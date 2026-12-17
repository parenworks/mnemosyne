(in-package #:mnemosyne)

(defun related-entries (book attribute value)
  (let ((view (tx:transactor-db (writer book))))
    (loop for ref in (tx:view-lookup-value view attribute value)
          collect (read-entry view (d:datom-e ref)))))

(defun github-label (item)
  (format nil "~A#~D" (repository item) (item-number item)))

(defun discussion-fields (id repo number pr-p previous)
  (let ((text (fetch-discussion repo number pr-p)))
    (append (unless (equal previous text) (fields id :remote/discussion text))
            (fields id :remote/downloaded (get-universal-time)))))

(defun save-discussion (book item)
  ;; Only publish a thread once every page of all three streams has arrived.
  (tx:transact (writer book)
               (discussion-fields (id item) (repository item) (item-number item)
                                  (typep item 'pull-request) (discussion item))))

(defun assign-priority (book item priority)
  (check-type priority (integer 0 4))
  (tx:transact (writer book) (fields (id item) :entry/priority priority)))

(defun item-fields (book project repo data &optional discussions)
  (let* ((number (gethash "number" data))
         (key (format nil "~D:~A#~D" (id project) (string-downcase repo) number))
         (view (tx:transactor-db (writer book)))
         (existing (first (tx:view-lookup-value view :remote/key key)))
         (id (if existing (d:datom-e existing) (gensym "ITEM")))
         (old (when existing (tx:view-pull view id)))
         (state (cond ((json-at data "pull_request" "merged_at") "Merged")
                      ((equal "closed" (gethash "state" data)) "Closed")
                      ((equal "open" (gethash "state" data)) "Open")
                      (t (error "Missing item state for ~A." key)))))
    (unless (and (typep number '(integer 1)) (stringp (gethash "title" data))
                 (stringp (gethash "updated_at" data)))
      (error "Incomplete GitHub item."))
    (append
     (unless existing
       (fields id :entry/kind (if (gethash "pull_request" data) "pr" "issue")
               :entry/created (get-universal-time) :remote/project (id project)
               :remote/key key :remote/repo repo :remote/number number))
     ;; Remote fields can change. Local priorities, task links and previously
     ;; downloaded discussions do not belong to this update.
     (loop for (attr value) on (list :entry/title (gethash "title" data)
                                    :remote/updated (gethash "updated_at" data)
                                    :remote/state state
                                    :remote/author (or (json-at data "user" "login") "[deleted]")
                                    :journal/body (or (gethash "body" data) ""))
             by #'cddr
           unless (equal value (getf old attr)) collect (d:make-datom id attr value))
     (when discussions
       (discussion-fields id repo number (gethash "pull_request" data)
                          (getf old :remote/discussion))))))

(defun updated-index (book project repo all-states)
  (let* ((endpoint (format nil "repos/~A/issues" repo))
         (items (github-get (format nil "~A?state=~A&per_page=100" endpoint
                                    (if all-states "all" "open")) :pages t))
         (seen (make-hash-table)))
    (dolist (data items)
      (let ((n (gethash "number" data)))
        (when (gethash n seen) (error "Item list changed during pagination; retry."))
        (setf (gethash n seen) t)))
    ;; Absence alone is not evidence of closure. Ask for the actual state.
    (dolist (old (related-entries book :remote/project (id project)))
      (when (and (string-equal repo (repository old)) (equal "Open" (remote-state old))
                 (not (gethash (item-number old) seen)))
        (let ((actual (github-get (format nil "~A/~D" endpoint (item-number old)))))
          (unless (eql (gethash "number" actual) (item-number old))
            (error "Item moved during sync."))
          (push actual items))))
    items))

(defun observation (project remote repo status tip body)
  (fields :observation :entry/kind "sync" :entry/title status :entry/created (get-universal-time)
          :sync/project (id project) :sync/remote remote :remote/repo repo
          :sync/tip (or tip "") :project/head (head project)
          :project/branch (branch project) :journal/body body))

(defun read-remote (book project remote owner name all-states discussions)
  (let* ((response (github-request owner name (branch project)))
         (data (json-at response "data" "repository"))
         (repo (json-at data "nameWithOwner"))
         (tip (json-at data "ref" "target" "oid")))
    (unless (and (not (gethash "errors" response)) (stringp repo))
      (error "Incomplete repository response."))
    (let* ((items (updated-index book project repo all-states))
           (status (compare-tips (location project) repo (branch project) (head project) tip))
           (summary (format nil "Release: ~A   /   ~D open issues   /   ~D open PRs"
                            (or (json-at data "latestRelease" "tagName") "none")
                            (json-at data "issues" "totalCount")
                            (json-at data "pullRequests" "totalCount"))))
      (values (append (observation project remote repo status tip summary)
                      (loop for item in items append (item-fields book project repo item discussions)))
              status))))

(defun sync-remote (book project remote owner name &key all-states discussions)
  (let ((repo (format nil "~A/~A" owner name)))
    (multiple-value-bind (datoms status)
        (handler-case (read-remote book project remote owner name all-states discussions)
          (error (e)
            (values (observation project remote repo "Failed" nil
                                 (if (typep e 'github-read-error) (princ-to-string e)
                                     "Unable to read GitHub data. Earlier items retained."))
                    "Failed")))
      ;; A failing durable write must propagate rather than masquerade as an API error.
      (tx:transact (writer book) datoms)
      status)))

(defun sync-projects (book projects &key progress all-states discussions)
  (let ((ok 0) (failed 0) (skipped 0) (total (length projects)))
    (loop for project in projects for index from 1
          for path = (location project)
          for seen = nil do
            (when (probe-file (merge-pathnames ".git" path))
              (dolist (remote '("origin" "upstream"))
                (multiple-value-bind (owner name)
                    (github-repository (git-output path "config" "--get"
                                                   (format nil "remote.~A.url" remote)))
                  (when (and owner (not (member (list owner name) seen :test #'equalp)))
                    (push (list owner name) seen)
                    (when progress
                      (funcall progress (format nil "~D/~D  ~A/~A" index total owner name)))
                    (let ((status (sync-remote book project remote owner name
                                               :all-states all-states :discussions discussions)))
                      (if (equal status "Failed") (incf failed) (incf ok))
                      (when progress
                        (funcall progress (format nil "~A/~A  ~A" owner name status))))))))
            (unless seen (incf skipped)))
    (values (format nil "Sync: ~D remotes checked, ~D failed, ~D projects skipped" ok failed skipped)
            failed)))

(defun last-origin-check (book project)
  (let* ((view (tx:transactor-db (writer book)))
         (refs (tx:view-lookup-value view :sync/project (id project))))
    (loop for ref in (sort (copy-list refs) #'> :key #'d:datom-e)
          for check = (read-entry view (d:datom-e ref))
          when (equal (remote-name check) "origin")
            return (and (not (equal (git-state project) "Unavailable"))
                        (equal (branch check) (branch project))
                        (equal (head check) (head project))
                        (string-equal (repository project) (repository check))
                        check))))
