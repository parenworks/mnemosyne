(in-package #:mnemosyne)

(defparameter *github-query*
  "query($owner:String!, $repo:String!, $branch:String!) {
     repository(owner:$owner, name:$repo) {
       nameWithOwner
       defaultBranchRef { name target { oid } }
       ref(qualifiedName:$branch) { target { oid } }
       latestRelease { tagName }
       pullRequests(first:8, states:OPEN, orderBy:{field:UPDATED_AT,direction:DESC}) {
         totalCount nodes { number title reviewDecision comments { totalCount } }
       }
       issues(first:8, states:OPEN, orderBy:{field:UPDATED_AT,direction:DESC}) {
         totalCount nodes { number title comments { totalCount } }
       }
     }
   }")

(define-condition github-read-error (error)
  ((reason :initarg :reason :reader read-error-reason))
  (:report (lambda (condition stream) (write-string (read-error-reason condition) stream))))

(defun github-read (args &key (seconds 15))
  ;; Only retry transient reads. Never retry rate-limit or permission errors.
  (loop for attempt from 1 to 2 do
    (multiple-value-bind (text stderr status)
        (uiop:run-program (append (list "timeout" (princ-to-string seconds)
                                        "gh" "api" "--hostname" "github.com") args)
                          :output :string :error-output :string :ignore-error-status t)
      (when (zerop status) (return (yason:parse text)))
      (let ((timeout (or (= status 124) (search "timeout" stderr :test #'char-equal))))
        (unless (and (= attempt 1)
                     (or timeout (search "connection reset" stderr)
                         (search "HTTP 502" stderr) (search "HTTP 503" stderr)))
          (error 'github-read-error
                 :reason (if timeout "GitHub timed out. Try again later."
                             "GitHub read failed. Check gh access and rate limits.")))))))

(defun github-request (owner name branch)
  ;; Pass only the repository coordinates and ref. The local commit, notes,
  ;; directory and raw remote URL do not belong in the request.
  (github-read (list "graphql" "-f" (concatenate 'string "query=" *github-query*)
                     "-f" (concatenate 'string "owner=" owner)
                     "-f" (concatenate 'string "repo=" name)
                     "-f" (concatenate 'string "branch=refs/heads/" branch))))

(defun json-at (object &rest keys)
  (loop for key in keys while object do (setf object (gethash key object)))
  object)

(defun annotate-pulls (owner name items)
  ;; The REST issues index omits PR review and mergeability information.
  ;; Fetch metadata in bounded batches without downloading private threads.
  (loop for tail = (remove-if-not (lambda (item) (gethash "pull_request" item)) items)
          then (nthcdr 40 tail)
        while tail
        for batch = (subseq tail 0 (min 40 (length tail)))
        for query = (with-output-to-string (out)
                      (write-string "query($owner:String!,$repo:String!){repository(owner:$owner,name:$repo){" out)
                      (loop for item in batch for i from 0
                            do (format out "p~D:pullRequest(number:~D){mergeable reviews{totalCount} reviewThreads{totalCount}} "
                                       i (gethash "number" item)))
                      (write-string "}}" out))
        for result = (github-read (list "graphql" "-f" (concatenate 'string "query=" query)
                                        "-f" (concatenate 'string "owner=" owner)
                                        "-f" (concatenate 'string "repo=" name)))
        do (when (gethash "errors" result) (error "Incomplete review information."))
           (loop for item in batch for i from 0
                 for node = (json-at result "data" "repository" (format nil "p~D" i))
                 do (unless node (error "PR missing from GitHub."))
                    (setf (gethash "reviews" item) (json-at node "reviews" "totalCount")
                          (gethash "threads" item) (json-at node "reviewThreads" "totalCount")
                          (gethash "mergeable" item) (gethash "mergeable" node)))))

(defun github-items (connection label)
  (let ((count (gethash "totalCount" connection))
        (items (gethash "nodes" connection)))
    (cons (format nil "~D open ~A~P~@[   /   latest ~D~]" count label count
                  (when (> count (length items)) (length items)))
          (loop for item in items
                for comments = (json-at item "comments" "totalCount")
                collect (format nil "#~D  ~A  (~D comment~:P)~@[  ~A~]"
                                (gethash "number" item) (gethash "title" item)
                                comments (gethash "reviewDecision" item))))))

(defun github-get (endpoint &key pages)
  (let ((result (github-read (append (list "--method" "GET" endpoint)
                                     (when pages '("--paginate" "--slurp")))
                             :seconds (if pages 90 15))))
    (if pages
        (progn
          (unless (and (consp result) (every #'listp result))
            (error "Expected a complete set of GitHub pages."))
          (loop for page in result append page))
        result)))

(defun commit-id-p (text)
  (and (stringp text) (= 40 (length text)) (every (lambda (c) (digit-char-p c 16)) text)))

(defun comparison-label (ahead behind)
  (cond ((and (plusp ahead) (plusp behind)) (format nil "Diverged +~D -~D" ahead behind))
        ((plusp ahead) (format nil "Ahead ~D" ahead))
        ((plusp behind) (format nil "Behind ~D" behind))
        (t "Matched")))

(defun compare-tips (path repo branch head remote)
  (cond ((equal branch "(detached)") "Detached")
        ((not (commit-id-p head)) "Unborn")
        ((not remote) "No remote branch")
        ((not (commit-id-p remote)) "Unknown")
        ((equal remote head) "Matched")
        (t
         ;; Count locally when both commits are present, including unpushed
         ;; work. A shallow boundary can invalidate those counts.
         (let* ((range (format nil "~A...~A" head remote))
                (counts (when (and path (equal "false" (git-output path "rev-parse" "--is-shallow-repository")))
                          (git-output path "rev-list" "--left-right" "--count" range "--"))))
           (if counts
               (apply #'comparison-label (mapcar #'parse-integer (uiop:split-string counts)))
               ;; GitHub counts HEAD relative to BASE. Here HEAD is remote.
               (handler-case
                   (let ((data (github-get (format nil "repos/~A/compare/~A?per_page=1" repo range))))
                     (comparison-label (gethash "behind_by" data) (gethash "ahead_by" data)))
                 (error () "Unknown")))))))

(defun github-summary (response branch head &optional path)
  (let* ((repo (json-at response "data" "repository"))
         (default (json-at repo "defaultBranchRef" "name"))
         (remote (json-at repo "ref" "target" "oid")))
    (when (or (gethash "errors" response) (null repo))
      (error "Incomplete GitHub response. No observation saved."))
    (append
     (list (format nil "~A   /   ~A" (gethash "nameWithOwner" repo) (timestamp (get-universal-time)))
           (format nil "Release   ~A" (or (json-at repo "latestRelease" "tagName") "None published"))
           (if default
               (format nil "Default   ~A   ~A" default (json-at repo "defaultBranchRef" "target" "oid"))
               "No default branch")
           (format nil "Local     ~A   ~A" branch head)
           (cond ((equal branch "(detached)") "Detached HEAD: no branch comparison")
                 ((null remote) "No same-named branch on origin")
                 ((equal remote head) "Branch tips match")
                 (t (format nil "Tips differ. Origin: ~A   /   Local: ~A" remote
                            (compare-tips path (gethash "nameWithOwner" repo) branch head remote))))
           "")
     (github-items (gethash "pullRequests" repo) "pull request")
     (list "")
     (github-items (gethash "issues" repo) "issue"))))

(defun check-github (project)
  (let ((path (location project)))
    (unless (probe-file (merge-pathnames ".git" path)) (error "Checkout unavailable."))
    (multiple-value-bind (owner repo)
        (github-repository (git-output path "config" "--get" "remote.origin.url"))
      (unless owner (error "The selected checkout has no recognised GitHub origin."))
      (let ((branch (or (git-output path "symbolic-ref" "--short" "-q" "HEAD") "(detached)"))
            (head (or (git-output path "rev-parse" "--verify" "HEAD") "(initial)")))
        (github-summary (github-request owner repo branch) branch head path)))))

(defun event-time (event)
  (or (gethash "submitted_at" event) (gethash "created_at" event) ""))

(defun event-lines (events)
  (with-output-to-string (out)
    (dolist (event (stable-sort events #'string< :key #'event-time))
      (format out "~A   ~A   ~A~@[   ~A~]~%~A~%~%"
              (event-time event) (or (json-at event "user" "login") "[deleted]")
              (or (gethash "state" event) (if (gethash "path" event) "Inline" "Comment"))
              (gethash "path" event) (or (gethash "body" event) "")))))

(defun fetch-discussion (repo number pr-p)
  (flet ((read-events (kind suffix)
           (github-get (format nil "repos/~A/~A/~D/~A?per_page=100"
                               repo kind number suffix)
                       :pages t)))
    (event-lines
     (append (read-events "issues" "comments")
             (when pr-p
               (append (read-events "pulls" "reviews") (read-events "pulls" "comments")))))))
