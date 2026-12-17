(in-package #:mnemosyne)
(fiveam:in-suite :mnemosyne)

(fiveam:test github-origin-coordinates
  (dolist (url '("github-example:example/Tools.el.git" "https://github.com/example/Tools.el"
                 "git@github.com:example/Tools.el.git" "ssh://git@github.com/example/Tools.el.git"))
    (fiveam:is (equal '("example" "Tools.el") (multiple-value-list (github-repository url)))))
  (dolist (url '(nil "/tmp/github.com/example/Tools" "https://other.test/example/Tools"
                 "https://github.com/example/Tools/issues"))
    (fiveam:is (null (github-repository url)))))

(fiveam:test github-branch-is-not-the-default
  (let* ((response (yason:parse
                    "{\"data\":{\"repository\":{\"nameWithOwner\":\"example/Tools\",
                      \"defaultBranchRef\":{\"name\":\"main\",\"target\":{\"oid\":\"aaa\"}},
                      \"ref\":{\"target\":{\"oid\":\"bbb\"}},\"latestRelease\":null,
                      \"pullRequests\":{\"totalCount\":9,\"nodes\":[{\"number\":12,
                        \"title\":\"Fix alignment\",\"reviewDecision\":\"CHANGES_REQUESTED\",
                        \"comments\":{\"totalCount\":1}}]},
                      \"issues\":{\"totalCount\":0,\"nodes\":[]}}}}"))
         (preview (github-summary response "topic" "bbb")))
    (fiveam:is (member "Branch tips match" preview :test #'equal))
    (fiveam:is (some (lambda (s) (search "9 open pull requests" s)) preview))
    (fiveam:is (some (lambda (s) (search "#12  Fix alignment  (1 comment)  CHANGES_REQUESTED" s)) preview))
    (fiveam:is (some (lambda (s) (search "Tips differ" s)) (github-summary response "topic" "aaa")))
    (remhash "ref" (json-at response "data" "repository"))
    (fiveam:is (member "No same-named branch on origin" (github-summary response "topic" "aaa")
                       :test #'equal))
    (setf (gethash "errors" response) '("partial result"))
    (fiveam:signals error (github-summary response "topic" "aaa"))))

(fiveam:test github-journal-is-opt-in
  (with-book (b :memory)
    (initialise b)
    (let ((ui (make-instance 'console :book b)))
      (flet ((preview ()
               (setf (github-lines ui) '("example/Tools" "PR #12") (detail-offset ui) 0)))
        (preview)
        (perform ui :escape nil)
        (perform ui #\a nil)
        (fiveam:is (= 1 (basis b)))
        (preview)
        (perform ui #\a nil)
        (fiveam:is (= 2 (basis b)))
        (fiveam:is (equal "GitHub" (source (first (rows ui)))))
        (fiveam:is (= (id (first (projects b))) (project-id (first (rows ui)))))))))

(fiveam:test branch-classification
  (fiveam:is (equal "Behind 2" (comparison-label 0 2)))
  (fiveam:is (equal "Ahead 4" (comparison-label 4 0)))
  (fiveam:is (equal "Diverged +2 -7" (comparison-label 2 7)))
  (let ((oid (make-string 40 :initial-element #\a)))
    (fiveam:is (equal "Matched" (compare-tips nil nil "main" oid oid)))
    (fiveam:is (equal "No remote branch" (compare-tips nil nil "topic" oid nil)))
    (fiveam:is (equal "Detached" (compare-tips nil nil "(detached)" oid nil)))
    (fiveam:is (equal "Unborn" (compare-tips nil nil "main" "(initial)" oid)))))

(fiveam:test remote-change-preserves-follow-up
  (with-book (book :memory)
    (initialise book)
    (let* ((project (first (projects book)))
           (data (yason:parse "{\"number\":12,\"title\":\"New feature\",\"state\":\"open\",
                   \"updated_at\":\"2026-12-01\",\"pull_request\":{},\"body\":\"Original\"}")))
      (flet ((update (repo) (item-fields book project repo data)))
        (tx:transact (writer book) (update "sample/tools"))
        (fiveam:is (null (update "sample/tools")))
        (let* ((item (first (entries book "pr")))
               (before (basis book)))
          (assign-priority book item 0)
          (add-entry book project "Respond" "" :priority 1 :item item)
          (setf (gethash "title" data) "Edited" (gethash "state" data) "closed"
                (gethash "merged_at" (gethash "pull_request" data)) "2026-12-17")
          (tx:transact (writer book) (update "sample/tools"))
          (let ((now (first (entries book "pr"))))
            (fiveam:is (equal "Merged" (remote-state now)))
            (fiveam:is (equal "Edited" (title now)))
            (fiveam:is (= 0 (priority now)))
            (fiveam:is (= (id now) (task-item (first (entries book "task")))))
            (fiveam:is (equal "Open" (remote-state (read-entry
                                                   (tx:db-as-of (tx:transactor-db (writer book)) before)
                                                   (id item)))))))
        (tx:transact (writer book) (update "other/tools"))
        (fiveam:is (= 2 (length (entries book "pr"))))))))

(fiveam:test upgrade-previous-register-and-restore
  (uiop:with-temporary-file (:pathname path :stream stream :keep t)
    (close stream)
    (let* ((root (uiop:ensure-directory-pathname (format nil "~A-data" path)))
           (log (merge-pathnames "book.log" root))
           (key (kairos/crypto:derive-keys (make-array 32 :element-type '(unsigned-byte 8)
                                                      :initial-element 17))))
      (sb-posix:mkdir (namestring root) #o700)
      (unwind-protect
           (progn
             (let* ((old (kairos/checkpoint:make-transactor-with-checkpoint
                          log :schema (original-schema) :encryption-key key))
                    (book (make-instance 'register-book :writer old :key key)))
               (unwind-protect
                    (progn
                      (tx:transact old
                                   (append (fields :self :entry/kind "project" :entry/title "mnemosyne"
                                                   :entry/created 0 :project/path (namestring (project-home))
                                                   :project/origin "Local" :project/head "(initial)"
                                                   :project/branch "main" :project/state "No upstream")
                                           (journal-fields :self "Original ADR" "Decisions" "ADR 0001")))
                      (add-entry book (first (projects book)) "Old note" "Before migration"))
                 (kairos/storage/wal:wal-close (tx:transactor-wal old))))
             (with-book (book log key)
               (fiveam:is (= 3 (basis book)))
               (fiveam:is (= 2 (length (entries book "note")))))
             (let ((archive (merge-pathnames "book-pre-sync-1.kdb" root)))
               (fiveam:is (= 2 (verify-backup archive key)))
               (fiveam:signals error (verify-backup archive nil))
               (with-book (copy (restore-copy archive (merge-pathnames "copy/" root) key) key)
                 (fiveam:is (find "Before migration" (entries copy "note") :key #'body :test #'equal))))
             (with-book (book log key) (fiveam:is (= 3 (basis book)))))
        (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)
        (delete-file path)))))
