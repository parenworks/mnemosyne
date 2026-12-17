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
