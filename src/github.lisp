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

(defun github-request (owner name branch)
  ;; Pass only the repository coordinates and ref. The local commit, notes,
  ;; directory and raw remote URL do not belong in the request.
  (multiple-value-bind (output stderr status)
      (uiop:run-program
       (list "timeout" "15" "gh" "api" "--hostname" "github.com" "graphql"
             "-f" (concatenate 'string "query=" *github-query*)
             "-f" (concatenate 'string "owner=" owner)
             "-f" (concatenate 'string "repo=" name)
             "-f" (concatenate 'string "branch=refs/heads/" branch))
       :output :string :error-output :string :ignore-error-status t)
    (declare (ignore stderr))
    (case status
      (0 (yason:parse output))
      (124 (error "GitHub timed out. Local Git state is unchanged."))
      (otherwise (error "Cannot read ~A/~A. Check gh login, repository access and connection."
                        owner name)))))

(defun json-at (object &rest keys)
  (loop for key in keys while object do (setf object (gethash key object)))
  object)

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

(defun github-summary (response branch head)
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
                 (t (format nil "Tips differ. Origin: ~A   /   direction not determined" remote)))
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
        (github-summary (github-request owner repo branch) branch head)))))
