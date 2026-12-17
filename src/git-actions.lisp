(in-package #:mnemosyne)

(defstruct (git-plan (:type list)) path branch remote source upstream head target)

(defun git-plan-for (project)
  "Resolve the checked-out branch's configured upstream, not GitHub's default branch."
  (let* ((path (location project))
         (top (git-output path "rev-parse" "--show-toplevel"))
         (ref (git-output path "symbolic-ref" "--quiet" "HEAD")))
    (unless (and top (probe-file (merge-pathnames ".git" path))
                 (equal (truename (uiop:ensure-directory-pathname top)) (truename path)))
      (error "Selected checkout unavailable."))
    (unless (and ref (uiop:string-prefix-p "refs/heads/" ref))
      (error "Detached HEAD: switch to a branch first."))
    (let* ((tracking (git-output path "for-each-ref" "--count=1"
                                 "--format=%(upstream:remotename)%09%(upstream:remoteref)%09%(upstream)"
                                 ref))
           (fields (when tracking (uiop:split-string tracking :separator '(#\Tab))))
           (head (git-output path "rev-parse" "--verify" "HEAD")))
      (unless head (error "No local commit to compare."))
      (destructuring-bind (&optional remote source upstream) fields
        (unless (and source upstream (plusp (length remote)) (not (equal remote "."))
                     (not (char= #\- (char remote 0)))
                     (uiop:string-prefix-p "refs/heads/" source)
                     (equal upstream (format nil "refs/remotes/~A/~A" remote (subseq source 11)))
                     (git-output path "remote" "get-url" remote))
          (error "No standard remote tracking branch. Configure the upstream in Git."))
        (make-git-plan :path path :branch ref :remote remote :source source :upstream upstream
                       :head head :target (git-output path "rev-parse" "--verify" upstream))))))

(defun tracking-label (plan)
  (subseq (git-plan-upstream plan) (length "refs/remotes/")))

(defun fetch-tracking (project plan)
  (unless (equal plan (git-plan-for project)) (error "Checkout changed. Inspect it again."))
  (multiple-value-bind (output stderr code)
      (uiop:run-program
       (list "timeout" "60" "git" "-C" (git-plan-path plan) "fetch"
             "--no-tags" "--no-prune" "--no-recurse-submodules" "--no-write-fetch-head"
             "--refmap=" "--" (git-plan-remote plan)
             (format nil "~A:~A" (git-plan-source plan) (git-plan-upstream plan)))
       :output nil :error-output nil :ignore-error-status t)
    (declare (ignore output stderr))
    (unless (zerop code) (error "Fetch failed or timed out. Check the configured remote in Git.")))
  (let ((next (git-plan-for project)))
    (unless (and (equal (git-plan-head next) (git-plan-head plan))
                 (equal (git-plan-branch next) (git-plan-branch plan))
                 (equal (git-plan-upstream next) (git-plan-upstream plan)))
      (error "Branch changed during fetch. Review again."))
    next))

(defun update-blocker (plan)
  (let ((path (git-plan-path plan)) (head (git-plan-head plan)) (target (git-plan-target plan)))
    (cond ((null target) "Tracking ref missing. Fetch first.")
          ((equal head target) "Already up to date.")
          ((not (git-output path "merge-base" "--is-ancestor" head target))
           "Not a fast-forward: ahead, diverged or incomplete history.")
          ((not (equal "" (git-output path "status" "--porcelain=v1" "--untracked-files=normal"
                                      "--ignore-submodules=none")))
           "Local changes or untracked files. Update blocked.")
          ((some (lambda (name)
                   (let ((file (git-output path "rev-parse" "--path-format=absolute" "--git-path" name)))
                     (or (null file) (probe-file file))))
                 '("MERGE_HEAD" "REBASE_HEAD" "CHERRY_PICK_HEAD" "REVERT_HEAD" "BISECT_START"
                   "rebase-merge" "rebase-apply" "sequencer" "index.lock"))
           "A Git operation is in progress."))))

(defun bounded-diff (stream)
  ;; Drain the child even when the patch is too large to keep in the TUI.
  (let* ((buffer (make-string 65536))
         (size (read-sequence buffer stream)))
    (if (and (= size (length buffer)) (peek-char nil stream nil))
        (let ((discard (make-string 8192)))
          (loop while (plusp (read-sequence discard stream)))
          (concatenate 'string buffer (format nil "~%[Diff truncated. Inspect the full patch in Git.]")))
        (subseq buffer 0 size))))

(defun patch-lines (path from &optional to)
  (multiple-value-bind (text stderr status)
      (uiop:run-program
       (append (list "git" "--no-optional-locks" "-C" path "diff" "--no-ext-diff"
                     "--no-textconv" "--no-color" "--stat" "--patch" from)
               (when to (list to)) (list "--"))
       :output #'bounded-diff :error-output nil :ignore-error-status t)
    (declare (ignore stderr))
    (unless (zerop status) (error "Cannot read diff."))
    (uiop:split-string text :separator '(#\Newline))))

(defun review-lines (plan)
  (let ((path (git-plan-path plan)) (head (git-plan-head plan)) (target (git-plan-target plan)))
    (unless target (error "Tracking ref missing. Press F to fetch."))
    (append
     (list (format nil "~A -> ~A" (subseq (git-plan-branch plan) 11) (tracking-label plan))
           (format nil "Local     ~A" head) (format nil "Upstream  ~A" target)
           (or (update-blocker plan) "Fast-forward available.") "")
     (unless (equal target head)
       (append (list "Upstream commits (latest 20)")
               (uiop:split-string
                (or (git-output path "log" "--no-color" "--oneline" "-20"
                                (format nil "~A..~A" head target) "--") "") :separator '(#\Newline))
               (list "" "Tip comparison: local -> upstream") (patch-lines path head target)))
     (list "" "Working tree against HEAD (tracked files)") (patch-lines path head))))

(defun fast-forward (project reviewed)
  (let ((current (git-plan-for project)))
    (unless (equal reviewed current) (error "Checkout changed since preview. Fetch again."))
    (let ((blocked (update-blocker current)))
      (when blocked (error "~A" blocked)))
    ;; Pin the reviewed object rather than resolving a moving ref in merge.
    (unless (git-output (git-plan-path current) "-c" "submodule.recurse=false"
                        "merge" "--ff-only" "--no-autostash" "--no-overwrite-ignore"
                        "--no-edit" (git-plan-target current))
      (error "Git refused the fast-forward. Inspect the checkout."))
    (unless (equal (git-plan-head (git-plan-for project)) (git-plan-target current))
      (error "HEAD differs from the reviewed commit. Inspect the checkout."))))
