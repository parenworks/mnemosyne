(in-package #:mnemosyne)

(defun project-home ()
  (asdf:system-source-directory :mnemosyne))

(defun project-name (directory)
  (car (last (pathname-directory directory))))

(defun project-directories (root)
  "Scan the source root and known group directories, not caches or recovery trees."
  (let ((seen (make-hash-table :test #'equal))
        (result nil))
    (dolist (group '("" "lisp/" "x-lisp-implementations/"))
      (let ((parent (merge-pathnames group root)))
        (when (uiop:directory-exists-p parent)
          (dolist (path (uiop:subdirectories parent))
            (let ((real (truename path)))
              (when (and (uiop:subpathp real root)
                         (not (uiop:string-prefix-p "." (project-name real)))
                         (probe-file (merge-pathnames ".git" real))
                         (not (gethash real seen)))
                (setf (gethash real seen) t)
                (push real result)))))))
    (sort result #'string-lessp :key #'namestring)))

(defun git-output (path &rest args)
  (multiple-value-bind (text errors code)
      (uiop:run-program (append (list "git" "--no-optional-locks" "-c" "core.fsmonitor=false"
                                      "-C" (namestring path)) args)
                        :output :string :error-output :string :ignore-error-status t)
    (declare (ignore errors))
    (when (zerop code) (string-right-trim '(#\Return #\Newline) text))))

(defun github-owner (url)
  ;; Never persist the URL: an HTTPS remote may contain embedded credentials.
  (when url
    (let* ((slash (position #\/ url :from-end t))
           (start (and slash (position-if (lambda (c) (find c ":/")) url
                                          :end slash :from-end t))))
      (when (and start (or (search "github.com/" url) (search "github.com:" url)
                           (search "github-" url)))
        (let ((owner (subseq url (1+ start) slash)))
          (when (and (plusp (length owner))
                     (every (lambda (c) (or (alphanumericp c) (char= c #\-))) owner))
            owner))))))

(defun status-field (lines name)
  (let ((line (find-if (lambda (line) (uiop:string-prefix-p name line)) lines)))
    (when line (subseq line (length name)))))

(defun describe-status (lines)
  (let* ((ab (status-field lines "# branch.ab "))
         (dirty (some (lambda (line) (not (uiop:string-prefix-p "# " line))) lines))
         (state (cond ((not lines) "Unavailable")
                      ((not (status-field lines "# branch.upstream ")) "No upstream")
                      ((not ab) "Tracking ref missing")
                      ((equal ab "+0 -0") nil)
                      ((uiop:string-prefix-p "+0 " ab) (format nil "Behind ~A" (subseq ab 4)))
                      ((uiop:string-suffix-p ab " -0") (format nil "Ahead ~A" (subseq ab 1 (position #\Space ab))))
                      (t (format nil "Diverged ~A" ab)))))
    (cond ((and dirty state) (format nil "Edit + ~A" state))
          (dirty "Modified")
          (state)
          (t "Clean"))))

(defun observe (path)
  (let* ((status (git-output path "status" "--porcelain=v2" "--branch" "--ignore-submodules=all"))
         (lines (when status (uiop:split-string status :separator '(#\Newline)))))
    (list :project/origin (or (github-owner (git-output path "config" "--get" "remote.origin.url")) "Local")
          :project/branch (or (status-field lines "# branch.head ") "?")
          :project/head (or (status-field lines "# branch.oid ") "?")
          :project/state (describe-status lines))))

(defun new-project (key path)
  (apply #'fields key :entry/kind "project" :entry/title (project-name path)
         :entry/created (get-universal-time) :project/path (namestring path) (observe path)))

(defun initialise (book)
  (when (zerop (basis book))
    (tx:transact (writer book) (new-project :self (project-home)))))

(defun refresh (book root)
  "Commit changed observations together. Missing projects retain their journal."
  (let* ((view (tx:transactor-db (writer book)))
         (paths (project-directories root))
         (changes
           (loop for path in paths
                 for found = (first (tx:view-lookup-value view :project/path (namestring path)))
                 append (if found
                            (let* ((id (d:datom-e found))
                                   (old (tx:view-pull view id)))
                              (loop for (key value) on (observe path) by #'cddr
                                    unless (equal value (getf old key))
                                      collect (d:make-datom id key value)))
                            (new-project (gensym "PROJECT") path)))))
    (dolist (project (entries book "project"))
      (unless (or (equal (git-state project) "Unavailable")
                  (probe-file (merge-pathnames ".git" (location project))))
        (push (d:make-datom (id project) :project/state "Unavailable") changes)))
    (when changes (tx:transact (writer book) changes))
    (length paths)))
