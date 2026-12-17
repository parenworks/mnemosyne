(require :asdf)
(let ((root (uiop:pathname-parent-directory-pathname
             (uiop:pathname-directory-pathname *load-truename*))))
  (push (merge-pathnames "kairos/" (uiop:pathname-parent-directory-pathname root))
        asdf:*central-registry*)
  (push root asdf:*central-registry*))

(let* ((args (uiop:command-line-arguments))
       (test-p (equal args '("test"))))
  (handler-case
      (progn
        (ql:quickload (if test-p :mnemosyne/tests :mnemosyne) :silent t)
        (if test-p (asdf:test-system :mnemosyne)
            (uiop:symbol-call :mnemosyne :main args)))
    (error (e)
      (format *error-output* "~&Mnemosyne: ~A~%" e)
      (uiop:quit 1))))
