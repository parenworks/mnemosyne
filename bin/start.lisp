(require :asdf)
(let ((root (uiop:pathname-parent-directory-pathname
             (uiop:pathname-directory-pathname *load-truename*))))
  (push (merge-pathnames "kairos/" (uiop:pathname-parent-directory-pathname root))
        asdf:*central-registry*)
  (push root asdf:*central-registry*))

(let* ((args (uiop:command-line-arguments))
       (test-p (equal args '("test")))
       (web-p (member args '(("web") ("web" "--edit") ("web" "--tailnet")
                             ("web" "--tailnet" "--edit")) :test #'equal)))
  (handler-case
      (progn
        (when web-p
          (let* ((parent (uiop:pathname-parent-directory-pathname
                          (uiop:pathname-parent-directory-pathname
                           (uiop:pathname-directory-pathname *load-truename*))))
                 (root (or (uiop:getenv-pathname "FLUXION_ROOT" :ensure-directory t)
                           (probe-file (merge-pathnames "Fluxion/" parent))
                           (merge-pathnames "_build/fluxion-integration/" parent))))
            (push (truename root) asdf:*central-registry*)
            (unless (equal (truename root) (truename (asdf:system-source-directory "fluxion")))
              (error "Could not load Fluxion from ~A" root))))
        (ql:quickload (cond (test-p :mnemosyne/tests) (web-p :mnemosyne/web) (t :mnemosyne))
                      :silent t)
        (cond (test-p (asdf:test-system :mnemosyne))
              (web-p (uiop:symbol-call :mnemosyne :start-web
                                       :editable (equal (car (last args)) "--edit")
                                       :tailnet (equal (second args) "--tailnet")))
              (t (uiop:symbol-call :mnemosyne :main args))))
    (error (e)
      (format *error-output* "~&Mnemosyne: ~A~%" e)
      (uiop:quit 1))))
