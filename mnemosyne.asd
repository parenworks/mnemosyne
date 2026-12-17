(asdf:defsystem "mnemosyne"
  :description "A local development register and journal backed by Kairos"
  :version "0.3.0"
  :depends-on ("kairos" "sb-posix" "yason")
  :serial t
  :components ((:module "src"
                :serial t
                :components ((:file "package")
                             (:file "register")
                             (:file "projects")
                             (:file "git-actions")
                             (:file "github")
                             (:file "sync")
                             (:file "workspace")
                             (:file "automation")
                             (:file "screen")
                             (:file "terminal")
                             (:file "main"))))
  :in-order-to ((test-op (test-op "mnemosyne/tests"))))

(asdf:defsystem "mnemosyne/tests"
  :depends-on ("mnemosyne" "fiveam")
  :serial t
  :components ((:file "tests/register")
               (:file "tests/layout")
               (:file "tests/github")
               (:file "tests/workspace"))
  :perform (test-op (op system)
             (unless (uiop:symbol-call :fiveam :run! :mnemosyne)
               (error "Mnemosyne tests failed."))))
