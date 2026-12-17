(asdf:defsystem "mnemosyne"
  :description "A local development register and journal backed by Kairos"
  :version "0.1.0"
  :depends-on ("kairos" "sb-posix")
  :serial t
  :components ((:module "src"
                :serial t
                :components ((:file "package")
                             (:file "register")
                             (:file "projects")
                             (:file "screen")
                             (:file "terminal")
                             (:file "main"))))
  :in-order-to ((test-op (test-op "mnemosyne/tests"))))

(asdf:defsystem "mnemosyne/tests"
  :depends-on ("mnemosyne" "fiveam")
  :components ((:file "tests/register"))
  :perform (test-op (op system)
             (unless (uiop:symbol-call :fiveam :run! :mnemosyne)
               (error "Mnemosyne tests failed."))))
