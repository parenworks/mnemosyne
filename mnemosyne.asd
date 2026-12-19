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

(asdf:defsystem "mnemosyne/web"
  :description "Local read-only development register for Fluxion"
  :depends-on ("mnemosyne" "fluxion/hunchentoot" "fluxion/client" "bordeaux-threads")
  :serial t
  :components ((:file "src/web")
               (:file "src/web-render")
               (:static-file "src/register.css")
               (:static-file "src/landscape.svg")))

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
