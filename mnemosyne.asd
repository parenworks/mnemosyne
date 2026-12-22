(asdf:defsystem "mnemosyne"
  :description "A local development register and journal backed by Kairos"
  :license "AGPL-3.0-or-later"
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
  :license "AGPL-3.0-or-later"
  :depends-on ("mnemosyne" "fluxion/hunchentoot" "fluxion/client" "bordeaux-threads")
  :serial t
  :components ((:file "src/web")
               (:file "src/web-render")
               (:static-file "src/register.css")
               (:module "src/fonts"
                :components ((:static-file "alegreya-sans-400.woff2")
                             (:static-file "alegreya-sans-700.woff2")
                             (:static-file "alegreya-sans-OFL.txt")
                             (:static-file "fraunces-500.woff2")
                             (:static-file "fraunces-OFL.txt")))))

(asdf:defsystem "mnemosyne/tests"
  :license "AGPL-3.0-or-later"
  :depends-on ("mnemosyne" "fiveam")
  :serial t
  :components ((:file "tests/register")
               (:file "tests/layout")
               (:file "tests/github")
               (:file "tests/workspace"))
  :perform (test-op (op system)
             (unless (uiop:symbol-call :fiveam :run! :mnemosyne)
               (error "Mnemosyne tests failed."))))
