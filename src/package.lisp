(defpackage #:mnemosyne
  (:use #:cl)
  (:local-nicknames (#:tx #:kairos/transactor)
                    (#:d #:kairos/datom))
  (:export #:main))
