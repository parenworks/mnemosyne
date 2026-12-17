(in-package #:mnemosyne)

(defun original-schema ()
  (kairos:defschema
    (:entry/kind :db.type/string)
    (:entry/title :db.type/string)
    (:entry/created :db.type/instant)
    (:entry/priority :db.type/integer)
    (:project/path :db.type/string :db.card/one :unique :identity)
    (:project/origin :db.type/string)
    (:project/branch :db.type/string)
    (:project/head :db.type/string)
    (:project/state :db.type/string)
    (:journal/project :db.type/ref)
    (:journal/body :db.type/string)
    (:journal/source :db.type/string)
    (:task/state :db.type/string)))

(defun add-sync-schema (schema)
  (let ((extra (kairos:defschema
                 (:kairos/migration :db.type/string)
                 (:remote/project :db.type/ref)
                 (:remote/repo :db.type/string)
                 (:remote/key :db.type/string :db.card/one :unique :identity)
                 (:remote/number :db.type/integer)
                 (:remote/author :db.type/string)
                 (:remote/updated :db.type/string)
                 (:remote/state :db.type/string)
                 (:remote/discussion :db.type/string)
                 (:remote/downloaded :db.type/instant)
                 (:project/repository :db.type/string)
                 (:sync/project :db.type/ref)
                 (:sync/remote :db.type/string)
                 (:sync/tip :db.type/string)
                 (:task/item :db.type/ref))))
    (loop for a being the hash-values of (kairos/schema:schema-attributes extra)
          do (kairos/schema:register-attribute schema a))
    schema))

(defun schema ()
  (add-sync-schema (original-schema)))

(defclass register-book ()
  ((writer :initarg :writer :reader writer)
   (key :initarg :key :initform nil :reader encryption-key)))

(defclass entry ()
  ((id :initarg :id :reader id)
   (title :initarg :entry/title :reader title)
   (created :initarg :entry/created :reader created)))

(defclass project (entry)
  ((path :initarg :project/path :reader location)
   (origin :initarg :project/origin :reader origin)
   (repository :initarg :project/repository :initform "" :reader repository)
   (branch :initarg :project/branch :reader branch)
   (head :initarg :project/head :reader head)
   (state :initarg :project/state :reader git-state)))

(defclass journal-entry (entry)
  ((project :initarg :journal/project :reader project-id)
   (source :initarg :journal/source :reader source)
   (body :initarg :journal/body :reader body)))

(defclass task (journal-entry)
  ((priority :initarg :entry/priority :reader priority)
   (item :initarg :task/item :initform nil :reader task-item)
   (state :initarg :task/state :reader task-state)))

(defclass github-item (entry)
  ((project :initarg :remote/project :reader project-id)
   (repository :initarg :remote/repo :reader repository)
   (key :initarg :remote/key :reader remote-key)
   (number :initarg :remote/number :reader item-number)
   (author :initarg :remote/author :reader author)
   (updated :initarg :remote/updated :reader updated)
   (state :initarg :remote/state :reader remote-state)
   (priority :initarg :entry/priority :initform nil :reader priority)
   (body :initarg :journal/body :reader body)
   (discussion :initarg :remote/discussion :initform nil :reader discussion)
   (downloaded :initarg :remote/downloaded :initform nil :reader downloaded)))

(defclass issue (github-item) ())
(defclass pull-request (github-item) ())

(defclass sync-record (entry)
  ((project :initarg :sync/project :reader project-id)
   (repository :initarg :remote/repo :reader repository)
   (remote :initarg :sync/remote :reader remote-name)
   (branch :initarg :project/branch :reader branch)
   (head :initarg :project/head :reader head)
   (tip :initarg :sync/tip :reader remote-tip)
   (body :initarg :journal/body :reader body)))

(defun basis (book)
  (tx:basis-tx-id (tx:transactor-db (writer book))))

(defun fields (id &rest pairs)
  (loop for (key value) on pairs by #'cddr collect (d:make-datom id key value)))

(defun read-entry (view id)
  (let* ((data (tx:view-pull view id))
         (kind (getf data :entry/kind))
         (class (cdr (assoc kind '(("project" . project) ("note" . journal-entry)
                                   ("task" . task) ("issue" . issue) ("pr" . pull-request)
                                   ("sync" . sync-record)) :test #'equal))))
    (unless class (error "No register entry ~D." id))
    (remf data :entry/kind)
    (apply #'make-instance class :id id data)))

(defun entries (book kind)
  (let ((view (tx:transactor-db (writer book))))
    (loop for datom in (tx:view-lookup-value view :entry/kind kind)
          collect (read-entry view (d:datom-e datom)))))

(defun journal-fields (project title body source &optional priority)
  (when (or (zerop (length (string-trim '(#\Space #\Tab) title)))
            (and (not priority) (zerop (length body))))
    (error "A title and note text are required."))
  (when priority (check-type priority (integer 0 4)))
  (append (fields :entry :entry/kind (if priority "task" "note")
                  :entry/created (get-universal-time) :entry/title title
                  :journal/project project :journal/body body :journal/source source)
          (when priority
            (fields :entry :entry/priority priority :task/state "Open"))))

(defun add-entry (book project title body &key (source "Manual") priority item)
  (when item
    (unless (and priority (= (project-id item) (id project)))
      (error "A follow-up needs its parent project and a priority.")))
  (tx:transact (writer book)
               (append (journal-fields (id project) title body source priority)
                       (when item (fields :entry :task/item (id item))))))

(defun change-task (book task &key (priority (priority task)) (state (task-state task)))
  (check-type priority (integer 0 4))
  (unless (member state '("Open" "Waiting" "Blocked" "Done") :test #'equal)
    (error "Unknown task state: ~A" state))
  (tx:transact (writer book) (fields (id task) :entry/priority priority :task/state state)))

(defun migrate-original (tx path key)
  (let* ((book (make-instance 'register-book :writer tx :key key))
         (file (loop for n from 1
                     for dest = (make-pathname :defaults (pathname path) :type "kdb"
                                               :name (format nil "~A-pre-sync-~D"
                                                             (pathname-name path) n))
                     unless (probe-file dest) return dest)))
    (unwind-protect
         (progn
           (kairos/backup:backup-to-file tx file)
           (unless (= (basis book) (verify-backup file key))
             (error "Pre-upgrade verification failed."))
           (kairos/migration:apply-migration
            tx (kairos/migration:make-migration
                :name :mnemosyne-sync
                :up (lambda (candidate)
                      (add-sync-schema (tx:transactor-schema candidate))
                      (tx:transact candidate (fields :migration :kairos/migration "MNEMOSYNE-SYNC")))))
           (prog1 tx (setf tx nil)))
      (when tx (kairos/storage/wal:wal-close (tx:transactor-wal tx))))))

(defun open-book (path key)
  (if (eq path :memory)
      (make-instance 'register-book :writer (tx:make-transactor :schema (schema)) :key key)
      (progn
        (ensure-directories-exist path)
        (flet ((recover (schema)
                 (kairos/checkpoint:make-transactor-with-checkpoint
                  path :schema schema :encryption-key key)))
          ;; Migrate only after Kairos has verified every old record against
          ;; the original fingerprint. Never reinterpret a broken WAL.
          (make-instance 'register-book :key key
                         :writer (handler-case (recover (schema))
                                   (simple-error (problem)
                                     (let ((old (ignore-errors (recover (original-schema)))))
                                       (unless old (error problem))
                                       (migrate-original old path key)))))))))

(defmacro with-book ((book path &optional key) &body body)
  `(let ((,book (open-book ,path ,key)))
     (unwind-protect (progn ,@body)
       (let ((wal (tx:transactor-wal (writer ,book))))
         (when wal (kairos/storage/wal:wal-close wal))))))

(defun timestamp (time &optional filename-p)
  (multiple-value-bind (ss mm hh day month year) (decode-universal-time time 0)
    (format nil "~4,'0D-~2,'0D-~2,'0D~A~2,'0D~A~2,'0D~A~2,'0DZ"
            year month day (if filename-p "T" " ") hh (if filename-p "" ":") mm
            (if filename-p "" ":") ss)))

(defun verify-backup (file key)
  (let* ((tx (kairos/backup:restore-from-file file :encryption-key key))
         (book (make-instance 'register-book :writer tx)))
    (unless (some (lambda (project)
                    (and (plusp (length (title project)))
                         (plusp (length (location project)))))
                  (entries book "project"))
      (error "Missing Mnemosyne project record."))
    (basis book)))

(defun restore-copy (file directory key)
  "Create a separate register. Never replace or switch the current register."
  (let* ((expected (verify-backup file key))
         (root (uiop:ensure-directory-pathname directory))
         (path (merge-pathnames "register.log" root)))
    (sb-posix:mkdir (namestring root) #o700)
    (let* ((restored (kairos/backup:restore-from-file file :wal-path path :encryption-key key))
           (wal (tx:transactor-wal restored)))
      (kairos/storage/wal:wal-close wal))
    (with-book (copy path key)
      (unless (or (= expected (basis copy))
                  (and (= (1+ expected) (basis copy))
                       (tx:view-lookup-value (tx:transactor-db (writer copy))
                                             :kairos/migration "MNEMOSYNE-SYNC")))
        (error "Restored register basis mismatch.")))
    path))

(defun backup (book directory)
  (let* ((dir (or (uiop:directory-exists-p directory)
                  (error "Choose an existing backup directory.")))
         (name (format nil "mnemosyne-~A-b~D.kdb" (timestamp (get-universal-time) t)
                       (basis book)))
         (file (merge-pathnames name dir)))
    ;; Reserve a new name exclusively before Kairos atomically publishes the snapshot.
    (with-open-file (out file :direction :output :if-exists :error)
      (finish-output out))
    (kairos/backup:backup-to-file (writer book) file :encryption-key (encryption-key book))
    (unless (= (basis book) (verify-backup file (encryption-key book)))
      (error "Backup basis mismatch."))
    file))
