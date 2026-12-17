(in-package #:mnemosyne)

(defun schema ()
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
   (branch :initarg :project/branch :reader branch)
   (head :initarg :project/head :reader head)
   (state :initarg :project/state :reader git-state)))

(defclass journal-entry (entry)
  ((project :initarg :journal/project :reader project-id)
   (source :initarg :journal/source :reader source)
   (body :initarg :journal/body :reader body)))

(defclass task (journal-entry)
  ((priority :initarg :entry/priority :reader priority)
   (state :initarg :task/state :reader task-state)))

(defun basis (book)
  (tx:basis-tx-id (tx:transactor-db (writer book))))

(defun fields (id &rest pairs)
  (loop for (key value) on pairs by #'cddr collect (d:make-datom id key value)))

(defun read-entry (view id)
  (let* ((data (tx:view-pull view id))
         (kind (getf data :entry/kind))
         (class (cdr (assoc kind '(("project" . project) ("note" . journal-entry)
                                   ("task" . task)) :test #'equal))))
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

(defun add-entry (book project title body &key (source "Manual") priority)
  (tx:transact (writer book) (journal-fields (id project) title body source priority)))

(defun change-task (book task &key (priority (priority task)) (state (task-state task)))
  (check-type priority (integer 0 4))
  (unless (member state '("Open" "Waiting" "Blocked" "Done") :test #'equal)
    (error "Unknown task state: ~A" state))
  (tx:transact (writer book) (fields (id task) :entry/priority priority :task/state state)))

(defun open-book (path key)
  (if (eq path :memory)
      (make-instance 'register-book :writer (tx:make-transactor :schema (schema)) :key key)
      (progn
        (ensure-directories-exist path)
        (make-instance 'register-book :key key
                       :writer (kairos/checkpoint:make-transactor-with-checkpoint
                                path :schema (schema) :encryption-key key)))))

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
      (unless (= expected (basis copy)) (error "Restored register basis mismatch.")))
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
