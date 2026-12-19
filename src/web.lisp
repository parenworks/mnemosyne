(in-package #:mnemosyne)

;; Every list, count and detail in an index belongs to one immutable basis.
(defstruct web-index book sections by-id syncs)

(defun sync-key (entry)
  (cons (if (typep entry 'project) (id entry) (project-id entry))
        (string-downcase (repository entry))))

(defun web-syncs (book)
  ;; A snapshot may be newer than its GitHub data. Keep the latest attempt
  ;; and last success per checkout and repository, including upstreams.
  (let ((checks (make-hash-table :test #'equal)))
    (dolist (record (sort (entries book "sync") #'> :key #'id) checks)
      (let* ((key (sync-key record))
             (pair (or (gethash key checks)
                       (setf (gethash key checks) (cons record nil)))))
        (unless (or (cdr pair) (equal (title record) "Failed"))
          (setf (cdr pair) record))))))

(defun index-snapshot (book)
  (let ((sections (list (cons "today" (today-items book))
                        (cons "projects" (projects book))
                        (cons "tasks" (ordered-tasks book))
                        (cons "journal" (sort (entries book "note") #'> :key #'id))
                        (cons "changes" (latest-changes book))
                        (cons "decisions" (decisions book))
                        (cons "issues" (ordered-items book "issue"))
                        (cons "pulls" (ordered-items book "pr"))))
        (by-id (make-hash-table)))
    (loop for (section . items) in sections do
      (dolist (item items) (setf (gethash (id item) by-id) item)))
    (make-web-index :book book :sections sections :by-id by-id :syncs (web-syncs book))))

(defun read-register-snapshot ()
  ;; OPEN-BOOK can create or upgrade a database. Only recover an existing,
  ;; current-schema register, then release Kairos' writer lock immediately.
  (multiple-value-bind (base wal)
      (kairos/checkpoint:recover-from-checkpoint
       (truename (data-file)) :schema (schema) :encryption-key (database-key))
    (kairos/storage/wal:wal-close wal)
    (index-snapshot (make-instance 'register-book :snapshot (tx:make-basis-view base)))))

(defstruct web-view latest index (section "overview") (query "") (offset 0) selected notice
  editable activity (minute (floor (get-universal-time) 60)) editor (form-id 0) comparison)

(defstruct comparison from to rows (offset 0))

(defun compare-snapshots (book from to)
  ;; DB-DIFF compares endpoint values, not individual edits in the interval.
  (let* ((db (register-view book))
         (before (tx:db-as-of db from)) (after (tx:db-as-of db to))
         (affected (make-hash-table)))
    (multiple-value-bind (added removed) (tx:db-diff db from to)
      (dolist (fact (append added removed))
        (pushnew (d:datom-a fact) (gethash (d:datom-e fact) affected))))
    (make-comparison
     :from from :to to
     :rows (loop for key in (sort (loop for k being the hash-keys of affected collect k) #'>)
                 for old = (tx:view-pull before key)
                 for new = (tx:view-pull after key)
                 when (or (getf old :entry/kind) (getf new :entry/kind))
                   collect (list key old new (gethash key affected))))))

(defstruct web-editor project original task-p)

(defun live-view-p (view)
  (eq (web-view-index view) (web-view-latest view)))

(defun writable-view-p (view)
  (and (web-view-editable view) (live-view-p view) (not (web-view-comparison view))))

(defun web-rows (index section)
  (cdr (assoc section (web-index-sections index) :test #'equal)))

(defun web-project (index item)
  (if (typep item 'project) item (gethash (project-id item) (web-index-by-id index))))

(defun web-matches (view)
  (let* ((index (web-view-index view))
         (query (web-view-query view))
         (items (web-rows index (web-view-section view))))
    (if (equal query "") items
        (remove-if-not
         (lambda (item)
           (flet ((matches (s) (search query s :test #'char-equal)))
             (or (matches (title item)) (matches (title (web-project index item)))
                 (typecase item
                   (project (or (matches (branch item)) (matches (git-state item))))
                   (journal-entry (or (matches (source item)) (matches (body item))))
                   (sync-record (matches (changes item)))
                   (github-item (or (matches (github-label item)) (matches (body item))))))))
         items))))

(defconstant +web-page-size+ 12)

(defun editable-values (item)
  (list (project-id item) (title item) (body item) (source item)
        (when (typep item 'task) (priority item))
        (when (typep item 'task) (task-state item))))

(defun save-web-entry (view params)
  (let* ((editor (web-view-editor view))
         (project (web-editor-project editor))
         (old (web-editor-original editor))
         (task-p (web-editor-task-p editor))
         (title (fx:action-field params "title" :min 1 :max 240))
         (text (fx:action-field params "body" :min (if task-p 0 1) :max 200000))
         (priority (when task-p (fx:action-field params "priority" :type :integer :max 4)))
         (state (when task-p (fx:action-field params "state" :choices '("Open" "Waiting" "Blocked" "Done"))))
         (committed nil))
    (unless (and title (plusp (length (string-trim '(#\Space #\Tab) title)))
                 text (or (not task-p) (and priority state)))
      (return-from save-web-entry "Check the title, note text or task fields."))
    (handler-case
        (let* ((tx (kairos/checkpoint:make-transactor-with-checkpoint
                    (truename (data-file)) :schema (schema) :encryption-key (database-key)))
               (book (make-instance 'register-book :writer tx)))
          (unwind-protect
               (progn
                 ;; Compare only the edited record, not the entire database:
                 ;; an unrelated sync must not invalidate a journal draft.
                 (unless (and (equal (location project) (location (read-entry (register-view book) (id project))))
                              (or (null old)
                                  (equal (editable-values old)
                                         (editable-values (read-entry (register-view book) (id old))))))
                   (return-from save-web-entry
                     "Changed elsewhere. Copy your draft, cancel and reopen the current record."))
                 (multiple-value-bind (snapshot ids)
                     (if old
                         (tx:transact tx (append (fields (id old) :entry/title title :journal/body text)
                                                (when task-p
                                                  (fields (id old) :task/state state :entry/priority priority))))
                         (add-entry book project title text :priority priority :state state))
                   (setf committed t (web-view-editor view) nil)
                   (let* ((index (index-snapshot (make-instance 'register-book :snapshot snapshot)))
                          (key (if old (id old) (cdr (assoc :entry ids)))))
                     (setf (web-view-index view) index (web-view-latest view) index
                           (web-view-selected view) (gethash key (web-index-by-id index)))
                     (format nil "Saved at b~D." (basis book)))))
            (kairos/storage/wal:wal-close (tx:transactor-wal tx))))
      (kairos/storage/wal:writer-busy () "Register busy. Close the TUI or wait for sync, then save again.")
      (error ()
        (if committed "Saved. Reload the register to see the change. Do not resubmit."
            "Save could not be confirmed. Copy your draft and check the register before retrying.")))))

(defun web-transition (old params reload &optional schedule)
  (let* ((view (copy-web-view old))
         (index (web-view-index old))
         (latest (web-view-latest old))
         (current (basis (web-index-book index)))
         (maximum (basis (web-index-book latest)))
         (op (fx:action-field params "op"))
         (arg (fx:action-field params "arg"))
         (number (fx:action-field params "arg" :type :integer)))
    (setf (web-view-notice view) nil)
    (flet ((reset-list ()
             (setf (web-view-selected view) nil (web-view-offset view) 0))
           (show-index (new)
             (let ((selected (web-view-selected old)))
               (setf (web-view-index view) new (web-view-offset view) 0
                     (web-view-selected view)
                     (when selected (gethash (id selected) (web-index-by-id new)))))))
      (cond
        ((web-view-editor old)
         (cond ((equal op "cancel") (setf (web-view-editor view) nil))
               ((and (writable-view-p old) (equal op "save")
                     (eql number (web-view-form-id old)))
                (setf (web-view-notice view) (save-web-entry view params)))))
        ((equal op "compare")
         (let* ((to (if (equal arg "range") (fx:action-field params "to" :type :integer) current))
                (from (if (equal arg "range") (fx:action-field params "from" :type :integer)
                          (max 0 (1- current)))))
           (if (and from to (<= 0 from to maximum))
               (setf (web-view-comparison view)
                     (compare-snapshots (web-index-book latest) from to))
               (setf (web-view-notice view) (format nil "Choose a range from b0 to b~D, oldest first." maximum)))))
        ((and (web-view-comparison old) (not (member op '("section" "snapshot") :test #'equal)))
         (let* ((comparison (copy-comparison (web-view-comparison old)))
                (offset (comparison-offset comparison)))
           (setf (web-view-comparison view) comparison)
           (cond ((equal op "back") (setf (web-view-comparison view) nil))
                 ((and (equal op "previous") (plusp offset))
                  (decf (comparison-offset comparison) +web-page-size+))
                 ((and (equal op "next")
                       (< (+ offset +web-page-size+) (length (comparison-rows comparison))))
                  (incf (comparison-offset comparison) +web-page-size+)))))
        ((and (writable-view-p old) (member op '("note" "task" "edit") :test #'equal))
         (let* ((selected (web-view-selected old))
                (edit (equal op "edit")))
           (when (if edit (typep selected 'journal-entry) (typep selected 'project))
             (incf (web-view-form-id view))
             (setf (web-view-editor view)
                   (make-web-editor :project (web-project index selected)
                                    :original (when edit selected)
                                    :task-p (if edit (typep selected 'task) (equal op "task")))))))
        ((and (equal op "section")
              (or (equal arg "overview") (assoc arg (web-index-sections index) :test #'equal)))
         (reset-list)
         (setf (web-view-section view) arg (web-view-query view) "" (web-view-comparison view) nil))
        ((equal op "search")
         (let ((text (fx:action-field params "value" :max 120)))
           (when (and text
                      (equal arg (web-view-section view)) (not (web-view-selected view)))
             (reset-list)
             (setf (web-view-query view) text))))
        ((equal op "open")
         (let ((item (gethash number (web-index-by-id index))))
           (when item (setf (web-view-selected view) item))))
        ((equal op "back") (setf (web-view-selected view) nil))
        ((equal op "next")
         (when (< (+ (web-view-offset old) +web-page-size+) (length (web-matches old)))
           (incf (web-view-offset view) +web-page-size+)))
        ((equal op "previous")
         (when (plusp (web-view-offset old)) (decf (web-view-offset view) +web-page-size+)))
        ((and schedule (writable-view-p old) (member op '("sync" "scan" "sync-all") :test #'equal))
         (let ((item (web-view-selected old)))
           (setf (web-view-notice view)
                 (cond ((equal op "scan") (funcall schedule '("scan")))
                       ((equal op "sync-all") (funcall schedule '("sync")))
                       (item (funcall schedule (list "sync" (location (web-project index item)))))
                       (t "Open a project to sync it.")))))
        ((equal op "refresh")
         (handler-case
             (let ((new (funcall reload)))
               (show-index new)
               (setf (web-view-latest view) new
                     (web-view-notice view) "Register reloaded. No Git or GitHub scan was run."))
           (error ()
             (setf (web-view-notice view)
                   "Could not reload the register. Close any active writer and try again. Your snapshot is unchanged."))))
        ((member op '("earlier" "later" "latest" "snapshot") :test #'equal)
         (let ((target (cond ((equal op "earlier") (max 0 (1- current)))
                             ((equal op "later") (min maximum (1+ current)))
                             ((equal op "snapshot") number)
                             (t maximum))))
           (when (and target (<= 0 target maximum))
             (setf (web-view-comparison view) nil)
             (show-index (if (= maximum target) latest
                             (index-snapshot (as-of (web-index-book latest) target)))))))))
    view))

(defclass web-register (fx:component)
  ((state :reader web-state :initarg :state)
   (reload :reader web-reload :initarg :reload)
   (lock :reader web-lock :initform (bt:make-lock "register browser")))
  (:default-initargs :id "register"))

(defmethod fx:component-mounted ((component web-register) session)
  (fx:make-effect (list (web-state component))
    (lambda (state) (declare (ignore state)) (fx:push-component-patch session component))
    :owner component))

(defun web-boundary (port)
  ;; Journal text is private. Do not expose any other files or action endpoints.
  (let ((hosts (list (format nil "127.0.0.1:~D" port) (format nil "localhost:~D" port)))
        (js (fluxion.client:client-js-string))
        (fonts (loop for file in '("alegreya-sans-400.woff2" "alegreya-sans-700.woff2" "fraunces-500.woff2")
                     collect (cons (concatenate 'string "/static/" file)
                                   (asdf:system-relative-pathname :mnemosyne/web
                                     (concatenate 'string "src/fonts/" file)))))
        (css (uiop:read-file-string (asdf:system-relative-pathname :mnemosyne/web "src/register.css"))))
    (lambda (handler)
      (lambda (env)
        (let ((path (getf env :path-info)) (method (getf env :request-method)))
          (cond
            ((not (member (gethash "host" (getf env :headers)) hosts :test #'equal))
             '(403 (:content-type "text/plain") ("Local register only")))
            ((and (eq method :get) (equal path "/static/fluxion.js"))
             (list 200 '(:content-type "application/javascript; charset=utf-8") (list js)))
            ((and (eq method :get) (equal path "/static/register.css"))
             (list 200 '(:content-type "text/css; charset=utf-8") (list css)))
            ((and (eq method :get) (assoc path fonts :test #'equal))
             (list 200 '(:content-type "font/woff2") (cdr (assoc path fonts :test #'equal))))
            ((or (and (eq method :get) (member path '("/" "/sse" "/health") :test #'equal))
                 (and (eq method :post) (equal path "/browse")))
             (funcall handler env))
            (t '(404 (:content-type "text/plain") ("Not found")))))))))

(defvar *web-stopping* nil)

(defun web-file-stamp ()
  ;; Stat before recovery. If another writer commits during the read,
  ;; the next poll must retry rather than acknowledge an unseen basis.
  (let ((s (sb-posix:stat (namestring (data-file)))))
    (list (sb-posix:stat-ino s) (sb-posix:stat-size s) (sb-posix:stat-mtime s))))

(defun publish-web-index (app index activity)
  ;; Never render under the session registry lock or enter two graphs at once.
  (let ((sessions (bt:with-lock-held ((fx:app-session-lock app))
                    (loop for s being the hash-values of (fx:app-sessions app) collect s))))
    (dolist (session sessions)
      (let ((component (fx:session-component session "register")))
        (when component
          (fx:with-graph ((fx:session-graph session))
            (bt:with-lock-held ((web-lock component))
              (let* ((state (web-state component))
                     (old (fx:cell-value state))
                     (minute (floor (get-universal-time) 60))
                     (newer (> (basis (web-index-book index))
                               (basis (web-index-book (web-view-latest old))))))
                (when (or newer (not (equal activity (web-view-activity old)))
                          (and (live-view-p old) (/= minute (web-view-minute old))))
                  (let ((view (copy-web-view old)))
                    (when newer
                      (when (live-view-p old)
                        (setf (web-view-index view) index)
                        (when (web-view-selected old)
                          (setf (web-view-selected view)
                                (gethash (id (web-view-selected old)) (web-index-by-id index))))
                        (when (and (plusp (web-view-offset old))
                                   (>= (web-view-offset old) (length (web-matches view))))
                          (setf (web-view-offset view) 0)))
                      (setf (web-view-latest view) index))
                    (setf (web-view-activity view) activity (web-view-minute view) minute
                          (fx:cell-value state) view)))))))))))

(defun web-job-interval (name default)
  (let ((seconds (parse-integer (or (uiop:getenv name) (princ-to-string default)))))
    (check-type seconds (integer 0 *))
    seconds))

(defun start-web (&key editable)
  (let* ((port (parse-integer (or (uiop:getenv "MNEMOSYNE_PORT") "5223")))
         (app (fx:make-fluxion-app :server :hunchentoot :port port :listen-backlog 32
                                   :session-cookie-name "mnemosyne-sid"
                                   :request-log nil :max-streams 16 :reactive-scope :session
                                   :parameter-keys :string))
         (stamp (web-file-stamp))
         (latest (read-register-snapshot))
         (lock (bt:make-lock "register reload"))
         (scan (if editable (web-job-interval "MNEMOSYNE_SCAN_SECONDS" 300) 0))
         (projects (uiop:split-string (or (uiop:getenv "MNEMOSYNE_PROJECTS") "")))
         (projects (remove "" projects :test #'equal))
         (sync (if (and editable projects) (web-job-interval "MNEMOSYNE_SYNC_SECONDS" 14400) 0))
         (next-scan (+ (get-universal-time) scan))
         (next-sync (+ (get-universal-time) sync))
         (job nil) (process nil) (status nil))
    (check-type port (integer 1 65535))
    (labels ((reload-index ()
               (bt:with-lock-held (lock)
                 (let* ((before (web-file-stamp))
                        (index (read-register-snapshot)))
                   (setf stamp before latest index))))
             (schedule (args)
               (bt:with-lock-held (lock)
                 (if job "A register job is already running."
                     (progn (setf job args) nil))))
             (poll-job ()
               (let ((now (get-universal-time)))
                 (bt:with-lock-held (lock)
                   (when (and process (not (uiop:process-alive-p process)))
                     (setf status (if (zerop (uiop:wait-process process))
                                      "Register job complete." "Job failed. Check the register lock and GitHub access.")
                           process nil job nil))
                   (unless job
                     (cond ((and (plusp sync) (>= now next-sync))
                            (setf job (cons "sync" projects) next-sync (+ now sync) next-scan (+ now scan)))
                           ((and (plusp scan) (>= now next-scan))
                            (setf job '("scan") next-scan (+ now scan)))))
                   (when (and job (not process))
                     (setf process (uiop:launch-program
                                    (cons (namestring (asdf:system-relative-pathname :mnemosyne "bin/mnemo")) job)
                                    :output nil :error-output nil)
                           status (if (equal (first job) "scan") "Scanning local Git…" "Syncing GitHub…"))))))
             (tick ()
               (poll-job)
               (let ((message status))
                 (handler-case
                     (unless (equal stamp (web-file-stamp)) (reload-index))
                   (error () (setf message "Register unavailable. Keeping the last snapshot and retrying.")))
                 (publish-web-index app (bt:with-lock-held (lock) latest) message))))
    (fx:add-middleware app (web-boundary port))
    (fx:register-component-factory app "register"
      (lambda ()
        (let ((index (bt:with-lock-held (lock) latest)))
          (make-instance 'web-register
            :state (fx:make-cell (make-web-view :latest index :index index :editable editable))
            :reload #'reload-index)))
      :recover t)
    (fx:register-action app "/browse"
      (lambda (app params)
        (declare (ignore app))
        (let ((component (fx:session-component fx:*current-session* "register")))
          (bt:with-lock-held ((web-lock component))
            (let ((state (web-state component)))
              (setf (fx:cell-value state)
                    (web-transition (fx:cell-value state) params (web-reload component) #'schedule)))))
        nil))
    (setf *web-stopping* nil)
    (dolist (signal (list sb-unix:sigterm sb-unix:sigint))
      (sb-sys:enable-interrupt signal
        (lambda (&rest args) (declare (ignore args)) (setf *web-stopping* t))))
    (unwind-protect
         (progn
           (fx:start app #'web-page :address "127.0.0.1" :debug nil)
           (format t "~&Mnemosyne at http://127.0.0.1:~D/ (~A b~D)~%"
                   port (if editable "local editing" "read-only") (basis (web-index-book latest)))
           (finish-output)
           (loop until *web-stopping* do
             (handler-case (tick)
               (error (e) (format *error-output* "~&Register watcher: ~A~%" e)))
             (sleep 1)))
      (fx:stop app)
      (when process (uiop:wait-process process))))))
