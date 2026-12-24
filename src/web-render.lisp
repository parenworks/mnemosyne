(in-package #:mnemosyne)

(defparameter *web-sections*
  '(("overview" "Overview" "M3 3h7v7H3z M14 3h7v7h-7z M3 14h7v7H3z M14 14h7v7h-7z")
    ("today" "Today" "M3 6h18v15H3z M7 3v5m10-5v5M3 11h18M8 16l3 2 5-5")
    ("projects" "Projects" "M2 6V4h8l3 3h9v13H2z M2 10h20")
    ("tasks" "Tasks" "M20 12v8H4V4h12 M9 11l4 4 9-11")
    ("journal" "Journal" "M5 3h15v18H5a2 2 0 0 1 0-4h15M4 3v15M9 7h7m-7 4h5")
    ("decisions" "Decisions" "M5 21V4l7-1 7 1v17l-7-5z")
    ("changes" "Changes" "M2 4v6h6 M3 10a9 9 0 1 1 2 8M12 7v5l4 2")
    ("issues" "Issues" "M21 12a9 9 0 1 1-18 0 9 9 0 1 1 18 0 M12 8v5m0 3v.1")
    ("pulls" "Pull requests" "M6 9v6 M9 6a3 3 0 1 1-6 0 3 3 0 1 1 6 0 M9 18a3 3 0 1 1-6 0 3 3 0 1 1 6 0 M21 18a3 3 0 1 1-6 0 3 3 0 1 1 6 0 M18 15v-5q0-4-4-4h-2m3-3-3 3 3 3")))

(defun web-icon (name)
  (let ((path (or (third (assoc name *web-sections* :test #'equal))
                  (ecase name
                    (:left "M15 6l-6 6 6 6")
                    (:right "M9 6l6 6-6 6")
                    (:arrow "M4 12h16m-6-6 6 6-6 6")
                    (:refresh "M20 4v6h-6 M20 10a8 8 0 1 0 0 5")
                    (:lock "M5 10h14v11H5z M8 10V7a4 4 0 0 1 8 0v3 M12 14v3")
                    (:search "M17 10a7 7 0 1 1-14 0 7 7 0 1 1 14 0 M15 15l6 6")
                    (:branch "M6 3v13m0-3q12 0 12-5 M9 19a3 3 0 1 1-6 0 3 3 0 1 1 6 0 M21 5a3 3 0 1 1-6 0 3 3 0 1 1 6 0")))))
    (format nil "<svg aria-hidden='true' viewBox='0 0 24 24'><path d='~A'/></svg>" path)))

(defun web-date (time &optional clock)
  (multiple-value-bind (ss mm hh day month year) (decode-universal-time time 0)
    (declare (ignore ss))
    (format nil "~D ~A ~D~:[~; ~2,'0D:~2,'0D UTC~]" day
            (aref #("Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul" "Aug" "Sep" "Oct" "Nov" "Dec")
                  (1- month))
            year clock hh mm)))

(defun web-sidebar (view)
  (spinneret:with-html-string
    (:aside
     (:div :class "brand"
      (:raw "<svg viewBox='0 0 44 44' aria-hidden='true'><path d='M3 35V9l19 20L41 9v26M9 35V23l13 13 13-13v12M12 7l10 11L32 7'/></svg>")
      "Mnemosyne")
     (:nav :aria-label "Register"
      (loop for (key label) in *web-sections* do
        (when (member key '("overview" "journal" "issues") :test #'equal)
          (:div :class "eyebrow"
           (cond ((equal key "overview") "Workspace") ((equal key "journal") "Memory") (t "GitHub"))))
        (:button :data-on-click "/browse" :data-param-op "section" :data-param-arg key
                 :class (when (equal key (web-view-section view)) "active")
          (:raw (web-icon key)) label
          (unless (equal key "overview")
            (:small (length (web-rows (web-view-index view) key)))))))
     (:footer (:raw (web-icon :lock))
              (cond ((and (web-view-tailnet view) (writable-view-p view)) "Tailnet · Editing")
                    ((web-view-tailnet view) "Tailnet · Read only")
                    ((writable-view-p view) "Local · Editing")
                    (t "Local · Read only"))))))

(defun web-toolbar (view)
  (let* ((book (web-index-book (web-view-index view)))
         (current (basis book))
         (latest (basis (web-index-book (web-view-latest view))))
         (ms (tx:transaction-time (register-view book) current)))
    (spinneret:with-html-string
      (:header
       (:div :class "stamp"
        (:span :class (if (= current latest) "dot" "dot past"))
        (:strong (if (= current latest) "Live" "Historical"))
        (when ms (:time (web-date (+ 2208988800 (floor ms 1000)) t))))
       (:div :class "controls"
        (:button :class "plain" :data-on-click "/browse" :data-param-op "compare" "Compare")
        (when (local-job-view-p view)
          (:button :class "plain" :data-on-click "/browse" :data-param-op "scan" "Scan Git")
          (:button :class "plain" :data-on-click "/browse" :data-param-op "sync-all"
                   :data-confirm "Check all registered GitHub repositories? This may take several minutes."
                   "Sync all"))
        (:div :class "stepper"
         (:button :aria-label "Previous snapshot" :title "Previous snapshot" :disabled (zerop current)
                  :data-on-click "/browse" :data-param-op "earlier" (:raw (web-icon :left)))
         (:code (format nil "b~D" current))
         (:button :aria-label "Next snapshot" :title "Next snapshot" :disabled (= current latest)
                  :data-on-click "/browse" :data-param-op "later" (:raw (web-icon :right))))
        (when (< current latest)
          (:button :class "plain" :data-on-click "/browse" :data-param-op "latest" "Latest"))
        (when (live-view-p view)
          (:button :class "plain" :title "Read the latest local snapshot without contacting GitHub"
                   :data-on-click "/browse" :data-param-op "refresh"
            (:raw (web-icon :refresh)) "Reload register")))))))

(defvar *web-live* nil)

(defun web-sync-label (index item)
  (let* ((pair (gethash (sync-key item) (web-index-syncs index)))
         (failed (and pair (equal (title (car pair)) "Failed")))
         (success (cdr pair)))
    (format nil "~A~A" (cond (failed "Last sync failed · ")
                            ((and *web-live* success
                                  (> (- (get-universal-time) (created success)) 14400))
                             "Stale · ")
                            (t ""))
            (if success (format nil "Repo synced ~A" (web-date (created success) t))
                "No saved GitHub sync"))))

(defun web-status (index item)
  (typecase item
    (project (today-state (web-index-book index) item))
    (task (format nil "P~D · ~A" (priority item) (today-state (web-index-book index) item)))
    (issue (remote-state item))
    (github-item (if (equal (remote-state item) "Open")
                     (today-state (web-index-book index) item) (remote-state item)))
    (dependency (dependency-state item))
    (sync-record (title item))))

(defun web-item-title (index item)
  (typecase item
    (sync-record (repository item))
    (dependency (dependency-label (web-index-book index) item))
    (github-item (format nil "#~D  ~A" (item-number item) (title item)))
    (t (title item))))

(defun web-row (index item)
  (let* ((status (web-status index item))
         (name (title (web-project index item)))
         (kind (typecase item (project :branch) (task "tasks") (issue "issues")
                         (pull-request "pulls") (sync-record "changes")
                         (dependency :lock) (t "journal"))))
    (spinneret:with-html-string
      (:button :class "row" :data-on-click "/browse" :data-param-op "open" :data-param-arg (id item)
       (:span :class "icon" (:raw (web-icon kind)))
       (:span :class "summary"
        (:strong (web-item-title index item))
        (:small (typecase item
                  (project (format nil "~A  ·  ~A" (branch item) (subseq (head item) 0 (min 8 (length (head item))))))
                  (journal-entry (format nil "~A  ·  ~A" name (source item)))
                  (github-item (format nil "~A  ·  ~A" name (web-sync-label index item)))
                  (sync-record (changes item))
                  (t name))))
       (if status
           (:span :class (cond ((member status '("Clean" "Matched" "Done") :test #'equal) "badge ok")
                               ((member status '("Modified" "Conflict" "Blocked" "Behind") :test #'equal) "badge alert")
                               (t "badge")) status)
           (:time (web-date (created item))))
       (:raw (web-icon :right))))))

(defun web-list (index items)
  (spinneret:with-html-string
    (if items
        (dolist (item items) (:raw (web-row index item)))
        (:p :class "empty" "No entries in this view."))))

(defun web-panel (index section heading limit)
  (let ((items (web-rows index section)))
    (spinneret:with-html-string
      (:section :class "panel"
       (:div :class "panel-title"
        (:h2 heading)
        (:button :class "link" :data-on-click "/browse" :data-param-op "section" :data-param-arg section
         "View all" (:raw (web-icon :arrow))))
       (:raw (web-list index (fx:collection-page items limit)))))))

(defun web-timeline (view)
  (let* ((book (web-index-book (web-view-latest view)))
         (current (basis (web-index-book (web-view-index view))))
         (end (min (basis book) (max 4 (+ 2 current)))))
    (spinneret:with-html-string
      (:div :class "timeline" :role "group" :aria-label "Kairos snapshots"
       (loop for n from (max 0 (- end 4)) to end
             for ms = (tx:transaction-time (register-view book) n)
             for label = (format nil "Snapshot b~D~@[ · ~A~]" n
                                 (when ms (web-date (+ 2208988800 (floor ms 1000)) t)))
             do (:button :data-on-click "/browse" :data-param-op "snapshot" :data-param-arg n
                         :aria-label label :title label :aria-current (if (= n current) "true" "false")
                  (format nil "b~D" n)))))))

(defun web-overview (view)
  (let* ((index (web-view-index view))
         (recent (first (web-rows index "journal"))))
    (spinneret:with-html-string
      (:div :class "hero"
       (:div (:div :class "eyebrow" "Development register")
             (:h1 "Where did we leave off?"))
       (:raw (web-timeline view)))
      (:div :class "spread"
       (:div :class "column"
        (:raw (web-panel index "today" "Needs attention" 5))
        (:raw (web-panel index "journal" "Recent journal" 5)))
       (:div :class "column"
        (when recent
          (:section :class "bookmark"
           (:div :class "eyebrow" (:raw (web-icon "decisions")) "Last journal entry")
           (:h2 (title recent))
           (:small (title (web-project index recent)) " · " (web-date (created recent)))
           (:div :class "excerpt" (subseq (body recent) 0 (min 600 (length (body recent)))))
           (:button :class "link" :data-on-click "/browse" :data-param-op "open" :data-param-arg (id recent)
            "Read entry" (:raw (web-icon :arrow)))))
        (:raw (web-panel index "changes" "What changed" 3))
        (:raw (web-panel index "decisions" "Decisions" 2)))))))

(defun web-directory (view)
  (let* ((section (web-view-section view))
         (items (web-matches view)) (start (web-view-offset view)))
    (multiple-value-bind (rows more) (fx:collection-page items +web-page-size+ :offset start)
      (spinneret:with-html-string
        (:div :class "page-title"
         (:h1 (second (assoc section *web-sections* :test #'equal)))
         (:label :class "search" (:raw (web-icon :search))
          (:input :type "search" :aria-label "Search this view" :placeholder "Search this view"
                  :value (web-view-query view) :maxlength 120 :autocomplete "off"
                  :data-on-input "/browse" :data-debounce 200 :data-param-op "search" :data-param-arg section)))
        (when (member section '("issues" "pulls") :test #'equal)
          (:p :class "sync-note" "Saved GitHub records. Reload register reads local data only."))
        (:section :class "panel"
         (:raw (web-list (web-view-index view) rows))
         (:div :class "pager"
          (:small (if rows (format nil "~D–~D of ~D" (1+ start) (+ start (length rows)) (length items))
                      "0 results"))
          (:button :class "plain" :disabled (zerop start) :data-on-click "/browse" :data-param-op "previous" "Previous")
          (:button :class "plain" :disabled (not more) :data-on-click "/browse" :data-param-op "next" "Next")))))))

(defun web-revisions (book item)
  (let* ((db (register-view book))
         (txs (sort (remove-duplicates
                     (mapcar #'d:datom-tx (tx:view-lookup-entity (tx:db-history db) (id item)))) #'>)))
    (spinneret:with-html-string
      (:div :class "revisions"
       (:small "Record history")
       (dolist (n (fx:collection-page txs 12))
         (let ((ms (tx:transaction-time db n)))
           (:button :class "plain" :data-on-click "/browse" :data-param-op "snapshot"
                    :data-param-arg n :title (when ms (web-date (+ 2208988800 (floor ms 1000)) t))
                    (format nil "b~D" n))))))))

(defun web-detail (view)
  (let* ((item (web-view-selected view)) (index (web-view-index view))
         (book (web-index-book index)) (project (web-project index item)))
    (spinneret:with-html-string
      (:div :class "page-title"
       (:button :class "plain" :data-on-click "/browse" :data-param-op "back" (:raw (web-icon :left)) "Back")
       (when (writable-view-p view)
         (:div :class "controls"
          (typecase item
            (project
             (:button :class "plain" :data-on-click "/browse" :data-param-op "note" "New note")
             (:button :class "plain" :data-on-click "/browse" :data-param-op "task" "New task"))
            (journal-entry
             (:button :class "plain" :data-on-click "/browse" :data-param-op "edit" "Edit")))))
       (unless (eq project item)
         (:button :class "link" :data-on-click "/browse" :data-param-op "open" :data-param-arg (id project)
          (title project) (:raw (web-icon :arrow)))))
      (:article :class "panel detail"
       (:div :class "eyebrow" (if (typep item 'journal-entry) (source item) (web-status index item)))
       (:h1 (web-item-title index item))
       (when (or (typep item 'github-item) (typep item 'project))
         (when (typep item 'project)
           (:div :class "sync-note" (web-sync-label index item)))
         (when (local-job-view-p view)
           (:button :class "plain" :data-on-click "/browse" :data-param-op "sync"
                    :data-confirm "Sync this project's GitHub origin and upstream?"
                    "Sync project")))
       (if (typep item 'github-item)
           (:div :class "sync-note"
            (:div (web-sync-label index item))
            (:a :href (format nil "https://github.com/~A/~A/~D" (repository item)
                              (if (typep item 'issue) "issues" "pull") (item-number item))
                :target "_blank" :rel "noopener noreferrer" "View on GitHub" (:raw (web-icon :arrow))))
           (:time (web-date (created item) t)))
       (:pre
        (typecase item
          (project (format nil "~A~%~A  ·  ~A~%~A" (location item) (branch item) (head item) (origin item)))
          (task (format nil "~A~%~%~A" (web-status index item) (body item)))
          (journal-entry (body item))
          (github-item (format nil "~A  ·  ~A~%~%~A~@[~%~%~A~]" (github-label item)
                               (author item) (body item) (discussion item)))
          (sync-record (format nil "~A  ·  ~A~%~%~A~%~A" (remote-name item) (branch item) (changes item) (body item)))
          (dependency (dependency-label book item))))
       (:raw (web-revisions (web-index-book (web-view-latest view)) item)))
      (when (typep item 'project)
        (dolist (key '("today" "journal" "changes" "issues" "pulls"))
          (let ((items (remove-if-not (lambda (entry) (and (not (typep entry 'project))
                                                           (= (project-id entry) (id item))))
                                      (web-rows index key))))
            (when items
              (:section :class "panel"
               (:div :class "panel-title" (:h2 (second (assoc key *web-sections* :test #'equal))))
               (:raw (web-list index items))))))))))

(defun web-editor-html (view)
  (let* ((editor (web-view-editor view)) (item (web-editor-original editor))
         (task-p (web-editor-task-p editor))
         (form-id (web-view-form-id view)))
    (spinneret:with-html-string
      (:form :class "panel detail editor" :data-on-submit "/browse" :data-param-op "save"
             :data-param-arg form-id :data-form-only "true"
       (:div :class "eyebrow" (title (web-editor-project editor)))
       (:h1 (format nil "~A ~A" (if item "Edit" "New") (if task-p "task" "note")))
       (:label "Title"
        (:input :name "title" :type "text" :required t :maxlength 240
                :data-fluxion-draft (format nil "title-~D" form-id) :value (if item (title item) "")))
       (when task-p
         (:div :class "controls"
          (:label "Priority"
           (:select :name "priority"
            (loop for n from 0 to 4 do
              (:option :value n :selected (= n (if item (priority item) 2)) (format nil "P~D" n)))))
          (:label "Status"
           (:select :name "state"
            (dolist (s '("Open" "Waiting" "Blocked" "Done"))
              (:option :value s :selected (equal s (if item (task-state item) "Open")) s))))))
       (:label (if task-p "Details" "Journal text")
        (:textarea :name "body" :rows 10 :required (not task-p) :maxlength 200000
                   :data-fluxion-draft (format nil "body-~D" form-id) (if item (body item) "")))
       (:small "Previous versions remain in Kairos history.")
       (:div :class "controls"
        (:button :class "plain save" :type "submit" "Save")
        (:button :class "plain" :type "button" :data-on-click "/browse" :data-param-op "cancel"
                 :data-confirm "Discard unsaved changes?" "Cancel"))))))

(defun diff-display (value)
  (cond ((null value) "—")
        ((equal value "") "(empty)")
        ((and (stringp value) (> (length value) 120)) (concatenate 'string (subseq value 0 120) "…"))
        (t (princ-to-string value))))

(defun web-diff-row (row)
  (destructuring-bind (key old new attributes) row
    (let ((entry (or new old)))
      (spinneret:with-html-string
        (:article :class "panel delta"
         (:div :class "eyebrow"
          (format nil "~A · ~A · ~D" (cond ((not old) "Added") ((not new) "Removed") (t "Changed"))
                  (getf entry :entry/kind) key))
         (:h2 (format nil "~@[~A~]~@[#~D~]~:[~; · ~]~A"
                      (getf entry :remote/repo) (getf entry :remote/number)
                      (getf entry :remote/repo) (getf entry :entry/title)))
         (dolist (attr (sort (copy-list attributes) #'string<))
           (unless (member attr '(:entry/created :entry/kind :remote/key))
             (:div :class "change"
              (:small (string-downcase (symbol-name attr)))
              (:del (diff-display (getf old attr))) (:span "→")
              (:ins (diff-display (getf new attr)))))))))))

(defun web-comparison (view)
  (let* ((diff (web-view-comparison view)) (rows (comparison-rows diff))
         (start (comparison-offset diff)) (limit (basis (web-index-book (web-view-latest view)))))
    (spinneret:with-html-string
      (:div :class "page-title"
       (:h1 "Compare snapshots")
       (:button :class "plain" :data-on-click "/browse" :data-param-op "back" "Back"))
      (:form :class "controls range" :data-on-submit "/browse" :data-form-only "true"
             :data-param-op "compare" :data-param-arg "range"
       (:label "From b" (:input :type "number" :name "from" :value (comparison-from diff) :min 0 :max limit :required t))
       (:label "To b" (:input :type "number" :name "to" :value (comparison-to diff) :min 0 :max limit :required t))
       (:button :class "plain" :type "submit" "Compare"))
      (:div :class "controls range"
       (:small (format nil "~D record~:P with net changes" (length rows)))
       (dolist (n (list (comparison-from diff) (comparison-to diff)))
         (:button :class "link" :data-on-click "/browse" :data-param-op "snapshot" :data-param-arg n
                  (format nil "Open b~D" n))))
      (multiple-value-bind (items more) (fx:collection-page rows +web-page-size+ :offset start)
        (dolist (row items) (:raw (web-diff-row row)))
        (when (or more (plusp start))
          (:div :class "pager"
           (:button :class "plain" :data-on-click "/browse" :data-param-op "previous" :disabled (zerop start) "Previous")
           (:button :class "plain" :data-on-click "/browse" :data-param-op "next" :disabled (not more) "Next")))))))

(defmethod fx:render ((register web-register))
  (let* ((view (fx:cell-value (web-state register)))
         (*web-live* (live-view-p view)))
    (spinneret:with-html-string
      (:div :id "register"
       (unless (web-view-editor view) (:raw (web-sidebar view)))
       (:main
        (unless (or (web-view-editor view) (web-view-comparison view)) (:raw (web-toolbar view)))
        (:div :class "content"
         (when (and (live-view-p view) (web-view-activity view))
           (:div :class "activity" :role "status" (web-view-activity view)))
         (when (web-view-notice view) (:p :class "notice" :role "status" (web-view-notice view)))
         (:raw (cond ((web-view-editor view) (web-editor-html view))
                     ((web-view-comparison view) (web-comparison view))
                     ((web-view-selected view) (web-detail view))
                     ((equal (web-view-section view) "overview") (web-overview view))
                     (t (web-directory view))))))))))

(defun web-page (app session env)
  (declare (ignore app env))
  (list 200 '(:content-type "text/html; charset=utf-8" :cache-control "no-store"
              :x-frame-options "DENY" :referrer-policy "no-referrer"
              :content-security-policy "default-src 'self'; img-src 'self' data:; style-src 'self' 'unsafe-inline'; frame-ancestors 'none'; base-uri 'none'")
        (list (fx:render-page
               :title "Mnemosyne · Development register"
               :head-html "<link rel='icon' href='data:,'><link rel='stylesheet' href='/static/register.css'>"
               :csrf-token (fx:session-csrf-token session)
               :body-html (fx:render (fx:session-component session "register"))))))
