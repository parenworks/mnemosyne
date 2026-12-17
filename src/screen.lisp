(in-package #:mnemosyne)

(defclass console ()
  ((book :initarg :book :reader book)
   (tab :initform 1 :accessor tab)
   (query :initform "" :accessor query)
   (cursor :initform 0 :accessor cursor)
   (github :initform nil :accessor github-lines)
   (offset :initform nil :accessor detail-offset)
   (notice :initform "" :accessor notice)))

(defgeneric row-fields (item ui))
(defgeneric detail-lines (item ui))
(defgeneric parent-project (item ui))

(defmethod parent-project ((item project) ui)
  item)

(defmethod parent-project ((item entry) ui)
  (read-entry (tx:transactor-db (writer (book ui))) (project-id item)))

(defun fmt (control &rest arguments)
  (apply #'format nil control arguments))

(defvar *colour* t)

(defun paint (style text)
  (if *colour*
      (fmt "~C[~Am~A~C[0m" #\Esc
           (ecase style
             (:brand "1;38;5;234;48;5;80") (:mint "1;38;5;80") (:gold "1;38;5;222")
             (:quiet "38;5;246") (:strong "1") (:focus "1;38;5;231;48;5;24")
             (:warn "1;38;5;210") (:blue "38;5;111"))
           text #\Esc)
      text))

(defun cell-width (c)
  (cond ((member (sb-unicode:general-category c) '(:mn :me)) 0)
        ((member (sb-unicode:east-asian-width c) '(:w :f)) 2)
        (t 1)))

(defun text-width (text)
  (loop for c across text sum (cell-width c)))

(defun fit (text width &optional pad)
  ;; Terminal controls from pasted IRC text must never become screen commands.
  (with-output-to-string (out)
    (loop for c across text
          for cells = (cell-width c)
          while (>= width cells)
          do (decf width cells)
             (write-char (if (member (sb-unicode:general-category c) '(:cc :cf)) #\Space c) out))
    (when pad (write-string (make-string width :initial-element #\Space) out))))

(defun wrap (lines width)
  (loop for line in lines append
    (loop for start = 0 then (+ start (length part))
          for part = (fit (subseq line start (min (length line) (+ start width))) width)
          collect part until (>= (+ start (length part)) (length line)))))

(defun projects (book)
  (let* ((all (entries book "project"))
         (first (find (namestring (project-home)) all :key #'location :test #'equal)))
    (append (when first (list first)) (sort (remove first all) #'string-lessp :key #'title))))

(defun ordered-tasks (book)
  (let ((states '("Open" "Waiting" "Blocked" "Done")))
    (stable-sort (sort (entries book "task") #'< :key #'id) #'<
                 :key (lambda (item)
                        (+ (* 5 (position (task-state item) states :test #'equal))
                           (priority item))))))

(defun ordered-items (book kind)
  (stable-sort (sort (entries book kind) #'string> :key #'updated)
               #'< :key (lambda (item)
                          (+ (if (equal (remote-state item) "Open") 0 10)
                             (or (priority item) 5)))))

(defun attention-p (book project)
  (or (not (equal "Clean" (git-state project)))
      (let ((check (last-origin-check book project)))
        (and check (not (equal (title check) "Matched"))))))

(defun rows (ui)
  (let* ((book (book ui))
         (items (ecase (tab ui)
                  (1 (projects book))
                  (2 (remove-if-not (lambda (p) (attention-p book p)) (projects book)))
                  (3 (ordered-tasks book))
                  (4 (sort (entries book "note") #'> :key #'id))
                  (5 (ordered-items book "issue"))
                  (6 (ordered-items book "pr"))
                  (7 (sort (entries book "sync") #'> :key #'id)))))
    (unless (equal "" (query ui))
      (setf items (remove-if-not
                   (lambda (item)
                     (some (lambda (s) (search (query ui) s :test #'char-equal))
                           (detail-lines item ui)))
                   items)))
    (setf (cursor ui) (max 0 (min (cursor ui) (1- (length items)))))
    items))

(defmethod row-fields ((item project) ui)
  (let ((check (last-origin-check (book ui) item)))
    (list :project (title item) :owner (origin item)
          :state (if check
                     (fmt "~A*~A" (if (or (search "Edit" (git-state item))
                                           (search "Modified" (git-state item))) "Edit " "")
                          (title check))
                     (git-state item))
          :branch (branch item) :head (fit (head item) 8))))

(defmethod row-fields ((item github-item) ui)
  (list :priority (if (priority item) (fmt "P~D" (priority item)) "-")
        :state (remote-state item) :repo (repository item)
        :number (fmt "#~D" (item-number item)) :title (title item)))

(defmethod row-fields ((item sync-record) ui)
  (list :time (subseq (timestamp (created item)) 0 16) :repo (repository item)
        :state (title item) :ref (branch item)))

(defmethod row-fields ((item journal-entry) ui)
  (list :source (source item) :project (title (parent-project item ui)) :title (title item)))

(defmethod row-fields ((item task) ui)
  (list :priority (fmt "P~D" (priority item)) :state (task-state item)
        :project (title (parent-project item ui)) :title (title item)))

(defmethod detail-lines ((item project) ui)
  (let* ((view (tx:transactor-db (writer (book ui))))
         (check (last-origin-check (book ui) item))
         (links (tx:view-lookup-value view :journal/project (id item))))
    (append (list (title item) (location item) ""
                  (fmt "Origin   ~A" (origin item)) (fmt "Branch   ~A" (branch item))
                  (fmt "Git      ~A" (git-state item)) (head item) "")
            (when check
              (list (fmt "Origin at ~A" (timestamp (created check)))
                    (title check) (body check) ""))
            (loop for ref in (sort (copy-list links) #'> :key #'d:datom-e)
                  for link = (read-entry view (d:datom-e ref))
                  collect (if (typep link 'task)
                              (fmt "P~D ~A: ~A" (priority link) (task-state link) (title link))
                              (fmt "~A: ~A" (source link) (title link)))))))

(defmethod detail-lines ((item journal-entry) ui)
  (append (list (title item) (title (parent-project item ui))
                (fmt "~A  /  ~A" (source item) (timestamp (created item))) "")
          (uiop:split-string (body item) :separator '(#\Newline))))

(defmethod detail-lines ((item task) ui)
  (append (list (fmt "P~D  /  ~A" (priority item) (task-state item)))
          (when (task-item item)
            (let ((linked (read-entry (tx:transactor-db (writer (book ui))) (task-item item))))
              (list (fmt "~A   ~A" (github-label linked) (remote-state linked)) (title linked))))
          (call-next-method)))

(defmethod detail-lines ((item sync-record) ui)
  (list (repository item) (timestamp (created item)) (title item)
        (fmt "~A / ~A" (remote-name item) (branch item))
        (fmt "Local   ~A" (head item)) (fmt "Remote  ~A" (remote-tip item)) (body item)))

(defmethod detail-lines ((item github-item) ui)
  (append
   (list (github-label item) (title item)
         (fmt "~A  /  ~A  /  ~A" (remote-state item) (author item) (updated item))
         (fmt "https://github.com/~A/~A/~D" (repository item)
              (if (typep item 'issue) "issues" "pull") (item-number item))
         (if (priority item) (fmt "Priority P~D" (priority item)) "No priority assigned"))
   (loop for task in (related-entries (book ui) :task/item (id item))
         collect (fmt "Follow-up P~D  ~A  ~A" (priority task) (task-state task) (title task)))
   (list "" (if (downloaded item)
                (fmt "Discussion saved ~A   /   h refresh" (timestamp (downloaded item)))
                "h Download comments and reviews"))
   (uiop:split-string (body item) :separator '(#\Newline))
   (when (discussion item)
     (cons "" (if (equal (discussion item) "") (list "No comments or reviews.")
                  (uiop:split-string (discussion item) :separator '(#\Newline)))))))

(defun table-columns (tab width)
  "Return (key label cells) specs. A missing size shares the remaining cells."
  (ecase tab
    ((1 2)
     `((:project "PROJECT")
       (:state "GIT / *ORIGIN" ,(min 22 (max 18 (floor width 5))))
       ,@(when (>= width 64) `((:owner "OWNER" ,(min 18 (max 11 (floor width 7))))))
       ,@(when (>= width 50) '((:branch "BRANCH")))
       ,@(when (>= width 76) '((:head "HEAD" 8)))))
    (3 `((:priority "PRI" 3) (:state "STATUS" 8)
         ,@(when (>= width 48) `((:project "PROJECT" ,(floor width 3))))
         (:title "WORK")))
    (4 `((:source "SOURCE" ,(min 20 (max 9 (floor width 6))))
         ,@(when (>= width 48) `((:project "PROJECT" ,(floor width 3))))
         (:title "JOURNAL")))
    ((5 6) `((:priority "PRI" 3) (:number "ITEM" 7)
             ,@(when (>= width 48) '((:state "STATE" 6)))
             ,@(when (>= width 58) `((:repo "REPOSITORY" ,(floor width 3))))
             (:title ,(if (= tab 5) "ISSUE" "PULL REQUEST"))))
    (7 `(,@(when (>= width 60) '((:time "UTC" 16)))
         (:state "LOCAL VS REMOTE" 18)
         ,@(when (>= width 80) `((:ref "BRANCH" ,(floor width 5))))
         (:repo "REPOSITORY")))))

(defun column-layout (tab width items)
  ;; Budget for the selection marker and gutters once per frame, not per row.
  (let* ((specs (table-columns tab width))
         (gap (cond ((>= width 130) 4) ((>= width 96) 3) ((>= width 60) 2) (t 1)))
         (left (- width 2 (* gap (1- (length specs)))
                  (loop for spec in specs sum (or (third spec) 0))))
         (flex (count nil specs :key #'third)))
    ;; Lend spare cells between the two variable columns. Use the whole result
    ;; set so that scrolling through a long branch name never shifts the table.
    (when (= flex 2)
      (let* ((half (floor left 2))
             (name (reduce #'max items :key (lambda (p) (text-width (title p))) :initial-value 7))
             (ref (reduce #'max items :key (lambda (p) (text-width (branch p))) :initial-value 6))
             (minimum (max 10 (floor left 3)))
             (size (cond ((< name half) (max minimum name (min half (- left ref))))
                         ((< ref half) (min (- left minimum) name (- left ref)))
                         (t half))))
        (setf specs (cons (list :project "PROJECT" size) (rest specs)))
        (decf left size)
        (decf flex)))
    (values (loop for (key label fixed) in specs
                  for size = (or fixed (floor left flex))
                  unless fixed do (decf left size) (decf flex)
                  collect (list key label size))
            (make-string gap :initial-element #\Space))))

(defun table-line (columns gap &optional fields)
  (with-output-to-string (out)
    (loop for (key label size) in columns for i from 0
          for text = (if fields (getf fields key) label)
          for clipped = (fit text size)
          unless (zerop i) do (write-string gap out)
          do (write-string
              (if (< (length clipped) (length text))
                  (concatenate 'string (fit text (- size 3) t) "...")
                  (fit text size t))
              out))))

(defun display-path (path width)
  "Prefer the full path. Abbreviate only the home prefix if that saves a wrap."
  (let ((home (namestring (user-homedir-pathname))))
    (if (and (uiop:string-prefix-p home path)
             (< (length (fit path width)) (length path)))
        (concatenate 'string "~/" (subseq path (length home)))
        path)))

(defun path-summary (path width)
  (let ((text (display-path path width)))
    (if (<= (text-width text) width)
        text
        (concatenate 'string "..." (reverse (fit (reverse text) (- width 3)))))))

(defun side-lines (item ui width)
  (let ((lines (detail-lines item ui)))
    (when (typep item 'project)
      (setf (second lines) (display-path (location item) width)))
    (wrap lines width)))

(defun tab-bar (ui width)
  (with-output-to-string (s)
    (loop for label in (cond ((< width 49) '("Git" "Att" "Do" "Log" "Iss" "PR" "GH"))
                             ((< width 71) '("Repo" "Git" "Task" "Log" "Iss" "PR" "Sync"))
                             (t '("Projects" "Attention" "Tasks" "Journal" "Issues" "PRs" "Sync")))
          for i from 1
          do (write-string (paint (if (= i (tab ui)) :mint :quiet)
                                  (fmt "~D~A~A~A" i (if (< width 49) "" " ") label
                                       (cond ((>= width 90) "    ") ((>= width 71) "  ") (t " ")))) s))))

(defun display-table (ui items current width height out)
  (let* ((side (if (and current (>= width 114))
                   ;; Avoid wrapping a 40-character commit by one cell when
                   ;; the table can spare it without losing a column.
                   (min (- width 76) (max 43 (floor width 3)))
                   0))
         (table (- width side))
         (panel (when (plusp side) (side-lines current ui (- side 3))))
         (start (max 0 (min (- (length items) height) (- (cursor ui) (floor height 2))))))
    (multiple-value-bind (columns gap) (column-layout (tab ui) table items)
      (write-string (paint :gold (fmt "  ~A" (table-line columns gap))) out)
      (when panel (write-string (paint :gold " | SELECTED   /   Enter to expand") out))
      (terpri out)
      (dotimes (i height)
        (let* ((item (nth (+ i start) items))
               (selected (and item (eq current item)))
               (line (if item
                         (fmt "~A ~A" (if selected ">" " ")
                              (table-line columns gap (row-fields item ui)))
                         (fit (if (and (null items) (zerop i)) "  No matching entries" "") table t))))
          (write-string (paint (cond (selected :focus)
                                     ((and (typep item 'task) (< (priority item) 2)) :warn)
                                     ((and (typep item 'project) (not (equal (git-state item) "Clean"))) :blue)
                                     (t :quiet))
                               line) out)
          (when panel
            (write-string (paint :quiet " | ") out)
            (write-string (paint (if (zerop i) :mint :strong) (or (nth i panel) "")) out))
          (terpri out))))))

(defun render (ui width height &key (colour t))
  (when (or (< width 36) (< height 13))
    (return-from render "Resize to 36 x 13. q exits."))
  (let* ((*colour* colour)
         (items (rows ui))
         (current (nth (cursor ui) items))
         (room (- height 9))
         (detail (and current (detail-offset ui)))
         (rule (make-string width :initial-element (code-char #x2500))))
    (with-output-to-string (out)
      (flet ((line (style text) (write-line (paint style (fit text width)) out)))
        (write-string (paint :brand " MNEMOSYNE ") out)
        (line :quiet (fit (fmt "  LOCAL  /  ~A    Development register    Kairos b~D"
                               (subseq (timestamp (get-universal-time)) 0 10) (basis (book ui)))
                          (- width 11)))
        (write-line (tab-bar ui width) out)
        (line :strong
              (if (equal (query ui) "")
                  (case (tab ui)
                    ((5 6) (fmt "~D item~:P    Open first, then priority and last update" (length items)))
                    (7 (fmt "~D check~:P   /   Newest first   /   Enter for details" (length items)))
                    (t (fmt "Projects ~D    Tasks ~D    Journal ~D    Git: cached   * last origin check"
                            (length (entries (book ui) "project")) (length (entries (book ui) "task"))
                            (length (entries (book ui) "note")))))
                  (fmt "Filter: ~A    ~D matches" (query ui) (length items))))
        (line :quiet rule)
        (if detail
            (let ((lines (wrap (or (github-lines ui) (detail-lines current ui)) width)))
              (setf (detail-offset ui) (max 0 (min detail (- (length lines) room))))
              (line :gold (if (github-lines ui)
                              "GITHUB   /   origin   /   j k scroll   Esc back"
                              "DETAILS   /   j k scroll   Esc back"))
              (dotimes (i room)
                (line (if (zerop i) :mint :strong) (or (nth (+ i (detail-offset ui)) lines) ""))))
            (display-table ui items current width room out))
        (line :quiet rule)
        (line :gold (cond ((plusp (length (notice ui))) (notice ui))
                          ((typep current 'project)
                           (let ((prefix (fmt "~D/~D   " (1+ (cursor ui)) (length items))))
                             (concatenate 'string prefix
                                          (path-summary (location current) (- width (length prefix))))))
                          (current (fmt "~D/~D   ~A" (1+ (cursor ui)) (length items) (title current)))
                          ((>= (tab ui) 5) "Use u on a project or G for all repositories.")
                          (t "Choose a project on tab 1 to get started.")))
        (line :mint (if (github-lines ui)
                        "a Save to local journal   g Check again   Esc Back"
                        (case (tab ui)
                          (3 "p Priority   s Status   t Task   n Note   B Backup")
                          (4 "y Copy text   n Note   t Task   B Backup")
                          ((5 6) "h Discussion   p Priority   t Follow-up   G Sync all")
                          (7 "G Sync all   Enter View check")
                          (t "u Sync   G Sync all   g Preview   n Note   t Task   r Git   B Backup"))))
        (write-string (paint :quiet (fit "j/k Move   Enter Details   / Filter   Esc Back   q Quit" width)) out)))))
