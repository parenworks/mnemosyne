(in-package #:mnemosyne)

(defclass console ()
  ((book :initarg :book :reader book)
   (tab :initform 1 :accessor tab)
   (query :initform "" :accessor query)
   (cursor :initform 0 :accessor cursor)
   (offset :initform nil :accessor detail-offset)
   (notice :initform "" :accessor notice)))

(defgeneric row-text (item ui))
(defgeneric detail-lines (item ui))
(defgeneric parent-project (item ui))

(defmethod parent-project ((item project) ui)
  item)

(defmethod parent-project ((item journal-entry) ui)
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

(defun fit (text width &optional pad)
  ;; Terminal controls from pasted IRC text must never become screen commands.
  (with-output-to-string (out)
    (loop for c across text
          for cells = (cond ((member (sb-unicode:general-category c) '(:mn :me)) 0)
                            ((member (sb-unicode:east-asian-width c) '(:w :f)) 2)
                            (t 1))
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

(defun rows (ui)
  (let* ((book (book ui))
         (items (ecase (tab ui)
                  (1 (projects book))
                  (2 (remove "Clean" (projects book) :test #'equal :key #'git-state))
                  (3 (ordered-tasks book))
                  (4 (sort (entries book "note") #'> :key #'id)))))
    (unless (equal "" (query ui))
      (setf items (remove-if-not
                   (lambda (item)
                     (some (lambda (s) (search (query ui) s :test #'char-equal))
                           (detail-lines item ui)))
                   items)))
    (setf (cursor ui) (max 0 (min (cursor ui) (1- (length items)))))
    items))

(defun project-columns (name state owner ref hash)
  (fmt "~A ~A ~A ~A ~A" (fit name 19 t) (fit state 17 t) (fit owner 13 t)
       (fit ref 16 t) (fit hash 8)))

(defmethod row-text ((item project) ui)
  (project-columns (title item) (git-state item) (origin item) (branch item) (head item)))

(defmethod row-text ((item journal-entry) ui)
  (fmt "~A  ~A  ~A" (fit (source item) 12 t) (fit (title (parent-project item ui)) 18 t)
       (title item)))

(defmethod row-text ((item task) ui)
  (fmt "P~D  ~A  ~A  ~A" (priority item) (fit (task-state item) 9 t)
       (fit (title (parent-project item ui)) 18 t) (title item)))

(defmethod detail-lines ((item project) ui)
  (let* ((view (tx:transactor-db (writer (book ui))))
         (links (tx:view-lookup-value view :journal/project (id item))))
    (append (list (title item) (location item) ""
                  (fmt "Origin   ~A" (origin item)) (fmt "Branch   ~A" (branch item))
                  (fmt "Git      ~A" (git-state item)) (head item) "")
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
  (cons (fmt "P~D  /  ~A" (priority item) (task-state item)) (call-next-method)))

(defun column-labels (tab)
  (ecase tab
    ((1 2) (project-columns "PROJECT" "GIT / CACHED" "OWNER" "BRANCH" "HEAD"))
    (3 "PRI STATUS     PROJECT             WORK")
    (4 "SOURCE        PROJECT             JOURNAL")))

(defun tab-bar (ui width)
  (with-output-to-string (s)
    (loop for label in (if (< width 50) '("Repos" "Git" "Work" "Notes")
                           '("Projects" "Attention" "Tasks" "Journal"))
          for i from 1
          do (write-string (paint (if (= i (tab ui)) :mint :quiet)
                                  (fmt "~D ~A~A" i label (if (< width 60) " " "    "))) s))))

(defun display-table (ui items current width height out)
  (let* ((side (if (and current (>= width 114)) (min 48 (floor width 3)) 0))
         (table (- width side))
         (panel (when (plusp side) (wrap (detail-lines current ui) (- side 3))))
         (start (max 0 (min (- (length items) height) (- (cursor ui) (floor height 2))))))
    (write-string (paint :gold (fit (fmt "  ~A" (column-labels (tab ui))) table t)) out)
    (when panel (write-string (paint :gold " | SELECTED   /   Enter to expand") out))
    (terpri out)
    (dotimes (i height)
      (let* ((item (nth (+ i start) items))
             (selected (and item (eq current item)))
             (line (cond (item (fmt "~A ~A" (if selected ">" " ") (row-text item ui)))
                         ((and (null items) (zerop i)) "  No matching entries")
                         (t ""))))
        (write-string (paint (cond (selected :focus)
                                   ((and (typep item 'task) (< (priority item) 2)) :warn)
                                   ((and (typep item 'project) (not (equal (git-state item) "Clean"))) :blue)
                                   (t :quiet))
                             (fit line table t)) out)
        (when panel
          (write-string (paint :quiet " | ") out)
          (write-string (paint (if (zerop i) :mint :strong) (or (nth i panel) "")) out))
        (terpri out)))))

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
                  (fmt "Projects ~D    Tasks ~D    Journal ~D    Git refs: local cache"
                       (length (entries (book ui) "project")) (length (entries (book ui) "task"))
                       (length (entries (book ui) "note")))
                  (fmt "Filter: ~A    ~D matches" (query ui) (length items))))
        (line :quiet rule)
        (if detail
            (let ((lines (wrap (detail-lines current ui) width)))
              (setf (detail-offset ui) (max 0 (min detail (- (length lines) room))))
              (line :gold "DETAILS   /   j k scroll   Esc back")
              (dotimes (i room)
                (line (if (zerop i) :mint :strong) (or (nth (+ i (detail-offset ui)) lines) ""))))
            (display-table ui items current width room out))
        (line :quiet rule)
        (line :gold (cond ((plusp (length (notice ui))) (notice ui))
                          (current (fmt "~D/~D   ~A" (1+ (cursor ui)) (length items) (title current)))
                          (t "Choose a project on tab 1 to get started.")))
        (line :mint (case (tab ui)
                      (3 "p Priority   s Status   t Task   n Note   B Backup")
                      (4 "y Copy text   n Note   t Task   B Backup")
                      (t "n Note   t Task   r Refresh Git   B Backup")))
        (write-string (paint :quiet (fit "j/k Move   Enter Details   / Filter   Esc Back   q Quit" width)) out)))))
