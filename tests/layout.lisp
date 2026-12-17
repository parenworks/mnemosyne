(in-package #:mnemosyne)
(fiveam:in-suite :mnemosyne)

(defun layout-fixture (book)
  (tx:transact (writer book)
               (fields :fixture :entry/kind "project" :entry/created 0
                       :entry/title "common-lisp-language-tools"
                       :project/path "/work/development/common-lisp/experimental/language-tools/"
                       :project/origin "example-owner" :project/state "Edit + No upstream"
                       :project/branch "feature/diagnostic-source-positions"
                       :project/head "aabbccdd00112233445566778899aabbccddeeff"))
  (make-instance 'console :book book))

(defun frame-lines (ui width)
  (uiop:split-string (render ui width 21 :colour nil) :separator '(#\Newline)))

(fiveam:test wide-table-uses-space-before-the-panel
  (with-book (b :memory)
    (let* ((ui (layout-fixture b))
           (project (first (projects b)))
           (frame (frame-lines ui 200))
           (header (fifth frame))
           (line (sixth frame)))
      (fiveam:is (search (location project) (seventh frame)))
      (fiveam:is (some (lambda (line) (search (head project) line)) (frame-lines ui 127)))
      (fiveam:is (search (branch project) line))
      (fiveam:is (search (title project) line))
      (fiveam:is (search (git-state project) line))
      (fiveam:is (< (- (position #\| header) (search "HEAD" header)) 16))
      (fiveam:is (> (search "BRANCH" header) (search "BRANCH" (fifth (frame-lines ui 100)))))
      (loop for label in '("PROJECT" "GIT" "OWNER" "BRANCH" "HEAD")
            for value in (list (title project) (git-state project) (origin project)
                               (branch project) "aabbccdd")
            do (fiveam:is (equal (search label header) (search value line)))))))

(fiveam:test narrow-table-and-full-details
  (with-book (b :memory)
    (let* ((ui (layout-fixture b))
           (frame (frame-lines ui 36)))
      (fiveam:is (search "Edit + No upstream" (sixth frame)))
      (fiveam:is (search "language-tools/" (nth 18 frame)))
      (fiveam:is (not (search "BRANCH" (fifth frame))))
      (fiveam:is (search "aabbccdd" (sixth (frame-lines ui 80))))
      (setf (detail-offset ui) 0)
      (fiveam:is (search (location (first (projects b)))
                         (apply #'concatenate 'string (nthcdr 5 (frame-lines ui 36))))))))

(fiveam:test project-names-fit-task-and-journal-tables
  (with-book (b :memory)
    (let* ((ui (layout-fixture b))
           (project (first (projects b))))
      (add-entry b project "Check positions" "" :priority 1)
      (add-entry b project "Discussion" "Transcript" :source "IRC")
      (dolist (index '(3 4))
        (go-to-tab ui index)
        (let ((frame (frame-lines ui 160)))
          (fiveam:is (search (title project) (sixth frame)))
          (fiveam:is (equal (search "PROJECT" (fifth frame))
                            (search (title project) (sixth frame)))))))))

(fiveam:test layout-breakpoints-and-wide-characters
  (with-book (b :memory)
    (let* ((ui (layout-fixture b))
           (project (first (projects b)))
           (wide-name (fmt "editor-~A" (make-string 12 :initial-element (code-char #x754c)))))
      (tx:transact (writer b) (fields (id project) :entry/title wide-name))
      (add-entry b project "Journal title" "One line" :source "IRC")
      (add-entry b project "Plan next release" "" :priority 1)
      (dolist (kind '("issue" "pr" "sync"))
        (tx:transact (writer b)
                     (if (equal kind "sync")
                         (observation project "origin" "sample/Tools" "Behind 2" "abc" "Release v1")
                         (fields :item :entry/kind kind :entry/created 0 :entry/title wide-name
                                 :remote/project (id project) :remote/number 40
                                 :remote/author "someone" :remote/state "Open" :remote/updated "2026"
                                 :remote/repo "sample/Tools" :journal/body "Discussion"))))
      (loop for index from 1 to 7 do
        (go-to-tab ui index)
        (let ((overflow
                (loop for width from 36 to 210
                      for lines = (frame-lines ui width)
                      when (or (/= (length lines) 21)
                               (some (lambda (line) (> (text-width line) width)) lines)
                               (/= (or (position #\| (fifth lines)) width)
                                   (if (position #\| (sixth lines))
                                       (text-width (subseq (sixth lines) 0 (position #\| (sixth lines))))
                                       width)))
                        collect width)))
          (fiveam:is (null overflow) "Misaligned tab ~D at ~S" index overflow)))
      (go-to-tab ui 1)
      (let* ((frame (frame-lines ui 208))
             (header (fifth frame))
             (row (sixth frame)))
        (fiveam:is (search wide-name row))
        ;; The 12 double-width characters each occupy one additional cell.
        (fiveam:is (= (search "GIT" header) (+ 12 (search "Edit" row))))))))
