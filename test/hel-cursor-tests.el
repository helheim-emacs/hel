;;; hel-cursor-tests.el --- Tests of cursor storage and drawing -*- lexical-binding: t -*-
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;;; Commentary:
;;
;; Cursor values, merging, drawing, and commands that fail at some cursors.
;; The texts use the notation of `hel-test-helpers.el'.
;;
;;; Code:

(require 'hel-test-helpers
         (expand-file-name "hel-test-helpers"
                           (file-name-directory (or load-file-name buffer-file-name))))

;;; The cursors as values

(ert-deftest hel-merge-cursors-overlapping-ranges ()
  "Overlapping ranges merge into one; ranges that only touch stay apart."
  ;; Nested.
  (should (equal (hel--merge-cursors '((1 (1 . 10) 1) (2 (2 . 3) nil)))
                 '((1 (1 . 10) 1))))
  ;; Chained: the third range overlaps only the second.
  (should (equal (hel--merge-cursors '((1 (1 . 3) 1)
                                       (2 (2 . 5) 1)
                                       (3 (4 . 6) -1)))
                 '((1 (1 . 6) 1))))
  ;; Touching.
  (let ((cursors '((1 (1 . 3) 1) (2 (3 . 5) 1))))
    (should (equal (hel--merge-cursors cursors) cursors)))
  ;; Equal: two cursors on the same cursor character.
  (should (equal (hel--merge-cursors '((1 (2 . 3) nil) (2 (2 . 3) nil)))
                 '((1 (2 . 3) nil))))
  ;; Two cursors with point at 3, and their cursor characters on the two
  ;; sides of it, only touch.
  (let ((cursors '((1 (2 . 3) nil) (2 (3 . 4) nil))))
    (should (equal (hel--merge-cursors cursors) cursors)))
  ;; Equal and empty, at the end of the buffer.
  (should (equal (hel--merge-cursors '((1 (9 . 9) nil) (2 (9 . 9) nil)))
                 '((1 (9 . 9) nil))))
  ;; An empty range at the end of another range only touches it.
  (let ((cursors '((1 (7 . 9) 1) (2 (9 . 9) nil))))
    (should (equal (hel--merge-cursors cursors) cursors)))
  ;; A bare survivor has no direction, so the longer result is forward.
  (should (equal (hel--merge-cursors '((1 (2 . 3) nil) (2 (2 . 5) -1)))
                 '((1 (2 . 5) 1))))
  ;; Groups keep their order.
  (should (equal (hel--merge-cursors '((1 (1 . 3) 1)
                                       (2 (2 . 4) 1)
                                       (3 (5 . 6) nil)
                                       (4 (7 . 9) 1)
                                       (5 (8 . 9) nil)))
                 '((1 (1 . 4) 1) (3 (5 . 6) nil) (4 (7 . 9) 1))))
  (should (equal (hel--merge-cursors nil) nil)))

(ert-deftest hel-merge-cursors-keeps-a-line-selection ()
  "Section Ranges as values: a merge keeps LINE? only on one character.
Two cursors on one empty line merge into its line selection when one of
them is the line selection.  A merged selection longer than one character
has no LINE?."
  (should (equal (hel--merge-cursors '((1 (2 . 3) nil) (2 (2 . 3) nil t)))
                 '((1 (2 . 3) nil t))))
  (should (equal (hel--merge-cursors '((1 (2 . 3) nil t) (2 (2 . 3) nil)))
                 '((1 (2 . 3) nil t))))
  (should (equal (hel--merge-cursors '((1 (2 . 3) nil t) (2 (2 . 5) 1)))
                 '((1 (2 . 5) 1)))))

(ert-deftest hel-merge-cursors-main-survives ()
  "The main cursor survives in its group, with its direction."
  (let ((after '((7 (8 . 9) nil))))
    ;; The main cursor first, inside and last in its group.
    (should (equal (hel--merge-cursors `((0 (1 . 4) -1)
                                         (5 (2 . 6) 1)
                                         (6 (3 . 7) 1)
                                         ,@after))
                   `((0 (1 . 7) -1) ,@after)))
    (should (equal (hel--merge-cursors `((5 (1 . 4) 1)
                                         (0 (2 . 6) -1)
                                         (6 (3 . 7) 1)
                                         ,@after))
                   `((0 (1 . 7) -1) ,@after)))
    (should (equal (hel--merge-cursors `((5 (1 . 4) 1)
                                         (6 (2 . 6) 1)
                                         (0 (3 . 7) -1)
                                         ,@after))
                   `((0 (1 . 7) -1) ,@after)))))

(defun hel-cursor-tests--cursors-state ()
  "Return point, the mark and the activity of every cursor, by ID."
  (cons (list 0 (point) (mark t) mark-active)
        (sort (mapcar (lambda (cursor)
                        (list (overlay-get cursor 'id)
                              (hel--secondary-cursor-point cursor)
                              (hel--secondary-cursor-mark cursor)
                              (overlay-get cursor 'mark-active)))
                      (hel-all-secondary-cursors))
              (lambda (a b) (< (car a) (car b))))))

(defun hel-cursor-tests--secondary-cursor (point mark active)
  "Create a secondary cursor with POINT, MARK and an ACTIVE region."
  (let ((mark-active active))
    (hel-test-add-secondary-cursor point mark)))

(ert-deftest hel-selections-law-of-reader-and-writer ()
  "Writing the values that the reader returned changes nothing."
  ;; a=1 b=2 c=4 d=5 e=7 f=8 g=10 h=11 i=13 j=14, and the end is 15.
  (hel-test-with #'fundamental-mode "ab\ncd\nef\ngh\nij"
    (hel-select '(1 . 3) -1)
    (hel-cursor-tests--secondary-cursor 4 5 nil)   ; "c"
    (hel-cursor-tests--secondary-cursor 9 7 t)     ; region "ef"
    (hel-cursor-tests--secondary-cursor 10 10 t)   ; empty region: "g"
    (hel-cursor-tests--secondary-cursor 13 15 nil) ; far mark: "i"
    (hel-cursor-tests--secondary-cursor 14 13 nil) ; "j"
    (hel-cursor-tests--secondary-cursor 15 15 nil) ; the end of the buffer
    (let ((values (hel-selections))
          (state (hel-cursor-tests--cursors-state)))
      (should (equal (mapcar #'cdr values)
                     '(((1 . 3) -1)
                       ((4 . 5) nil)
                       ((7 . 9) 1)
                       ((10 . 11) nil)
                       ((13 . 14) nil)
                       ((14 . 15) nil)
                       ((15 . 15) nil))))
      (hel-set-selections values)
      (should (equal (hel-cursor-tests--cursors-state) state))
      (should (equal (hel-selections) values)))))

(ert-deftest hel-secondary-cursor-law-of-writer-and-reader ()
  "A selection written into a secondary cursor reads back unchanged.
The writer goes straight into the cursor, both when it creates the
cursor and when it moves one."
  ;; a=1 b=2 c=4 d=5 e=7 f=8 g=10 h=11 i=13 j=14, and the end is 15.
  (hel-test-with #'fundamental-mode "|ab\ncd\nef\ngh\nij"
    (let ((selections '(((4 . 5) nil)         ; "c"
                        ((7 . 8) nil)         ; "e"
                        ((7 . 9) 1)           ; region "ef" forward
                        ((10 . 12) -1)        ; region "gh" backward
                        ((15 . 15) nil))))    ; the end of the buffer
      (dolist (selection selections)
        (let ((cursor (apply #'hel-create-secondary-selection selection)))
          (should (equal (cdr (hel--secondary-cursor-value cursor))
                         selection))
          (apply #'hel--set-secondary-selection cursor (car selections))
          (should (equal (cdr (hel--secondary-cursor-value cursor))
                         (car selections)))
          (apply #'hel--set-secondary-selection cursor selection)
          (should (equal (cdr (hel--secondary-cursor-value cursor))
                         selection)))))))

(ert-deftest hel-set-selections-moves-creates-and-deletes ()
  "The writer moves a cursor by its ID, creates and deletes cursors."
  (hel-test-with #'fundamental-mode "|abcdefgh"
    (let* ((kept (hel-cursor-tests--secondary-cursor 3 3 nil))
           (deleted (hel-cursor-tests--secondary-cursor 5 5 nil))
           (kept-id (overlay-get kept 'id)))
      (overlay-put kept 'kill-ring '("kept"))
      (setq kill-ring '("main"))
      (hel-set-selections `((0 (2 . 3) nil)
                            (,kept-id (4 . 6) -1)
                            (nil (7 . 8) nil)))
      (should (equal (hel-test-render) "a|bc¦de¬f¦gh"))
      (should (equal (hel-test-cursor-chars)
                     '(("b" nil) ("de" -1) ("g" nil))))
      (should (eq kept (gethash kept-id hel--cursors-table)))
      (should (equal (overlay-get kept 'kill-ring) '("kept")))
      (should (equal kill-ring '("main")))
      (should-not (overlay-buffer deleted))
      (should (= 3 (hel-number-of-cursors)))
      ;; A value whose cursor was deleted since gets a cursor with its ID.
      (let ((id (overlay-get deleted 'id)))
        (hel-set-selections `((0 (2 . 3) nil)
                              (,id (5 . 6) nil)))
        (should (gethash id hel--cursors-table))
        (should (equal (hel-test-cursor-chars) '(("b" nil) ("e" nil))))))))

(ert-deftest hel-merge-overlapping-selections-keeps-main-state ()
  "A merge keeps the main cursor with its own state and deletes the others."
  (hel-test-with #'fundamental-mode "|abcdefgh"
    (setq kill-ring '("main"))
    (hel-select '(3 . 6) -1)
    (overlay-put (hel-cursor-tests--secondary-cursor 4 1 t)
                 'kill-ring '("secondary"))
    (hel-cursor-tests--secondary-cursor 7 8 nil)   ; "g", apart
    (hel-merge-overlapping-selections)
    (should (equal (hel-test-render) "|abcde^f¦gh"))
    (should (equal kill-ring '("main")))
    (should (= 1 (length (hel-all-secondary-cursors))))))

(ert-deftest hel-selections-line-selection-round-trip ()
  "Section Cursors: a cursor value is (ID . SELECTION), LINE? included.
Writing the values that the reader returned changes nothing, also for
a line selection of an empty line and for an active region of one
character, which reads as a bare cursor."
  ;; a=1 b=2 newline 3, the empty line 4, c=5 d=6, and the end 7.
  (hel-test-with #'fundamental-mode "|ab\n\ncd"
    (hel-cursor-tests--secondary-cursor 4 5 t)     ; the empty line
    (hel-cursor-tests--secondary-cursor 6 5 t)     ; region "c"
    (let ((values (hel-selections))
          (state (hel-cursor-tests--cursors-state)))
      (should (equal (mapcar #'cdr values)
                     '(((1 . 2) nil)
                       ((4 . 5) nil t)
                       ((5 . 6) nil))))
      (should (eql 0 (car (car values))))
      (hel-set-selections values)
      (should (equal (hel-cursor-tests--cursors-state) state))
      (should (equal (hel-selections) values)))))

(ert-deftest hel-set-selections-writes-a-line-selection ()
  "Section Cursors: the writer gives each cursor its LINE?."
  (hel-test-with #'fundamental-mode "|a\n\nb\n\nc"
    ;; The empty lines are at 3 and 6.
    (let ((cursor (hel-create-secondary-selection '(6 . 7) nil)))
      (hel-set-selections `((0 (3 . 4) nil t)
                            (,(overlay-get cursor 'id) (6 . 7) nil t)))
      (should (equal (mapcar #'cdr (hel-selections))
                     '(((3 . 4) nil t) ((6 . 7) nil t))))
      (hel-set-selections `((0 (3 . 4) nil)
                            (,(overlay-get cursor 'id) (6 . 7) nil)))
      (should (equal (mapcar #'cdr (hel-selections))
                     '(((3 . 4) nil) ((6 . 7) nil))))
      (should (equal (hel-test-render) "a\n|\nb\n¦\nc")))))

(ert-deftest hel-secondary-cursor-line-selection-writer-and-reader ()
  "Section Cursors: a secondary cursor keeps the line selection of its line."
  (hel-test-with #'fundamental-mode "|a\n\nb"
    (let ((cursor (hel-create-secondary-selection '(3 . 4) nil t)))
      (should (equal (cdr (hel--secondary-cursor-value cursor))
                     '((3 . 4) nil t)))
      (hel--set-secondary-selection cursor '(3 . 4) nil)
      (should (equal (cdr (hel--secondary-cursor-value cursor))
                     '((3 . 4) nil)))
      (hel--set-secondary-selection cursor '(3 . 4) nil t)
      (should (equal (cdr (hel--secondary-cursor-value cursor))
                     '((3 . 4) nil t))))))

(ert-deftest hel-secondary-cursor-follows-edits ()
  "Point and the mark of a secondary cursor move with edits as markers do.
Text inserted at point goes before it, and text inserted at the mark goes
after it.  A deletion that covers them moves them to its start."
  (hel-test-with #'fundamental-mode "|abcdef"
    (let ((cursor (hel-test-add-secondary-cursor 5 3)))
      (cl-flet ((positions ()
                  (list (hel--secondary-cursor-point cursor)
                        (hel--secondary-cursor-mark cursor))))
        (goto-char 1)
        (insert "xx")                   ; before the cursor
        (should (equal (positions) '(7 5)))
        (goto-char 7)
        (insert "y")                    ; at point
        (should (equal (positions) '(8 5)))
        (goto-char 5)
        (insert "z")                    ; at the mark
        (should (equal (positions) '(9 5)))
        (delete-region 4 10)
        (should (equal (positions) '(4 4)))))))

;;; Drawing the cursor character

;; Batch Emacs does no redisplay, so `hel-test-redisplay' calls
;; `pre-redisplay-function' there; `make test-display' runs the real one.

(ert-deftest hel-main-cursor-drawing-follows-redisplay-windows ()
  (hel-test-with #'fundamental-mode "ab|cd"
    (let ((window (selected-window))
          (other (split-window))
          drawn)
      (cl-letf (((symbol-function 'hel--draw-main-cursor-in-window)
                 (lambda (window) (push window drawn))))
        (-each (list (cons nil (list window))
                     (cons t (window-list-1 nil t t))
                     (cons (list other) (list other)))
          (-lambda ((windows . expected))
            (setq drawn nil)
            (hel--draw-main-cursor windows)
            (should (equal (nreverse drawn) expected))))))))

(ert-deftest hel-cursor-char-drawn-after-point ()
  "The face covers the cursor character after point."
  (hel-test-with #'fundamental-mode "ab|cd"
    (hel-set-cursor 3)
    (hel-test-redisplay)
    (should (equal (hel-test-drawn-cursor-char)
                   '(3 4 hel-normal-state-main-cursor nil)))))

(ert-deftest hel-cursor-char-drawn-on-a-newline ()
  "A cursor character on a newline is a cell after the last character."
  (hel-test-with #'fundamental-mode "ab|\ncd"
    (hel-test-redisplay)
    (should (equal (hel-test-drawn-cursor-char)
                   '(3 3 nil hel-normal-state-main-cursor)))
    (should (get-text-property
             0 'cursor
             (overlay-get (alist-get (selected-window) hel--main-cursor-overlays)
                          'after-string)))))

(ert-deftest hel-cursor-char-drawn-at-the-end-of-buffer ()
  "The empty bounds at the end of the buffer are a cell too."
  (hel-test-with #'fundamental-mode "ab|"
    (hel-test-redisplay)
    (should (equal (hel-test-drawn-cursor-char)
                   '(3 3 nil hel-normal-state-main-cursor)))))

(ert-deftest hel-cursor-char-drawn-inside-an-active-region ()
  "With an active region the box covers the head character, inside the
region: before point in a forward region, after it in a backward one."
  (hel-test-with #'fundamental-mode "ab|cd"
    (hel-select (cons 1 3))
    (hel-test-redisplay)
    (should (equal (hel-test-drawn-cursor-char)
                   '(2 3 hel-normal-state-main-cursor nil)))
    (hel-select (cons 1 3) -1)
    (hel-test-redisplay)
    (should (equal (hel-test-drawn-cursor-char)
                   '(1 2 hel-normal-state-main-cursor nil)))
    ;; An empty region reads as a bare cursor.
    (push-mark (point) t t)
    (should (region-active-p))
    (hel-test-redisplay)
    (should (equal (hel-test-drawn-cursor-char)
                   '(1 2 hel-normal-state-main-cursor nil)))))

(ert-deftest hel-cursor-char-only-in-normal-state ()
  (hel-test-with #'fundamental-mode "ab|cd"
    (hel-switch-state 'insert)
    (hel-test-redisplay)
    (should-not (hel-test-drawn-cursor-char))
    (hel-switch-state 'emacs)
    (hel-test-redisplay)
    (should-not (hel-test-drawn-cursor-char))
    (hel-switch-state 'normal)
    (hel-test-redisplay)
    (should (hel-test-drawn-cursor-char))))

(ert-deftest hel-cursor-char-in-every-window ()
  "Every window shows the box of its cursor at its own point.
The selected window uses the face of the main cursor, and another window
the face `hel-other-window-cursor'.  Each window has its own overlay."
  (hel-test-with #'fundamental-mode "ab|cd"
    (let ((first (selected-window))
          (second (split-window)))
      (set-window-point second 1)
      (hel-test-redisplay)
      (should (equal (hel-test-drawn-cursor-char first)
                     '(3 4 hel-normal-state-main-cursor nil)))
      (should (equal (hel-test-drawn-cursor-char second)
                     '(1 2 hel-other-window-cursor nil)))
      (should (eq second (overlay-get (alist-get second hel--main-cursor-overlays)
                                      'window)))
      (select-window second)
      (hel-test-redisplay)
      (should (equal (hel-test-drawn-cursor-char first)
                     '(3 4 hel-other-window-cursor nil)))
      (should (equal (hel-test-drawn-cursor-char second)
                     '(1 2 hel-normal-state-main-cursor nil))))))

(ert-deftest hel-cursor-box-dims-without-focus ()
  "When the frame loses focus, the selected window draws its box with the
face `hel-other-window-cursor', as Emacs draws a hollow cursor there.  The
box stays over the head character of the selection."
  (hel-test-with #'fundamental-mode "a^bc|d"
    (cl-letf (((symbol-function 'frame-focus-state) #'ignore))
      (hel-test-redisplay)
      (should (equal (hel-test-drawn-cursor-char)
                     '(3 4 hel-other-window-cursor nil))))
    (hel-test-redisplay)
    (should (equal (hel-test-drawn-cursor-char)
                   '(3 4 hel-normal-state-main-cursor nil)))))

(ert-deftest hel-cursor-box-follows-selection-owner ()
  "The selection owner's box covers its head even when its region is hidden."
  (hel-test-with #'fundamental-mode "a^bc|d"
    (let ((window (selected-window))
          (other (split-window)))
      (hel--switch-selection-owner)
      (set-window-point other 1)
      (-each '(1 -1)
        (lambda (dir)
          (hel-select '(2 . 4) dir)
          (with-selected-window other
            (let ((highlight-nonselected-windows t))
              (hel-test-redisplay)
              (should (= (car (hel-test-drawn-cursor-char window))
                         (if (< dir 0) 2 3)))
              (should (= (overlay-get (alist-get window hel--main-cursor-overlays)
                                     'priority)
                         1001)))
            (let ((highlight-nonselected-windows nil))
              (hel-test-redisplay)
              (should (= (car (hel-test-drawn-cursor-char window))
                         (if (< dir 0) 2 3)))
              (should (= (overlay-get (alist-get window hel--main-cursor-overlays)
                                     'priority)
                         0)))))))))

(ert-deftest hel-cursor-box-stays-on-head-in-another-buffer ()
  "Selecting another buffer leaves the inactive cursor on the selection head."
  (hel-test-with #'fundamental-mode "^excursion| rest"
    (let ((window (selected-window))
          (other (hel-test-split-window))
          (highlight-nonselected-windows nil))
      (with-temp-buffer
        (set-window-buffer other (current-buffer))
        (with-selected-window other
          (hel-test-redisplay)
          (should (equal (hel-test-drawn-cursor-char window)
                         '(9 10 hel-other-window-cursor nil))))))))

(ert-deftest hel-cursor-box-follows-saved-window-selection ()
  "An inactive window keeps its box on the head of its saved selection."
  (-each '(1 -1)
    (lambda (dir)
      (hel-test-with #'fundamental-mode "^excursion| rest"
        (let ((window (selected-window))
              (other (hel-test-split-window))
              (highlight-nonselected-windows nil))
          (hel-select (cons 1 10) dir)
          (hel-test-press! "C-x o")
          (should (eq (selected-window) other))
          (hel-test-redisplay)
          (should (= (car (hel-test-drawn-cursor-char window))
                     (if (< dir 0) 1 9)))
          ;; A moved point invalidates the saved selection.
          (set-window-point window 12)
          (hel-test-redisplay)
          (should (= (car (hel-test-drawn-cursor-char window)) 12)))))))

(ert-deftest hel-cursor-box-in-another-window-under-highlights ()
  "In another window the box lies under a highlight with a priority, as
the match that Consult previews there with priority 2.  In the selected
window it lies above that highlight."
  (hel-test-with #'fundamental-mode "ab|cd"
    (let* ((first (selected-window))
           (second (split-window))
           (match (make-overlay 1 3)))
      (overlay-put match 'priority 2)
      (cl-flet ((box-priority (window)
                  (overlay-get (alist-get window hel--main-cursor-overlays)
                               'priority)))
        (hel-test-redisplay)
        (should (< (box-priority second) 2 (box-priority first)))
        (select-window second)
        (hel-test-redisplay)
        (should (< (box-priority first) 2 (box-priority second)))))))

(ert-deftest hel-cursor-box-on-trailing-whitespace ()
  "A box over a trailing space or tab is a display string of the
character with the face of the box, because the face of
`show-trailing-whitespace' would hide the face of the box.  A space
inside the line keeps the face alone.  So do the secondary cursors."
  (hel-test-with #'fundamental-mode "a b| \t\nc"
    (setq-local show-trailing-whitespace t)
    (cl-flet ((display ()
                (overlay-get (alist-get (selected-window) hel--main-cursor-overlays)
                             'display)))
      (hel-test-redisplay)
      (should (equal (display) " "))
      (should (get-text-property 0 'face (display)))
      (goto-char 5)
      (hel-test-redisplay)
      (should (equal (display) "\t"))
      (goto-char 2)
      (hel-test-redisplay)
      (should-not (display))
      (goto-char 4)
      (setq-local show-trailing-whitespace nil)
      (hel-test-redisplay)
      (should-not (display))
      (setq-local show-trailing-whitespace t)
      (should (equal (overlay-get (hel-test-add-secondary-cursor 4) 'display)
                     " ")))))

(ert-deftest hel-cursor-box-on-a-char-in-the-fringe ()
  "A character that a `display' spec draws in the fringe, as the prefix
of a line in `diff-mode', has no cell in the text.  The next character
gets a hollow box in the colour of the face of the box, on an empty line
the cell after it.  Point stays on the hidden character.  So do the
secondary cursors and the box in another window."
  (hel-test-with #'fundamental-mode "|+x\n+\nc"
    (-each '(1 4)
      (lambda (pos)
        (put-text-property pos (1+ pos) 'display '(left-fringe right-arrow))))
    (cl-flet ((hollow (face)
                `(:box (:line-width (-1 . -1)
                        :color ,(face-background face nil t)))))
      (let ((first (selected-window))
            (main (hollow 'hel-normal-state-main-cursor)))
        (hel-test-redisplay)
        (should (= (point) 1))
        (should (equal (hel-test-drawn-cursor-char) `(2 3 ,main nil)))
        (goto-char 4)
        (hel-test-redisplay)
        (should (equal (hel-test-drawn-cursor-char) `(5 5 nil ,main)))
        (goto-char 2)
        (hel-test-redisplay)
        (should (equal (hel-test-drawn-cursor-char)
                       '(2 3 hel-normal-state-main-cursor nil)))
        (should (equal (hel-test--drawing (hel-test-add-secondary-cursor 1))
                       `(2 3 ,(hollow 'hel-normal-state-secondary-cursor) nil)))
        (goto-char 1)
        (select-window (split-window))
        (hel-test-redisplay)
        (should (equal (hel-test-drawn-cursor-char first)
                       `(2 3 ,(hollow 'hel-other-window-cursor) nil)))))))

(ert-deftest hel-cursor-box-on-an-invisible-char ()
  "A cursor on invisible text, such as a folded section in Org mode, stays
visible: the first character after the invisible text gets a hollow box.
After a fold that is the newline at the end of the visible line, so the
box is the cell after the ellipsis.  Point stays on the invisible
character.  So do the secondary cursors."
  (hel-test-with #'org-mode "* A|\nbody 1\nbody 2\n* B\nx\n"
    (save-excursion
      (goto-char 1)
      (org-fold-subtree t))
    (cl-flet ((hollow (face)
                `(:box (:line-width (-1 . -1)
                        :color ,(face-background face nil t)))))
      (hel-test-redisplay)
      (should (= (point) 4))
      (should (equal (hel-test-drawn-cursor-char)
                     `(18 18 nil ,(hollow 'hel-normal-state-main-cursor))))
      (should (equal (hel-test--drawing (hel-test-add-secondary-cursor 8))
                     `(18 18 nil ,(hollow 'hel-normal-state-secondary-cursor))))
      (org-fold-show-all)
      (hel-test-redisplay)
      (should (equal (hel-test-drawn-cursor-char)
                     '(4 4 nil hel-normal-state-main-cursor))))))

(ert-deftest hel-cursor-box-of-a-deleted-window-goes ()
  "A change of the window configuration deletes the boxes of deleted
windows, and a new window draws a box of its own."
  (hel-test-with #'fundamental-mode "ab|cd"
    (cl-flet ((boxes ()
                (seq-filter (lambda (overlay)
                              (eq (overlay-get overlay 'type) 'main-cursor))
                            (overlays-in (point-min) (point-max)))))
      (dotimes (_ 3)
        (let ((window (split-window)))
          (hel-test-redisplay)
          (should (= 2 (length (boxes))))
          (delete-window window)
          (run-hooks 'window-configuration-change-hook)
          (should (equal (list (selected-window))
                         (-map (lambda (overlay) (overlay-get overlay 'window))
                               (boxes)))))))))

(ert-deftest hel-hybrid-cursor-draws-a-bar-and-a-box-on-a-bare-cursor ()
  "With the `hybrid' cursor type the main cursor is a bar at point on a graphic
display.  A bare cursor also has a box with the face `hel-cursor-highlight',
and any other selection has no box.  The secondary cursors keep their boxes,
and a text terminal keeps its own cursor."
  (hel-test-with #'fundamental-mode "ab|cd"
    (let ((hel-cursor-type 'hybrid))
      (cl-letf (((symbol-function 'display-graphic-p) #'always))
        (should (equal (hel--cursor-look 'main t)
                       '(:cursor-type bar :color hel-normal-state-main-cursor
                         :shape box :face hel-cursor-highlight)))
        (should (equal (hel--cursor-look 'main nil)
                       '(:cursor-type bar :color hel-normal-state-main-cursor
                         :shape nil :face hel-cursor-highlight)))
        (should (equal (hel--cursor-look 'secondary)
                       '(:shape box :face hel-normal-state-secondary-cursor))))
      (cl-letf (((symbol-function 'display-graphic-p) #'ignore))
        (should (equal (plist-get (hel--cursor-look 'main t) :cursor-type)
                       'box)))
      (hel-test-redisplay)
      (should (equal (hel-test-drawn-cursor-char)
                     '(3 4 hel-cursor-highlight nil)))
      (hel-select (cons 1 3))
      (hel-test-redisplay)
      (should-not (hel-test-drawn-cursor-char))
      ;; The line selection of an empty line is not a bare cursor, and the
      ;; paint of the line stays.
      (erase-buffer)
      (insert "a\n\nb")
      (hel-select (cons 3 4) nil t)
      (hel-test-redisplay)
      (should-not (hel-test-drawn-cursor-char))
      (should (overlay-buffer hel--main-empty-line-selection-overlay)))
    (cl-letf (((symbol-function 'display-graphic-p) #'always))
      (should (equal (hel--cursor-look 'main t)
                     '(:cursor-type nil :color hel-normal-state-main-cursor
                       :shape box :face hel-normal-state-main-cursor))))))

(ert-deftest hel-hidden-cursor-hides-every-cursor ()
  "A major mode that hides the cursor hides the main and the secondary
cursors.  The region of a secondary cursor stays."
  (hel-test-with #'fundamental-mode "|abcdef"
    (setq-local cursor-type nil)
    (hel--check-if-cursor-is-hidden)
    (should-not (hel--cursor-look 'main t))
    (should-not (hel--cursor-look 'secondary))
    (hel-test-redisplay)
    (should-not (hel-test-drawn-cursor-char))
    (let ((cursor (hel-create-secondary-selection '(3 . 6) 1)))
      (should (equal (hel-test--drawing cursor) '(6 6 nil nil)))
      (should (overlay-buffer (overlay-get cursor 'secondary-region))))))

(ert-deftest hel-paint-cursor ()
  "The painter draws a box over the head character, a cell with the cursor
of Emacs on it at a newline, a bar at point, or nothing."
  (hel-test-with #'fundamental-mode "|ab\ncd"
    (let ((overlay (make-overlay 1 1))
          (box '(:shape box :face bold)))
      (hel--paint-cursor overlay box (hel-selection))
      (should (equal (hel-test--drawing overlay) '(1 2 bold nil)))
      (hel--paint-cursor overlay box (hel--selection-from 3 3 nil))
      (should (equal (hel-test--drawing overlay) '(3 3 nil bold)))
      (should (equal (overlay-get overlay 'after-string) "↵"))
      (should (get-text-property 0 'cursor (overlay-get overlay 'after-string)))
      (let ((hel-cursor-newline-string "¶"))
        (hel--paint-cursor overlay box (hel--selection-from 3 3 nil))
        (should (equal (overlay-get overlay 'after-string) "¶")))
      (hel--paint-cursor overlay box (hel--selection-from 6 6 nil))
      (should (equal (overlay-get overlay 'after-string) " "))
      (hel--paint-cursor overlay '(:shape bar :face bold)
                               (hel--selection-from 4 4 nil))
      (should (equal (hel-test--drawing overlay) '(4 4 nil nil)))
      (should (overlay-get overlay 'before-string))
      (should-not (overlay-get overlay 'after-string))
      (hel--paint-cursor overlay nil (hel--selection-from 5 5 nil))
      (should (equal (hel-test--drawing overlay) '(5 5 nil nil)))
      (should-not (overlay-get overlay 'before-string))
      (delete-overlay overlay))))

(ert-deftest hel-secondary-cursor-drawn-on-its-cursor-char ()
  "A secondary cursor covers its own cursor character, as the main cursor does."
  (hel-test-with #'fundamental-mode "|ab\ncd\nef"
    (hel-test-add-secondary-cursor 4)         ; "c"
    (hel-test-add-secondary-cursor 8)         ; "f"
    (hel-test-add-secondary-cursor 3)         ; the newline after "b"
    (should (equal (hel-test-drawn-secondary-cursors)
                   '((3 3 nil hel-normal-state-secondary-cursor)
                     (4 5 hel-normal-state-secondary-cursor nil)
                     (8 9 hel-normal-state-secondary-cursor nil))))))

(ert-deftest hel-secondary-cursor-drawn-at-its-head-with-a-region ()
  "A secondary cursor with an active region covers its head character.
The head character is the character of the selection at point, inside
the selection."
  ;; a=1 b=2 c=4 d=5 e=7 f=8, and the end is 9.
  (hel-test-with #'fundamental-mode "|ab\ncd\nef"
    (hel-create-secondary-selection '(1 . 5) 1)      ; "ab\nc" forward: "c"
    (should (equal (hel-test-drawn-secondary-cursors)
                   '((4 5 hel-normal-state-secondary-cursor nil))))
    (hel-disable-multiple-cursors-mode)
    (hel-create-secondary-selection '(7 . 9) -1)     ; "ef" backward: "e"
    (should (equal (hel-test-drawn-secondary-cursors)
                   '((7 8 hel-normal-state-secondary-cursor nil))))
    (hel-disable-multiple-cursors-mode)
    (hel-create-secondary-selection '(4 . 7) 1)      ; "cd\n" forward: a cell
    (should (equal (hel-test-drawn-secondary-cursors)
                   '((6 6 nil hel-normal-state-secondary-cursor))))))

(ert-deftest hel-cursor-look-for-each-state ()
  "The shape of a cursor follows from the state, the role and the kind of
display.  The cursor of Emacs belongs to the main cursor only."
  (hel-test-with #'fundamental-mode "|ab"
    (pcase-dolist (`(,state ,graphic ,main-type ,main ,secondary ,other)
                   '((normal t   nil       box box box)
                     (normal nil box       box box box)
                     (insert t   bar       nil bar nil)
                     (insert nil box       nil box nil)
                     (emacs  t   (hbar . 4) nil nil nil)
                     (emacs  nil (hbar . 4) nil nil nil)))
      (funcall (hel-state-property state :function) 1)
      (cl-letf (((symbol-function 'display-graphic-p)
                 (lambda (&rest _) graphic)))
        (should (equal (list state graphic
                             (plist-get (hel--cursor-look 'main t) :cursor-type)
                             (plist-get (hel--cursor-look 'main t) :shape)
                             (plist-get (hel--cursor-look 'secondary) :shape)
                             (plist-get (hel--cursor-look 'other t) :shape))
                       (list state graphic main-type main secondary other)))
        (should-not (plist-get (hel--cursor-look 'secondary) :cursor-type))
        (should-not (plist-get (hel--cursor-look 'other t) :cursor-type))))))

(ert-deftest hel-cursor-look-faces ()
  "The faces come from the state, and extending gives its own face.
Another window keeps the face `hel-other-window-cursor'."
  (hel-test-with #'fundamental-mode "|ab"
    (cl-flet ((face (role) (plist-get (hel--cursor-look role t) :face)))
      (should (equal (face 'main) 'hel-normal-state-main-cursor))
      (should (equal (face 'secondary) 'hel-normal-state-secondary-cursor))
      (should (equal (face 'other) 'hel-other-window-cursor))
      (hel-extend-selection 1)
      (should (equal (face 'main) 'hel-extend-selection-cursor))
      (should (equal (face 'secondary) 'hel-extend-selection-cursor))
      (should (equal (face 'other) 'hel-other-window-cursor))
      (hel-insert-state 1)
      (should (equal (plist-get (hel--cursor-look 'main) :color)
                     'hel-insert-state-main-cursor))
      (should (equal (face 'secondary) 'hel-insert-state-secondary-cursor)))))

(ert-deftest hel-main-cursor-drawn-by-state ()
  "The cursor of Emacs is hidden in Normal state on a graphic display,
where Hel draws the box.  It is a bar or a box in Insert state, and an
underscore in Emacs state."
  (hel-test-with #'fundamental-mode "|ab"
    (pcase-dolist (`(,state ,graphic ,type)
                   '((normal t nil) (normal nil box)
                     (insert t bar) (insert nil box)
                     (emacs t (hbar . 4))))
      (cl-letf (((symbol-function 'display-graphic-p)
                 (lambda (&rest _) graphic)))
        (funcall (hel-state-property state :function) 1)
        (hel-set-emacs-cursor)
        (should (equal (list state graphic cursor-type)
                       (list state graphic type)))))))

(ert-deftest hel-secondary-cursor-drawn-in-insert-state ()
  "In Insert state a secondary cursor is a bar at its point on a graphic
display, and a box over the character after its point in a terminal."
  (hel-test-with #'fundamental-mode "|ab\ncd\nef"
    (cl-letf (((symbol-function 'display-graphic-p) #'always))
      (let ((cursor (hel-test-add-secondary-cursor 5 4)))
        (hel-insert-state 1)
        (hel--draw-secondary-cursor cursor)
        (should (equal (hel-test--drawing cursor) '(5 5 nil nil)))
        (should (equal hel-bar-secondary-cursor
                       (substring-no-properties
                        (overlay-get cursor 'before-string))))
        (should (eq 'hel-insert-state-secondary-cursor
                    (car (get-text-property
                          0 'face (overlay-get cursor 'before-string)))))))
    (cl-letf (((symbol-function 'display-graphic-p) #'ignore))
      (let ((cursor (car (hel-all-secondary-cursors))))
        (hel--draw-secondary-cursor cursor)
        (should (equal (hel-test--drawing cursor)
                       '(5 6 hel-insert-state-secondary-cursor nil)))
        (should-not (overlay-get cursor 'before-string))))))

;;; Drawing the line selection of an empty line

(defconst hel-cursor-tests--line-face '(:inherit region :extend t)
  "The face spec that draws the line selection of an empty line.")

(defun hel-cursor-tests--line-overlays ()
  "Return the overlays that draw the line selection of an empty line."
  (-filter (lambda (overlay)
             (equal (overlay-get overlay 'face) hel-cursor-tests--line-face))
           (overlays-in (point-min) (point-max))))

(ert-deftest hel-line-selection-drawn-for-the-main-cursor ()
  "Section Drawing: the line selection of an empty line paints its line.
The face reaches the edge of the window whatever the theme says, only in
the selected window, and it goes when the selection goes."
  (hel-test-with 'text-mode "a\n|\n^b\n"
    (hel-test-redisplay)
    (let ((overlays (hel-cursor-tests--line-overlays)))
      (should (equal (mapcar (lambda (overlay)
                               (list (overlay-start overlay)
                                     (overlay-end overlay)))
                             overlays)
                     '((3 4))))
      (should (eq (overlay-get (car overlays) 'window) (selected-window))))
    (hel-set-cursor 3)
    (hel-test-redisplay)
    (should-not (hel-cursor-tests--line-overlays))))

(ert-deftest hel-line-selection-not-drawn-for-a-bare-cursor ()
  "Section Drawing: a bare cursor on an empty line stays a box."
  (hel-test-with 'text-mode "a\n|\nb\n"
    (hel-test-redisplay)
    (should-not (hel-cursor-tests--line-overlays))))

(ert-deftest hel-line-selection-drawing-respects-selected-window ()
  (hel-test-with 'text-mode "a\n|\n^b\n"
    (let ((window (selected-window))
          (buffer (current-buffer))
          (other (split-window)))
      (with-temp-buffer
        (text-mode)
        (hel-local-mode -1)
        (set-window-buffer other (current-buffer))
        (hel--draw-main-cursor-in-window window)
        (let ((overlay hel--main-empty-line-selection-overlay))
          (should (eq (overlay-buffer overlay) buffer))
          (should (eq (overlay-get overlay 'window) window))
          (hel--draw-main-cursor-in-window other)
          (should (eq (overlay-buffer overlay) buffer))
          (select-window other)
          (hel--draw-main-cursor-in-window other)
          (should-not (overlay-buffer overlay)))))))

(ert-deftest hel-line-selection-drawn-for-a-secondary-cursor ()
  "Section Drawing: a secondary cursor paints the line of its line selection."
  (hel-test-with 'text-mode "|a\n\nb\n"
    (let ((cursor (hel-create-secondary-selection '(3 . 4) nil t)))
      (should (equal (mapcar (lambda (overlay)
                               (list (overlay-start overlay)
                                     (overlay-end overlay)))
                             (hel-cursor-tests--line-overlays))
                     '((3 4))))
      (hel--set-secondary-selection cursor '(3 . 4) nil)
      (should-not (hel-cursor-tests--line-overlays)))))

;;; A command that fails at some cursors

(defun hel-cursor-tests--always-fail ()
  "Signal a user error at every cursor."
  (interactive)
  (user-error "Nothing here"))

(put 'hel-cursor-tests--always-fail 'multiple-cursors t)

(defun hel-cursor-tests--fail-at-main-cursor ()
  "Signal a user error.  The command runs only for the main cursor."
  (interactive)
  (user-error "Nothing here"))

(put 'hel-cursor-tests--fail-at-main-cursor 'multiple-cursors nil)

(ert-deftest hel-failed-secondary-cursor-deleted ()
  "A secondary cursor where the command fails is deleted, the others go on.
The cursor at the end of the buffer, after a newline, has no word to
select.  `hel-restore-cursors' brings all three cursors back."
  (hel-test-with #'fundamental-mode "|foo bar\n"
    (hel-test-add-secondary-cursor 5)         ; "b"
    (hel-test-add-secondary-cursor 9)         ; the end of the buffer
    (hel-test-run #'hel-mark-word)
    (should (equal (hel-test-selections) '("foo" "bar")))
    (should (equal (hel-test-selection) "foo"))
    (should (= 3 (length hel--selections-history)))))

(ert-deftest hel-failed-main-cursor-replaced ()
  "When the command fails at the main cursor, the nearest cursor becomes main.
The error goes the way of the command loop: `command-error-function'
reports it, and `post-command-hook' then runs the command for the secondary
cursors.  The default `command-error-function' ends a batch Emacs, so the
test calls only the function that Hel adds to it."
  (should (advice-function-member-p #'hel--record-main-cursor-error
                                    command-error-function))
  (hel-test-with #'fundamental-mode "foo bar\n|"
    (hel-test-add-secondary-cursor 1)         ; "f"
    (hel-test-add-secondary-cursor 5)         ; "b"
    (setq this-command #'hel-mark-word)
    (run-hooks 'pre-command-hook)
    (condition-case err
        (call-interactively #'hel-mark-word)
      (error (hel--record-main-cursor-error err "" nil)))
    (run-hooks 'post-command-hook)
    (should (equal (hel-test-selections) '("foo" "bar")))
    (should (equal (hel-test-selection) "bar"))))

(ert-deftest hel-command-failed-at-every-cursor ()
  "When the command fails at every cursor, every cursor stays."
  (hel-test-with #'fundamental-mode "|foo bar\n"
    (hel-test-add-secondary-cursor 5)
    (hel-test-add-secondary-cursor 9)
    (should-error (hel-test-run #'hel-cursor-tests--always-fail) :type 'user-error)
    (should (equal (hel-test-selections) '("f" "b" "")))
    (should-not hel--selections-history)))

(ert-deftest hel-command-for-main-cursor-failed ()
  "A command that runs only for the main cursor keeps it when it fails.
The secondary cursors did not run the command, so no cursor has a result
that the main cursor would differ from."
  (hel-test-with #'fundamental-mode "|foo bar\n"
    (hel-test-add-secondary-cursor 5)
    (should-error (hel-test-run #'hel-cursor-tests--fail-at-main-cursor)
                  :type 'user-error)
    (should (equal (hel-test-selections) '("f" "b")))
    (should-not hel--selections-history)))

;;; hel-cursor-tests.el ends here
