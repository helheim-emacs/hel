;;; hel-selection-tests.el --- Tests of setting the selection -*- lexical-binding: t -*-
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;;; Commentary:
;;
;; The functions that set and read the selection and work on ranges:
;; `hel-select', `hel-set-cursor', `hel-move-to-pos', `hel-move-onto-char',
;; `hel-selection' and their relatives.
;;
;; The texts of the tests use the notation of `hel-test-helpers.el'.
;;
;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'dash)
(require 'treesit)
(require 'eldoc)
(require 'hel)
(require 'hel-commands)
(require 'hel-structural-selection)
(require 'hel-test-helpers
         (expand-file-name "hel-test-helpers"
                           (file-name-directory (or load-file-name buffer-file-name))))

;;; Setting the selection

(defun hel-selection-tests--state ()
  "Return the mark and point, and whether the region is active."
  (list (mark t) (point) (and (region-active-p) t)))

(defconst hel-selection-tests--text "xxxxxxxxx|xxxxxxxxxxx"
  "Twenty characters with point at 10.")

(ert-deftest hel-select-direction ()
  (hel-test-with #'fundamental-mode hel-selection-tests--text
    (hel-select (cons 3 7))
    (should (equal (hel-selection-tests--state) '(3 7 t)))
    (hel-select (cons 3 7) 1)
    (should (equal (hel-selection-tests--state) '(3 7 t)))
    (hel-select (cons 3 7) -1)
    (should (equal (hel-selection-tests--state) '(7 3 t)))))

(ert-deftest hel-normalize-selection-keeps-value ()
  (dolist (input '("fo|o" "fo^o|" "fo|o^" "f^oo|" "f|oo^" "foo|"
                   "a\n|\n^b" "a\n^\n|b"))
    (hel-test-with 'text-mode input
      (let ((selection (hel-selection)))
        (hel-normalize-selection)
        (should (equal (hel-selection) selection))
        (when (hel-bare-cursor-p selection)
          (should (= (point) (car (hel-selection-bounds selection))))
          (should-not (region-active-p)))
        (hel-normalize-selection)
        (should (equal (hel-selection) selection))))))

(ert-deftest hel-select-ignores-extending ()
  (hel-test-with #'fundamental-mode hel-selection-tests--text
    (set-mark 15)
    (let ((hel-extend-selection t))
      (hel-select (cons 3 7))
      (should (equal (hel-selection-tests--state) '(3 7 t))))))

(ert-deftest hel-move-to-pos-new-selection ()
  "Without EXTEND, `hel-move-to-pos' selects from FROM to TO, whatever the
flag of extending says."
  (hel-test-with #'fundamental-mode hel-selection-tests--text
    (let ((hel-extend-selection t))
      (hel-move-to-pos 10 15 nil)
      (should (equal (hel-selection-tests--state) '(10 15 t)))
      (hel-move-to-pos 15 10 nil)
      (should (equal (hel-selection-tests--state) '(15 10 t))))))

(ert-deftest hel-move-to-pos-keeps-anchor-when-extending ()
  "With EXTEND, `hel-move-to-pos' keeps the anchor and ignores FROM,
whatever the flag of extending says."
  (hel-test-with #'fundamental-mode hel-selection-tests--text
    (hel-select (cons 5 10))
    (let ((hel-extend-selection nil))
      (hel-move-to-pos 10 15 t)
      (should (equal (hel-selection-tests--state) '(5 15 t)))
      (hel-move-to-pos nil 2 t)
      (should (equal (hel-selection-tests--state) '(5 2 t))))))

(ert-deftest hel-move-to-pos-without-from ()
  "With FROM nil and no EXTEND, `hel-move-to-pos' leaves a bare cursor on
the character after TO, whatever the flag of extending says."
  (hel-test-with #'fundamental-mode hel-selection-tests--text
    (hel-select (cons 5 10))
    (let ((hel-extend-selection t))
      (hel-move-to-pos nil 15 nil)
      (should (equal (point) 15))
      (should-not (region-active-p))
      (should (equal (hel-selection) '((15 . 16) nil))))))

(ert-deftest hel-move-onto-char-across-the-anchor ()
  "With EXTEND, `hel-move-onto-char' keeps the anchor character inside the
selection, when the head crosses it in either direction."
  ;; "abcd": forward "bc", the head goes back twice: "b", then "ab".
  (hel-test-with #'fundamental-mode "abcd|"
    (hel-select (cons 2 4) 1)
    (hel-move-onto-char 2 t)
    (should (equal (hel-selection) '((2 . 3) nil)))
    (hel-move-onto-char 1 t)
    (should (equal (hel-selection) '((1 . 3) -1))))
  ;; Backward "bc", the head goes forward twice: "c", then "cd".
  (hel-test-with #'fundamental-mode "abcd|"
    (hel-select (cons 2 4) -1)
    (hel-move-onto-char 3 t)
    (should (equal (hel-selection) '((3 . 4) nil)))
    (hel-move-onto-char 4 t)
    (should (equal (hel-selection) '((3 . 5) 1)))))

(ert-deftest hel-move-onto-char-puts-point-before-it ()
  "Without EXTEND, `hel-move-onto-char' puts point before the character."
  (hel-test-with #'fundamental-mode "ab|cd"
    (hel-move-onto-char 2 nil)
    (should (= (point) 2))
    (should (equal (hel-selection) '((2 . 3) nil)))))

(ert-deftest hel-extend-selection-argument ()
  "`hel-extend-selection' reads its argument as a minor mode does."
  (hel-test-with #'fundamental-mode hel-selection-tests--text
    (pcase-dolist (`(,before ,arg ,after)
                   '((nil nil t) (t nil t) (nil 1 t) (nil 2 t)
                     (t 0 nil) (t -1 nil) (t -2 nil)
                     (nil toggle t) (t toggle nil)))
      (setq hel-extend-selection before)
      (hel-extend-selection arg)
      (should (equal (list before arg (and hel-extend-selection t))
                     (list before arg after))))))

(ert-deftest hel-command-takes-extend ()
  "A command called from Lisp uses its EXTEND argument, not the flag."
  (hel-test-with #'fundamental-mode "|foo bar baz"
    (hel-mode 1)
    (let ((hel-extend-selection nil))
      (hel-forward-word-start 1 t)
      (hel-forward-word-start 1 t)
      (should (equal (hel-test-selection) "foo bar ")))
    (let ((hel-extend-selection t))
      (hel-forward-word-start 1 nil)
      (should (equal (hel-test-selection) "baz")))))

(ert-deftest hel-selection-shape ()
  (hel-test-with #'fundamental-mode hel-selection-tests--text
    (hel-select (cons 3 7) -1)
    (should (equal (hel-selection) (list (cons 3 7) -1)))
    (should (equal (hel-selection-bounds) (cons 3 7)))
    (should (= (hel-selection-direction) -1))))

(ert-deftest hel-trim-whitespace-takes-a-range ()
  (hel-test-with #'fundamental-mode "  ab \n|"
    (should (equal (hel-trim-whitespace-from-range (cons 1 7)) (cons 3 5)))
    (should-not (hel-trim-whitespace-from-range (cons 1 3)))))

(ert-deftest hel-invert-case-takes-a-range ()
  (hel-test-with #'fundamental-mode "abcd|"
    (hel-invert-case-in-range (cons 2 4))
    (should (equal (buffer-string) "aBCd"))))

(ert-deftest hel-replace-chars-takes-a-range ()
  (hel-test-with #'fundamental-mode "ab\ncd|"
    (hel-replace-chars (cons 2 5) ?x)
    (should (equal (buffer-string) "ax\nxd"))))

(ert-deftest hel-range-any-order ()
  (should (equal (hel-range 3 7) (hel-range 7 3)))
  (should (= 3 (car (hel-range 7 3))))
  (should (= 7 (cdr (hel-range 7 3))))
  (should (= 3 (car (hel-range 3 3))))
  (should (= 3 (cdr (hel-range 3 3)))))

(ert-deftest hel-selection-round-trip ()
  (hel-test-with #'fundamental-mode hel-selection-tests--text
    (dolist (dir '(1 -1))
      (hel-select (cons 3 7) dir)
      (let ((region (hel-selection))
            (state (hel-selection-tests--state)))
        (hel-select (cons 11 13))
        (apply #'hel-select region)
        (should (equal (hel-selection-tests--state) state))))))

(ert-deftest hel-sexp-at-closing-bracket ()
  "From either bracket, the sexp holds its prefix and covers the range."
  (hel-test-with #'emacs-lisp-mode "(f '(a b) y)\n|"
    ;; 4 is the quote, 5 the open bracket, 9 the close bracket.
    (let ((producer (hel-tree-syntax-source)))
      (should (equal (hel-node-on producer (cons 5 6)) (cons 4 10)))
      (should (equal (hel-node-on producer (cons 9 10)) (cons 4 10)))
      (should (equal (hel-node-on producer (cons 9 12)) (cons 4 12))))))

;;; Reading the cursor character

;; Without an active region, `hel-selection' returns the character after
;; point, whatever the inactive mark says.

(defun hel-selection-tests--read ()
  "Return the selection as (TEXT DIRECTION), and check where point is.
TEXT is the text of the selection.  Point must be at the end of the
selection that DIRECTION names, or at its beginning without a direction."
  (-let [((begin . end) dir) (hel-selection)]
    (should (= (point) (if (and dir (< 0 dir)) end begin)))
    (list (buffer-substring-no-properties begin end) dir)))

(ert-deftest hel-selection-without-mark ()
  "Without a mark, the cursor character is the character after point."
  (hel-test-with #'fundamental-mode "ab|cd"
    (should-not (mark t))
    (should (equal (hel-selection-tests--read) '("c" nil)))))

(ert-deftest hel-selection-ignores-the-inactive-mark ()
  "The inactive mark does not change the cursor character."
  (hel-test-with #'fundamental-mode "ab|cd"
    (dolist (offset '(-2 -1 0 1 2))
      (set-marker (mark-marker) (+ (point) offset))
      (should-not (region-active-p))
      (should (equal (list offset (hel-selection-tests--read))
                     (list offset '("c" nil)))))))

(ert-deftest hel-selection-before-a-newline ()
  "Before a newline, the cursor character is the newline."
  (hel-test-with #'fundamental-mode "abc|\ndef"
    (should (equal (hel-selection-tests--read) '("\n" nil)))))

(ert-deftest hel-selection-at-the-end-of-the-buffer ()
  "At the end of the buffer, the cursor character is empty."
  (hel-test-with #'fundamental-mode "abc|"
    (should (equal (hel-selection) (list (cons 4 4) nil)))))

(ert-deftest hel-selection-active-region ()
  "An active region that is not empty is the selection."
  (hel-test-with #'fundamental-mode "abcdefgh|"
    (hel-select (cons 3 6) 1)
    (should (equal (hel-selection) (list (cons 3 6) 1)))
    (hel-select (cons 3 6) -1)
    (should (equal (hel-selection) (list (cons 3 6) -1)))
    ;; A region of one character has no direction.
    (hel-select (cons 3 4) -1)
    (should (equal (hel-selection) (list (cons 3 4) nil)))
    (hel-select (cons 3 4) 1)
    (should (equal (hel-selection) (list (cons 3 4) nil)))))

(ert-deftest hel-selection-empty-active-region ()
  "An empty active region reads as a bare cursor."
  (hel-test-with #'fundamental-mode "ab|cd"
    (push-mark (point) t t)
    (should (region-active-p))
    (should (equal (hel-selection-tests--read) '("c" nil)))))

;;; The round-trip laws

(ert-deftest hel-selection-law-of-select ()
  "After `hel-select', `hel-selection' returns what `hel-select' took."
  (hel-test-with #'fundamental-mode "ab\n\ncd|"
    (cl-loop for begin from (point-min) below (point-max)
             do (cl-loop for end from (1+ begin) to (point-max)
                         do (dolist (dir (if (< 1 (- end begin))
                                             '(1 -1)
                                           '(1 -1 nil)))
                              (hel-select (cons begin end) dir)
                              ;; A selection of one character has no
                              ;; direction.
                              (should (equal (hel-selection)
                                             (list (cons begin end)
                                                   (and (< 1 (- end begin))
                                                        dir)))))))))

(ert-deftest hel-selection-one-character-has-no-direction ()
  "Every stored form of one character gives the same value, without a
direction.  So does the empty selection at the end of the buffer."
  (dolist (input '("fo|o" "fo^o|" "fo|o^"))
    (hel-test-with #'fundamental-mode input
      (should (equal (hel-selection) '((3 . 4) nil)))
      (should (null (hel-selection-direction)))
      (should (hel-bare-cursor-p))))
  (hel-test-with #'fundamental-mode "foo|"
    (should (equal (hel-selection) '((4 . 4) nil)))
    (should (hel-bare-cursor-p)))
  (hel-test-with #'fundamental-mode "f^oo|"
    (should (equal (hel-selection) '((2 . 4) 1)))
    (should-not (hel-bare-cursor-p)))
  ;; The predicate reads the length, also of a value built by hand.
  (should (hel-bare-cursor-p '((3 . 4) 1)))
  (should-not (hel-bare-cursor-p '((3 . 5) nil))))

(ert-deftest hel-selection-head-without-direction ()
  "The head of a selection without a direction is its first character."
  (should (= (hel-selection-head '((3 . 4) nil)) 3))
  (should (= (hel-selection-head '((4 . 4) nil)) 4))
  (should (= (hel-selection-head '((1 . 4) 1)) 3))
  (should (= (hel-selection-head '((1 . 4) -1)) 1)))

(ert-deftest hel-selection-nonempty-preserves-selection ()
  (dolist (selection '(((1 . 3) 1)
                       ((1 . 3) -1)
                       ((1 . 2) nil)
                       ((1 . 2) nil t)))
    (should (eq (hel-nonempty-selection selection) selection))))

(ert-deftest hel-selection-trimmed-empty-and-command-start ()
  (dolist (input '("|" "abc\n|"))
    (hel-test-with #'fundamental-mode input
      (should (equal (hel-trimmed-selection) (hel-selection)))
      (should-not (hel-nonempty-selection (hel-trimmed-selection)))
      (should-error (hel-mark-text-object 'word :inner 1) :type 'user-error)
      (should-error (hel-surround-select-pair (hel-selection) nil :inner 1)
                    :type 'user-error)
      (let ((text (buffer-string)))
        (hel-surround "(" ")")
        (cl-letf (((symbol-function 'hel-surround-read-tag)
                   (lambda (&rest _) '("<p>" . "</p>"))))
          (hel-surround-with-tag))
        (should (equal (buffer-string) text))))))

(ert-deftest hel-selection-trimmed-at-end-of-buffer ()
  (dolist (input '("abc|" "ab |" "ab\t|"))
    (hel-test-with #'fundamental-mode input
      (should (equal (hel-trimmed-selection) '((4 . 4) nil)))
      (should (equal (hel-nonempty-selection (hel-trimmed-selection))
                     '((3 . 4) nil))))))

(ert-deftest hel-selection-trimmed-command-start-at-end-of-buffer ()
  (hel-test-with #'text-mode "abc|"
    (hel-mark-text-object 'word :inner 1)
    (should (equal (hel-selection-bounds (hel-selection)) '(1 . 4))))
  (dolist (input '("abc|" "ab |" "ab\t|"))
    (hel-test-with #'fundamental-mode input
      (let ((text (buffer-string)))
        (hel-surround "(" ")")
        (should (equal (buffer-string) text))
        (should (equal (hel-test-render) input))))))

(ert-deftest hel-selection-trimmed-preserves-whitespace-selection ()
  (hel-test-with #'fundamental-mode "^  |x"
    (should (equal (hel-trimmed-selection) (hel-selection))))
  (hel-test-with #'fundamental-mode "|\n"
    (hel-select (cons 1 2) nil t)
    (should (equal (hel-trimmed-selection) (hel-selection)))))

(ert-deftest hel-selection-trimmed-keeps-direction ()
  (hel-test-with #'fundamental-mode "  ab  |"
    (should (equal (hel-trimmed-selection '((1 . 7) 1)) '((3 . 5) 1)))
    (should (equal (hel-trimmed-selection '((1 . 7) -1)) '((3 . 5) -1)))
    (should (equal (hel-trimmed-selection '((2 . 4) 1)) '((3 . 4) nil)))))

(ert-deftest hel-selection-select-needs-a-direction ()
  "`hel-select' signals an error for a longer range without a direction."
  (hel-test-with #'fundamental-mode "ab\n\ncd|"
    (should-error (hel-select (cons 1 3) nil))
    (hel-select (cons 1 2) nil)
    (should (equal (hel-selection) '((1 . 2) nil)))))

(ert-deftest hel-selection-law-of-set-cursor ()
  "After `hel-set-cursor', the cursor character is the character after POS."
  (hel-test-with #'fundamental-mode "ab\n\ncd|"
    (hel-select (cons 1 3))
    (cl-loop for pos from (point-min) to (point-max)
             do (hel-set-cursor pos)
             (should-not (region-active-p))
             (should (= (point) pos))
             (should (equal (hel-selection)
                            (list (hel-char-range pos) nil))))))

;;; The selection of each window

(defun hel-selection-tests--window-state ()
  "Return the selection, whether it is active, and whether motions extend."
  (list (hel-selection) (and (region-active-p) t) hel-extend-selection))

(defun hel-selection-tests--select-and-mark ()
  "Select the other window and select the first word in it, in one command."
  (interactive)
  (select-window (next-window))
  (goto-char (point-min))
  (push-mark (+ (point) 3) t t))

(put 'hel-selection-tests--select-and-mark 'multiple-cursors nil)

(ert-deftest hel-window-selection-return-after-h ()
  (hel-test-with #'fundamental-mode "one two thr|ee four five six"
    (hel-test-split-window)
    (hel-test-press! "h h")
    (let ((before (hel-selection-tests--window-state)))
      (should (equal (car before) (list (cons (point) (1+ (point))) nil)))
      (hel-test-press! "C-x o l l l")
      (hel-test-press! "C-x o")
      (should (equal (hel-selection-tests--window-state) before)))))

(ert-deftest hel-window-selection-return-after-region ()
  (hel-test-with #'fundamental-mode "one |two three four five six"
    (hel-test-split-window)
    (hel-test-press! "w")
    (let ((before (hel-selection-tests--window-state)))
      (should (equal (hel-test-selection) "two "))
      (hel-test-press! "C-x o")
      ;; The new window does not see the region of the first one.
      (should-not (region-active-p))
      (hel-test-press! "w w")
      (should (equal (hel-test-selection) "three "))
      (hel-test-press! "C-x o")
      (should (equal (hel-selection-tests--window-state) before))
      (hel-test-press! "C-x o")
      (should (equal (hel-test-selection) "three ")))))

(ert-deftest hel-window-selection-return-after-v ()
  (hel-test-with #'fundamental-mode "one |two three four five six"
    (hel-test-split-window)
    (hel-test-press! "v l")
    (let ((before (hel-selection-tests--window-state)))
      (should (nth 2 before))
      (hel-test-press! "C-x o")
      (should-not hel-extend-selection)
      (should-not (region-active-p))
      (hel-test-press! "C-x o")
      (should (equal (hel-selection-tests--window-state) before)))))

(ert-deftest hel-window-selection-point-moved ()
  (hel-test-with #'fundamental-mode "one |two three four five six"
    (let ((first (selected-window))
          (mark (progn (hel-test-split-window)
                       (hel-test-press! "v w")
                       (mark t))))
      (hel-test-press! "C-x o")
      (set-window-point first 15)
      (hel-test-press! "C-x o")
      (should (eq (selected-window) first))
      (should (= (point) 15))
      ;; A jump: no region and no extending, and the mark stays.
      (should-not (region-active-p))
      (should-not hel-extend-selection)
      (should (= (mark t) mark)))))

(ert-deftest hel-window-selection-command-sets-region ()
  (hel-test-with #'fundamental-mode "one two |three four five six"
    (let ((first (selected-window)))
      (hel-test-split-window)
      (hel-test-press! "w")
      (let ((before (hel-selection-tests--window-state)))
        (global-set-key [f34] #'hel-selection-tests--select-and-mark)
        (unwind-protect (hel-test-press! "<f34>")
          (global-unset-key [f34]))
        (should-not (eq (selected-window) first))
        (should (equal (hel-test-selection) "one"))
        (hel-test-press! "C-x o")
        (should (equal (hel-selection-tests--window-state) before))
        (hel-test-press! "C-x o")
        (should (equal (hel-test-selection) "one"))))))

(ert-deftest hel-window-selection-owner-deleted ()
  "When the owner of the selection is deleted, the window that the user
lands in gets back its own selection, not the mark of the deleted owner."
  (hel-test-with #'fundamental-mode "one |two three four five six"
    (hel-test-split-window)
    (hel-test-press! "C-x o w w")
    (let ((before (hel-selection-tests--window-state)))
      (should (equal (hel-test-selection) "three "))
      (hel-test-press! "C-x o w")
      (should (equal (hel-test-selection) "two "))
      (hel-test-press! "C-x 0")
      (should (equal (hel-selection-tests--window-state) before)))))

(ert-deftest hel-window-selection-owner-shows-another-buffer ()
  "When the owner of the selection shows another buffer, the window that
the user lands in gets back its own selection."
  (hel-test-with #'fundamental-mode "one |two three four five six"
    (let ((buffer (current-buffer))
          (other (get-buffer-create "*hel-test-other*")))
      (unwind-protect
          (progn
            (hel-test-split-window)
            (hel-test-press! "C-x o w w")
            (let ((before (hel-selection-tests--window-state)))
              (hel-test-press! "C-x o w")
              (switch-to-buffer other)
              (hel-test-press! "C-x o")
              (should (eq (current-buffer) buffer))
              (should (equal (hel-selection-tests--window-state) before))))
        (kill-buffer other)))))

(ert-deftest hel-window-selection-first-switch-after-split ()
  (hel-test-with #'fundamental-mode "one two thr|ee four five six"
    (hel-test-press! "h")
    (let ((before (hel-selection)))
      (should (equal before (list (cons (point) (1+ (point))) nil)))
      (hel-test-press! "C-x 3 C-x o")
      (should-not (eq (selected-window) (frame-first-window)))
      (should (equal (hel-selection) before)))))

(ert-deftest hel-window-selection-through-another-buffer ()
  (hel-test-with #'fundamental-mode "one |two three four five six"
    (let ((other (get-buffer-create "*hel-test-other*")))
      (unwind-protect
          (progn
            (hel-test-split-window)
            (set-window-buffer (split-window-below) other)
            (hel-test-press! "w")
            (let ((before (hel-selection-tests--window-state)))
              ;; Through the window on the other buffer to the second window
              ;; on this one, and around again.
              (hel-test-press! "C-x o C-x o")
              (should (eq (window-buffer) (window-buffer (frame-first-window))))
              (should-not (region-active-p))
              (hel-test-press! "C-x o")
              (should (eq (selected-window) (frame-first-window)))
              (should (equal (hel-selection-tests--window-state) before))))
        (kill-buffer other)))))

(ert-deftest hel-window-selection-edit-before-it ()
  (hel-test-with #'fundamental-mode "one two three four |five six"
    (hel-test-split-window)
    (hel-test-press! "w")
    (should (equal (hel-test-selection) "five "))
    (hel-test-press! "C-x o g g i new SPC <escape>")
    (should (string-prefix-p "new one" (buffer-string)))
    (hel-test-press! "C-x o")
    (should (equal (hel-test-selection) "five "))))

;;; Saving the selection around an edit

(ert-deftest hel-selection-save-follows-replaced-char ()
  "A bare cursor whose character BODY replaces covers the new text."
  (dolist (input '("a|bc" "a^b|c" "a|b^c"))
    (hel-test-with 'text-mode input
      (hel-save-selection
        (delete-region 2 3)
        (goto-char 2)
        (insert "xyz"))
      (should (equal (list input (hel-selection))
                     (list input '((2 . 5) 1)))))))

;;; The line selection of an empty line
;;
;; In "a\n\nb\n" the positions are a=1, its newline 2, the empty line 3,
;; b=4, its newline 5, and the end 6.

(ert-deftest hel-selection-line-of-an-empty-line ()
  "Section Ranges as values: an active region over an empty line is its line.
The value then carries LINE? as a third element.  A bare cursor on the
same line has no third element, so the two values differ."
  (dolist (input '("a\n|\n^b\n" "a\n^\n|b\n"))
    (hel-test-with 'text-mode input
      (should (equal (list input (hel-selection))
                     (list input '((3 . 4) nil t))))))
  (hel-test-with 'text-mode "a\n|\nb\n"
    (should (equal (hel-selection) '((3 . 4) nil)))))

(ert-deftest hel-selection-one-character-elsewhere-is-bare ()
  "Section Ranges as values: LINE? belongs only to one empty line.
An active region of one character anywhere else reads as a bare cursor,
also over the newline of a line that is not empty."
  (dolist (input '("|a^\nb\n" "a^\n|b\n" "a|\n^b\n" "a^\n|\nb\n"))
    (hel-test-with 'text-mode input
      (-let [(range) (hel-selection)]
        (should (equal (list input (hel-selection))
                       (list input (list range nil))))))))

(ert-deftest hel-selection-law-of-select-with-line ()
  "Section Ranges as values: `hel-select' writes LINE? back.
With LINE? a range of one empty line reads back as its line selection, and
any other range of one character reads back as a bare cursor.  Without
LINE? every range of one character is a bare cursor."
  (hel-test-with 'text-mode "ab\n\ncd\n|"
    (cl-loop for begin from (point-min) below (point-max)
             for range = (cons begin (1+ begin))
             for empty-line? = (memq begin '(4))
             do (hel-select range nil t)
                (should (equal (list range (hel-selection))
                               (list range (if empty-line?
                                               (list range nil t)
                                             (list range nil)))))
                (hel-select range nil)
                (should (equal (list range (hel-selection))
                               (list range (list range nil))))
                (should (equal (hel-test-render)
                               (hel-selection-tests--bare-render begin))))))

(defun hel-selection-tests--bare-render (pos)
  "Return the marked text of the buffer with a bare cursor at POS."
  (concat (buffer-substring-no-properties (point-min) pos)
          "|"
          (buffer-substring-no-properties pos (point-max))))

(ert-deftest hel-selection-line-is-checked-on-read ()
  "Section Ranges as values: LINE? is a hint that the reader checks.
A stored line selection whose line has gained text reads back as a bare
cursor on the newline."
  (hel-test-with 'text-mode "a\n|\n^b\n"
    (let ((value (hel-selection)))
      (should (equal value '((3 . 4) nil t)))
      (goto-char 3)
      (deactivate-mark)
      (insert "zz")
      ;; The newline of the line "zz" is at 5.
      (apply #'hel-select (cons '(5 . 6) (cdr value)))
      (should (equal (hel-selection) '((5 . 6) nil))))))

(ert-deftest hel-bare-cursor-p-is-not-a-line-selection ()
  "Section Ranges as values: the line selection of an empty line is not bare.
It covers one character, as a bare cursor does, but the user sees
a selected line."
  (should (hel-bare-cursor-p '((3 . 4) nil)))
  (should (hel-bare-cursor-p '((5 . 5) nil)))
  (should-not (hel-bare-cursor-p '((3 . 4) nil t)))
  (should-not (hel-bare-cursor-p '((3 . 5) 1)))
  (hel-test-with 'text-mode "a\n|\n^b\n"
    (should-not (hel-bare-cursor-p)))
  (hel-test-with 'text-mode "a\n|\nb\n"
    (should (hel-bare-cursor-p))))

(ert-deftest hel-line-selection-p-cases ()
  "Section Ranges as values: whole lines, and one empty line only with LINE?."
  ;; a=1 b=2 newline 3, the empty line 4, c=5 d=6 newline 7, e=8 f=9
  ;; newline 10, and the end is 11.
  (hel-test-with 'text-mode "|ab\n\ncd\nef\n"
    (pcase-dolist (`(,selection ,expected)
                   '((((1 . 4) 1) t)          ; "ab\n"
                     (((1 . 8) -1) t)         ; "ab\n\ncd\n"
                     (((4 . 8) 1) t)          ; "\ncd\n"
                     (((4 . 5) nil t) t)      ; the line selection
                     (((4 . 5) nil) nil)      ; a bare cursor there
                     (((2 . 4) 1) nil)        ; "b\n"
                     (((1 . 7) 1) nil)        ; "ab\n\ncd"
                     (((1 . 2) nil) nil)      ; "a"
                     (((3 . 4) nil) nil)      ; the newline of "ab"
                     (((11 . 11) nil) nil)))  ; the end of the buffer
      (should (equal (list selection (and (hel-line-selection-p selection) t))
                     (list selection expected))))
    ;; Without an argument it reads the selection.
    (hel-select '(1 . 4) 1)
    (should (hel-line-selection-p))
    (hel-select '(4 . 5) nil t)
    (should (hel-line-selection-p))
    (hel-select '(4 . 5) nil)
    (should-not (hel-line-selection-p))))

(ert-deftest hel-paste-line-p-cases ()
  "Section Ranges as values: where pasted text goes on a line of its own.
At the end side the selection must end with a line end; at the beginning
side it must start a line and hold the end of that line.  On one
character only LINE? decides."
  ;; a=1 b=2 newline 3, the empty line 4, c=5 d=6 newline 7, and the end 8.
  (hel-test-with 'text-mode "|ab\n\ncd\n"
    (pcase-dolist (`(,selection ,after ,before)
                   '((((2 . 4) 1) t nil)       ; "b\n"
                     (((1 . 3) -1) nil nil)    ; "ab"
                     (((1 . 6) -1) nil t)      ; "ab\n\nc"
                     (((1 . 4) 1) t t)         ; "ab\n"
                     (((4 . 5) nil t) t t)     ; the line selection
                     (((4 . 5) nil) nil nil)   ; a bare cursor there
                     (((3 . 4) nil) nil nil))) ; the newline of "ab"
      (should (equal (list selection
                           (and (hel--paste-line-p selection 1) t)
                           (and (hel--paste-line-p selection -1) t))
                     (list selection after before))))))

(ert-deftest hel-selection-save-keeps-empty-line-selection ()
  "The line selection of an empty line stays a line selection."
  (hel-test-with 'text-mode "a\n|\nb"
    (hel-test-press! "x")
    (should (hel-line-selection-p))
    (hel-save-selection nil)
    (should (hel-line-selection-p))
    (should (equal (hel-selection) '((3 . 4) nil t)))))

(ert-deftest hel-selection-save-keeps-a-bare-cursor-on-an-empty-line ()
  "A bare cursor on an empty line stays a bare cursor."
  (hel-test-with 'text-mode "a\n|\nb"
    (hel-save-selection nil)
    (should (equal (hel-selection) '((3 . 4) nil)))
    (should (equal (hel-test-render) "a\n|\nb"))))

;;; Emacs commands that read the text before point

(ert-deftest hel-preceding-sexp-ends-at-the-selection ()
  "In Normal state the sexp before point ends where the selection ends."
  (require 'pp)
  (pcase-dolist (`(,input ,expected)
                 '(("(a b|)" (a b))         ; on the closing bracket
                   ("(fo|o bar)" foo)       ; on the last character of foo
                   ("(^foo bar|)" bar)      ; a forward selection
                   ("(|foo^ bar)" foo)))    ; a backward selection
    (hel-test-with #'emacs-lisp-mode input
      (should (equal (list input (elisp--preceding-sexp) (pp-last-sexp))
                     (list input expected expected)))))
  ;; In Insert state point is a gap, and the sexp ends at point.
  (hel-test-with #'emacs-lisp-mode "(a b|)"
    (hel-insert-state 1)
    (should (equal (elisp--preceding-sexp) 'b))))

(ert-deftest hel-show-paren-at-the-cursor ()
  "In Normal state `show-paren-mode' shows the pair of the bracket under
the box, the head character of the selection."
  (require 'paren)
  (pcase-dolist (`(,input ,pair)
                 '(("(a |b)" nil)            ; not on a bracket
                   ("(a b)| c" nil)          ; after a closing bracket
                   ("(a b)|" nil)            ; at the end of the buffer
                   ("|(a b)" (1 2 5 6))      ; on the opening bracket
                   ("(a b|)" (5 6 1 2))      ; on the closing bracket
                   ("^(a b)|" (5 6 1 2))     ; a forward selection
                   ("|(a b)^" (1 2 5 6))))   ; a backward selection
    (hel-test-with #'emacs-lisp-mode input
      (should (equal (list input (-take 4 (funcall show-paren-data-function)))
                     (list input pair))))))

;;; hel-selection-tests.el ends here
