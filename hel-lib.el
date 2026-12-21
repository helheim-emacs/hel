;;; hel-lib.el --- Common functions -*- lexical-binding: t -*-
;;
;; Copyright © 2025-2026 Yuriy Artemyev
;;
;; Author: Yuriy Artemyev <anuvyklack@gmail.com>
;; Maintainer: Yuriy Artemyev <anuvyklack@gmail.com>
;; Version: 2.0.0
;; Homepage: https://github.com/helheim-emacs/hel
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is not part of GNU Emacs.
;;
;; Hel is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; Hel is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.
;;
;;; Commentary:
;;
;; Functions shared by the rest of Hel.
;;
;;; Code:

(eval-when-compile (require 'cl-lib))
(require 'dash)
(require 'map)

(require 'thingatpt)

(require 'pcre2el)
(require 'pulse)
(require 'hel-vars)

;;; Macros

(cl-defmacro hel-motion-loop ((dir count) &rest body)
  "Run BODY COUNT times, and stop early when BODY leaves point in place.
DIR is bound to 1 or -1, depending on the sign of COUNT. Each iteration must
move point; if point does not change, the loop immediately quits. Emacs motions
return different values or nothing, so point is the one reliable sign that
a step worked.

Return the number of steps that were not made, with the sign of COUNT: 0 when
every step was made."
  (declare (indent 1)
           (debug ((symbolp form) body)))
  (macroexp-let2 symbolp n count
    `(let ((,dir (hel-sign ,n)))
       (while (and (/= ,n 0)
                   (/= (point) (progn ,@body (point))))
         (cl-callf - ,n ,dir))
       ,n)))

(defmacro hel-recenter-point-on-jump (&rest body)
  "Evaluate BODY, and recenter the window if point is off screen after it.
This macro calls `redisplay' internally and should be used with care to
avoid flickering."
  (declare (indent 0) (debug t))
  `(let ((scroll-conservatively 0))
     (prog1 (progn ,@body)
       ;; Update the screen so that the temporary value for
       ;; `scroll-conservatively' is taken into account.
       (unless hel-executing-command-for-secondary-cursor
         (redisplay)))))

(defmacro hel-save-selection (&rest body)
  "Evaluate BODY, then restore the selection.
Unlike `save-mark-and-excursion', the selection follows its text.
Text that BODY inserts at either end of the selection stays outside it,
and when BODY replaces the text of the selection, the selection covers
the new text. The selection comes back as the value that `hel-selection'
returned before BODY, so a bare cursor stays a bare cursor and the line
selection of an empty line stays a line selection."
  (declare (indent 0) (debug t))
  (cl-with-gensyms (begin end dir line?)
    `(-let* ((((,begin . ,end) ,dir ,line?) (hel-selection))
             (,begin (copy-marker ,begin t))
             (,end (copy-marker ,end)))
       (unwind-protect
           (let ((deactivate-mark nil))
             (save-excursion ,@body))
         ;; A bare cursor has no direction. When BODY has replaced its character
         ;; with longer text, the selection of that text is forward.
         (hel-select (hel-range ,begin ,end) (or ,dir 1) ,line?)
         (set-marker ,begin nil)
         (set-marker ,end nil)))))

(defmacro hel-restore-selection-on-error (&rest body)
  "Evaluate BODY, and restore the selection if BODY signals an error."
  (declare (indent 0) (debug t))
  (cl-with-gensyms (selection something-goes-wrong?)
    `(let ((,selection (hel-selection))
           (,something-goes-wrong? t))
       (unwind-protect
           (prog1 (progn ,@body)
             (setq ,something-goes-wrong? nil))
         (when ,something-goes-wrong?
           (apply #'hel-select ,selection))))))

;;; Utils

(defun hel-unquote (form)
  "Strip a leading `\'' (`quote') or `#\'' (`function') from FORM."
  (if (memq (car-safe form) '(quote function))
      (cadr form)
    form))

(defun hel--exchange-point-and-mark ()
  "Exchange point and mark."
  (goto-char (prog1 (marker-position (mark-marker))
               (set-marker (mark-marker) (point)))))

(defun hel-region-direction ()
  "Return the direction of region: -1 if point precedes mark, 1 otherwise."
  (if (< (point) (mark-marker)) -1 1))


(defun hel-linewise-selection-p (&optional direction)
  "Return t if active region spawns full logical lines.
DIRECTION: 1 or -1. If provided — check if region spawns at least one full
logical line on desired end of the region."
  (and (use-region-p)
       (save-excursion
         (let ((begin (region-beginning))
               (end (region-end)))
           (cond ((null direction)
                  (and (progn (goto-char begin) (bolp))
                       (progn (goto-char end) (bolp))))
                 ((<= direction 0)
                  (goto-char begin)
                  (and (bolp)
                       ;; at least one full line is selected:
                       ;; point is at BEGIN, END should be on a later line
                       (< (line-end-position) end)))
                 (t
                  (goto-char end)
                  (and (bolp)
                       ;; at least one full line is selected:
                       ;; point is at END, BEGIN should be on an earlier line
                       (< begin (line-beginning-position)))))))))


(defsubst hel-sign (num)
  "Return the sign of NUM as -1, 0, or 1."
  (cond ((< num 0) -1)
        ((zerop num) 0)
        (t 1)))

(defsubst hel-distance (x y)
  "Return the absolute distance between X and Y."
  (abs (- y x)))

(defsubst hel-clamp (min-val val max-val)
  "Return VAL clamped to the range [MIN-VAL, MAX-VAL]."
  (max min-val (min val max-val)))

(cl-defun hel-looking-at (string &optional (direction 1) regexp?)
  "Return t if text directly after point toward the DIRECTION
matches STRING.

If REGEXP? is non-nil STRING will be searched as regexp pattern,
otherwise it will be searched literally.

When REGEXP? is non-nil this function modifies the match data
that `match-beginning', `match-end' and `match-data' access."
  (if regexp?
      (if (< 0 direction)
          (looking-at string)
        (looking-back string (line-beginning-position)))
    ;; literall
    (let* ((begin (point))
           (end (+ begin (* (length string) direction))))
      (and (<= (point-min) end (point-max))
           (string-equal (buffer-substring-no-properties begin end) string)))))


(defun hel-string-ends-with-newline (string)
  "Return t if STRING ends with newline character."
  (eql (elt string (1- (length string)))
       ?\n))

(cl-defun hel-all-elements-are-the-same-p (list &key (test #'equal))
  "Return t if all elements in the LIST are the same."
  (let ((first (car list)))
    (-all? (lambda (x) (funcall test first x))
           (cdr list))))

(defun hel-range (a b)
  "Return the range between positions A and B, which can come in any order."
  (cons (min a b) (max a b)))

(cl-defun hel-range-length ((begin . end))
  "Return the length of a (BEGIN . END) range."
  (- end begin))

(cl-defun hel-nonempty-range-p ((begin . end))
  "Return non-nil if RANGE contains at least one character.
RANGE is a (BEGIN . END) pair with BEGIN no greater than END."
  (< begin end))

(defun hel-range-strictly-inside-p (inner outer)
  "Return non-nil if the range OUTER holds the range INNER and is larger."
  (and (<= (car outer) (car inner) (cdr inner) (cdr outer))
       (not (equal inner outer))))

(cl-defun hel-char-in-range-p (pos (begin . end))
  "Return non-nil if the char at POS is inside (BEGIN . END) half-opened range."
  (and (<= begin pos) (< pos end)))

(defun hel-char-range (pos)
  "Return the range of the character at POS.
At the end of the buffer there is no character, and the range is empty."
  (cons pos (min (1+ pos) (point-max))))

(defun hel-maybe-set-mark ()
  "Set mark at point unless extending selection is active."
  (or hel-extend-selection
      (set-mark (point))))


(defun hel-maybe-deactivate-mark ()
  "Deactivate mark unless extending selection is active."
  (or hel-extend-selection
      (deactivate-mark)))


(defun hel-ensure-region-direction (direction)
  "Exchange point and mark if the region direction mismatches DIRECTION.
DIRECTION should be 1 or -1."
  (when (/= direction (hel-region-direction))
    (hel--exchange-point-and-mark)))


(defun hel-destructive-filter (predicate list &optional pointer)
  "Destructively remove elements in LIST that satisfy PREDICATE
between start and POINTER. POINTER is a cons cell of LIST.
Without POINTER, the whole LIST is checked.

Returns the modified list, which may have a new starting element
if removals occur at the beginning of the list, therefore, assign
the returned list to the original symbol like this:

  (setq foo (hel-destructive-filter #\\='predicate foo))"
  (let ((tail list)
        elem head)
    (while (and tail (not (eq tail pointer)))
      (setq elem (car tail))
      (if (funcall predicate elem)
          (progn
            (setq tail (cdr tail))
            (if head
                (setcdr head tail)
              (setq list tail)))
        ;; else advance
        (setq head tail
              tail (cdr tail))))
    list))

(defun hel-pcre-to-elisp (regexp)
  "Return REGEXP in Emacs syntax, when Hel reads regexps as PCRE.
Hel reads them as PCRE when `hel-use-pcre-regex' is non-nil. Otherwise, return
REGEXP as it is. When REGEXP is not valid PCRE, show the error and return nil."
  (if (and hel-use-pcre-regex
           (not (string-empty-p regexp)))
      (condition-case err
          (pcre-to-elisp regexp)
        (rxt-invalid-regexp
         (message (-> (error-message-string err)
                      (propertize 'face 'error)))
         nil))
    regexp))

(cl-defun hel-collect-positions (fun &optional (begin (window-start)) (end (window-end)))
  "Consecutively call FUN and collect point positions after each invocation.
Each call must move point; the calls stop when point does not change, when FUN
signals an error, or when point moves outside BEGIN..END, the visible part of
the window by default. Each position comes as (POS . WINDOW), where WINDOW shows
the buffer. Point stays where it is."
  (save-excursion
    (cl-loop with win = (get-buffer-window)
             for old-point = (point)
             do (ignore-errors
                  ;; Bind `last-command' and `this-command' to the same value,
                  ;; to get uniform result in case `fun' behaves differently
                  ;; depending on their values.
                  (let ((last-command fun)
                        (this-command fun))
                    (call-interactively fun)))
             while (and (/= (point) old-point)
                        (<= begin (point) end))
             collect (cons (point) win))))

(cl-defun hel-invert-case-in-range ((begin . end))
  "Invert case of characters in the range BEGIN..END."
  (goto-char begin)
  (while (< (point) end)
    (let ((char (char-after)))
      (delete-char 1)
      (insert-char (if (eq (upcase char) char)
                       (downcase char)
                     (upcase char))))))

(defun hel-letters-are-self-insert-p ()
  "Return non-nil if one of the a-z keys a self-insert command.
A self-insert commands are those whose name contains \"self-insert\"."
  (-any (lambda (key)
          (and-let* ((cmd (key-binding key))
                     ((symbolp cmd))
                     ((string-match-p "\\`.*self-insert.*\\'"
                                      (symbol-name cmd))))))
        ;; This is just a fancy way to produce ("a"..."z") list in compile time.
        ;; I just couldn't help myself :)
        (eval-when-compile
          (-map #'char-to-string (number-sequence ?a ?z)))))

(defun hel-comment-at-pos-p (pos)
  "Return non-nil if position POS is inside a comment, or comment starts
right after the point."
  (ignore-errors
    ;; We cannot be in a comment if we are inside a string
    (unless (nth 3 (syntax-ppss pos))
      (or (nth 4 (syntax-ppss pos))
          ;; This test opening and closing comment delimiters... We need
          ;; to check that it is not newline, which is in "comment ender"
          ;; class in elisp-mode, but we just want it to be treated as
          ;; whitespace.
          (and (< pos (point-max))
               (memq (char-syntax (char-after pos)) '(?< ?>))
               (not (eq (char-after pos) ?\n)))
          ;; We also need to test the special syntax flag for comment
          ;; starters and enders, because `syntax-ppss' does not yet know if
          ;; we are inside a comment or not (e.g. / can be a division or
          ;; comment starter...).
          (when-let* ((s (car (syntax-after pos))))
            (or
             ;; First char of 2 chars comment opener
             (and (/= 0 (logand (ash 1 16) s))
                  (nth 4 (syntax-ppss (+ pos 2))))
             ;; Second char of 2 chars comment opener
             (and (/= 0 (logand (ash 1 17) s))
                  (nth 4 (syntax-ppss (+ pos 1))))
             ;; First char of 2 chars comment closer
             (and (/= 0 (logand (ash 1 18) s))
                  (nth 4 (syntax-ppss (- pos 1))))
             ;; Second char of 2 chars comment closer
             (and (/= 0 (logand (ash 1 19) s))
                  (nth 4 (syntax-ppss (- pos 2))))))))))


(defun hel-string-at-p (position)
  "Return non-nil if POSITION is inside string.
This function actually returns the 3rd element of `syntax-ppss' which
can be a number if the string is delimited by that character or t if
the string is delimited by general string fences."
  (ignore-errors
    (save-excursion
      (nth 3 (syntax-ppss position)))))


(defun hel-overlay-live-p (overlay)
  "Return non-nil if OVERLAY is not deleted from buffer."
  (-some-> overlay
    (overlay-buffer)
    (buffer-live-p)))

(defun hel-reveal-point-when-on-top (&rest _)
  "Reveal point when it's only partially visible.
For some reason, Emacs can become slow while point is partially visible, so this
function prevents that. It is intended to be used as `:after' advice."
  (unless hel-executing-command-for-secondary-cursor
    (redisplay)
    (when (zerop (cdr (posn-col-row (posn-at-point))))
      (recenter 0))))

(defun hel-split-keyword-args (args)
  "Split ARGS list into keyword-value pairs and remaining arguments.
Returns a cons cell (PLIST . REST) where:
PLIST is a list with keyword-value pairs from the beginning of ARGS list;
REST contains all other elements."
  (let (plist)
    (while (keywordp (car-safe args))
      (cl-callf plist-put plist (car args) (cadr args))
      (cl-callf cddr args)) ; advance by 2
    (cons plist args)))

(defun hel-transpose (lol)
  "Transpose list of lists.
  ((1 2 3)    ((1 1 1)
   (1 2)   =>  (2 2)
   (1))        (3))"
  (let (result)
    (while (progn
             (push (-map #'car lol) result)
             (setq lol (-non-nil (-map #'cdr lol)))))
    (nreverse result)))

(cl-defun hel-replace-chars ((begin . end) char)
  "Replace each non-newline character in the range BEGIN..END with CHAR."
  (save-excursion
    (goto-char begin)
    (while (< (point) end)
      (if (eq (char-after) ?\n)
          (forward-char 1)
        (insert-char char)
        (delete-char 1)))))

(defun hel-read-char-and-replace (range)
  "Read a character, and replace each character in RANGE with it.
Newlines stay. The range is highlighted while Emacs waits for the key."
  (when (hel-nonempty-range-p range)
    (let ((overlay (-doto (make-overlay (car range) (cdr range) nil t nil)
                     (overlay-put 'face 'region))))
      (unwind-protect
          (hel-replace-chars range (pcase (read-char "replace: " t)
                                     (?\r ?\n)
                                     (char char)))
        (delete-overlay overlay)))))

(cl-defun hel-hide-cursor (&optional (window (selected-window)))
  "Hide the cursor in WINDOW and return a function that restores it."
  (cond ((and (fboundp 'window-cursor-type) ;; Emacs 30.1
              (fboundp 'set-window-cursor-type))
         (let ((orig (window-cursor-type window)))
           (set-window-cursor-type window nil)
           (lambda () (set-window-cursor-type window orig))))
        ((local-variable-p 'cursor-type)
         (let ((orig cursor-type))
           (setq-local cursor-type nil)
           (lambda () (setq-local cursor-type orig))))
        (t
         (setq-local cursor-type nil)
         (lambda () (kill-local-variable 'cursor-type)))))

(defun hel-self-insert-command-p (command)
  "Return non-nil if COMMAND inserts the character that was typed.
A major mode may remap `self-insert-command' like Org mode does."
  (or (eq command 'self-insert-command)
      (eq command (command-remapping 'self-insert-command))))

(defun hel-partition-index (vector pred)
  "Return the first index I in VECTOR for which (PRED VECTOR[I]) is non-nil.
VECTOR must be partitioned by PRED: all elements for which PRED is nil
come before all elements for which it is non-nil.  Return (length VECTOR)
when PRED holds for no element.  Call PRED O(log n) times."
  (let ((low 0)
        (high (length vector)))
    (while (< low high)
      (let ((mid (/ (+ low high) 2)))
        (if (funcall pred (aref vector mid))
            (setq high mid)
          (setq low (1+ mid)))))
    low))

(cl-defun hel-lower-bound (vector value &key (key #'identity))
  "Return the first index I in VECTOR for which (KEY VECTOR[I]) >= VALUE.
This is the first index where VALUE can be inserted with the order kept:
before all elements whose key equals VALUE. VECTOR must be sorted by KEY
in ascending order. Return (length VECTOR) when there is no such index."
  (hel-partition-index vector (lambda (x) (<= value (funcall key x)))))

(cl-defun hel-upper-bound (vector value &key (key #'identity))
  "Return the first index I in VECTOR for which (KEY VECTOR[I]) > VALUE.
This is the last index where VALUE can be inserted with the order kept:
after all elements whose key equals VALUE. VECTOR must be sorted by KEY
in ascending order. Return (length VECTOR) when there is no such index."
  (hel-partition-index vector (lambda (x) (< value (funcall key x)))))

(defun hel-motion-select (start end)
  "Select from START to END, with point at END.
When extending selection is active, keep the mark and only move point."
  (set-mark (if hel-extend-selection (mark) start))
  (goto-char end))


;;; Selection
;;
;; Emacs represents the selection with two positions, `point' and the `mark',
;; and a switch, `mark-active', that indicates whether the text between them is
;; selected. When the switch is off, nothing is selected, and point is simply
;; a position between two characters.
;;
;; Hel always has a selection. When no text is selected, the cursor covers
;; a single character, called the cursor character, and Hel calls this a bare
;; cursor. Hel code therefore does not read `point' and `mark' directly.
;; Instead, we provide `hel-selection', which converts them into a value of the
;; form:
;;
;;   ((BEGIN . END) DIRECTION)
;;
;; The pair is the range of the selection, and DIRECTION indicates which end
;; the cursor is at: 1 for the end, -1 for the beginning. A bare cursor has no
;; direction, so DIRECTION is nil. `hel-select' takes such a value and restores
;; the corresponding `point' and `mark'.
;;
;; We represent the selection value as a plain list rather than a struct for
;; two reasons:
;;
;; - Destructuring the selection value with `-let' is very convenient and
;;   simplifies the API:
;;
;;     (-let [((begin . end) dir) selection]
;;       body)
;;
;; - Lists are faster in Emacs (although structs are much faster in SBCL).
;;   A struct accessor checks the type on every read, and Hel reads the
;;   selection many times during each command, once for every cursor.
;;
;; In almost all cases, the range alone tells us what the user sees. When both
;; ends are at the beginnings of different lines, the selection covers whole
;; lines, as it does when made with `x'. A selection of a single character is
;; a bare cursor. These two rules coincide on an empty line: since the line
;; contains only its newline, `x' selects a single character there, giving the
;; same range as a bare cursor on that line. But the two look different to the
;; user, who expects different behavior from them: `p' after `x' pastes the text
;; on a line of its own, whereas with a bare cursor it pastes the text at the
;; cursor position.
;;
;; To distinguish these cases, the value has a third element: a private flag,
;; represented as `t':
;;
;;   ((BEGIN . END) nil t)
;;
;; The reader adds this flag only when the active region covers the newline of
;; an empty line. All other values omit it. Do not inspect the flag directly.
;; Use `hel-line-selection-p' to check whether a selection covers whole lines,
;; and `hel-bare-cursor-p' to check whether it is a bare cursor. These functions
;; account for the special case of an empty line. Use `hel-selection-empty-p'
;; to check whether a selection is empty, at the end of the buffer.
;; Destructuring with `-let' ignores the flag, while `apply' passes it along to
;; `hel-select'.
;;
;; A selection value describes the selection at the time it was read. If the
;; buffer changes, its positions may become stale.

(defun hel-selection ()
  "Return the selection as (RANGE DIRECTION).
The selection is the active region, or the cursor character when the
region is inactive or empty. RANGE is a (BEGIN . END) pair, and
DIRECTION is the way from mark to point: 1 forward, -1 backward.
A selection of one character, such as a bare cursor, has no direction,
and DIRECTION is nil. RANGE is empty only at the end of the buffer.

The value may have a third element, a private flag. Never read it: ask
`hel-line-selection-p' whether the selection is whole lines, and
`hel-bare-cursor-p' whether it is a bare cursor. On an empty line the
bare cursor and the line selection cover the same range, the newline,
and the flag tells them apart. Destructuring with `-let' ignores the
flag, and `apply' of `hel-select' to the value restores the selection
with it."
  (hel--selection-from (point) (mark t) (region-active-p)))

(defun hel--selection-from (point mark region-active?)
  "Return the Hel selection for POINT, MARK and REGION-ACTIVE?.
Emacs selects the text from MARK to POINT. Hel operates on the same
selection as \(RANGE DIRECTION) where:
- RANGE is a (BEGIN . END) pair;
- DIRECTION is the way from MARK to POINT: 1 forward, -1 backward.

A selection of at most one character has no direction: DIRECTION is nil.

Without an active region, or with an empty one, the selection is the cursor
character, the one after POINT:

  ((POINT . POINT+1) nil)

At the end of the buffer this selection is empty.

POINT and MARK are buffer positions. MARK may be nil when REGION-ACTIVE? is nil.

On an empty line the bare cursor and the line selection cover the same range:
the newline. An active region over that newline is the line selection.
To distinguish this specific case the returned list has the third private flag:
\(RANGE nil t)."
  (cond ((and region-active? (< 1 (abs (- point mark))))
         (if (< point mark)
             (list (cons point mark) -1)
           (list (cons mark point) 1)))
        ((and region-active? (/= point mark))
         (let ((range (hel-range point mark)))
           (if (hel--empty-line-range-p range)
               (list range nil t)
             (list range nil))))
        (t
         (list (hel-char-range point) nil))))

(cl-defun hel--empty-line-range-p ((begin . end))
  "Return non-nil if BEGIN..END is exactly one empty line.
The range is one character, a newline at the start of a line."
  (and (= end (1+ begin))
       (eq (char-after begin) ?\n)
       (or (= begin (point-min))
           (eq (char-before begin) ?\n))))

(cl-defun hel-select (range &optional (direction 1) line?)
  "Select RANGE, with point at the end that DIRECTION gives.
DIRECTION is the way from the `mark' to `point': 1 forward, -1 backward.

A range of one character is a bare cursor, and has no direction.

LINE? is the private flag of `hel-selection'. It matters only on an empty line,
where the bare cursor and the line selection cover the same range, the newline:
there non-nil LINE? selects the line. Pass it through `apply' of `hel-select' to
a value of `hel-selection', or as t to select an empty line as a line.

RANGE is a (BEGIN . END) pair.

`hel-selection' returns the arguments in the same order, so `apply'
`hel-select' to its value restores the selection."
  (-let [(begin . end) range]
    (cond ((< 1 (hel-range-length range))
           (unless direction
             (error "No direction for a selection of %d characters"
                    (hel-range-length range)))
           (if (< direction 0)
               (progn (set-mark end)
                      (goto-char begin))
             (set-mark begin)
             (goto-char end)))
          (line?
           (set-mark end)
           (goto-char begin))
          (t
           (hel-set-cursor begin)))))

(defun hel-normalize-selection ()
  "Normalize the current selection's stored representation.
Keep the selection value unchanged. Store a bare cursor with point at
its start and an inactive region, so native commands see it as a cursor."
  (apply #'hel-select (hel-selection)))

(cl-defun hel-selection-bounds (&optional (selection (hel-selection)))
  "Return the bounds of SELECTION: a (BEGIN . END) pair.
SELECTION has the form that `hel-selection' returns, and is the
selection by default."
  (-first-item selection))

(cl-defun hel-selection-direction (&optional (selection (hel-selection)))
  "Return the direction of SELECTION: 1 forward, -1 backward.
Return nil for a selection of at most one character, such as a bare cursor.
SELECTION has the form that `hel-selection' returns, and is the selection
by default."
  (-second-item selection))

(cl-defun hel-selection-empty-p (&optional (selection (hel-selection)))
  "Return non-nil if SELECTION covers no characters.
This happens only at the end of the buffer, where no character follows
point, so a command there has nothing to act on.  SELECTION has the form
that `hel-selection' returns, and is the selection by default."
  (not (hel-nonempty-range-p (hel-selection-bounds selection))))

(cl-defun hel-selection-head (&optional (selection (hel-selection)))
  "Return the position of the head character of SELECTION.
The head character is the character that the cursor covers: the last character
of a forward selection, and the first character otherwise, which for a bare
cursor is the character after point. SELECTION is \((BEGIN . END) DIRECTION),
as `hel-selection' returns it."
  (-let [((begin . end) dir) selection]
    (if (and dir (< 0 dir))
        (1- end)
      begin)))

(defun hel-selection-anchor (selection dir)
  "Return the edge of SELECTION that stays in place when a motion extends it.
The anchor depends on whether the selection has a direction. A selection
of two or more characters has one, and its anchor is the edge at the mark,
opposite to point. A selection of one character has no direction, so its
anchor is the edge opposite to DIR: BEGIN for a forward motion, END for
a backward one. So the character stays in the selection whichever way the
motion goes. The line selection of an empty line is such a selection too,
although it is not a bare cursor.

DIR is the direction of the motion: 1 forward, -1 backward.
SELECTION has the form that `hel-selection' returns."
  (-let [((begin . end) side) selection]
    (cond ((<= (- end begin) 1) (if (< 0 dir) begin end))
          ((< 0 side) begin)
          (t end))))

(cl-defun hel-trimmed-selection (&optional (selection (hel-selection)))
  "Return SELECTION without the whitespace at its edges.
A selection of whitespace alone stays as it is, because trimming would leave
nothing. An empty selection stays empty.

The result keeps the direction of SELECTION. When it is one character long it
has no direction, like every selection of one character. SELECTION has the form
that `hel-selection' returns."
  (if-let* ((trimmed (-> (hel-selection-bounds selection)
                         (hel-trim-whitespace-from-range))))
      (list trimmed (if (< 1 (hel-range-length trimmed))
                        (hel-selection-direction selection)))
    selection))

(cl-defun hel-nonempty-selection (&optional (selection (hel-selection)))
  "Return SELECTION, or a selection of the preceding character when empty.
Return a nonempty SELECTION unchanged, preserving its direction and line
selection. An empty selection is at the end of the buffer, where no character
follows point; use the character before point as the starting character.
Return nil if that character is a newline or there is none.

SELECTION has the form that `hel-selection' returns, and is the selection
by default."
  (if (hel-selection-empty-p selection)
      (-let [(begin . _end) (hel-selection-bounds selection)]
        (when-let* ((char (char-before begin))
                    ((/= char ?\n)))
          (list (cons (1- begin) begin) nil)))
    ;; else
    selection))

(cl-defun hel-bare-cursor-p (&optional (selection (hel-selection)))
  "Return non-nil if SELECTION is a bare cursor, which shows only the cursor.
A bare cursor covers at most its cursor character.  On an empty line the
line selection covers the same range, the newline, but the user sees a
selected line, so it is not a bare cursor.  The private flag of the
selection tells the two apart.  SELECTION has the form that
`hel-selection' returns, and is the selection by default."
  (-let [(range _dir line?) selection]
    (and (not line?)
         (<= (hel-range-length range) 1))))

(cl-defun hel-line-selection-p (&optional (selection (hel-selection)))
  "Return non-nil if SELECTION consists of whole lines.
Both bounds of the selection are at the start of a line, because a line
holds its newline character:

   |first line
    second line
   |

On an empty line the bare cursor and the line selection cover the same
range: the newline. Only the line selection is whole lines there, because
the user sees a selected line, and with the bare cursor only the cursor.
The private flag of the selection tells the two apart.

SELECTION has the form that `hel-selection' returns, and is the selection
by default."
  (and (not (hel-bare-cursor-p selection))
       (save-excursion
         (-let [(begin . end) (hel-selection-bounds selection)]
           (and (progn (goto-char begin) (bolp))
                (progn (goto-char end) (bolp)))))))

(defun hel-set-cursor (pos)
  "Leave a bare cursor at POS: point there, and no active region.
The cursor character is the character after POS."
  (deactivate-mark)
  (goto-char pos))

;;; Selection history

(cl-defstruct (hel--selection-history-step
               (:constructor hel--selection-history-step-create
                             (selection &optional data))
               (:copier nil))
  "A step in the selection history."
  (selection nil :documentation "The value returned by `hel-selection'.")
  (data nil :documentation "\
Data associated with this selection step.
The history preserves this value unchanged. The selecting command determines
its meaning."))

(defun hel--sync-selection-history (selection)
  "Synchronize the selection history with SELECTION.
When their bounds match, replace the saved selection with SELECTION so shrink
restores the direction after an exchange of point and mark. When their bounds
differ, clear the history because it describes a different selection.
Return non-nil when the bounds match, or nil when no history remains."
  (when-let* ((step (car hel-selection-history)))
    (cl-symbol-macrolet ((last-selection (hel--selection-history-step-selection step)))
      (if (equal (hel-selection-bounds last-selection)
                 (hel-selection-bounds selection))
          (setf last-selection selection)
        (setq hel-selection-history nil)))))

(defun hel--selection-history-start ()
  "Return the selection before the first step, or nil without history."
  (-some-> hel-selection-history
    (-last-item)
    (hel--selection-history-step-selection)))

(defun hel--selection-history-data ()
  "Return the latest selection history step's data.
This is the DATA supplied to `hel--select-with-history' unchanged.
Return nil without history or when the step has no data."
  (-some-> (car hel-selection-history)
    (hel--selection-history-step-data)))

(defun hel--restore-previous-selection ()
  "Restore the previous selection and return t, or nil without history.
At the starting selection, clear the history because there is no earlier step."
  (when hel-selection-history
    (pop hel-selection-history)
    (->> hel-selection-history
         (-first-item)
         (hel--selection-history-step-selection)
         (apply #'hel-select))
    (unless (cdr hel-selection-history)
      (setq hel-selection-history nil))
    t))

(defun hel--select-with-history (range direction &optional data)
  "Select RANGE and record the step in the selection history.
For RANGE and DIRECTION see `hel-select'. Return t if a step was taken,
or nil if RANGE was skipped.

DATA is associated with the resulting selection step and returned unchanged
by `hel--selection-history-data'. When the history is empty, record the
starting selection too, so shrink can return to it.

When RANGE has the same bounds as the current selection, skip it so shrink
does not have to pass through a duplicate step. At a bare cursor, record
the step even if the bounds match, so a repeated key can go on from the
object selected there. RANGE is a (BEGIN . END) pair."
  (let ((selection (hel-selection)))
    (when (or (hel-bare-cursor-p selection)
              (not (equal range (hel-selection-bounds selection))))
      (unless hel-selection-history
        (push (hel--selection-history-step-create selection)
              hel-selection-history))
      (hel-select range direction)
      (push (hel--selection-history-step-create (hel-selection) data)
            hel-selection-history)
      t)))

(defun hel-forward-following-thing (thing &optional count)
  "Move forward to the end of the COUNT following THING.
`forward-thing' first moves to the  boundary of the current THING, then to the
next THING. This function skips first step and always moves to the next THING."
  (or count (setq count 1))
  (if (zerop count) 0
    (-when-let ((beg . end) (bounds-of-thing-at-point thing))
      (goto-char (if (< count 0) beg end)))
    (forward-thing thing count)))


(defun hel-forward-beginning-of-thing (thing &optional count)
  "Move to the beginning of COUNT-th next THING.
Move backward if COUNT is negative.
Returns the count of steps left to move.

Works only with THINGs, that returns the count of steps left to move,
such as `hel-word', `hel-sentence', `hel-line', `paragraph'."
  (or count (setq count 1))
  (if (zerop count) 0
    (let ((rest (hel-forward-following-thing thing count)))
      (when-let* (((/= rest count))
                  ((natnump count)) ; moving forward
                  (bounds (bounds-of-thing-at-point thing)))
        (goto-char (car bounds)))
      rest)))


(defun hel-forward-end-of-thing (thing &optional count)
  "Move to the end of COUNT-th next THING.
Move backward if COUNT is negative.
Returns the count of steps left to move.

Works only with THINGs, that returns the count of steps left to move,
such as `hel-word', `hel-sentence', `hel-line', `paragraph'."
  (or count (setq count 1))
  (if (zerop count) 0
    (let ((rest (hel-forward-following-thing thing count)))
      (when (and (/= rest count)
                 (< count 0)) ;; moving backward
        (forward-thing thing))
      rest)))


;;; Motions

(cl-defun hel-skip-chars (chars &optional (direction 1))
  "Move point across the characters in CHARS in direction DIRECTION.
CHARS is a set in the form that `skip-chars-forward' takes. Return the
distance traveled, with the sign of DIRECTION."
  (if (< 0 direction)
      (skip-chars-forward chars)
    (skip-chars-backward chars)))

(defun hel-move-to-pos (from to extend?)
  "Select the region FROM..TO.
When EXTEND? is non-nil, select from `hel-selection-anchor' to TO, FROM
is ignored. When FROM is nil, nothing is selected, just a bare cursor
moved at TO."
  (cond (extend?
         (let ((anchor (hel-selection-anchor (hel-selection)
                                             (hel-sign (- to (point))))))
           (hel-select (hel-range anchor to)
                       (if (< to anchor) -1 1))))
        (from
         (hel-select (hel-range from to)
                     (if (< to from) -1 1)))
        (t
         (hel-set-cursor to))))

;; These functions switch between two kinds of coordinates: gaps and characters.
;; A ruler shows the difference:
;;
;;   gap      1   2   3   4   5
;;            │ a │ b │ c │ d │
;;   char       1   2   3   4
;;
;; Emacs positions are gaps, the marks on the ruler. A range (BEGIN . END)
;; is the stretch between two marks, and it holds END − BEGIN characters.
;; Emacs names a character by the gap before it: "b" is character 2, because
;; it lies between gaps 2 and 3. So character C covers the range (C . C+1).
;;
;; The functions think in characters: they move the head character and
;; keep the anchor character.  Three expressions convert between the
;; two kinds of coordinates:
;;
;; - (1- END) goes from a gap to a character. The last character of a range ends
;;   at gap END, so it is character END − 1: in the selection "bc" = (2 . 4),
;;   the last character is "c" = 3. The first character starts at BEGIN and
;;   needs no conversion: "b" = 2.
;; - (+ ... DIR) is one step in characters: the neighbours of character 3
;;   are characters 2 and 4.
;; - (1+ (max CHAR ANCHOR)) goes from a character back to a gap. The new
;;   selection ends where its right character ends, one gap after that
;;   character's own gap.
;;
;; This is also why ranges are half-open, [BEGIN, END): the ruler always
;; has one more mark than it has spaces, so a range of N characters is
;; (BEGIN . BEGIN+N), and an empty range is (P . P).
(defun hel-move-onto-char (pos extend?)
  "Move the cursor onto the character at POS.
When EXTEND? is non-nil, the selection stretches from `hel-selection-anchor'
to POS."
  (if extend?
      (-let* ((((begin . end) dir) (hel-selection))
              (anchor (if (and dir (< 0 dir)) begin (1- end))))
        (hel-select (cons (min pos anchor) (1+ (max pos anchor)))
                    (if (< pos anchor) -1 1)))
    (hel-set-cursor pos)))

;;; Blanks and whitespace

(defconst hel-whitespace-chars "[:space:]\r\n"
  "The set of whitespace: the blanks and the line ends.
See `hel-blank-p' for a blank.")

(defun hel-blank-p (char)
  "Return non-nil if CHAR is a blank.
A blank is a character with whitespace syntax that is not a line end."
  (and char
       (eql (char-syntax char) ?\s)
       (not (memq char '(?\r ?\n)))))

(cl-defun hel-skip-blanks (&optional (dir 1))
  "Move point across the blanks on its line in direction DIR.
Return the distance traveled, with the sign of DIR."
  (if (< 0 dir)
      (skip-syntax-forward " " (line-end-position))
    (skip-syntax-backward " " (line-beginning-position))))

(cl-defun hel-skip-whitespace (&optional (dir 1))
  "Move point across the whitespace in direction DIR.
Return the distance traveled, with the sign of DIR."
  (hel-skip-chars hel-whitespace-chars dir))

(defun hel-after-blanks (pos dir)
  "Return the position after the blanks on the line from POS in direction DIR."
  (save-excursion
    (goto-char pos)
    (hel-skip-blanks dir)
    (point)))

(defun hel-after-whitespace (pos dir)
  "Return the position after the whitespace from POS in direction DIR."
  (save-excursion
    (goto-char pos)
    (hel-skip-whitespace dir)
    (point)))

(cl-defun hel-trim-whitespace-from-range ((begin . end))
  "Return the range BEGIN..END without the whitespace at its edges.
Return nil if nothing remains."
  (save-excursion
    (setq begin (progn
                  (goto-char begin)
                  (skip-chars-forward hel-whitespace-chars end)
                  (point)))
    (setq end (progn
                (goto-char end)
                (skip-chars-backward hel-whitespace-chars begin)
                (point)))
    (if (< begin end)
        (cons begin end))))

;;; Lines

(defun hel-line-boundary-p (direction)
  "Return non-nil if point is at the edge of its line in DIRECTION.
The edge is the end of the line when DIRECTION is positive, and the
beginning of the line when it is negative."
  (if (< direction 0) (bolp) (eolp)))

(cl-defun hel-next-char (&optional (direction 1))
  "Return the next after point char toward the DIRECTION.
If DIRECTION is positive number — get following char, otherwise preceding char."
  (if (natnump direction)
      (following-char)
    (preceding-char)))


(defun hel--forward-word-start (thing count)
  "Move to the COUNT-th next start of a word-like THING."
  (cl-assert (< 0 count))
  (skip-chars-forward "\r\n")
  (hel-motion-select (point)
                     (progn (when (hel-blank-p (following-char))
                              (cl-decf count))
                            (forward-thing thing count)
                            (hel-skip-blanks)
                            (point))))


(defun hel--backward-word-start (thing count)
  "Move to the COUNT-th previous start of a word-like THING."
  (cl-assert (< 0 count))
  (skip-chars-backward "\r\n")
  (hel-motion-select (point)
                     (progn (forward-thing thing (- count))
                            (point))))


(defun hel--forward-word-end (thing count)
  "Move to the COUNT-th next word-like THING end."
  (interactive "p")
  (cl-assert (< 0 count))
  (skip-chars-forward "\r\n")
  (hel-motion-select (point)
                     (progn (forward-thing thing count)
                            (point))))


(cl-defun hel-visible-line-bounds (&optional (pos (point)))
  "Return the bounds of the visible logical line at POS, with its line end.
The built-in `line' thing stops at lines that are invisible. This range
holds them, such as the lines that `outline-minor-mode' folds, so the `x'
key selects a folded section as one line."
  (save-excursion
    (goto-char pos)
    (cons (save-excursion
            (hel-beginning-of-visible-line)
            ;; `hel-beginning-of-visible-line' may leave point after invisible
            ;; characters if line starts with such of these (e.g., with
            ;; a link at column 0 in Org mode). Really move to the beginning
            ;; of the current visible line.
            (beginning-of-line)
            (point))
          (progn
            (hel-forward-line 1)
            (point)))))

;; Adopted from `move-end-of-line'.
(defun hel-forward-line (&optional count)
  "Move point COUNT visible lines forward, or backward when COUNT is negative.
Unlike `forward-line', the motion skips the lines that are invisible, such as
the lines that `outline-minor-mode' folds, and always moves only over visible
lines. Point goes to the start of the line."
  (or count (setq count 1))
  (let ((goal-column 0)
        (line-move-visual nil)
        (inhibit-field-text-motion (minibufferp))) ; bug#65980
    (and (line-move count t)
         (not (bobp))
         (while (and (not (bobp))
                     (invisible-p (1- (point))))
           (goto-char (previous-single-char-property-change
                       (point) 'invisible))))))

(defun hel-beginning-of-visible-line ()
  "Move point to the beginning of the current line as the screen shows it.
The beginning is the first visible character of the line: hidden lines before
it and hidden text at its start do not count, as with `move-beginning-of-line'."
  (let ((init-point (point)))
    ;; Move to beginning-of-line, ignoring fields and invisible text.
    (let ((inhibit-field-text-motion t))
      (beginning-of-line)
      (while (and (not (bobp)) (invisible-p (1- (point))))
        (goto-char (previous-char-property-change (point)))
        (beginning-of-line)))
    ;; Now find first visible char in the line.
    (while (and (< (point) init-point)
                (invisible-p (point)))
      (goto-char (next-char-property-change (point) init-point)))
    ;; Obey field constraints.
    (goto-char (constrain-to-field (point) init-point nil t nil))))

(cl-defun hel-line-begin (&optional (pos (point)))
  "Return the start of the line at POS.
This is the visual line of the selected window when `visual-line-mode' is
active, and otherwise the visible logical line."
  (save-excursion
    (goto-char pos)
    (if visual-line-mode
        (beginning-of-visual-line)
      (hel-beginning-of-visible-line))
    (point)))

(cl-defun hel-line-end (&optional (pos (point)))
  "Return the end of the line at POS.
This is the visual line of the selected window when `visual-line-mode' is
active, and otherwise the logical line."
  (save-excursion
    (goto-char pos)
    (if visual-line-mode
        (end-of-visual-line)
      (move-end-of-line 1))
    (point)))

(cl-defun hel-line-bounds ((begin . end))
  "Return the bounds of the whole lines from BEGIN to END.
The range runs from the start of the line of BEGIN to the end of the line
of END, with its line end. END must not follow a line end."
  (save-excursion
    (cons (progn
            (goto-char begin)
            (line-beginning-position))
          (progn
            (goto-char end)
            (min (1+ (line-end-position))
                 (point-max))))))

(cl-defun hel-only-text-on-lines-p ((begin . end))
  "Return non-nil if BEGIN..END is the only text on its lines.
Indentation and trailing whitespace do not count."
  (save-excursion
    (and (progn (goto-char (hel-after-blanks begin -1)) (bolp))
         (progn (goto-char (hel-after-blanks end 1)) (eolp)))))

(defun hel--forward-word (&optional count)
  "Move point COUNT words forward (backward if COUNT is negative).
Returns the count of word left to move, positive or negative depending
on sign of COUNT.

Word is:
- sequence of characters matching `[[:word:]]'
- sequence non-word non-whitespace characters matching `[^[:word:]\\n\\r\\t\\f ]'"
  (hel-motion-loop (dir (or count 1))
    (hel-skip-chars "\r\n" dir)
    (hel-skip-blanks dir)
    (or (hel-line-boundary-p dir)
        (/= 0 (hel-skip-chars (concat "^[:word:]" hel-whitespace-chars) dir))
        (let ((word-separating-categories hel-cjk-word-separating-categories)
              (word-combining-categories  hel-cjk-word-combining-categories))
          (forward-word dir)))))


(put 'hel-word 'forward-op #'hel--forward-word)


(defun hel--forward-WORD (&optional count)
  "Move point COUNT WORDs forward (backward if COUNT is negative).
Returns the count of WORD left to move, positive or negative depending
on sign of COUNT.

WORD is any space separated sequence of characters."
  (hel-motion-loop (dir (or count 1))
    (hel-skip-chars "\r\n" dir)
    (hel-skip-blanks dir)
    (unless (hel-line-boundary-p dir)
      (hel-skip-chars (concat "^" hel-whitespace-chars) dir))))


(put 'hel-WORD 'forward-op #'hel--forward-WORD)


(defun hel--forward-sentence (&optional count)
  "Move point COUNT sentences forward (backward if COUNT is negative).
Returns then count of sentences left to move, positive of negative depending
on sign of COUNT.

What is sentence is defined by `forward-sentence-function'."
  (hel-motion-loop (dir (or count 1))
    (ignore-errors (forward-sentence dir))))


(put 'hel-sentence 'forward-op #'hel--forward-sentence)


(defun hel--forward-paragraph (&optional count)
  "Move point COUNT paragraphs forward (backward if COUNT is negative).
Returns then count of paragraphs left to move, positive of negative depending
on sign of COUNT."
  (let ((paragraph-start    (default-value 'paragraph-start))
        (paragraph-separate (default-value 'paragraph-separate)))
    (hel-motion-loop (dir (or count 1))
      (cond ((natnump dir) (forward-paragraph))
            ((not (bobp))
             (start-of-paragraph-text)
             (beginning-of-line))))))


(put 'hel-paragraph 'forward-op #'hel--forward-paragraph)


(defun hel--forward-function (&optional count)
  "Move point COUNT functions forward (backward if COUNT is negative).
Returns then count of functions left to move, positive of negative depending
on sign of COUNT."
  (hel-motion-loop (dir (or count 1))
    (if (< dir 0) (beginning-of-defun) (end-of-defun))))


(put 'hel-function 'forward-op #'hel--forward-function)


(defun hel--forward-sexp (&optional count)
  "Move point COUNT sexps forward (backward if COUNT is negative).
Returns the count of sexps left to move, positive or negative depending
on sign of COUNT."
  ;; Make binding only during this motion instead of global one, because some
  ;; major-modes rely on the jump to the buffer end.
  (let ((forward-sexp-function
         (if (memq forward-sexp-function '(forward-sexp-default-function nil))
             #'hel-forward-sexp-only
           ;; Do not rebind in modes that use their own version of
           ;; `forward-sexp-function' (`c-mode', `python-mode').
           forward-sexp-function)))
    (hel-motion-loop (dir (or count 1))
      (ignore-errors
        (forward-sexp dir)))))


(put 'hel-sexp 'forward-op #'hel--forward-sexp)


(defun hel-forward-sexp-only (&optional count)
  "Move forward across COUNT balanced expressions (sexps).
Hel binds `forward-sexp-function' to this function during its own sexp
motions.  Unlike the default `forward-sexp' behavior, it does not move to
the end of the buffer when there is no sexp ahead.

Signal `scan-error' when there is no sexp to move over. The error
arguments follow the format used by `forward-sexp'."
  (or count (setq count 1))
  (if-let* ((pos (scan-sexps (point) count)))
      (progn
        (goto-char pos)
        (if (< count 0) (backward-prefix-chars)))
    (signal 'scan-error (if (< count 0)
                            (list "No previous sexp" (point-min) (point))
                          (list "No next sexp" (point) (point-max))))))


(put 'hel-comment 'bounds-of-thing-at-point #'hel-bounds-of-comment-at-point-ppss)


(defun hel-bounds-of-comment-at-point-ppss ()
  "Return the bounds of a comment at point using Parse-Partial-Sexp Scanner."
  (save-excursion
    (let ((state (syntax-ppss)))
      (when (nth 4 state)
        (cons (nth 8 state)
              (when (parse-partial-sexp
                     (point) (point-max) nil nil state 'syntax-table)
                (point)))))))


(defun hel-expand-selection-to-full-lines (&optional direction)
  "Extend the selection to the whole lines that it covers.
The selection grows from the beginning of the line of its first character
to the end of the line of its last character, so a bare cursor selects its
line, and a selection that ends with a newline does not take the next line.
Return t, or nil when the selection already consists of whole lines and
stays as it is.  DIRECTION is the direction of the new selection, 1 forward
or -1 backward; by default the selection keeps its direction, and a bare
cursor, which has none, becomes forward."
  (-let [(selection &as (begin . end) dir) (hel-selection)]
    (unless (hel-line-selection-p selection)
      (hel-select (cons (car (hel-visible-line-bounds begin))
                        (cdr (hel-visible-line-bounds (max begin (1- end)))))
                  (or direction dir 1)
                  t)
      t)))

(defun hel--add-final-newline (pos)
  "When POS is at the end of the buffer add last line doesn't finishes with
a newline, then add it. Return POS, moved past the newline when one was
inserted. A read-only buffer and the minibuffer stay as they are."
  (if (and (= pos (point-max))
           (not buffer-read-only)
           (not (minibufferp))
           (/= pos (save-excursion (goto-char pos) (line-beginning-position))))
      ;; The newline is a part of the selection that the caller writes,
      ;; so it must not deactivate the mark.
      (let ((deactivate-mark nil))
        (save-excursion (goto-char pos) (insert ?\n) (point)))
    pos))

(cl-defun hel-visual-line-selection-p (&optional (selection (hel-selection)))
  "Return non-nil if SELECTION consists of whole visual lines.
Both bounds of the selection are at the start of a visual line.
Without `visual-line-mode' the answer is always nil.

SELECTION has the form that `hel-selection' returns, and is the
selection by default."
  (-let [(begin . end) (hel-selection-bounds selection)]
    (and visual-line-mode
         (not (hel-bare-cursor-p selection))
         (= begin (hel-line-begin begin))
         (= end (hel-line-begin end)))))

(defun hel-least-indentation (begin end)
  "Return the least indentation of the lines from BEGIN to END.
Blank lines do not count. Return 0 when every line is blank."
  (save-excursion
    (goto-char begin)
    (let ((least most-positive-fixnum))
      (while (< (point) end)
        (unless (looking-at-p "[ \t]*$")
          (setq least (min least (current-indentation))))
        (forward-line 1))
      (if (= least most-positive-fixnum)
          0
        least))))

(cl-defun hel-mark-inner-thing (thing &optional (count 1))
  (cl-assert (/= count 0))
  (-let (((beg . end) (hel-bounds-of-count-things-at-point thing count)))
    (hel-select (cons beg end) (hel-sign count))))


(defun hel-mark-a-thing (thing count)
  "Select COUNT THINGs with spacing around.
Works only with THINGs, that returns the count of steps left to move,
such as `paragraph', `hel-function'."
  (-let* (((thing-beg . thing-end) (hel-bounds-of-count-things-at-point thing count))
          ((beg . end)
           (or (progn
                 (goto-char thing-end)
                 (-if-let ((_ . space-end)
                           (hel-bounds-of-complement-of-thing-at-point thing))
                     (cons thing-beg space-end)))
               (progn
                 (goto-char thing-beg)
                 (if-let* ((space-beg
                            (car (hel-bounds-of-complement-of-thing-at-point thing))))
                     (cons space-beg thing-end)))
               (cons thing-beg thing-end))))
    (hel-select (cons beg end) (hel-sign count))))


(defun hel-bounds-of-count-things-at-point (thing count)
  "Return the bounds of COUNT things at point.
Count things forward if COUNT is positive, or backward if negative."
  (cl-assert (/= count 0))
  (save-excursion
    (let* ((dir (hel-sign count))
           (beg (-if-let ((thing-beg . thing-end) (bounds-of-thing-at-point thing))
                    (progn
                      (if (< dir 0) (cl-rotatef thing-beg thing-end))
                      (prog1 thing-beg
                        (goto-char thing-end)
                        (cl-callf - count dir)))
                  ;; else
                  (forward-thing thing dir)
                  (forward-thing thing (- dir))
                  (point)))
           (end (progn
                  (setq count (forward-thing thing count))
                  (point))))
      (when (/= count 0)
        (goto-char beg)
        (forward-thing thing (- count))
        (setq beg (point)))
      (if (< end beg) (cl-rotatef beg end))
      (cons beg end))))


(defun hel-bounds-of-complement-of-thing-at-point (thing)
  "Return the bounds of the gap between two THINGs at point.
If there is a THING at point — return nil.

Works only with THINGs, that returns the count of steps left to move,
such as `hel-word', `hel-sentence', `hel-line', `paragraph'."
  (let ((orig-point (point)))
    (if-let* ((beg (save-excursion
                     (and (zerop (forward-thing thing -1))
                          (forward-thing thing))
                     (if (<= (point) orig-point)
                         (point))))
              (end (save-excursion
                     (and (zerop (forward-thing thing))
                          (forward-thing thing -1))
                     (if (<= orig-point (point))
                         (point))))
              ((and (<= beg (point) end)
                    (< beg end))))
        (cons beg end))))


(defun hel-mark-thing-forward (thing count)
  "Select from point to the end of the THING (or COUNT following THINGs).
If no THING at point select COUNT following THINGs."
  (hel-restore-selection-on-error
    (let ((point-pos (point))
          (dir (hel-sign count)))
      (if (< dir 0)
          (when (bobp) (user-error "Beginning of buffer"))
        (when (eobp) (user-error "End of buffer")))
      (hel-push-point point-pos)
      (let ((start (if hel-extend-selection
                       (mark)
                     (when (-if-let ((thing-beg . thing-end)
                                     (bounds-of-thing-at-point thing))
                               ;; We are at the boundary of the THING toward
                               ;; the motion direction.
                               (= (point)
                                  (if (< dir 0) thing-beg thing-end))
                             ;; No thing at point at all.
                             t)
                       (hel-forward-following-thing thing dir)
                       (forward-thing thing (- dir)))
                     (point)))
            (end (progn (forward-thing thing count)
                        (point))))
        (set-mark start)
        (goto-char end)
        (when (= (region-beginning) (region-end))
          (hel-mark-thing-forward thing dir))
        (hel-reveal-point-when-on-top)))))


(defun hel--mark-a-word (thing)
  "Inner implementation of `hel-mark-a-word' and `hel-mark-a-WORD' commands."
  (-when-let ((thing-beg . thing-end) (bounds-of-thing-at-point thing))
    (-let [(beg . end)
           (or (progn
                 (goto-char thing-end)
                 (with-restriction
                     (line-beginning-position) (line-end-position)
                   (-if-let ((_ . space-end)
                             (hel-bounds-of-complement-of-thing-at-point thing))
                       (cons thing-beg space-end))))
               (progn
                 (goto-char thing-beg)
                 (with-restriction
                     (save-excursion (back-to-indentation) (point))
                     (line-end-position)
                   (if-let* ((space-beg
                              (car (hel-bounds-of-complement-of-thing-at-point thing))))
                       (cons space-beg thing-end))))
               (cons thing-beg thing-end))]
      (hel-select (cons beg end)))))


;;; Mark-ring

(cl-defun hel-push-point (&optional (position (point)))
  "Push POSITION on the `mark-ring' and the `global-mark-ring'.
POSITION is point by default. The mark ring skips POSITION when its top
is POSITION already. The global ring takes POSITION only when its top is
in another buffer."
  ;; Don't store POSITION into mark ring if it equals to the last stored one.
  (unless (and mark-ring
               (= position (car mark-ring)))
    (let ((old (nth mark-ring-max mark-ring))
          (history-delete-duplicates nil))
      (add-to-history 'mark-ring (copy-marker position)
                      mark-ring-max t)
      (when old
        (set-marker old nil))))
  ;; Don't store POSITION into global mark ring if the last position there is
  ;; in this same buffer. Also don't do it in a minibuffer: it dies on exit.
  (unless (or (minibufferp)
              (and global-mark-ring
                   (eq (marker-buffer (car global-mark-ring))
                       (current-buffer))))
    (let ((old (nth global-mark-ring-max global-mark-ring))
          (history-delete-duplicates nil))
      (add-to-history 'global-mark-ring (copy-marker position)
                      global-mark-ring-max t)
      (when old
        (set-marker old nil))))
  nil)

(defun hel--jump-over-mark-ring (backward? extend?)
  "Jump to the top position of `mark-ring'.
When point is already there, rotate the ring first, backward when BACKWARD?
is non-nil, and jump to the new top. EXTEND? is as in `hel-move-to-pos'."
  (when mark-ring
    (when (= (point) (car mark-ring))
      (cl-callf hel-rotate-ring mark-ring backward?))
    (hel-recenter-point-on-jump
      (hel-move-to-pos nil (car mark-ring) extend?))))

(defun hel--jump-over-global-mark-ring (&optional backward?)
  "Jump to the top location on the `global-mark-ring'.
When the top is in the current buffer, rotate the ring first, backward when
BACKWARD? is non-nil, and jump to the new top. The jump removes the secondary
cursors, because they have no place in the target buffer."
  ;; Delete entries that refer to non-existent buffers.
  (when (setq global-mark-ring (-filter #'marker-buffer global-mark-ring))
    (when (eq (marker-buffer (car global-mark-ring))
              (current-buffer))
      (cl-callf hel-rotate-ring global-mark-ring backward?))
    (hel-disable-multiple-cursors-mode)
    (hel-recenter-point-on-jump
      (let* ((marker (car global-mark-ring))
             (buffer (marker-buffer marker))
             (position (marker-position marker)))
        ;; `switch-to-buffer' goes first: it moves point back to where
        ;; the window last showed the buffer, when
        ;; `switch-to-buffer-preserve-window-point' is t, as by default.
        (switch-to-buffer buffer)
        (or (<= (point-min) position (point-max))
            (if widen-automatically
                (widen)
              (error "Global mark position is outside accessible part of buffer %s"
                     (buffer-name buffer))))
        (goto-char position)
        (deactivate-mark)))))

(defun hel-rotate-ring (ring &optional backward?)
  "Rotate the list RING by one element, and return it.
The first element goes to the end, or with BACKWARD? the last element goes
to the front. The function changes RING in place, so store the result:

  \(setq RING (hel-rotate-ring RING))

RING should be a list like `mark-ring', not the ring structure from `ring.el'."
  (if backward?
      (nconc (last ring) (nbutlast ring))
    (nconc (cdr ring) (list (car ring)))))

;;; Copy/paste

(defun hel--paste-line-p (selection side)
  "Return non-nil if text pasted at SIDE of SELECTION goes on its own line.
SIDE is 1 for the end of the selection and -1 for its beginning.  At the
end, the selection must end with a line end and start on an earlier
line.  At the beginning, it must start a line and hold the end of that
line.  A bare cursor pastes on its line, also on a newline.  SELECTION
has the form that `hel-selection' returns."
  (-let [((begin . end)) selection]
    (and (not (hel-bare-cursor-p selection))
         (save-excursion
           (if (< side 0)
               (progn
                 (goto-char begin)
                 (and (bolp)
                      (< (line-end-position) end)))
             (goto-char end)
             (and (bolp)
                  (< begin (line-beginning-position))))))))

(cl-defun hel-push-mark (&optional (position (point)) nomsg activate)
  "Set mark to POSITION, and push POSITION on the `mark-rings'.
POSITION is point by default.
If NOMSG is nil show `Mark set' message in echo area.
With ACTIVATE, activate the mark."
  (hel-push-point position)
  (set-marker (mark-marker) position (current-buffer))
  (or nomsg executing-kbd-macro (< 0 (minibuffer-depth))
      (message "Mark set"))
  (when activate
    (set-mark (mark t)))
  nil)

(defun hel-paste (yank-function side)
  "Paste after the selection when SIDE is 1, and before it when -1.
The selection decides where the text goes, never the text itself, so the user
chooses at the destination. The text goes on lines of its own when the selection
has whole lines at SIDE, and into the line otherwise. At its end, the selection
must end at the start of a line and begin on an earlier line; at its beginning,
it must start a line and hold the end of that line. A bare cursor pastes on its
line: on a newline the text goes before the newline.

The pasted text becomes the selection, in the direction of the old
selection, or forward when the old one has none. YANK-FUNCTION inserts
the text, as `yank' does."
  (-let* (((selection &as (begin . end) dir) (hel-selection))
          (shape (and (hel--paste-line-p selection side) 'line))
          (deactivate-mark nil))
    ;; The text goes in at a bare cursor, which `yank' needs: it sets
    ;; the mark at the start of the text itself.
    (hel-set-cursor (if (and (< 0 side)
                            (not (and (hel-bare-cursor-p selection)
                                      (memq (char-after begin) '(?\n nil)))))
                        end
                      begin))
    (hel--paste-insert yank-function shape (or dir 1))))

(defun hel--paste-insert (yank-function shape dir)
  "Insert a text at point with YANK-FUNCTION, in SHAPE, and select it.
SHAPE says where the text goes, as `hel--paste-shape' takes it.  The new
selection has the direction DIR.  In a `prog-mode' buffer the text is
indented.  Return the bounds of the inserted text, or nil when the text
is empty."
  (let ((deactivate-mark nil))
    (cl-letf ((yank-transform-functions
               (cons (-partial #'hel--paste-shape shape)
                     yank-transform-functions))
              ;; Intercept `push-mark' so that any time `yank' calls it,
              ;; `hel-push-mark' is executed instead.
              ((symbol-function 'push-mark) #'hel-push-mark))
      (funcall yank-function))
    (let ((empty? (= (point) (mark t))))
      (hel-select (hel-range (point) (mark t)) dir shape)
      (hel-extend-selection -1)
      (when (derived-mode-p 'prog-mode)
        (-let [(begin . end) (hel-selection-bounds)]
          (indent-region begin end)))
      (unless empty?
        (hel-selection-bounds)))))

(defun hel--paste-shape (shape text)
  "Return TEXT in the SHAPE that a paste gives it.
When SHAPE is nil, remove trailing newlines so TEXT fits into the line.
When SHAPE is `line', add a final newline if TEXT has none, so it occupies
whole lines.  Empty TEXT stays empty."
  (if (string-empty-p text)
      text
    (pcase-exhaustive shape
      ('nil (string-trim-right text "\n"))
      ('line (if (string-suffix-p "\n" text)
                 text
               (concat text "\n"))))))

(defun hel--copy-append (string)
  "Append STRING to the end of the latest kill in the kill ring.
The separator is a newline when the kill ends with one or STRING starts
with one, and a space otherwise."
  (let* ((left (or (car kill-ring) ""))
         (right string)
         (separator (if (or (string-suffix-p "\n" left)
                            (string-prefix-p "\n" right))
                        "\n"
                      " "))
         (replace? (or (= (length left) 0)
                       (null (get-text-property 0 'yank-handler left)))))
    (kill-new (concat (string-trim-right left)
                      separator
                      (string-trim-right right))
              replace?)))

;;; Changes

(defun hel-indent (indent-function count)
  "Indent the lines of the selection COUNT times with INDENT-FUNCTION.
A bare cursor indents its line. INDENT-FUNCTION takes the beginning and
the end of the text to indent, as `indent-rigidly-left' does."
  (cl-flet ((indent-selection ()
              (dotimes (_ count)
                (-let [(begin . end) (hel-selection-bounds)]
                  (funcall indent-function begin end)))))
    (let ((selection (hel-selection)))
      (cond ((hel-line-selection-p selection)
             (let ((deactivate-mark nil))
               (indent-selection))
             (hel-extend-selection -1))
            ((hel-bare-cursor-p selection)
             ;; The beginning of the line stays in place while its
             ;; indentation changes, so each step finds the line from it.
             (let ((line-begin (-> (hel-selection-bounds selection)
                                   (car)
                                   (hel-visible-line-bounds)
                                   (car))))
               (hel-save-selection
                 (dotimes (_ count)
                   (-let [(begin . end) (hel-visible-line-bounds line-begin)]
                     (funcall indent-function begin end))))))
            (t
             (hel-save-selection
               (hel-expand-selection-to-full-lines)
               (indent-selection))
             (hel-extend-selection -1))))))

;;; Fold opening

(cl-defun hel-range-visible-p ((begin . end))
  "Test whether the text in the range BEGIN..END can be shown to the user.

Return how to show the text in BEGIN..END:

  nil     The range is truly-invisible — i.e. it is fully hidden by
          an `invisible' text property or by a non-openable overlay.

  list    The range is fully or partially folded — i.e. is hidden by
          openable overlay — the one with `isearch-open-invisible'
          property. Return a list of these overlays.

  t       The range is, at least partially, visible with no folds to open.
          (E.g. Org link with hidden target.)"
  (when (/= begin end)
    (save-excursion
      ;; The range is "showable" if any of its positions is visible, or
      ;; or hidden by openable overlay.
      (let ((visible? nil)
            (openable-overlays nil))
        ;; Walk the whole range, stepping at every text-property or
        ;; overlay boundary.
        (goto-char begin)
        (while (< (point) end)
          (cond ((not (invisible-p (point)))
                 (setq visible? t))
                ;; Hidden by an `invisible' text property — can't be opened.
                ((invisible-p (get-text-property (point) 'invisible)))
                ;; Else hidden by overlay.
                (t
                 (let ((can-be-opened? t)
                       (overlays nil))
                   (dolist (ov (overlays-at (point)))
                     (when (invisible-p (overlay-get ov 'invisible))
                       (if (overlay-get ov 'isearch-open-invisible)
                           (push ov overlays)
                         ;; We found one overlay that cannot be opened, that
                         ;; means the whole chunk cannot be opened.
                         (setq can-be-opened? nil))))
                   (when can-be-opened?
                     (cl-callf append openable-overlays overlays)))))
          (goto-char (next-char-property-change (point) end)))
        (if openable-overlays
            (delete-dups openable-overlays)
          visible?)))))

(defun hel-open-overlay (ov)
  "Permanently open folded overlay OV.
See `isearch-open-necessary-overlays'."
  (when (invisible-p (overlay-get ov 'invisible))
    (if-let* ((fun (overlay-get ov 'isearch-open-invisible)))
        (funcall fun ov)
      (overlay-put ov 'invisible nil))))

(defun hel-temporary-open-overlay (ov)
  "See `isearch-open-overlay-temporary'."
  ;; Modes can provide custom function to open overlays termporary.
  (if-let* ((fun (overlay-get ov 'isearch-open-invisible-temporary)))
      (funcall fun ov nil)
    ;; Else set `invisible' property to nil, and store the original value to
    ;; `isearch-invisible' property.
    (overlay-put ov 'isearch-invisible (overlay-get ov 'invisible))
    (overlay-put ov 'invisible nil)))

(defun hel-close-temporary-opened-overlay (ov)
  "See `isearch-open-overlay-temporary'."
  ;; If this exists it means that the overlay was opened using this function,
  ;; not by tweaking the overlay properties.
  (if-let* ((fun (overlay-get ov 'isearch-open-invisible-temporary)))
      (funcall fun ov t)
    ;; Else restore the original value of `invisible' property.
    (overlay-put ov 'invisible (overlay-get ov 'isearch-invisible))
    (overlay-put ov 'isearch-invisible nil)))

(defun hel-reveal-position (pos)
  "Permanently open folds at POS."
  (-each (overlays-at pos) #'hel-open-overlay))

;;; Advices

(declare-function hel-extend-selection "hel-core" (arg) t)
(declare-function hel-insert-state "hel-core" (&optional arg) t)

(defun hel-keep-selection-a (command &rest args)
  "Run COMMAND with ARGS, and keep its selection.
The region stays active after COMMAND, and extending the selection, (`v' key),
turns off.  Use this function as `:around' advice."
  (prog1 (let ((deactivate-mark nil))
           (apply command args))
    (hel-extend-selection -1)))

(defun hel-deactivate-mark-a (&rest _)
  "Deactivate the mark. Use this function as advice."
  (deactivate-mark))

(defun hel-maybe-deactivate-mark-a (&rest _)
  "Deactivate the mark, unless the selection is being extended (`v' key).
Use this function as advice."
  (or hel-extend-selection
      (deactivate-mark)))

(declare-function hel-disable-multiple-cursors-mode "hel-cursors")

(defun hel-jump-command-a (command &rest args)
  "Aroung advice for COMMAND that jump inside the buffer.
A jump drops the secondary cursors and the selection, and leaves a bare
cursor at its target. Any folds at the tartge are opened. Use this
function as `:around' advice."
  (hel-disable-multiple-cursors-mode)
  (deactivate-mark)
  (hel-recenter-point-on-jump
    (prog1 (apply command args)
      ;; We can land in another buffer, so deactivate mark there as well.
      (deactivate-mark)
      (-each (overlays-at (point)) #'hel-open-overlay))))

(defun hel-switch-to-insert-state-a (&rest _)
  "Switch Hel into Insert state. Use this function as advice."
  (hel-insert-state 1))

(defun hel--execute-for-all-cursors-a (&rest _)
  "Let the secondary cursors repeat the command that `M-x' runs.
`M-x' itself runs only for the main cursor, so without this advice the
secondary cursors would do nothing. Use this function as `:after' advice
of `execute-extended-command'."
  (setq hel-this-command this-command))

;;; .
(provide 'hel-lib)
;;; hel-lib.el ends here
