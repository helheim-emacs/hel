;;; hel-surround.el --- Text objects and edits of delimited text -*- lexical-binding: t -*-
;;
;; Copyright © 2025-2026 Yuriy Artemyev
;;
;; Author: Yuriy Artemyev <anuvyklack@gmail.com>
;; Maintainer: Yuriy Artemyev <anuvyklack@gmail.com>
;; Version: 0.13.0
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
;; Pairs of delimiters: brackets, quotes, HTML tags and any two strings.
;;
;; A pair is a value, `hel-surround-pair': the start and the end of the opening
;; delimiter and of the closing one. A *pair producer* finds the pairs
;; of one or more kinds of delimiter. The producer finds the pair at a
;; position, finds its parent, and gives the bounds of its inner text.
;; The commands use those operations to select a pair, walk outward with
;; a count, or delete or replace the delimiters.
;;
;; `hel-surround-alist' gives each key an independent rule for finding
;; a pair and for inserting its delimiters, and a rule for padding.
;; `ms' wraps text with `hel-surround-wrap', and `md' and `mr' change a
;; pair with `hel-surround-replace'.
;;
;;; Code:

(eval-when-compile (require 'cl-lib))
(require 'dash)
(require 'thingatpt)
(require 'hel-vars)
(require 'hel-lib)
(require 'hel-text-objects)

;;; The pair object

(cl-defstruct (hel-surround-pair
               (:constructor hel-surround-pair-create ( open-begin open-end
                                                        close-begin close-end))
               (:copier nil))
  "Two delimiters around a text.
Two pairs with the same four positions are equal each other."
  (open-begin  nil :documentation "The start of the opening delimiter.")
  (open-end    nil :documentation "The end of the opening delimiter.")
  (close-begin nil :documentation "The start of the closing delimiter.")
  (close-end   nil :documentation "The end of the closing delimiter."))

(defun hel-surround-pair-outer-bounds (pair)
  "Return the bounds of PAIR with its delimiters.
PAIR is `hel-surround-pair' instance."
  (cons (hel-surround-pair-open-begin pair)
        (hel-surround-pair-close-end pair)))

(defun hel-surround-pair-inner-bounds (pair)
  "Return the bounds of the text between the delimiters of PAIR.
PAIR is `hel-surround-pair' instance."
  (cons (hel-surround-pair-open-end pair)
        (hel-surround-pair-close-begin pair)))

(defun hel-surround-pair-padded (pair)
  "Return PAIR with the whitespace inside it added to its delimiters.
PAIR is `hel-surround-pair' instance. The opening delimiter takes the whitespace
after it, and the closing one the whitespace before it. When only whitespace
lies between them, the opening delimiter stays as it is, and the closing one
takes all the whitespace."
  (-let (((begin . end) (or (-> (hel-surround-pair-inner-bounds pair)
                                (hel-trim-whitespace-from-range))
                            ;; empty range
                            (cons (hel-surround-pair-open-end pair)
                                  (hel-surround-pair-open-end pair)))))
    (hel-surround-pair-create (hel-surround-pair-open-begin pair)
                              begin end
                              (hel-surround-pair-close-end pair))))

;;; The pair producer

(cl-defgeneric hel-surround-pair-at (producer pos)
  "Return the innermost pair of PRODUCER that contains the char at POS.
Both delimiters belong to the pair, but the position after the last
delimiter does not. Return nil when no pair contains that char.

When the delimiters are indistinguishable, as in *bold*, the pair uses
the nearest delimiter on each side. A char on such a delimiter may
therefore have no pair.")

(cl-defgeneric hel-surround-pair-parent (producer pair)
  "Return the smallest pair that encloses PAIR.
PRODUCER found PAIR. PAIR is `hel-surround-pair' instance.")

(cl-defmethod hel-surround-pair-parent (_producer _pair)
  "By default, return nil: pairs do not nest."
  nil)

(cl-defgeneric hel-surround-pair-text-bounds (producer pair)
  "Return the bounds of the text that `mi' command selects inside PAIR.
PRODUCER found PAIR. PAIR is `hel-surround-pair' instance.")

(cl-defmethod hel-surround-pair-text-bounds (_producer pair)
  "By default, return all the text between the delimiters."
  (hel-surround-pair-inner-bounds pair))

;;;; Searching the text for delimiters

(cl-defstruct (hel-surround-text-pair-producer
               (:constructor hel-surround-text-pair-producer-create)
               (:copier nil))
  "Finds a pair of any strings literal or regexps, using the raw search."
  (left nil :documentation "The opening delimiter, a string.")
  (right nil :documentation "The closing delimiter, a string.")
  (regexp nil :documentation "\
When non-nil, LEFT and RIGHT are regexps, and otherwise plain text.
A delimiter must match non-empty text. Use non-overlapping patterns
if the match bounds must agree in both search directions.")
  (balanced nil :documentation "\
When non-nil, the nested pairs of LEFT and RIGHT are skipped. The pairs
then nest, and a pair has a parent.")
  (limits #'hel--surround-default-scope :documentation "\
A function that takes a position and returns the (BEGIN . END) bounds of
the search. By default use the enclosing defun or paragraph. A nil function
or a nil return value leaves the search unrestricted."))

(defun hel--surround-search (string dir bound regexp?)
  "Return the bounds of the next match of STRING in direction DIR.
Move point to the far end of the match. Do not search past BOUND.
When REGEXP? is non-nil, search for a regexp instead of literal text.
An empty match does not count as a delimiter."
  (when (and (or (null bound)
                 (< 0 (* dir (- bound (point)))))
             (if regexp?
                 (re-search-forward string bound t dir)
               (search-forward string bound t dir)))
    (when (< (match-beginning 0) (match-end 0))
      (cons (match-beginning 0) (match-end 0)))))

(defun hel--surround-search-balanced (open close dir bound regexp?)
  "Return the bounds of the matching CLOSE in direction DIR, or nil.
Point starts inside the pair. Skip nested OPEN and CLOSE matches, and
stop at BOUND. When REGEXP? is non-nil, OPEN and CLOSE are regexps."
  (let ((level 1))
    (cl-loop for start = (point)
             for closing = (hel--surround-search close dir bound regexp?)
             while closing
             for far = (point)
             do (goto-char start)
             (if (and (hel--surround-search open dir far regexp?)
                      (< (hel-distance start (point)) (hel-distance start far)))
                 (cl-incf level)
               (goto-char far)
               (cl-decf level))
             when (zerop level) return closing)))

(defun hel--delimiter-at (delimiter pos limits regexp?)
  "Return the bounds of DELIMITER containing the char at POS, or nil.
Stay inside LIMITS, or the accessible buffer when LIMITS is nil.
When REGEXP? is non-nil, DELIMITER is a regexp."
  (unless limits
    (setq limits (cons (point-min) (point-max))))
  (when (hel-char-in-range-p pos limits)
    (save-excursion
      (-let [(begin . end) limits]
        (goto-char pos)
        (if regexp?
            (progn
              (goto-char begin)
              ;; Search forward so a variable-length regexp is not truncated
              ;; at POS, as it would be in a backward search from POS.
              (cl-loop for match = (hel--surround-search delimiter 1 end t)
                       while (and match (<= (car match) pos))
                       when (hel-char-in-range-p pos match) return match))
          (let ((len (length delimiter)))
            (->> (number-sequence (max begin (1+ (- pos len)))
                                  pos)
                 (-some (lambda (start)
                          (goto-char start)
                          (when (and (<= (+ start len) end)
                                     (hel-looking-at delimiter))
                            (cons start (+ start len))))))))))))

(defun hel--pair-delimiter-bounds (producer pos side limits balanced?)
  "Return the bounds of PRODUCER's delimiter on SIDE of POS, or nil.
SIDE is -1 for the opening delimiter and 1 for the closing delimiter.
Search outward within LIMITS. Skip nested pairs when BALANCED? is non-nil."
  (let* ((backward? (< side 0))
         (left  (hel-surround-text-pair-producer-left producer))
         (right (hel-surround-text-pair-producer-right producer))
         (outer (if backward? left right))
         (inner (if backward? right left))
         (bound (if backward? (car limits) (cdr limits)))
         (regexp? (hel-surround-text-pair-producer-regexp producer)))
    (save-excursion
      (goto-char pos)
      (if balanced?
          (hel--surround-search-balanced inner outer side bound regexp?)
        (hel--surround-search outer side bound regexp?)))))

(defun hel--delimited-pair-around (producer pos limits balanced?)
  "Return the pair of PRODUCER around POS, or nil.
Search within LIMITS, skipping nested pairs when BALANCED? is non-nil."
  (-when-let* (((open-begin . open-end)
                (hel--pair-delimiter-bounds producer pos -1 limits balanced?))
               ((close-begin . close-end)
                (hel--pair-delimiter-bounds producer pos 1 limits balanced?)))
    (when (< pos close-end)
      (hel-surround-pair-create open-begin open-end close-begin close-end))))

(defun hel--surround-default-scope (pos)
  "Return the bounds of the enclosing defun or paragraph at POS.
Use a defun when the major mode provides defun motion and the defun
contains the char at POS."
  (save-match-data
    (save-excursion
      (goto-char pos)
      (or (when (or (derived-mode-p 'prog-mode)
                    beginning-of-defun-function)
            (when-let* ((bounds (bounds-of-thing-at-point 'defun))
                        ((hel-char-in-range-p pos bounds)))
              bounds))
          (bounds-of-thing-at-point 'paragraph)
          (cons pos pos)))))

;;;; Brackets

(cl-defstruct (hel-surround-brackets-producer
               (:constructor hel-surround-brackets-producer-create (open close))
               (:copier nil))
  "Find bracket pairs of one shape."
  (open  nil :documentation "The opening bracket, a character.")
  (close nil :documentation "The closing bracket, a character."))

(defun hel-surround-brackets-source (open close)
  "Return a source for `hel-surround-brackets-producer'.
A source is a function of a position that returns producer for the
OPEN and CLOSE brackets, two characters."
  (-const (hel-surround-brackets-producer-create open close)))

(defun hel--pair-syntax-table (open close)
  "Return a syntax table in which OPEN and CLOSE are a pair of brackets."
  (if (and (eq ?\( (char-syntax open))
           (eq ?\) (char-syntax close)))
      (syntax-table)
    ;; else
    (let ((table (make-syntax-table (syntax-table))))
      (modify-syntax-entry open  (format "(%c" close) table)
      (modify-syntax-entry close (format ")%c" open) table)
      table)))

(defun hel--syntax-pair-at (producer pos &optional around?)
  "Return the innermost pair of PRODUCER at POS, or nil.
With AROUND? non-nil, skip a pair opening at POS to find its parent."
  (let* ((open  (hel-surround-brackets-producer-open producer))
         (close (hel-surround-brackets-producer-close producer))
         (table (hel--pair-syntax-table open close))
         (limits (unless (eq table (syntax-table))
                   (hel--surround-default-scope pos))))
    (cl-flet* ((create-pair (begin)
                 ;; Return the pair of brackets that opens at BEGIN, or nil.
                 (with-syntax-table table
                   (when-let* ((end (ignore-errors (scan-lists begin 1 0))))
                     (hel-surround-pair-create begin (1+ begin) (1- end) end))))
               (find-pair ()
                 (if (and (not around?)
                          (eq open (char-after pos)))
                     (create-pair pos)
                   ;; else
                   (save-excursion
                     (-some->> (hel--parse-state pos table (point-min))
                       (nth 9)
                       (reverse)
                       (-first (lambda (begin)
                                 (eq open (char-after begin))))
                       (create-pair))))))
      (if limits
          (save-restriction
            (narrow-to-region (car limits) (cdr limits))
            (find-pair))
        (find-pair)))))

(defun hel--parse-state (pos table start)
  "Return the parse state at POS with syntax TABLE.
Only the buffer's table can use the cached parse. For another table,
parse from START so that its state does not enter the cache."
  (if (eq table (syntax-table))
      (syntax-ppss pos)
    (save-excursion
      (with-syntax-table table
        (parse-partial-sexp start pos)))))

(cl-defmethod hel-surround-pair-at ((producer hel-surround-brackets-producer) pos)
  "Search the text of the comment or the string at POS first."
  (let ((limits (or (hel-bounds-of-thing-at 'comment pos)
                    (hel-bounds-of-thing-at 'string pos))))
    (or (when limits
          (hel-surround-pair-at (hel--literal-bracket-producer producer limits)
                                pos))
        (hel--syntax-pair-at producer (if limits (car limits) pos)))))

(cl-defmethod hel-surround-pair-parent ((producer hel-surround-brackets-producer)
                                        pair)
  "Search the text of the comment or the string of PAIR first."
  (let* ((pos (hel-surround-pair-open-begin pair))
         (limits (or (hel-bounds-of-thing-at 'comment pos)
                     (hel-bounds-of-thing-at 'string pos))))
    (or (when (and limits (< (car limits) pos))
          (hel-surround-pair-parent (hel--literal-bracket-producer producer limits)
                                    pair))
        (hel--syntax-pair-at producer
                             (if limits (car limits) pos)
                             t))))

(defun hel--literal-bracket-producer (producer limits)
  "Return a producer that finds PRODUCER's brackets as text in LIMITS."
  (hel-surround-text-pair-producer-create
   :left  (string (hel-surround-brackets-producer-open producer))
   :right (string (hel-surround-brackets-producer-close producer))
   :balanced t
   :limits (-const limits)))

(cl-defmethod hel-surround-pair-text-bounds ((_producer hel-surround-brackets-producer)
                                             pair)
  "Leave out the whitespace at the edges of the text."
  (-> (hel-surround-pair-padded pair)
      (hel-surround-pair-inner-bounds)))

(cl-defmethod hel-surround-pair-at ((_producer (eql 'hel-surround-brackets)) pos)
  (save-excursion
    (let* ((state (syntax-ppss pos))
           (opening-brackets (reverse (nth 9 state))))
      (when (and (not (or (nth 3 state)   ; not inside string
                          (nth 4 state)   ; not inside comment
                          (nth 5 state))) ; character at POS is not escaped
                 ;; character at POS is an opening bracket
                 (eq 4 (syntax-class (syntax-after pos))))
        (push pos opening-brackets))
      (->> opening-brackets
           (-some #'hel--native-bracket-from-open)))))

(cl-defmethod hel-surround-pair-parent ((_producer (eql 'hel-surround-brackets)) pair)
  (save-excursion
    (->> (syntax-ppss (hel-surround-pair-open-begin pair))
         (nth 9)
         (reverse)
         (-some #'hel--native-bracket-from-open))))

(cl-defmethod hel-surround-pair-text-bounds ((_producer (eql 'hel-surround-brackets)) pair)
  "Leave out the whitespace at the edges of the text."
  (-> (hel-surround-pair-padded pair)
      (hel-surround-pair-inner-bounds)))

(defun hel--native-bracket-from-open (begin)
  "Return the bracket pair opening at BEGIN, or nil if no closer matches.
At least one delimiter must name the other in its syntax descriptor, and neither
may name a different char: nesting depth alone cannot distinguish a matching
closer from a different kind of bracket."
  (let ((parse-sexp-ignore-comments t))
    (when-let* ((end (ignore-errors (scan-lists begin 1 0)))
                (closing (syntax-after (1- end)))
                ((eq 5 (syntax-class closing))))
      (let ((open-mate (cdr (syntax-after begin)))
            (close-mate (cdr closing)))
        (when (and (or open-mate close-mate)
                   (or (not open-mate)
                       (eq open-mate (char-before end)))
                   (or (not close-mate)
                       (eq close-mate (char-after begin))))
          (hel-surround-pair-create begin (1+ begin) (1- end) end))))))

;;;; Quotes

(defconst hel--quotation-marks '((?\" . ?\") (?' . ?') (?` . ?`)
                                 (?“ . ?”) (?‘ . ?’) (?« . ?») (?「 . ?」))
  "Opening and closing quotation marks.")

(defconst hel--quotation-mark-regexp
  (regexp-opt (-mapcat (-lambda ((left . right))
                         (list (string left) (string right)))
                       hel--quotation-marks))
  "Match a single supported quotation mark.")

(cl-defstruct (hel-surround-quote-producer
               (:constructor hel-surround-quote-producer-create (quote-mark))
               (:copier nil))
  "Find an inner quotation or the complete string literal at a position.
QUOTE-MARK restricts the search to one opening quote mark. A nil QUOTE-MARK
accepts all quote marks in text, comments and strings, and only ASCII quote
marks in code."
  (quote-mark nil :read-only t :documentation "The opening quote mark, or nil."))

(defun hel-surround-quote-source (quote-mark)
  "Return a source of pairs for QUOTE-MARK, or any quote mark if it is nil."
  (-const (hel-surround-quote-producer-create quote-mark)))

(cl-defmethod hel-surround-pair-at ((producer hel-surround-quote-producer) pos)
  (car (hel--best-pair-match producer pos)))

(cl-defmethod hel-surround-pair-parent ((producer hel-surround-quote-producer) pair)
  (car (hel--pair-match-holding producer (hel-surround-pair-outer-bounds pair))))

(defun hel--quote-pairs-at (pos quote-mark)
  "Return the quote pairs at POS whose opening quote mark matches QUOTE-MARK.
A nil QUOTE-MARK accepts any supported quote mark. Search a paragraph in
text, the contents of a programming string or comment, or the local code scope.
Include the containing literal as the outermost candidate, so selection
can grow from a quotation inside it to the complete string."
  (cond ((derived-mode-p 'prog-mode)
         (if-let* ((literal-pair (-some->> (hel-find-thing-at 'string pos)
                                   (hel-string-delimiter-bounds)
                                   (apply #'hel-surround-pair-create))))
             (let* ((bounds (hel-surround-pair-inner-bounds literal-pair))
                    (pairs (when (hel-char-in-range-p pos bounds)
                             (hel--scan-quotation-pairs bounds pos quote-mark t))))
               (if (hel--literal-quote-mark-p literal-pair quote-mark)
                   (cons literal-pair pairs)
                 pairs))
           ;; else
           (if-let* ((comment (hel-bounds-of-thing-at 'comment pos)))
               (hel--scan-quotation-pairs comment pos quote-mark nil)
             (->> (if quote-mark (list quote-mark) '(?\" ?' ?`))
                  (-keep (lambda (quote-mark)
                           (hel--quoted-pair-by-syntax quote-mark pos)))))))
        (t
         (save-excursion
           (goto-char pos)
           (when-let* ((paragraph (bounds-of-thing-at-point 'paragraph)))
             (hel--scan-quotation-pairs paragraph pos quote-mark nil))))))

(defun hel--literal-quote-mark-p (literal quote-mark)
  "Return non-nil if LITERAL uses QUOTE-MARK.
A nil QUOTE-MARK accepts any supported quote mark.
Find the first quote in the opening delimiter and its mate in the closing
delimiter, so prefixes and tags do not hide the quote marks."
  (save-excursion
    (save-match-data
      (goto-char (hel-surround-pair-open-begin literal))
      (when (re-search-forward hel--quotation-mark-regexp
                               (hel-surround-pair-open-end literal) t)
        (let* ((open (char-before))
               (close (alist-get open hel--quotation-marks)))
          (when (and close (or (not quote-mark) (eq quote-mark open)))
            (goto-char (hel-surround-pair-close-begin literal))
            (search-forward (char-to-string close)
                            (hel-surround-pair-close-end literal) t)))))))

(defun hel--scan-quotation-pairs (limits pos quote-mark string?)
  "Return the balanced quote pairs in LIMITS that contain the char at POS.
QUOTE-MARK limits the opening quote mark, or nil accepts all quote marks.
With STRING? non-nil, a backslash escaping a quote mark belongs to that
delimiter's span. Pair repeated symmetric quote marks in order and nest
asymmetric quote marks of the same kind. Keep only pairs covering POS to
avoid storing unrelated pairs."
  (save-excursion
    (save-match-data
      (goto-char (car limits))
      (let (openings pairs)
        (while (re-search-forward hel--quotation-mark-regexp (cdr limits) t)
          (let* ((end (point))
                 (char (char-before end))
                 (opening (assq char hel--quotation-marks))
                 (key (or (car opening) (car (rassq char hel--quotation-marks))))
                 (starts (alist-get key openings)))
            (when (and (or (not quote-mark) (eq key quote-mark))
                       (not (hel--word-apostrophe-p char (1- end) limits)))
              (let ((begin (hel--quotation-delimiter-begin end (car limits) string?)))
                (if (and opening (or (not (eq char (cdr opening))) (not starts)))
                    (setf (alist-get key openings) (cons (cons begin end) starts))
                  (when starts
                    (setf (alist-get key openings) (cdr starts))
                    (-let (((open-begin . open-end) (car starts)))
                      (when (and (<= open-begin pos) (< pos end))
                        (push (hel-surround-pair-create open-begin open-end begin end)
                              pairs)))))))))
        (nreverse pairs)))))

(defun hel--word-apostrophe-p (char pos bounds)
  "Return non-nil if CHAR at POS is an apostrophe between two word chars.
Check both neighbors inside BOUNDS so an apostrophe in a word does not
open or close a quotation."
  (and (memq char '(?' ?’))
       (< (car bounds) pos (1- (cdr bounds)))
       (eq (char-syntax (char-before pos)) ?w)
       (eq (char-syntax (char-after (1+ pos))) ?w)))

(defun hel--quotation-delimiter-begin (end limit string?)
  "Return the start of the quotation mark ending at END.
In a string, include the preceding backslash if an odd number of
backslashes ends immediately before the quote mark. Do not scan past LIMIT."
  (let ((begin (1- end)))
    (if (and string? (eq (char-before begin) ?\\)
             (save-excursion
               (goto-char begin)
               (cl-oddp (skip-chars-backward "\\\\" limit))))
        (1- begin)
      begin)))

(defun hel--quoted-pair-by-syntax (quote-mark pos)
  "Return the code quote pair that contains the char at POS, or nil.
Use the buffer syntax for a string quote. For another quote mark, parse the
enclosing defun or paragraph with a table that gives QUOTE-MARK quote
syntax. Reject a promoted quote mark in a string or comment of the buffer's
own syntax so it cannot pair across those boundaries."
  (-when-let ((begin . end)
              (if (eq (char-syntax quote-mark) ?\")
                  (hel--bounds-of-syntax-string-at pos)
                (-let (((start . stop) (hel--surround-default-scope pos))
                       (table (make-syntax-table (syntax-table))))
                  (modify-syntax-entry quote-mark "\"" table)
                  (save-excursion
                    (save-restriction
                      (narrow-to-region start stop)
                      (with-syntax-table table
                        (hel--bounds-of-syntax-string-at
                         pos (parse-partial-sexp start pos))))))))
    (when (and (eq quote-mark (char-after begin))
               (eq quote-mark (char-before end))
               (or (eq (char-syntax quote-mark) ?\")
                   (save-excursion
                     (not (or (nth 8 (syntax-ppss begin))
                              (nth 8 (syntax-ppss (1- end))))))))
      (hel-surround-pair-create begin (1+ begin) (1- end) end))))

;;;; Any two strings

(defun hel-surround-delimiter-source (left right &rest slots)
  "Return a source for pairs with delimiters LEFT and RIGHT.
A source is a function of a position that returns a producer.
SLOTS are the other slots of `hel-surround-text-pair-producer', as keywords."
  (-const (apply #'hel-surround-text-pair-producer-create
                 :left left :right right slots)))

(defun hel--delimiter-pair-limits (producer pos)
  "Return the bounds that the search of PRODUCER from POS stays in."
  (-some-> (hel-surround-text-pair-producer-limits producer) (funcall pos)))

(cl-defmethod hel-surround-pair-at
  ((producer hel-surround-text-pair-producer) pos)
  (let ((limits (hel--delimiter-pair-limits producer pos)))
    (hel--delimiter-pair-at producer pos limits limits)))

(defun hel--delimiter-pair-at (producer pos limits delimiter-limits)
  "Return the pair of PRODUCER containing the char at POS, or nil.
A delimiter containing POS must lie within DELIMITER-LIMITS. Search
within LIMITS for the other delimiter or for a pair around POS."
  (let ((left (hel-surround-text-pair-producer-left producer))
        (right (hel-surround-text-pair-producer-right producer))
        (regexp? (hel-surround-text-pair-producer-regexp producer))
        (balanced? (hel-surround-text-pair-producer-balanced producer)))
    (save-match-data
      (if (string-equal left right)
          (hel--delimited-pair-around producer pos limits nil)
        (or (-when-let* (((open-begin . open-end)
                          (hel--delimiter-at left pos delimiter-limits regexp?))
                         ((close-begin . close-end)
                          (hel--pair-delimiter-bounds producer open-end 1
                                                      limits balanced?)))
              (hel-surround-pair-create open-begin open-end close-begin close-end))
            (-when-let* (((close-begin . close-end)
                          (hel--delimiter-at right pos delimiter-limits regexp?))
                         ((open-begin . open-end)
                          (hel--pair-delimiter-bounds producer close-begin -1
                                                      limits balanced?)))
              (hel-surround-pair-create open-begin open-end close-begin close-end))
            (hel--delimited-pair-around producer pos limits balanced?))))))

(cl-defmethod hel-surround-pair-parent
  ((producer hel-surround-text-pair-producer) pair)
  (when (and (hel-surround-text-pair-producer-balanced producer)
             (not (string-equal (hel-surround-text-pair-producer-left producer)
                                (hel-surround-text-pair-producer-right producer))))
    (let ((pos (hel-surround-pair-open-begin pair)))
      (save-match-data
        (hel--delimited-pair-around
         producer pos (hel--delimiter-pair-limits producer pos) t)))))

;;;; HTML tags

(cl-defstruct (hel-surround-tag-producer
               (:constructor hel-surround-tag-producer-create (name))
               (:copier nil))
  "The producer of the HTML tags of one name.
When the name is empty, it finds the nearest pair of tags of any name.
A self-closing tag such as <br/> does not open a pair."
  (name nil :documentation "The name of the tags, a string."))

(defun hel-surround-tag-source (_pos)
  "Read a tag name and return the producer of the tags of that name.
An empty name stands for the tags of any name."
  (hel-surround-tag-producer-create (string-trim (read-string "Find tag: "))))

(cl-defun hel-surround-read-tag (&optional (prompt "tag: "))
  "Read an HTML tag with PROMPT and return the cons cell (OPENING . CLOSING).
The input is a tag name with optional attributes, such as `div class=\"box\"'."
  (let* ((input (string-trim (read-string prompt)))
         (name (car (split-string input))))
    (unless name
      (user-error "Empty tag name"))
    (cons (concat "<" input ">")
          (concat "</" name ">"))))

(defun hel--tag-regexps (name)
  "Return the regexps of the opening and the closing tag NAME, as a cons.
An empty NAME matches any name."
  (if (string-empty-p name)
      (cons "<[[:alpha:]]\\(?:[^<>]*[^/<>]\\)?>"
            "</[^<>]+>")
    (cons (concat "<"  (regexp-quote name) "\\(?:[[:space:]]\\(?:[^<>]*[^/<>]\\)?\\)?>")
          (concat "</" (regexp-quote name) "[[:space:]]*>"))))

(defun hel--tag-delimiter-producer (producer)
  "Return a producer of PRODUCER's tags as whole-buffer delimiters."
  (-let [(open . close) (hel--tag-regexps (hel-surround-tag-producer-name producer))]
    ;; An HTML major mode can treat each tag as a defun.
    (hel-surround-text-pair-producer-create
     :left open :right close :regexp t :balanced t :limits nil)))

(cl-defmethod hel-surround-pair-at ((producer hel-surround-tag-producer) pos)
  (save-excursion
    (goto-char pos)
    (let ((begin (if (eq (char-after) ?<)
                     pos
                   (skip-chars-backward "^<>")
                   (if (eq (char-before) ?<) (1- (point)) pos)))
          (end (progn
                 (goto-char pos)
                 (when (eq (char-after) ?<) (forward-char))
                 (skip-chars-forward "^<>")
                 (if (eq (char-after) ?>) (1+ (point)) pos))))
      ;; Only a tag containing POS can supply the delimiter there, but
      ;; that tag's partner can be anywhere in the accessible buffer.
      (hel--delimiter-pair-at (hel--tag-delimiter-producer producer)
                              pos nil (cons begin end)))))

(cl-defmethod hel-surround-pair-parent ((producer hel-surround-tag-producer) pair)
  (hel-surround-pair-parent (hel--tag-delimiter-producer producer) pair))

;;;; Pairs from a function

(cl-defstruct (hel-surround-function-producer
               (:constructor hel-surround-function-producer-create (fun))
               (:copier nil))
  "The producer of the pairs that a function finds.
We cannot tell how these pairs nest, so they have no parent."
  (fun nil :documentation "\
A function of no arguments that returns the list of the four positions
of the pair around point: (OPEN-BEGIN OPEN-END CLOSE-BEGIN CLOSE-END),
or nil."))

(defun hel-surround-function-source (fun)
  "Return a source of the pairs that function FUN finds.
A source is a function of a position that returns a producer.
See `hel-surround-function-producer'."
  (-const (hel-surround-function-producer-create fun)))

(cl-defmethod hel-surround-pair-at ((producer hel-surround-function-producer) pos)
  (save-excursion
    (goto-char pos)
    (when-let* ((bounds (funcall (hel-surround-function-producer-fun producer)))
                (pair (apply #'hel-surround-pair-create bounds))
                ((hel-char-in-range-p pos (hel-surround-pair-outer-bounds pair))))
      pair)))

;;;; Matching pairs

(defun hel--best-pair-match (producer pos &optional bounds project)
  "Return the best pair match from PRODUCER at POS, or nil if none qualifies.
If BOUNDS is non-nil, consider only pairs whose bounds from PROJECT
properly contain BOUNDS, so a crossing pair cannot hide an enclosing
one. PROJECT takes a pair and its producer. For quotes, compare the
qualifying pairs by outer width and prefer later candidates on a tie.

The result is (PAIR . PRODUCER), so callers can ask for the pair's text
bounds. Quote matches use (PAIR . nil) because their text is the full
interior and outward search compares all quote candidates again."
  (if (hel-surround-quote-producer-p producer)
      (let ((quote-mark (hel-surround-quote-producer-quote-mark producer)))
        (-reduce-from (lambda (best pair)
                        (hel--choose-pair-match best pair nil bounds project))
                      nil (hel--quote-pairs-at pos quote-mark)))
    ;; else
    (hel--choose-pair-match nil (hel-surround-pair-at producer pos)
                            producer bounds project)))

(defun hel--choose-pair-match (best pair producer bounds project)
  "Choose the better match between BEST and PAIR from PRODUCER.
If BOUNDS is non-nil, first find the smallest pair in PAIR's parent
chain whose bounds from PROJECT properly hold BOUNDS. A nil PAIR or
a chain with no qualifying pair cannot replace BEST. On equal outer
widths, prefer the match examined later."
  (cl-flet ((pair-length (pair)
              (- (hel-surround-pair-close-end pair)
                 (hel-surround-pair-open-begin pair))))
    (when (and pair bounds)
      (setq pair (hel--first-pair-holding pair producer bounds project)))
    (if (and pair
             (or (not best)
                 (<= (pair-length pair)
                     (pair-length (car best)))))
        (cons pair producer)
      best)))

(defun hel--pair-match-holding (producer bounds &optional project)
  "Return the smallest pair properly holding BOUNDS and its producer.
Use the bounds from PROJECT, or the pair's outer bounds if PROJECT is nil.
Start at the first char of BOUNDS because a containing pair must cover
that char."
  (hel--best-pair-match producer (car bounds) bounds
                        (or project
                            (lambda (pair _producer)
                              (hel-surround-pair-outer-bounds pair)))))

(defun hel--first-pair-holding (pair producer bounds project)
  "Return the first pair whose bounds from PROJECT properly contain BOUNDS.
Start at PAIR and walk its parents. PROJECT takes a pair and the
PRODUCER that found it."
  (cl-loop for candidate = pair then (hel-surround-pair-parent producer candidate)
           while candidate
           when (hel-range-strictly-inside-p
                 bounds (funcall project candidate producer))
           return candidate))

;;; The key table

(defvar-local hel-surround-alist
  `((?\( :delimiters ("(" . ")") :padding t
         :source ,(hel-surround-brackets-source ?\( ?\)))
    (?\) :delimiters ("(" . ")")
         :source ,(hel-surround-brackets-source ?\( ?\)))
    (?\[ :delimiters ("[" . "]") :padding t
         :source ,(hel-surround-brackets-source ?\[ ?\]))
    (?\] :delimiters ("[" . "]")
         :source ,(hel-surround-brackets-source ?\[ ?\]))
    (?{  :delimiters ("{" . "}") :padding t
         :source ,(hel-surround-brackets-source ?{ ?}))
    (?}  :delimiters ("{" . "}")
         :source ,(hel-surround-brackets-source ?{ ?}))
    (?<  :delimiters ("<" . ">") :padding t
         :source ,(hel-surround-brackets-source ?< ?>))
    (?>  :delimiters ("<" . ">")
         :source ,(hel-surround-brackets-source ?< ?>))
    (?b  :delimiters ("(" . ")")
         :source ,(-const 'hel-surround-brackets))
    (?\" :source ,(hel-surround-quote-source ?\"))
    (?'  :source ,(hel-surround-quote-source ?'))
    (?`  :source ,(hel-surround-quote-source ?`))
    (?q  :delimiters ("\"" . "\"")
         :source ,(hel-surround-quote-source nil))
    (?x  :delimiters hel-surround-read-tag
         :padding linewise
         :source hel-surround-tag-source))
  "The delimiters, padding and pair source of each surround key.
Each entry is (CHAR . PROPERTIES), with the following properties:

`:delimiters' is a (LEFT . RIGHT) pair of strings to insert, or
a function of no arguments that returns one.

`:source' is a source or a list of sources tried in order. A source is
a function of the search position that returns a pair producer, or nil
where it does not apply. The first source that returns a producer wins.
If want to write your custom source look at `hel-surround-function-source'.

`:padding' is the whitespace between a delimiter and the text:

  nil       none, as for `)' and the quotes;

  t         A space, or a line of its own for each delimiter when the
            selection is linewise, as for `(';

  `linewise'  A line of its own for each delimiter when the selection
            is linewise, and none otherwise, as for the HTML tags.

`ms' inserts the padding, and `md' takes back the padding t; see
`hel-surround-widen'. `mr' keeps the layout that the pair has.

The first entry for a key wins. The variable is buffer-local, so a major
mode can override entries in its hook.")

(defun hel-surround-pair-producer (char pos)
  "Return the producer of the pairs of the key CHAR at POS, or nil.
Use the first source in `hel-surround-alist' that applies at POS.
If CHAR has no source, look for the character on both sides."
  (pcase (plist-get (hel--surround-spec char) :source)
    ('nil
     (hel-surround-text-pair-producer-create :left (string char)
                                             :right (string char)))
    ((and (pred functionp) source)
     (funcall source pos))
    (sources
     (->> sources
          (-some (lambda (source)
                   (funcall source pos)))))))

(defun hel--surround-edit-pair (char pos)
  "Return the pair to delete or replace for key CHAR at POS.
The any-quote producer also accepts native string fences for edits,
so a mode can supply editable delimiters through its syntax table."
  (when-let* ((producer (hel-surround-pair-producer char pos)))
    (or (hel-surround-pair-at producer pos)
        (when (and (hel-surround-quote-producer-p producer)
                   (not (hel-surround-quote-producer-quote-mark producer)))
          (-when-let ((begin . end) (hel--bounds-of-syntax-string-at pos))
            (when (= (syntax-class (syntax-after begin)) 15)
              (hel-surround-pair-create begin (1+ begin) (1- end) end)))))))

(defun hel-surround--delimiters (char)
  "Return (DELIMITERS . PADDING) of the key CHAR, for `ms' and `mr'.
DELIMITERS is the cons (LEFT . RIGHT) of the strings to insert, and
PADDING is the whitespace rule in `hel-surround-alist'."
  (let* ((spec (hel--surround-spec char))
         (value (plist-get spec :delimiters))
         (delimiters (if (functionp value)
                         (funcall value)
                       (or value (cons (string char) (string char))))))
    (cons delimiters (plist-get spec :padding))))

(defun hel-surround--padding (char)
  "Return the padding of the key CHAR, see `hel-surround-alist'."
  (plist-get (hel--surround-spec char) :padding))

(defun hel--surround-spec (char)
  "Return the surround properties of CHAR, or nil if it has no entry.
Signal a user error for `:insert' or `:remove' so an entry in the legacy
format does not silently fall back to the literal key."
  (let ((spec (alist-get char hel-surround-alist)))
    (when (or (plist-member spec :insert)
              (plist-member spec :remove))
      (user-error "Update hel-surround-alist for %s: use :delimiters and :source, not :insert or :remove"
                  (single-key-description char)))
    spec))

(defun hel--least-indentation (begin end)
  "Return the least indentation of the lines from BEGIN to END.
Blank lines do not count. Return 0 when every line is blank."
  (save-excursion
    (goto-char begin)
    (let (least)
      (while (< (point) end)
        (unless (looking-at-p "[ \t]*$")
          (setq least (min (current-indentation) (or least most-positive-fixnum))))
        (forward-line 1))
      (or least 0))))

(defun hel-surround-wrap (begin end delimiters padding linewise?)
  "Insert the DELIMITERS around the text from BEGIN to END.
DELIMITERS is a cons (LEFT . RIGHT) of strings. With LINEWISE? non-nil,
the text is whole lines, BEGIN and END are line starts, and each delimiter
goes on a line of its own. Otherwise PADDING t puts a space between each
delimiter and the text, see `hel-surround-alist'."
  (-let [(left . right) delimiters]
    (save-excursion
      (if linewise?
          (let ((start (copy-marker begin))
                (stop (copy-marker end t)))
            (if (derived-mode-p 'prog-mode)
                (progn
                  (goto-char end)
                  (insert right "\n")
                  (goto-char begin)
                  (insert left "\n")
                  (indent-region start stop))
              ;; else
              (let ((column (hel--least-indentation begin end)))
                (goto-char end)
                (indent-to column)
                (insert right "\n")
                (goto-char begin)
                (indent-to column)
                (insert left "\n")))
            (set-marker start nil)
            (set-marker stop nil))
        ;; else
        (let ((space (if (eq padding t) " " "")))
          (goto-char end)
          (insert space right)
          (goto-char begin)
          (insert left space))))))

(defun hel-surround-replace (pair delimiters)
  "Put the strings of DELIMITERS in place of the delimiters of PAIR.
DELIMITERS is a cons (LEFT . RIGHT). The text between them stays as it
is. An empty string deletes its delimiter."
  (-let [(left . right) delimiters]
    (save-excursion
      (goto-char (hel-surround-pair-close-begin pair))
      (delete-region (hel-surround-pair-close-begin pair)
                     (hel-surround-pair-close-end pair))
      (insert right)
      (goto-char (hel-surround-pair-open-begin pair))
      (delete-region (hel-surround-pair-open-begin pair)
                     (hel-surround-pair-open-end pair))
      (insert left))))

(defun hel-surround-widen (pair padding)
  "Return PAIR with its delimiters widened over what `md' deletes with them.
- A delimiter alone on its line takes its whole line.
- Otherwise, with PADDING t, a delimiter takes the blanks next to it inside
  the pair, on its own line.
- A delimiter that would leave blanks at the end of its line takes them
  too.
PADDING is that of `hel-surround-alist'."
  (let ((open-begin  (hel-surround-pair-open-begin pair))
        (open-end    (hel-surround-pair-open-end pair))
        (close-begin (hel-surround-pair-close-begin pair))
        (close-end   (hel-surround-pair-close-end pair)))
    (cl-flet ((line-end-p (pos)
                (save-excursion (goto-char pos) (eolp))))
      (if (hel-only-text-on-lines-p (cons open-begin open-end))
          (-setq (open-begin . open-end) (hel-line-bounds
                                          (cons open-begin open-end)))
        (when (eq padding t)
          (setq open-end (min (hel-after-blanks open-end 1)
                              close-begin)))
        (when (line-end-p open-end)
          (setq open-begin (hel-after-blanks open-begin -1))))
      (if (hel-only-text-on-lines-p (cons close-begin close-end))
          (-setq (close-begin . close-end) (hel-line-bounds
                                            (cons close-begin close-end)))
        (let* ((line-rest (hel-after-blanks close-end 1))
               (eol? (line-end-p line-rest)))
          (when (or (eq padding t) eol?)
            (setq close-begin (max open-end
                                   (hel-after-blanks close-begin -1))))
          (when eol?
            (setq close-end line-rest)))))
    (hel-surround-pair-create open-begin open-end close-begin close-end)))

(defun hel--pair-on-own-lines-p (pair)
  "Return non-nil if a delimiter of PAIR covers whole lines."
  (save-excursion
    (cl-flet ((line-start-p (pos) (goto-char pos) (bolp)))
      (or (and (line-start-p (hel-surround-pair-open-begin pair))
               (line-start-p (hel-surround-pair-open-end pair)))
          (and (line-start-p (hel-surround-pair-close-begin pair))
               (or (line-start-p (hel-surround-pair-close-end pair))
                   (= (hel-surround-pair-close-end pair) (point-max))))))))

;;; Selecting pairs

(defun hel-surround-select-pair (char kind count)
  "Select the pair of the key CHAR at the cursor, inner or around as KIND says.
KIND is `:inner' for the text that `mi' selects, or `:around' for the
whole pair that `ma' selects. COUNT goes COUNT - 1 pairs further outward
and stops when no pair encloses the current one.

At a bare cursor with no `hel-selection-history', take the pair at the
cursor character, so `mi(' on an opening bracket can select its text.
Otherwise take the smallest pair whose bounds for KIND hold the
selection and are larger. This lets repeats grow even from a selection
of one character. Trim whitespace at the edges, but keep a selection of
whitespace alone. With selection history, keep the original bounds so
the same quoted text cannot count as a larger selection.
If no pair qualifies, take the pair at the cursor.
This lets `ma\"' followed by `mi\"' select the inside of the same string."
  (let* ((selection (hel-selection))
         (trimmed (hel-trimmed-selection selection))
         (head (-some-> trimmed (hel-selection-head)))
         (producer (or (if head
                           (hel-surround-pair-producer char head))
                       (user-error "No %c pair here" char))))
    (hel--sync-selection-history selection)
    (cl-flet ((kind-bounds (pair producer)
                (if (eq kind :inner)
                    (hel-surround-pair-text-bounds producer pair)
                  (hel-surround-pair-outer-bounds pair))))
      (let* ((bounds (cond (hel-selection-history
                             (hel-selection-bounds selection))
                            ((not (hel-bare-cursor-p selection))
                             (hel-selection-bounds trimmed))))
             (match (or (when bounds
                          (hel--pair-match-holding producer bounds #'kind-bounds))
                        (hel--best-pair-match producer head))))
        (when match
          (-let [(pair . producer) (hel--pair-match-outward producer match count)]
            (hel--select-step selection (kind-bounds pair producer) 1)))))))

(defun hel--pair-match-outward (producer match count)
  "Return MATCH after up to COUNT - 1 parent steps in PRODUCER.
When MATCH has a nil producer, search all quote candidates again:
a quote can cross another without enclosing it."
  (cl-loop repeat (1- count)
           for pair = (car match)
           for parent = (if (eq producer (cdr match))
                            (-some-> (hel-surround-pair-parent producer pair)
                              (cons producer))
                          (hel--pair-match-holding
                           producer (hel-surround-pair-outer-bounds pair)))
           while parent
           do (setq match parent)
           finally return match))

;;; .
(provide 'hel-surround)
;;; hel-surround.el ends here
