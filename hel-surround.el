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
(require 'treesit)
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
  "Search based producer that finds a pair of strings literal or regexps."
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

(defun hel--parse-state (pos table start)
  "Return the parse state at POS with syntax TABLE.
Only the buffer's table can use the cached parse. For another table,
parse from START so that its state does not enter the cache."
  (if (eq table (syntax-table))
      (syntax-ppss pos)
    (save-excursion
      (with-syntax-table table
        (parse-partial-sexp start pos)))))

;;;; Brackets of the syntax table

(cl-defstruct (hel-surround-brackets-producer
               (:constructor hel-surround-brackets-producer-create (open close))
               (:copier nil))
  "Find bracket pairs of one shape."
  (open  nil :documentation "The opening bracket, a character.")
  (close nil :documentation "The closing bracket, a character."))

(defun hel-surround-syntax-source (open close)
  "Return a source for `hel-surround-brackets-producer'.
A source is a function of a position that returns producer for the
OPEN and CLOSE brackets, two characters."
  (-const (hel-surround-brackets-producer-create open close)))

(defun hel--pair-syntax-table (open close)
  "Return a syntax table in which OPEN and CLOSE are a pair of brackets."
  (if (and (eq ?\( (char-syntax open))
           (eq ?\) (char-syntax close)))
      (syntax-table)
    (let ((table (make-syntax-table (syntax-table))))
      (modify-syntax-entry open  (format "(%c" close) table)
      (modify-syntax-entry close (format ")%c" open) table)
      table)))

(defun hel--syntax-pair-from-open (begin)
  "Return the pair of brackets that opens at BEGIN, or nil."
  (when-let* ((end (ignore-errors (scan-lists begin 1 0))))
    (hel-surround-pair-create begin (1+ begin) (1- end) end)))

(defun hel--syntax-pair-at (producer pos &optional around?)
  "Return the innermost pair of PRODUCER at POS, or nil.
With AROUND? non-nil, skip a pair opening at POS to find its parent."
  (let* ((open  (hel-surround-brackets-producer-open producer))
         (close (hel-surround-brackets-producer-close producer))
         (table (hel--pair-syntax-table open close))
         (limits (unless (eq table (syntax-table))
                   (hel--surround-default-scope pos))))
    (cl-flet ((find-pair ()
                (or (when (and (not around?)
                               (eq open (char-after pos)))
                      (hel--syntax-pair-in-table table pos))
                    (save-excursion
                      (-some->> (hel--parse-state pos table (point-min))
                        (nth 9)
                        (-last (lambda (begin)
                                 (eq open (char-after begin))))
                        (hel--syntax-pair-in-table table))))))
      (if limits
          (save-restriction
            (narrow-to-region (car limits) (cdr limits))
            (find-pair))
        (find-pair)))))

(defun hel--syntax-pair-in-table (table begin)
  "Return the pair that opens at BEGIN under the syntax TABLE."
  (with-syntax-table table
    (hel--syntax-pair-from-open begin)))

(cl-defmethod hel-surround-pair-at ((producer hel-surround-brackets-producer) pos)
  "Search the text of the comment or the string at POS first."
  (let ((limits (or (hel-bounds-of-comment-at pos)
                    (hel-bounds-of-string-at pos))))
    (or (when limits
          (hel-surround-pair-at (hel--literal-bracket-producer producer limits)
                                pos))
        (hel--syntax-pair-at producer (if limits (car limits) pos)))))

(cl-defmethod hel-surround-pair-parent ((producer hel-surround-brackets-producer)
                                        pair)
  "Search the text of the comment or the string of PAIR first."
  (let* ((pos (hel-surround-pair-open-begin pair))
         (limits (or (hel-bounds-of-comment-at pos)
                     (hel-bounds-of-string-at pos))))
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
  (hel-surround-pair-inner-bounds (hel-surround-pair-padded pair)))

(defun hel--native-bracket-at (pos &optional around?)
  "Return the innermost bracket pair that the buffer's syntax gives POS.
With AROUND? non-nil, skip a pair opening at POS to find its parent.
Try a larger pair if the scan fails or the delimiters do not match."
  (save-excursion
    (let* ((state (syntax-ppss pos))
           (openers (reverse (nth 9 state))))
      (unless (or around?
                  (nth 3 state)
                  (nth 4 state)
                  (nth 5 state)
                  (not (eq 4 (syntax-class (syntax-after pos)))))
        (push pos openers))
      (->> openers
           (-some (lambda (begin)
                    (hel--native-bracket-from-open begin pos)))))))

(defun hel--native-bracket-from-open (begin pos)
  "Return the native pair opening at BEGIN if it contains POS.
At least one delimiter must name the other in its syntax descriptor,
and neither may name a different character."
  (when-let* ((end (ignore-errors (scan-lists begin 1 0)))
              ((< pos end))
              (closing (syntax-after (1- end)))
              ((eq 5 (syntax-class closing))))
    (let ((open-mate (cdr (syntax-after begin)))
          (close-mate (cdr closing)))
      (when (and (or open-mate close-mate)
                 (or (not open-mate) (eq open-mate (char-before end)))
                 (or (not close-mate) (eq close-mate (char-after begin))))
        (hel-surround-pair-create begin (1+ begin) (1- end) end)))))

(cl-defmethod hel-surround-pair-at ((_producer (eql 'hel--native-bracket)) pos)
  (hel--native-bracket-at pos))

(cl-defmethod hel-surround-pair-parent ((_producer (eql 'hel--native-bracket)) pair)
  (hel--native-bracket-at (hel-surround-pair-open-begin pair) t))

(cl-defmethod hel-surround-pair-text-bounds ((_producer (eql 'hel--native-bracket)) pair)
  (-> pair
      (hel-surround-pair-padded)
      (hel-surround-pair-inner-bounds)))

;;;; Quotes

(declare-function org-at-table-p  "org-table")
(declare-function org-table-begin "org-table")
(declare-function org-table-end   "org-table")

(cl-defstruct (hel-surround-string-producer
               (:constructor hel-surround-string-producer-create (quote-mark))
               (:copier nil))
  "Find pairs delimited by QUOTE-MARK, a single character.
Use a string that contains the char at the search position, including
either delimiter, if it opens with QUOTE-MARK. Otherwise, look for the
nearest QUOTE-MARK on each side within the containing comment, string
or Org table, in that order, to keep the search inside that context.
Outside those contexts, if QUOTE-MARK lacks string quote syntax,
give it that syntax in a copy of the buffer's table and parse from the
start of the enclosing defun or paragraph."
  (quote-mark nil :documentation "The quote mark, a character."))

(defun hel-surround-string-source (quote-mark)
  "Return a source of pairs delimited by the character QUOTE-MARK.
A source is a function of a position that returns a producer."
  (-const (hel-surround-string-producer-create quote-mark)))

(defun hel--quoted-pair-by-syntax (quote-mark pos)
  "Return the string pair at POS that opens with QUOTE-MARK.
Parse from the start of the enclosing defun or paragraph using a copy
of the syntax table that gives QUOTE-MARK string quote syntax."
  (-let (((start . stop) (hel--surround-default-scope pos))
         (table (make-syntax-table (syntax-table))))
    (modify-syntax-entry quote-mark "\"" table)
    (save-excursion
      (save-restriction
        (narrow-to-region start stop)
        (with-syntax-table table
          (-when-let* ((state (parse-partial-sexp start pos))
                       ((begin . end) (hel--bounds-of-syntax-string-at pos state)))
            (when (eq quote-mark (char-after begin))
              (hel-surround-pair-create begin (1+ begin) (1- end) end))))))))

(defun hel--native-quote-at (pos)
  "Return the string pair that the buffer's syntax gives at POS."
  (-when-let ((begin . end) (hel--bounds-of-syntax-string-at pos))
    (hel-surround-pair-create begin (1+ begin) (1- end) end)))

(defun hel--quote-text-limits (pos string)
  "Return the bounds for looking for quotes as text at POS, or nil.
Use the comment, STRING bounds, or Org table at POS, in that order."
  (or (hel-bounds-of-comment-at pos)
      string
      (save-excursion
        (goto-char pos)
        (and (require 'org-table nil t)
             (org-at-table-p)
             (cons (org-table-begin) (org-table-end))))))

(defun hel--quote-pair-by-text (quote-mark pos limits)
  "Find a pair delimited by QUOTE-MARK at POS as a fallback.
Search for the quote marks literally within LIMITS. With no LIMITS, parse
with an alternate syntax table if QUOTE-MARK is not already a string quote."
  (if limits
      (let ((producer (hel-surround-text-pair-producer-create
                       :left (string quote-mark)
                       :right (string quote-mark))))
        (hel--delimiter-pair-at producer pos limits limits))
    (unless (eq (char-syntax quote-mark) ?\")
      (hel--quoted-pair-by-syntax quote-mark pos))))

(cl-defmethod hel-surround-pair-at ((producer hel-surround-string-producer) pos)
  (let ((quote-mark (hel-surround-string-producer-quote-mark producer))
        (pair (hel--native-quote-at pos)))
    (if (and pair
             (eq quote-mark (char-after (hel-surround-pair-open-begin pair))))
        pair
      (hel--quote-pair-by-text
       quote-mark pos (hel--quote-text-limits
                       pos (and pair (hel-surround-pair-outer-bounds pair)))))))

;;;; Strings of the syntax tree

(cl-defstruct (hel-surround-treesit-string-producer
               (:constructor hel-surround-treesit-string-producer-create (quote-mark))
               (:copier nil))
  "The producer of the strings that a tree-sitter query finds.
The text object query captures a string as `@string'. A string counts
for QUOTE-MARK when its opening delimiter contains QUOTE-MARK. A Python
\"\"\"text\"\"\" is one pair with three quotes on each side, and a prefix,
as in f\"text\", belongs to the opening delimiter."
  (quote-mark nil :documentation "The quote mark, a character."))

(defun hel-surround-treesit-string-source (quote-mark)
  "Return a tree-sitter string pair source for QUOTE-MARK.
The source applies only where the query finds such a string at the
position. Elsewhere, as in a comment, the next source of the key applies."
  (let ((producer (hel-surround-treesit-string-producer-create quote-mark)))
    (lambda (pos)
      (when (and (hel-treesit-text-objects-p pos)
                 (hel-surround-pair-at producer pos))
        producer))))

(cl-defmethod hel-surround-pair-at ((producer hel-surround-treesit-string-producer) pos)
  (let ((quote-mark (hel-surround-treesit-string-producer-quote-mark producer)))
    (-> (hel--treesit-string-pairs-at pos quote-mark)
        (hel--smallest-pair))))

(defun hel--treesit-string-pairs-at (pos &optional quote-mark)
  "Return the complete tree-sitter string pairs that contain the char at POS.
With QUOTE-MARK, keep only pairs whose opening delimiter contains it."
  (when (< pos (point-max))
    (->> (hel-treesit--capture-things 'string pos (1+ pos))
         (-keep (lambda (instance)
                  (hel--treesit-string-pair
                   (-first-item (hel-treesit--thing-nodes instance))
                   quote-mark)))
         (-filter (lambda (pair)
                    (hel-char-in-range-p pos (hel-surround-pair-outer-bounds pair)))))))

(defun hel--treesit-string-pair (node &optional quote-mark)
  "Return the string pair for NODE, or nil if its delimiters overlap.
If QUOTE-MARK is non-nil, its char must occur in the opening delimiter.
Use the first or last child when NODE has at least two children and that
child reaches the corresponding edge, preserving multi-char delimiters.
At either edge without such a child, use one character."
  (-let* (((begin . end) (hel-treesit-node-bounds node))
          (count (treesit-node-child-count node))
          (first (when (< 1 count) (treesit-node-child node 0)))
          (last  (when (< 1 count) (treesit-node-child node (1- count))))
          (open-end (if (and first (= begin (treesit-node-start first)))
                        (treesit-node-end first)
                      (1+ begin)))
          (close-begin (if (and last (= end (treesit-node-end last)))
                           (treesit-node-start last)
                         (1- end))))
    (when (and (<= open-end close-begin)
               (or (not quote-mark)
                   (string-search (string quote-mark)
                                  (buffer-substring-no-properties begin open-end))))
      (hel-surround-pair-create begin open-end close-begin end))))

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

;;;; The closest pair of several kinds

(cl-defstruct (hel-surround-any-producer
               (:constructor hel--surround-any-producer-create)
               (:copier nil))
  "The producer of the closest pair among pairs of several kinds.
The closest pair has the smallest outer bounds."
  (matches-at nil :documentation "\
A function of a position that returns the pair matches in source order.
See `hel--pair-matches-at'."))

(defun hel-surround-any-producer-create (producers)
  "Return a composite producer that asks PRODUCERS in order."
  (hel--surround-any-producer-create
   :matches-at (lambda (pos)
                 (-mapcat (lambda (producer)
                            (hel--pair-matches-at producer pos))
                          producers))))

(defun hel-surround-any-source (&rest sources)
  "Return a source of the closest pair that the producers of SOURCES find.
A source is a function of a position that returns a producer."
  (lambda (pos)
    (->> sources
         (-keep (lambda (source)
                  (funcall source pos)))
         (hel-surround-any-producer-create))))

(defun hel--smallest-pair (pairs)
  "Return the pair of PAIRS with the smallest outer bounds."
  (-some->> pairs
    (-min-by (-on #'> #'hel--pair-width))))

(defun hel--smallest-pair-match (matches)
  "Return the match with the smallest outer bounds, or nil for no matches.
When the widths are equal, the later match wins, so source order breaks ties.
Each match is a (PAIR . PRODUCER) pair. The search takes linear time in MATCHES."
  (-some->> matches
    (-min-by (-on #'> (-compose #'hel--pair-width
                                #'car)))))

(defun hel--pair-width (pair)
  "Return the number of chars in PAIR, including its delimiters."
  (- (hel-surround-pair-close-end pair)
     (hel-surround-pair-open-begin pair)))

(defun hel--pair-matches-at (producer pos)
  "Return the pair matches of PRODUCER at POS, in source order.
Each match is (PAIR . PRODUCER) so that its producer supplies its parent
and text bounds. A nil producer marks a pair with no parent of its own
and with all the text between its delimiters."
  (if (hel-surround-any-producer-p producer)
      (funcall (hel-surround-any-producer-matches-at producer) pos)
    (when-let* ((pair (hel-surround-pair-at producer pos)))
      (list (cons pair producer)))))

(defun hel--first-pair-holding (pair producer bounds project)
  "Return the first pair whose bounds from PROJECT properly contain BOUNDS.
Start at PAIR and walk its parents. PROJECT takes a pair and the
PRODUCER that found it."
  (cl-loop for candidate = pair then (hel-surround-pair-parent producer candidate)
           while candidate
           when (hel-range-strictly-inside-p
                 bounds (funcall project candidate producer))
           return candidate))

(defun hel--pair-match-holding (producer bounds &optional project)
  "Return the smallest pair properly containing BOUNDS and its producer.
Compare each candidate on the side given by PROJECT, or use its
outer bounds if PROJECT is nil. Start at the first char of BOUNDS."
  (let ((project (or project (lambda (pair _producer)
                               (hel-surround-pair-outer-bounds pair)))))
    (->> (hel--pair-matches-at producer (car bounds))
         (-keep (-lambda ((pair . member))
                  (when-let* ((holding (hel--first-pair-holding
                                        pair member bounds project)))
                    (cons holding member))))
         (hel--smallest-pair-match))))

(cl-defmethod hel-surround-pair-at ((producer hel-surround-any-producer) pos)
  (->> (hel--pair-matches-at producer pos)
       (hel--smallest-pair-match)
       (car)))

(cl-defmethod hel-surround-pair-parent ((producer hel-surround-any-producer) pair)
  (->> (hel--pair-match-holding producer (hel-surround-pair-outer-bounds pair))
       (car)))

;;;; Quotes of any kind

(defun hel--quote-pair-matches-at (pos)
  "Return the quote pair matches at POS in tree-sitter, native, and text order.
Omit a native or text pair that opens within a tree-sitter opening
delimiter or lies wholly in its closing delimiter, so the complete
tree-sitter string counts as one pair."
  (let* ((native (hel--native-quote-at pos))
         (treesit-pairs (when (hel-treesit-text-objects-p pos)
                          (hel--treesit-string-pairs-at pos)))
         (native-mark (when native
                        (char-after (hel-surround-pair-open-begin native))))
         (limits (hel--quote-text-limits
                  pos (-some-> (or native (hel--smallest-pair treesit-pairs))
                        (hel-surround-pair-outer-bounds))))
         (text (->> '(?\" ?' ?`)
                    (-keep (lambda (quote-mark)
                             (unless (or (eq quote-mark native-mark)
                                         (->> treesit-pairs
                                              (-some (lambda (pair)
                                                       (hel--quote-opens-with-p pair quote-mark)))))
                               (when-let* ((pair (hel--quote-pair-by-text quote-mark pos limits))
                                           ((not (hel--quote-shadowed-p pair treesit-pairs))))
                                 pair)))))))
    (->> (append treesit-pairs
                 (when (and native (not (hel--quote-shadowed-p native treesit-pairs)))
                   (list native))
                 text)
         (-map #'list))))

(defun hel--quote-opens-with-p (pair quote-mark)
  "Return non-nil if the opening delimiter of PAIR contains QUOTE-MARK."
  (->> (buffer-substring-no-properties (hel-surround-pair-open-begin pair)
                                       (hel-surround-pair-open-end pair))
       (string-search (string quote-mark))))

(defun hel--quote-shadowed-p (pair treesit-pairs)
  "Return non-nil if a tree-sitter string in TREESIT-PAIRS shadows PAIR.
The opening delimiter of a tree-sitter string may include a prefix or
several quote chars. Ignore a pair opening there, or one wholly inside
the closing delimiter, so it cannot hide the complete string."
  (let ((begin (hel-surround-pair-open-begin pair))
        (end (hel-surround-pair-close-end pair)))
    (->> treesit-pairs
         (-some (lambda (t-pair)
                  (or (<= (hel-surround-pair-open-begin t-pair) begin (1- (hel-surround-pair-open-end t-pair)))
                      (<= (hel-surround-pair-close-begin t-pair) begin end (hel-surround-pair-close-end t-pair))))))))

;;; The key table

(defvar-local hel-surround-alist
  `((?\( :delimiters ("(" . ")") :padding t
         :source ,(hel-surround-syntax-source ?\( ?\)))
    (?\) :delimiters ("(" . ")")
         :source ,(hel-surround-syntax-source ?\( ?\)))
    (?\[ :delimiters ("[" . "]") :padding t
         :source ,(hel-surround-syntax-source ?\[ ?\]))
    (?\] :delimiters ("[" . "]")
         :source ,(hel-surround-syntax-source ?\[ ?\]))
    (?{  :delimiters ("{" . "}") :padding t
         :source ,(hel-surround-syntax-source ?{ ?}))
    (?}  :delimiters ("{" . "}")
         :source ,(hel-surround-syntax-source ?{ ?}))
    (?<  :delimiters ("<" . ">") :padding t
         :source ,(hel-surround-syntax-source ?< ?>))
    (?>  :delimiters ("<" . ">")
         :source ,(hel-surround-syntax-source ?< ?>))
    (?b  :delimiters ("(" . ")")
         :source ,(-const 'hel--native-bracket))
    (?\" :source ,(list (hel-surround-treesit-string-source ?\")
                        (hel-surround-string-source ?\")))
    (?'  :source ,(list (hel-surround-treesit-string-source ?')
                        (hel-surround-string-source ?')))
    (?`  :source ,(list (hel-surround-treesit-string-source ?`)
                        (hel-surround-string-source ?`)))
    (?q  :delimiters ("\"" . "\"")
         :source ,(-const (hel--surround-any-producer-create
                           :matches-at #'hel--quote-pair-matches-at)))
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

(defun hel-surround-select-pair (char side count)
  "Select the pair of the key CHAR at the cursor, inner or around as SIDE says.
SIDE is `:inner' for what `mi' selects, and `:around' for what `ma'
selects. COUNT goes COUNT - 1 pairs further outward.

At a bare cursor, take the pair at the cursor character, see
`hel-surround-pair-at': on `(' that is the pair that this `(' opens.
With a longer selection, or with a selection that the previous command
of a chain made, as `hel-selection-history' records it, take the smallest
pair whose SIDE holds the selection and is larger, so a repeated `mi('
grows outward also from a pair text of one character. When continuing
a chain, keep whitespace in the current bounds so that the same quoted
text cannot count as a larger selection. When no pair on SIDE holds the
selection, take the pair at the cursor. This lets `ma\"'followed by `mi\"'
select the inside of the same string."
  (let* ((selection (hel-selection))
         (trimmed (hel-trimmed-selection selection))
         (head (-some-> trimmed (hel-selection-head)))
         (producer (or (if head
                           (hel-surround-pair-producer char head))
                       (user-error "No %c pair here" char))))
    (hel--sync-selection-history)
    (cl-flet ((side-bounds (pair producer)
                (if (eq side :inner)
                    (hel-surround-pair-text-bounds producer pair)
                  (hel-surround-pair-outer-bounds pair))))
      (let* ((before (hel--selection-entry))
             (bounds (cond (hel-selection-history
                            (hel-selection-bounds selection))
                           ((not (hel-bare-cursor-p selection))
                            (hel-selection-bounds trimmed))))
             (match (or (when bounds
                          (hel--pair-match-holding producer bounds #'side-bounds))
                        (->> (hel--pair-matches-at producer head)
                             (hel--smallest-pair-match)))))
        (when match
          (-let [(pair . producer) (hel--pair-match-outward producer match count)]
            (hel--select-step before (side-bounds pair producer) 1)))))))

(defun hel--pair-match-outward (producer match count)
  "Return MATCH after up to COUNT - 1 parent steps in PRODUCER."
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
