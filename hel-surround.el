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
;; delimiter and of the closing one. A *pair producer* finds the pairs of one or
;; more kinds of delimiter. The producer finds the smallest pair that contains
;; and enlarges a range. Querying the result's outer bounds walks outward.
;; The commands use this search to select a pair, walk outward with a count,
;; or delete or replace the delimiters.
;;
;; `hel-surround-alist' gives each key an independent rule for finding a pair
;; and for inserting its delimiters, and a rule for padding. `ms' wraps text
;; with `hel-surround-wrap', and `md' and `mr' change a pair with
;; `hel-surround-replace'.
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
  "The opening and closing delimiters around a stretch of text.
Each delimiter has a start and an end, so it may contain several chars.
For example, <b> and </b> are the delimiters of <b>text</b>."
  (open-begin  nil :documentation "The start of the opening delimiter.")
  (open-end    nil :documentation "The end of the opening delimiter.")
  (close-begin nil :documentation "The start of the closing delimiter.")
  (close-end   nil :documentation "The end of the closing delimiter."))

(defun hel-surround-pair-outer-bounds (pair)
  "Return the bounds of PAIR, including both delimiters.
PAIR is a `hel-surround-pair'. The result is a (BEGIN . END) pair."
  (cons (hel-surround-pair-open-begin pair)
        (hel-surround-pair-close-end pair)))

(defun hel-surround-pair-inner-bounds (pair)
  "Return the bounds of the text between PAIR's delimiters.
PAIR is a `hel-surround-pair'. The result is a (BEGIN . END) pair."
  (cons (hel-surround-pair-open-end pair)
        (hel-surround-pair-close-begin pair)))

(defun hel-surround-pair-padded (pair)
  "Return a copy of PAIR with inner whitespace included in its delimiters.
Include leading whitespace in the opening delimiter and trailing whitespace in
the closing delimiter. If only whitespace lies between the delimiters, include
all of it in the closing delimiter. This leaves the returned pair's inner
bounds empty.

PAIR is a `hel-surround-pair'."
  (-let (((begin . end) (or (-> (hel-surround-pair-inner-bounds pair)
                                (hel-trim-whitespace-from-range))
                            ;; empty range
                            (cons (hel-surround-pair-open-end pair)
                                  (hel-surround-pair-open-end pair)))))
    (hel-surround-pair-create (hel-surround-pair-open-begin pair)
                              begin end
                              (hel-surround-pair-close-end pair))))

(defun hel-surround-pair-text-bounds (pair)
  "Return the bounds of the text that `mi' selects inside PAIR.
Trim leading and trailing whitespace between the delimiters. If only whitespace
lies between them, return an empty range at the end of the opening delimiter.

PAIR is a `hel-surround-pair'."
  (->> (hel-surround-pair-padded pair)
       (hel-surround-pair-inner-bounds)))

;;; The pair producers

(cl-defgeneric hel-surround-pair-on (producer range)
  "Return the innermost delimiter pair enclosing all of RANGE, or nil.
The pair's outer bounds must contain RANGE and extend beyond at least one
of its edges. Querying a pair's outer bounds therefore finds the next larger
pair. An empty range belongs to a pair only before its closing delimiter's
end, so the position after a pair belongs only to a larger enclosing pair.

PRODUCER finds the pair. RANGE is a (BEGIN . END) pair of buffer positions.
The result is a `hel-surround-pair'.")

;;;; The producer based on raw text search

(cl-defstruct (hel-surround-raw-search-producer
               (:constructor hel-surround-raw-search-producer-create)
               (:copier nil))
  "Find surround pairs by searching for two strings or regexp patterns.
With distinct LEFT and RIGHT delimiters, BALANCED controls whether pairs nest.
When LEFT and RIGHT are equal, use the nearest match on each side of the
search position. A char on such a delimiter may have no pair."
  (left  nil :documentation "The opening delimiter, a string.")
  (right nil :documentation "The closing delimiter, a string.")
  (regexp nil :documentation "\
Whether LEFT and RIGHT are regexp patterns rather than literal strings.
The default nil searches for literal text. A non-nil value uses Emacs
regexps. Empty matches are rejected. Use non-overlapping patterns so
forward and backward searches agree on each delimiter's bounds.")
  (balanced nil :documentation "\
Whether distinct LEFT and RIGHT delimiters form nested pairs. With non-nil,
skip nested pairs to find the matching delimiter and allow outward selection
to find a parent pair. The default nil uses the nearest delimiter on each side.
Equal LEFT and RIGHT always use that nearest rule.")
  (limits #'hel--surround-default-limits :documentation "\
The function that supplies search bounds for a buffer position. It takes POS
and returns a (BEGIN . END) pair. The default uses the containing function in
programming modes, then the containing paragraph, then the accessible buffer.
A nil function or nil result searches the whole accessible buffer."))

(defun hel-surround-raw-search-source (left right &rest slots)
  "Return a source that searches for opening LEFT and closing RIGHT.
LEFT and RIGHT are strings, or regexp patterns when SLOTS includes
`:regexp t'. SLOTS supplies keyword arguments to
`hel-surround-raw-search-producer-create'.

The source takes a buffer position and returns the same producer at every
position. Use it as a `:source' in `hel-surround-alist'."
  (-const (apply #'hel-surround-raw-search-producer-create
                 :left left :right right slots)))

(defun hel--surround-default-limits (pos)
  "Return the bounds used by default for raw delimiter searches at POS.
In a programming mode, use the containing function if one is found.
Otherwise use the containing paragraph, or the accessible buffer if no
paragraph is found. The result is a (BEGIN . END) pair."
  (or (when (derived-mode-p 'prog-mode)
        (hel-bounds-of-thing-at 'function pos))
      (hel-bounds-of-thing-at 'paragraph pos)
      (cons (point-min) (point-max))))

(cl-defmethod hel-surround-pair-on ((producer hel-surround-raw-search-producer) range)
  (let* ((pos (car range))
         (left  (hel-surround-raw-search-producer-left producer))
         (right (hel-surround-raw-search-producer-right producer))
         (limits (-some-> (hel-surround-raw-search-producer-limits producer)
                   (funcall pos)))
         (regexp? (hel-surround-raw-search-producer-regexp producer))
         (balanced? (and (hel-surround-raw-search-producer-balanced producer)
                         (not (string-equal left right))))
         (pair
          (if (string-equal left right)
              (hel-search-surround-pair left right pos limits regexp? nil)
            (or (-when-let* (((open-begin . open-end)
                              (hel-match-bounds-at left pos limits regexp?))
                             ((close-begin . close-end)
                              (hel-surround-search-delimiter-bounds
                               left right open-end 1 limits regexp? balanced?)))
                  (hel-surround-pair-create open-begin open-end close-begin close-end))
                (-when-let* (((close-begin . close-end)
                              (hel-match-bounds-at right pos limits regexp?))
                             ((open-begin . open-end)
                              (hel-surround-search-delimiter-bounds
                               left right close-begin -1 limits regexp? balanced?)))
                  (hel-surround-pair-create open-begin open-end close-begin close-end))
                (hel-search-surround-pair left right pos limits regexp? balanced?)))))
    (while (and pair
                (not (hel--surround-pair-matches-p pair range)))
      (setq pair (if balanced?
                    (hel-search-surround-pair left right
                                              (hel-surround-pair-open-begin pair)
                                              limits regexp? t)
                  nil)))
    pair))

(defun hel-search-surround-pair (left right pos limits regexp? balanced?)
  "Return the delimiter pair with delimiters on either side of POS.
Return nil if either delimiter is missing. With BALANCED? non-nil, skip nested
pairs to find the matching delimiters.

LEFT and RIGHT are the opening and closing delimiter strings, or regexp
patterns when REGEXP? is non-nil. LIMITS is a (BEGIN . END) pair, or nil for
the accessible buffer."
  (-when-let* (((open-begin . open-end) (hel-surround-search-delimiter-bounds
                                         left right pos -1 limits regexp? balanced?))
               ((close-begin . close-end) (hel-surround-search-delimiter-bounds
                                           left right pos 1 limits regexp? balanced?)))
    (when (< pos close-end)
      (hel-surround-pair-create open-begin open-end close-begin close-end))))

(defun hel-surround-search-delimiter-bounds (left right pos dir limits regexp? balanced?)
  "Search for an opening or closing delimiter and return its bounds.
Search backward from POS for LEFT when DIR is -1, or forward for RIGHT
when DIR is 1. With BALANCED? non-nil, skip nested pairs to find the
matching delimiter. Otherwise return the nearest delimiter in that direction.
Return a (BEGIN . END) pair, or nil if no delimiter is found.
Preserve point. The search may change match data.

LEFT and RIGHT are the opening and closing delimiter strings, or regexp
patterns when REGEXP? is non-nil. LIMITS is a (BEGIN . END) pair, or nil for
the accessible buffer."
  (let* ((backward? (< dir 0))
         (target (if backward? left right))
         (limit (if backward? (car limits) (cdr limits))))
    (save-excursion
      (goto-char pos)
      (if balanced?
          (let ((nesting (if backward? right left))
                (level 1))
            (cl-loop for start = (point)
                     for target-bounds = (hel--surround-search target dir limit regexp?)
                     while target-bounds
                     for target-pos = (point)
                     do (goto-char start)
                     (if (and (hel--surround-search nesting dir target-pos regexp?)
                              (< (hel-distance start (point))
                                 (hel-distance start target-pos)))
                         (cl-incf level)
                       (goto-char target-pos)
                       (cl-decf level))
                     when (zerop level) return target-bounds))
        (hel--surround-search target dir limit regexp?)))))

(defun hel--surround-search (string dir limit regexp?)
  "Find the next non-empty match of STRING and return its bounds.
Search from point forward when DIR is 1, or backward when DIR is -1.
Move point past the match in that direction. Return nil if the search
fails or finds an empty match.

LIMIT is the furthest position to search, or nil for the accessible buffer
edge. When REGEXP? is non-nil, STRING is a regexp pattern; otherwise it is
literal text. The result is a (BEGIN . END) pair."
  (when (and (or (null limit)
                 (< 0 (* dir (- limit (point)))))
             (if regexp?
                 (re-search-forward string limit t dir)
               (search-forward string limit t dir)))
    (when (< (match-beginning 0) (match-end 0))
      (cons (match-beginning 0) (match-end 0)))))

(defun hel-match-bounds-at (string pos &optional limits regexp?)
  "Return the bounds of a STRING match containing the char at POS, or nil.
STRING is literal text, or a regexp pattern when REGEXP? is non-nil.
The result is a (BEGIN . END) pair; empty matches are rejected.
LIMITS is a (BEGIN . END) pair within which the whole match must fit,
or nil for the accessible buffer.

When REGEXP? is non-nil this function modifies the match data that
`match-beginning', `match-end' and `match-data' access."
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
              (let (range)
                (catch 'match
                  (while (and (setq range (hel--surround-search string 1 end t))
                              (<= (car range) pos))
                    (when (< pos (cdr range))
                      (throw 'match range))))))
          (let ((len (length string)))
            (->> (number-sequence (max begin (1+ (- pos len)))
                                  pos)
                 (-some (lambda (start)
                          (when (and (<= (+ start len) end)
                                     (string-equal
                                      (buffer-substring-no-properties start (+ start len))
                                      string))
                            (cons start (+ start len))))))))))))

;;;; Syntax-aware producers

(defconst hel--surround-asymmetric-delimiter-pairs
  '((?\( . ?\)) (?\[ . ?\]) (?{ . ?})
    (?“ . ?”) (?‘ . ?’) (?« . ?») (?「 . ?」) (?（ . ?）))
  "Asymmetric delimiter pairs that nest in prose, strings and comments.
Each entry is an (OPEN . CLOSE) char pair.")

(defconst hel--surround-quote-delimiter-pairs
  '((?\" . ?\") (?' . ?') (?` . ?`) (?“ . ?”) (?‘ . ?’) (?« . ?») (?「 . ?」))
  "Quotation delimiter pairs accepted by quotation search.
Each entry is an (OPEN . CLOSE) char pair.")

(defconst hel--surround-quote-char-regexp
  (regexp-opt (->> hel--surround-quote-delimiter-pairs
                   (-mapcat (-lambda ((open . close))
                              (list (string open) (string close))))))
  "Regexp matching one quote char from `hel--surround-quote-delimiter-pairs'.")

(defun hel--surround-syntax-table (delimiter-pairs)
  "Return a syntax table for matching nested brackets and quotations.
DELIMITER-PAIRS is a list of (OPEN . CLOSE) char pairs, such as ((?\\( . ?\\))).
Register each delimiter pair as opening and closing parentheses. Give every
other char punctuation syntax, so ASCII quotes and backslashes cannot hide
brackets inside quotations."
  (let ((table (make-char-table 'syntax-table (string-to-syntax "."))))
    (-each delimiter-pairs
      (-lambda ((open . close))
        (modify-syntax-entry open (format "(%c" close) table)
        (modify-syntax-entry close (format ")%c" open) table)))
    table))

(defconst hel--surround-text-syntax-table
  (hel--surround-syntax-table hel--surround-asymmetric-delimiter-pairs)
  "Syntax table for nested brackets and quotations in text.
It gives `hel--surround-asymmetric-delimiter-pairs' parenthesis syntax and every
other char punctuation syntax. Treat this shared table as read-only.")

(defun hel-surround-asymmetric-source (open close)
  "Return a source for nested pairs with distinct opening and closing chars.
With OPEN and CLOSE supplied, find that delimiter pair in prose, strings
and comments. Brackets also match in code. Other delimiter pairs still
participate in nesting.

With both arguments nil or omitted, find brackets defined by the mode.
Use tree-sitter where a parser is available and bounded syntax parsing
otherwise. General angle-bracket matching requires a syntax-tree node
enclosed by < >, or HTML/XML markup. Explicit OPEN and CLOSE can request
< > in any context.

The source takes a buffer position and returns a surround producer.
OPEN and CLOSE are chars."
  (let* ((delimiter-pair (cons open close))
         (quotation? (assq open hel--surround-quote-delimiter-pairs))
         (table (if (member delimiter-pair hel--surround-asymmetric-delimiter-pairs)
                    hel--surround-text-syntax-table
                  ;; else
                  (hel--surround-syntax-table
                   (cons delimiter-pair
                         hel--surround-asymmetric-delimiter-pairs))))
         (delimiter-pairs (list delimiter-pair)))
    (lambda (pos)
      (let ((text-producer (hel-surround-syntax-asymmetric-producer-create
                            :delimiter-pairs delimiter-pairs
                            :syntax-table table
                            :limits (hel--surround-text-limits pos))))
        (if quotation?
            text-producer
          ;; else
          (hel-surround-or-producer-create
           text-producer
           (hel-surround-code-source pos delimiter-pairs)))))))

(defun hel-surround-code-source (pos &optional delimiter-pairs)
  "Return a producer that finds code brackets around POS.
Use tree-sitter when a parser covers POS, or syntax-table parsing otherwise.
An explicit < > request uses syntax-table parsing so it also works where the
parser treats these chars as operators.

DELIMITER-PAIRS is a list of (OPEN . CLOSE) char pairs to accept, or nil for all
brackets supported by the chosen producer."
  (if (and (hel-treesit-active-p)
           (treesit-language-at pos)
           (not (equal delimiter-pairs '((?< . ?>)))))
      (hel-surround-treesit-producer-create delimiter-pairs)
    ;; else
    (hel-surround-syntax-asymmetric-producer-create
     :delimiter-pairs delimiter-pairs
     :syntax-table (hel--surround-code-syntax-table delimiter-pairs)
     :limits (hel--surround-code-limits pos))))

(defun hel--surround-code-syntax-table (delimiter-pairs)
  "Return a syntax table for matching the requested code brackets.
Register each pair in DELIMITER-PAIRS when either char lacks opening or
closing bracket syntax. Keep the mode's string, comment and escape syntax.

Treat < and > as punctuation outside HTML/XML modes unless DELIMITER-PAIRS
contains (?< . ?>), because syntax-table entries alone cannot distinguish
angle brackets from comparison operators.

DELIMITER-PAIRS is a list of (OPEN . CLOSE) char pairs, or nil."
  (let ((table (copy-syntax-table (syntax-table))))
    (unless (or (member '(?< . ?>) delimiter-pairs)
                (derived-mode-p 'sgml-mode 'nxml-mode))
      (modify-syntax-entry ?< "." table)
      (modify-syntax-entry ?> "." table))
    (-each delimiter-pairs
      (-lambda ((open . close))
        (unless (and (eq (char-syntax open) ?\()
                     (eq (char-syntax close) ?\)))
          (modify-syntax-entry open (format "(%c" close) table)
          (modify-syntax-entry close (format ")%c" open) table))))
    table))

(defun hel--surround-escaped-char-p (pos)
  "Return non-nil if the char at POS is escaped according to the mode's syntax.
Count consecutive preceding chars with escape or character-quote syntax.
An odd count escapes the char; an even count leaves it unescaped."
  (save-excursion
    (goto-char pos)
    (let ((count 0))
      (while (and (< (point-min) (point))
                  (memq (syntax-class (syntax-after (1- (point))))
                        '(9 10)))
        (backward-char)
        (cl-incf count))
      (cl-oddp count))))

(defun hel--surround-compatible-brackets-p (open-begin close-begin)
  "Return non-nil if both brackets name each other as their matching char.
OPEN-BEGIN and CLOSE-BEGIN are the positions of the opening and closing chars.
Both positions must have bracket syntax. Reciprocal mates distinguish a matching
pair from unrelated brackets at the same nesting depth."
  (and (eq (cdr (syntax-after open-begin)) (char-after close-begin))
       (eq (cdr (syntax-after close-begin)) (char-after open-begin))))

(defun hel--surround-pair-matches-delimiter-pairs-p (pair delimiter-pairs)
  "Return non-nil if PAIR's delimiters match one of DELIMITER-PAIRS.
DELIMITER-PAIRS is a list of (OPEN . CLOSE) char pairs. A nil list accepts all."
  (or (not delimiter-pairs)
      (member (cons (char-after (hel-surround-pair-open-begin pair))
                    (char-after (hel-surround-pair-close-begin pair)))
              delimiter-pairs)))

(defun hel--surround-pair-matches-p (pair range &optional delimiter-pairs)
  "Return non-nil if PAIR encloses RANGE and matches DELIMITER-PAIRS.
The pair's outer bounds must contain RANGE and extend beyond at least
one edge. An empty range must lie before the closing delimiter's end.

PAIR is a `hel-surround-pair'. RANGE is a (BEGIN . END) pair.
DELIMITER-PAIRS is a list of (OPEN . CLOSE) char pairs, or nil to
accept all."
  (let ((bounds (hel-surround-pair-outer-bounds pair)))
    (and (< (car range) (cdr range)) ; RANGE is not empty
         (hel-range-strictly-inside-p range bounds)
         (hel--surround-pair-matches-delimiter-pairs-p pair delimiter-pairs))))

(defun hel--surround-text-limits (pos)
  "Return the bounds within which to match brackets and quotes as text at POS.
In a programming mode, return the containing string's contents or the
containing comment. Return nil on a string delimiter or outside strings
and comments. In other modes, use the paragraph scope described by
`hel--surround-paragraph-limits'. The result is a (BEGIN . END) pair."
  (if (derived-mode-p 'prog-mode)
      (if-let* ((pair (hel--surround-string-at pos)))
          (let ((inner (hel-surround-pair-inner-bounds pair)))
            (when (hel-char-in-range-p pos inner)
              inner))
        (hel-bounds-of-thing-at 'comment pos))
    (hel--surround-paragraph-limits pos)))

(defun hel--surround-code-limits (pos)
  "Return the bounds within which to search for code brackets at POS.
In a programming mode, use the containing function if one is found. Otherwise
use the containing paragraph, or the paragraphs on either side when POS is on
a blank line. Return a (BEGIN . END) pair."
  (or (when (derived-mode-p 'prog-mode)
        (hel-bounds-of-thing-at 'function pos))
      (hel--surround-paragraph-limits pos)))

(defun hel--surround-paragraph-limits (pos)
  "Return the paragraph bounds used to limit surround searches at POS.
Use the containing paragraph, or the immediately preceding and following
paragraphs when POS is in a gap. Find paragraphs through the paragraph thing
so every scope uses the same definition. At a buffer edge, include the gap
up to that edge. The result is a (BEGIN . END) pair."
  (let ((producer (hel-find-thing-producer 'paragraph pos)))
    (if-let* ((paragraph (hel-thing-at 'paragraph producer pos)))
        (hel-thing-bounds paragraph)
      (cons (or (-some-> (hel-thing-next 'paragraph producer pos -1)
                  (hel-thing-begin))
                (point-min))
            (or (-some-> (hel-thing-next 'paragraph producer pos 1)
                  (hel-thing-end))
                (point-max))))))

(defun hel--surround-string-at (pos)
  "Return the delimiters of the string containing the char at POS.
The result is a `hel-surround-pair', or nil if no string delimiters are found.
Include string prefixes and all delimiter chars supplied by the string lookup.
For example, the opening delimiter of f\"text\" is f\", and each delimiter of
\"\"\"text\"\"\" consists of three quotes."
  (-some->> (hel-find-thing-at 'string pos)
    (hel-string-delimiter-bounds)
    (apply #'hel-surround-pair-create)))

(defun hel-surround-any-quote-source (pos)
  "Return a producer that finds quotations and their enclosing strings.
Combine ASCII and asymmetric quotation matching with string lookup. Accept
strings whose delimiters contain supported quote chars."
  (hel-surround-or-producer-create
   (hel--surround-string-producer-create nil)
   (hel--surround-symmetric-producer-create ?\")
   (hel--surround-symmetric-producer-create ?')
   (hel--surround-symmetric-producer-create ?`)
   (hel-surround-syntax-asymmetric-producer-create
    :delimiter-pairs '((?“ . ?”) (?‘ . ?’) (?« . ?») (?「 . ?」))
    :syntax-table hel--surround-text-syntax-table
    :limits (hel--surround-text-limits pos))))

(defun hel-surround-closest-source (pos)
  "Return a producer of the innermost bracket pair, quotation or string at POS.
Combine text matching with string lookup and the applicable code bracket
producer. POS determines which code parser can be used."
  (->> (list (hel--surround-string-producer-create nil t)
             (hel-surround-syntax-asymmetric-producer-create
              :syntax-table hel--surround-text-syntax-table
              :limits (hel--surround-text-limits pos))
             (hel--surround-symmetric-producer-create ?\")
             (hel--surround-symmetric-producer-create ?')
             (hel--surround-symmetric-producer-create ?`)
             (if (derived-mode-p 'prog-mode 'sgml-mode 'nxml-mode)
                 (hel-surround-code-source pos)))
       (delq nil)
       (apply #'hel-surround-or-producer-create)))

;;;;; Tree-sitter based producer

(cl-defstruct (hel-surround-treesit-producer
               (:constructor hel-surround-treesit-producer-create (delimiter-pairs))
               (:copier nil))
  "Find bracket pairs from the syntax tree around the search position.
Read a node's first and last tokens when they form a bracket pair.
When brackets cover only part of a node, match its direct delimiter-token
children. Search the node at the position and then its ancestors."
  (delimiter-pairs nil :documentation "\
The delimiter pairs that may be returned, as (OPEN . CLOSE) char pairs.
When nil accepts all mode-defined brackets and angle brackets."))

(cl-defmethod hel-surround-pair-on ((producer hel-surround-treesit-producer) range)
  (let ((delimiter-pairs (hel-surround-treesit-producer-delimiter-pairs producer))
        (pos (car range)))
    (when (< pos (point-max))
      (let ((node (treesit-node-on pos (1+ pos)))
            (string-pair (hel--surround-string-at pos))
            result)
        (while (and node (not result))
          (unless (if string-pair
                      (<= (hel-surround-pair-open-begin string-pair)
                          (treesit-node-start node)
                          (treesit-node-end node)
                          (hel-surround-pair-close-end string-pair)))
            (setq result (hel--surround-treesit-node-pair node range delimiter-pairs)))
          (setq node (treesit-node-parent node)))
        result))))

(defun hel--surround-treesit-node-pair (node range delimiter-pairs)
  "Return NODE's innermost bracket pair enclosing all of RANGE.
Use NODE's boundary tokens when they form a bracket pair. Otherwise match
brackets among its direct children, as for a C for statement's parentheses.

DELIMITER-PAIRS is a list of (OPEN . CLOSE) char pairs, or nil for all.
RANGE is a (BEGIN . END) pair. The pair's outer bounds must extend beyond at
least one edge of RANGE. Return nil if none qualifies."
  (if-let* ((pair (hel--surround-treesit-boundary-pair node)))
      (when (hel--surround-pair-matches-p pair range delimiter-pairs)
        pair)
    (hel--surround-treesit-child-pair
     (treesit-node-children node) range delimiter-pairs)))

(defun hel--surround-treesit-boundary-pair (node)
  "Return the bracket pair formed by NODE's first and last tokens, or nil.
Accept mode-defined bracket pairs and < >. The node groups the angle tokens
as delimiters, distinguishing them from comparison operators."
  (-when-let* ((first (treesit-node-child node 0))
               (last (treesit-node-child node -1))
               ((open-begin . open-end) (hel--surround-treesit-token-bounds first))
               ((close-begin . close-end) (hel--surround-treesit-token-bounds last)))
    (when (or (and (eq (char-after open-begin) ?<)
                   (eq (char-after close-begin) ?>))
              (and (= (syntax-class (syntax-after open-begin)) 4)
                   (= (syntax-class (syntax-after close-begin)) 5)
                   (eq (cdr (syntax-after open-begin))
                       (char-after close-begin))))
      (hel-surround-pair-create open-begin open-end close-begin close-end))))

(defun hel--surround-treesit-child-pair (children range delimiter-pairs)
  "Return the innermost bracket pair among CHILDREN enclosing all of RANGE.
Match mode-defined bracket tokens that are direct children of one node.
Skip angle brackets: they must enclose a whole node to qualify as delimiters.

DELIMITER-PAIRS is a list of (OPEN . CLOSE) char pairs, or nil to accept all.
RANGE is a (BEGIN . END) pair. The pair's outer bounds must extend beyond at
least one edge of RANGE. Return nil if no pair qualifies."
  (let (stack result)
    (cl-loop for child in children
             until result
             do (-when-let* (((begin . end) (hel--surround-treesit-token-bounds child))
                             (char (char-after begin))
                             (syntax-descriptor (syntax-after begin)))
                  (when (and (not (memq char '(?< ?>)))
                             (memq (syntax-class syntax-descriptor) '(4 5)))
                    (cond ((= (syntax-class syntax-descriptor) 4)
                           (push (cons (cdr syntax-descriptor) begin) stack))
                          ((not (and stack (eq char (caar stack))))
                           (setq stack nil))
                          (t
                           (let* ((open (cdr (pop stack)))
                                  (pair (hel-surround-pair-create open (1+ open) begin end)))
                             (when (hel--surround-pair-matches-p pair range delimiter-pairs)
                               (setq result pair)))))))
             finally return result)))

(defun hel--surround-treesit-token-bounds (node)
  "Return the bounds of the single char that NODE can supply as a delimiter.
Accept a one-char unnamed token, or the angle bracket from an HTML </ or />
token. Return nil for other tokens, missing tokens and tokens outside the
accessible buffer."
  (let ((begin (treesit-node-start node))
        (end (treesit-node-end node)))
    (when (and (<= (point-min) begin end (point-max))
               (not (treesit-node-check node 'named))
               (not (treesit-node-check node 'missing)))
      (cond ((= (1+ begin) end)
             (cons begin end))
            ((equal "</" (treesit-node-type node))
             (cons begin (1+ begin)))
            ((equal "/>" (treesit-node-type node))
             (cons (1- end) end))))))

;;;;; Syntax table based producer for asymmetric delimiter pairs

(cl-defstruct (hel-surround-syntax-asymmetric-producer
               (:constructor hel-surround-syntax-asymmetric-producer-create)
               (:copier nil))
  "Find nested brackets and quotations with distinct opening and closing chars.
All delimiter pairs in SYNTAX-TABLE nest together, so a bracket inside
curly quotes can be found without ignoring the surrounding quotation."
  (limits nil :documentation "\
The (BEGIN . END) bounds within which both delimiters must lie.
A nil value allows no matches. Searches also respect the accessible buffer,
so narrowing can further restrict these bounds.")
  (syntax-table nil :documentation "\
The syntax table used to parse brackets, strings, comments and escapes.
A nil value uses the buffer's syntax table. Each bracket pair must name
both chars as matching opening and closing parentheses.")
  (delimiter-pairs nil :documentation "\
The delimiter pairs that may be returned, as (OPEN . CLOSE) char pairs.
The default nil accepts all. Other delimiter pairs in the syntax table still
participate in nesting. For example, when accepting only round brackets,
square brackets still nest with them."))

(cl-defmethod hel-surround-pair-on ((producer hel-surround-syntax-asymmetric-producer) range)
  "Parse nested brackets within PRODUCER's search limits.
Each bracket must name the other as its matching char."
  (when-let* ((limits (hel-surround-syntax-asymmetric-producer-limits producer))
              (table (or (hel-surround-syntax-asymmetric-producer-syntax-table producer)
                         (syntax-table)))
              (begin (max (car limits) (point-min)))
              (limit (min (cdr limits) (point-max)))
              (pos (car range))
              (end (cdr range))
              ((<= begin pos end limit)))
    (save-excursion
      (save-restriction
        (narrow-to-region begin limit)
        (with-syntax-table table
          (let ((delimiter-pairs (hel-surround-syntax-asymmetric-producer-delimiter-pairs producer))
                (state (parse-partial-sexp (point-min) pos))
                result)
            (when (and (< pos (point-max))
                       (= 4 (syntax-class (syntax-after pos)))
                       (not (or (nth 3 state) (nth 4 state) (nth 5 state))))
              (setq state (parse-partial-sexp pos (1+ pos) nil nil state)))
            (while (and (nth 1 state)
                        (< (point) (point-max))
                        (not result))
              (let ((open (nth 1 state))
                    (depth (1- (nth 0 state))))
                (setq state (parse-partial-sexp (point) (point-max) depth nil state))
                (when (and (= depth (nth 0 state))
                           (< pos (point))
                           (<= end (point))
                           (or (< open pos)
                               (< end (point)))
                           (hel--surround-compatible-brackets-p open (1- (point)))
                           (or (not delimiter-pairs)
                               (member (cons (char-after open)
                                             (char-before))
                                       delimiter-pairs)))
                  (setq result (hel-surround-pair-create
                                open (1+ open) (1- (point)) (point))))))
            result))))))

;;;;; The producer for symmetric delimiter pairs

(cl-defstruct (hel--surround-symmetric-producer
               (:constructor hel--surround-symmetric-producer-create (quote-char))
               (:copier nil))
  "Find quotations that open and close with the same quote char.
Pair successive occurrences from the start of the search scope.
Ignore apostrophes between word chars, so they do not open or close quotations."
  (quote-char nil :documentation "The char that opens and closes each quotation."))

(defun hel-surround-symmetric-source (quote-char)
  "Return a source for quotations that open and close with QUOTE-CHAR.
Pair successive occurrences within a paragraph, comment or string's contents.
Ignore apostrophes within words. Inside a string, include an escaping backslash
in a quotation delimiter.

Also recognize strings delimited by QUOTE-CHAR. When the language's string
lookup includes prefixes or raw-string tags in their delimiters, keep those
chars too, such as f\" and \" in f\"text\".

QUOTE-CHAR is a char. The source takes a buffer position and returns
a surround producer."
  (-const (hel-surround-or-producer-create
           (hel--surround-string-producer-create quote-char)
           (hel--surround-symmetric-producer-create quote-char))))

(cl-defmethod hel-surround-pair-on ((producer hel--surround-symmetric-producer) range)
  (let ((quote-char (hel--surround-symmetric-producer-quote-char producer))
        (pos (car range)))
    (if (derived-mode-p 'prog-mode)
        (if-let* ((string (hel--surround-string-at pos)))
            (let ((contents (hel-surround-pair-inner-bounds string)))
              (when (hel-char-in-range-p pos contents)
                (hel--scan-symmetric-pair contents range quote-char t)))
          (if-let* ((comment (hel-bounds-of-thing-at 'comment pos)))
              (hel--scan-symmetric-pair comment range quote-char)
            (unless (eq (char-syntax quote-char) ?\")
              (hel--scan-symmetric-pair (hel--surround-code-limits pos)
                                        range quote-char nil t))))
      ;; else
      (hel--scan-symmetric-pair (hel--surround-paragraph-limits pos)
                                range quote-char))))

(defun hel--scan-symmetric-pair (limits range quote-char &optional include-escape? code-scope?)
  "Return the quotation enclosing all of RANGE, or nil.
The quotation's outer bounds must extend beyond at least one edge of RANGE.
Pair successive QUOTE-CHAR occurrences from the start of LIMITS, so the gap
between two completed quotations is not itself quoted. Ignore apostrophes
between word chars.

With INCLUDE-ESCAPE? non-nil, include a preceding escaping backslash in
each delimiter.

With CODE-SCOPE? non-nil, skip strings, comments and escaped quote chars.

RANGE and LIMITS are (BEGIN . END) pairs."
  (save-excursion
    (let ((quote-mark (string quote-char))
          open-bounds result)
      (goto-char (car limits))
      (while (and (not result)
                  (search-forward quote-mark (cdr limits) t))
        (let* ((end (point))
               (text-bounds (if code-scope?
                                (or (hel-bounds-of-thing-at 'string (1- end))
                                    (hel-bounds-of-thing-at 'comment (1- end))))))
          (cond (text-bounds
                 (setq open-bounds nil)
                 (goto-char (min (cdr text-bounds)
                                 (cdr limits))))
                ((not (or (hel--word-apostrophe-p quote-char (1- end) limits)
                          (and code-scope?
                               (hel--surround-escaped-char-p (1- end)))))
                 (let ((begin (hel--quotation-delimiter-begin end (car limits)
                                                              include-escape?)))
                   (if open-bounds
                       (let ((pair (hel-surround-pair-create (car open-bounds)
                                                             (cdr open-bounds)
                                                             begin end)))
                         (when (hel--surround-pair-matches-p pair range)
                           (setq result pair))
                         (setq open-bounds nil))
                     (setq open-bounds (cons begin end))))))))
      result)))

(defun hel--word-apostrophe-p (quote-char pos bounds)
  "Return non-nil if QUOTE-CHAR at POS is an apostrophe between two word chars.
Accept straight and curly apostrophes only. Both neighbors must lie within
BOUNDS, a (BEGIN . END) pair, and have word syntax in the current syntax table."
  (and (memq quote-char '(?' ?’))
       (< (car bounds) pos (1- (cdr bounds)))
       (eq (char-syntax (char-before pos)) ?w)
       (eq (char-syntax (char-after (1+ pos))) ?w)))

(defun hel--quotation-delimiter-begin (end limit include-escape?)
  "Return the start of the quote delimiter ending at END.
The quote char is immediately before END. With INCLUDE-ESCAPE? non-nil,
include its preceding backslash when an odd run of backslashes escapes that
quote char. LIMIT is the earliest position that run may reach."
  (let ((begin (1- end)))
    (if (and include-escape? (eq (char-before begin) ?\\)
             (save-excursion
               (goto-char begin)
               (cl-oddp (skip-chars-backward "\\\\" limit))))
        (1- begin)
      begin)))

;;;;; Producer for strings

(cl-defstruct (hel--surround-string-producer
               (:constructor hel--surround-string-producer-create
                             (&optional quote-char any-string))
               (:copier nil))
  "Find surround pairs formed by string literals.
Use the string's opening and closing delimiters, including prefixes and
raw-string tags supplied by the language's string lookup. For example, the
opening delimiter of f\"text\" is f\", not just its quote char."
  (quote-char nil :documentation "\
The opening quote char required in the string's delimiter The default nil
accepts any pair in `hel--surround-quote-delimiter-pairs'. ANY-STRING, when
non-nil, bypasses this filter.")
  (any-string nil :documentation "\
Whether to accept strings regardless of their delimiters or major mode. With
non-nil, ignore QUOTE-CHAR and accept any string found by string lookup,
including strings delimited by syntax properties in text modes. The default
nil accepts only strings in modes derived from `prog-mode' whose delimiters
pass the QUOTE-CHAR filter."))

(cl-defmethod hel-surround-pair-on ((producer hel--surround-string-producer) range)
  (let ((any-string? (hel--surround-string-producer-any-string producer)))
    (when (or any-string? (derived-mode-p 'prog-mode))
      (when-let* ((pair (hel--surround-string-at (car range)))
                  ((hel--surround-pair-matches-p pair range))
                  ((or any-string?
                       (hel--surround-string-quote-char-p
                        pair (hel--surround-string-producer-quote-char producer)))))
        pair))))

(defun hel--surround-string-quote-char-p (string-pair quote-char)
  "Return non-nil if STRING-PAIR uses the requested QUOTE-CHAR.
Inspect the opening and closing delimiters, including any prefixes or
raw-string tags. The first supported quote char in the opening delimiter
must have its matching quote char in the closing delimiter.

STRING-PAIR is a `hel-surround-pair'. QUOTE-CHAR is the opening quote
char to accept, or nil to accept any of `hel--surround-quote-delimiter-pairs'."
  (save-excursion
    (goto-char (hel-surround-pair-open-begin string-pair))
    (when-let* (((hel--surround-search hel--surround-quote-char-regexp 1
                                       (hel-surround-pair-open-end string-pair) t))
                (open (char-before))
                (close (alist-get open hel--surround-quote-delimiter-pairs))
                ((or (not quote-char)
                     (eq quote-char open))))
      (goto-char (hel-surround-pair-close-begin string-pair))
      (hel--surround-search (char-to-string close) 1
                            (hel-surround-pair-close-end string-pair) nil))))

;;;; Producer for HTML tags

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
  "Read an HTML tag and return the cons cell (OPENING . CLOSING).
The input is a tag name with optional attributes, such as `div class=\"box\"'."
  (let* ((input (string-trim (read-string prompt)))
         (tag (car (split-string input))))
    (unless tag
      (user-error "Empty tag name"))
    (cons (concat "<" input ">")
          (concat "</" tag ">"))))

(defun hel--tag-regexps (tag)
  "Return the regexps of the opening and the closing TAG, as a cons.
An empty TAG matches any tag."
  (if (string-empty-p tag)
      (cons "<[[:alpha:]]\\(?:[^<>]*[^/<>]\\)?>"
            "</[^<>]+>")
    (cons (concat "<"  (regexp-quote tag) "\\(?:[[:space:]]\\(?:[^<>]*[^/<>]\\)?\\)?>")
          (concat "</" (regexp-quote tag) "[[:space:]]*>"))))

(cl-defmethod hel-surround-pair-on ((producer hel-surround-tag-producer) range)
  (save-excursion
    (-let ((pos (car range))
           ((open . close) (hel--tag-regexps (hel-surround-tag-producer-name producer))))
      (goto-char pos)
      (unless (eq (char-after) ?<)
        (skip-chars-backward "^<>")
        (when (eq (char-before) ?<)
          (backward-char)))
      ;; An HTML mode can treat each tag as a defun, so search without limits.
      ;; Search from the end of an opening tag or the start of a closing
      ;; tag so every tag char belongs to the pair around it.
      (let ((pair (or (when-let* ((inner-pos (cond ((and (looking-at open)
                                                         (< pos (match-end 0)))
                                                    (match-end 0))
                                                   ((and (looking-at close)
                                                         (< pos (match-end 0)))
                                                    (point)))))
                        (hel-search-surround-pair open close inner-pos nil t t))
                      (hel-search-surround-pair open close pos nil t t))))
        (while (and pair
                    (not (hel--surround-pair-matches-p pair range)))
          (setq pair (hel-search-surround-pair open close
                                               (hel-surround-pair-open-begin pair)
                                               nil t t)))
        pair))))

;;;; Custom function based producer

(cl-defstruct (hel-surround-function-producer
               (:constructor hel-surround-function-producer-create (fun))
               (:copier nil))
  "Find surround pairs with a caller-supplied function.
The function supplies the two delimiter spans around point."
  (fun nil :documentation "\
A function of no arguments that returns the list of the four positions of the
pair around point: (OPEN-BEGIN OPEN-END CLOSE-BEGIN CLOSE-END), or nil."))

(defun hel-surround-function-source (fun)
  "Return a source that finds surround pairs with function FUN.
FUN takes no arguments and returns (OPEN-BEGIN OPEN-END CLOSE-BEGIN CLOSE-END),
or nil if no pair surrounds point. Each delimiter's start and end are buffer
positions.

The source takes a buffer position and returns the same
`hel-surround-function-producer' at every position."
  (-const (hel-surround-function-producer-create fun)))

(cl-defmethod hel-surround-pair-on ((producer hel-surround-function-producer) range)
  (save-excursion
    (goto-char (car range))
    (when-let* ((bounds (funcall (hel-surround-function-producer-fun producer)))
                (pair (apply #'hel-surround-pair-create bounds))
                ((hel--surround-pair-matches-p pair range)))
      pair)))

;;;; Producer wrapper for list of producers

(cl-defstruct (hel-surround-or-producer
               (:constructor hel-surround-or-producer-create (&rest producers))
               ;; BUG: Emacs 31's constructor compiler macro treats the rest
               ;;   arguments as a function call rather than a list.
               (:noinline t)
               (:copier nil))
  "Find the smallest surround pair among several producers.
Compare candidates by their widths including delimiters. For equal widths,
prefer the later member, so list order decides between duplicate matches."
  (producers nil :documentation "The surround producers whose pairs compete."))

(cl-defmethod hel-surround-pair-on ((producer hel-surround-or-producer) range)
  (-some->> (hel-surround-or-producer-producers producer)
    (-map (lambda (producer)
            (hel-surround-pair-on producer range)))
    (delq nil)
    (-min-by (-on #'> (-compose #'hel-range-length
                                #'hel-surround-pair-outer-bounds)))))

;;; The key table

(defvar-local hel-surround-alist
  `((?\( :source ,(hel-surround-asymmetric-source ?\( ?\))
         :delimiters ("(" . ")") :padding t)
    (?\) :source ,(hel-surround-asymmetric-source ?\( ?\))
         :delimiters ("(" . ")"))
    (?\[ :source ,(hel-surround-asymmetric-source ?\[ ?\])
         :delimiters ("[" . "]") :padding t)
    (?\] :source ,(hel-surround-asymmetric-source ?\[ ?\])
         :delimiters ("[" . "]"))
    (?{  :source ,(hel-surround-asymmetric-source ?{ ?})
         :delimiters ("{" . "}") :padding t)
    (?}  :source ,(hel-surround-asymmetric-source ?{ ?})
         :delimiters ("{" . "}"))
    (?<  :source ,(hel-surround-asymmetric-source ?< ?>)
         :delimiters ("<" . ">") :padding t)
    (?>  :source ,(hel-surround-asymmetric-source ?< ?>)
         :delimiters ("<" . ">"))
    (?\" :source ,(hel-surround-symmetric-source ?\"))
    (?'  :source ,(hel-surround-symmetric-source ?'))
    (?`  :source ,(hel-surround-symmetric-source ?`))
    (?m  :source hel-surround-closest-source)
    (?b  :source hel-surround-code-source
         :delimiters ("(" . ")"))
    (?q  :source hel-surround-any-quote-source
         :delimiters ("\"" . "\""))
    (?x  :source hel-surround-tag-source
         :delimiters hel-surround-read-tag :padding linewise)
    ;; Enter
    (?\r :delimiters ("\n" . "\n")))
  "The delimiters, padding and pair source of each surround key.
Each entry is (CHAR . PROPERTIES), with the following properties:

`:delimiters' is a (LEFT . RIGHT) pair of strings to insert, or
a function of no arguments that returns one.

`:source' is a source or a list of sources tried in order. A source is
a function of the search position that returns a pair producer, or nil
where it does not apply. The first source that returns a producer wins.
For a custom lookup function, see `hel-surround-function-source'.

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

(defun hel--surround-spec (char)
  "Return the surround properties of CHAR, or nil if it has no entry.
Signal a user error if the entry has unsupported `:insert' or `:remove'
properties, rather than silently treating CHAR as a literal delimiter."
  (let ((spec (alist-get char hel-surround-alist)))
    (when (or (plist-member spec :insert)
              (plist-member spec :remove))
      (user-error "Update hel-surround-alist for %s: use :delimiters and :source, not :insert or :remove"
                  (single-key-description char)))
    spec))

(defun hel-find-surround-producer (char pos)
  "Return the surround producer assigned to key CHAR at POS, or nil.
Use the first source in `hel-surround-alist' that applies at POS.
If CHAR has no source, return a raw-search producer that looks for
CHAR as both the opening and closing delimiter."
  (or (pcase (plist-get (hel--surround-spec char) :source)
        ('nil
         (hel-surround-raw-search-producer-create :left (string char)
                                                  :right (string char)))
        ((and (pred functionp) source)
         (funcall source pos))
        (sources
         (->> sources
              (-some (lambda (source)
                       (funcall source pos))))))
      (user-error "No %c pair here" char)))

(defun hel-surround--delimiters (char)
  "Return DELIMITERS of the key CHAR, for `ms' and `mr'.
DELIMITERS is the cons (LEFT . RIGHT) of the strings to insert
in `hel-surround-alist'."
  (pcase (plist-get (hel--surround-spec char) :delimiters)
    ('nil (cons (string char) (string char)))
    ((and (pred functionp) fun)
     (funcall fun))
    (value value)))

(defun hel-surround--padding (char)
  "Return the padding of the key CHAR, see `hel-surround-alist'."
  (plist-get (hel--surround-spec char) :padding))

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
              (let ((column (hel-least-indentation begin end)))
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
  "Select a surround pair for key CHAR, inside or including its delimiters.
KIND is:
- `:inner' the text between delimiters for what `mi' selects;
- `:around' the text with delimiters for what `ma' selects.

COUNT is a positive number of nesting levels to select: 1 chooses the first
pair, 2 its parent, and so on. Stop at the outermost available pair.

For a bare cursor with no selection history, choose the pair containing the
cursor char. Otherwise choose the smallest pair whose bounds for KIND contain
the selection and extend beyond at least one of its edges. This lets repeated
selections grow even when the selected text is only one char.

Without selection history, ignore whitespace at the selection's edges when
looking for a larger pair, unless only whitespace is selected. With history,
compare the original bounds so the same quoted text cannot count as larger.

If no larger pair is found, choose the pair containing the cursor char.
This allows `ma\"' followed by `mi\"' to select the inside of the same string."
  (let* ((selection (hel-selection))
         (trimmed (hel-trimmed-selection selection))
         (head (hel-selection-head trimmed))
         (producer (hel-find-surround-producer char head)))
    (hel--sync-selection-history selection)
    (let* ((bounds (pcase kind
                     (:inner #'hel-surround-pair-text-bounds)
                     (:around #'hel-surround-pair-outer-bounds)))
           (region (hel-selection-bounds (if hel-selection-history
                                             selection
                                           trimmed)))
           (pair (or (when (or hel-selection-history
                               (not (hel-bare-cursor-p selection)))
                       (cl-loop for pair = (hel-surround-pair-on producer region)
                                then (hel-surround-pair-on
                                      producer (hel-surround-pair-outer-bounds pair))
                                while pair
                                when (hel-range-strictly-inside-p
                                      region (funcall bounds pair))
                                return pair))
                     (hel-surround-pair-on producer (hel-char-range head)))))
      (when pair
        (cl-loop repeat (1- count)
                 for parent = (hel-surround-pair-on
                               producer (hel-surround-pair-outer-bounds pair))
                 while parent
                 do (setq pair parent))
        (hel--select-step selection (funcall bounds pair) 1)))))

;;; .
(provide 'hel-surround)
;;; hel-surround.el ends here
