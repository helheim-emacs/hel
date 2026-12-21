;;; hel-structural-selection.el --- Syntax tree selection -*- lexical-binding: t -*-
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
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program. If not, see <https://www.gnu.org/licenses/>.
;;
;;; Commentary:
;;
;; The tree level of the thing protocol: the operations on nodes, the
;; producers of nodes, and the algorithms that walk a syntax tree. The node
;; commands in `hel-commands.el' call them: `M-o' expands the selection to
;; the enclosing node, `M-n' selects the next sibling.
;;
;; The run level in `hel-text-objects.el' gives things one after another.
;; The tree level knows the parent and the children of a node. The two do
;; not overlap, and a node is not a thing: nothing dispatches on a kind of
;; node. The first function in `hel-node-source-functions' that returns
;; a producer gives the tree of the buffer, so a new tree is a new function
;; in that hook. The operations on a node take only the producer and
;; dispatch on it.
;;
;; A node is whatever the producer uses for it: a tree-sitter node, or the
;; (BEGIN . END) range of a sexp. `hel-node-bounds' gives its bounds.
;;
;;; Code:

(eval-when-compile
  (require 'cl-lib))
(require 'dash)
(require 'thingatpt)
(require 'treesit)
(require 'hel-vars)
(require 'hel-lib)
(require 'hel-cursors)
(require 'hel-core)
(require 'hel-text-objects)

;;; Operations on nodes

(cl-defgeneric hel-node-on (producer range)
  "Return the smallest node that covers RANGE, or nil.
RANGE is a (BEGIN . END) pair. PRODUCER supplies the nodes.")

(cl-defgeneric hel-node-bounds (producer node)
  "Return the (BEGIN . END) bounds of NODE.")

(cl-defgeneric hel-node-parent (producer node)
  "Return the parent of NODE, or nil.")

(cl-defgeneric hel-node-children (producer node)
  "Return the children of NODE, in buffer order.")

(cl-defgeneric hel-node-sibling (producer node dir)
  "Return the sibling of NODE in direction DIR, or nil.
DIR is 1 for forward or -1 for backward.")

(cl-defgeneric hel-node-enclosing (producer pos)
  "Return the smallest node with POS inside it, not on its boundary, or nil.")

(cl-defgeneric hel-node-enclosing-leaf (producer pos)
  "Return the leaf node strictly enclosing POS, or nil.
A leaf is a node without children."
  (when-let* ((enclosing (hel-node-enclosing producer pos))
              ((null (hel-node-children producer enclosing))))
    enclosing))

(cl-defgeneric hel-node-side-child (producer pos side)
  "Return the nearest node next to POS on SIDE, or nil.
With SIDE 1 the node starts at or after POS, and with SIDE -1 it ends at
or before POS. The node lies on the same level as POS: it is a child of
the node that encloses POS."
  (when-let* ((enclosing (hel-node-enclosing producer pos))
              (children (hel-node-children producer enclosing)))
    (if (< 0 side)
        (-first (lambda (child)
                  (<= pos (car (hel-node-bounds producer child))))
                children)
      (-last (lambda (child)
               (<= (cdr (hel-node-bounds producer child)) pos))
             children))))

(cl-defgeneric hel-node-expand-steps (producer range)
  "Return candidate ranges for outward selection starting from RANGE.
The result is a list of (BEGIN . END) pairs or nil entries, in any order.
By default, include the covering node and its ancestors, except the root."
  (let ((node (hel-node-on producer range))
        ranges)
    (while-let ((node)
                (parent (hel-node-parent producer node)))
      (push (hel-node-bounds producer node) ranges)
      (setq node parent))
    ranges))

;;; Node producers
;;;; Tree-sitter

(cl-defstruct (hel-tree-treesit-producer
               (:constructor hel-tree-treesit-producer-create)
               (:copier nil))
  "A producer of named tree-sitter nodes.")

(defun hel-tree-treesit-source ()
  "Return the producer of tree-sitter nodes, or nil without a parser."
  (when (hel-treesit-active-p)
    (hel-tree-treesit-producer-create)))

(cl-defmethod hel-node-on ((_producer hel-tree-treesit-producer) range)
  "Return the smallest named node that covers RANGE."
  (treesit-node-on (car range) (cdr range) nil t))

(cl-defmethod hel-node-bounds ((_producer hel-tree-treesit-producer) node)
  (hel-treesit-node-bounds node))

(cl-defmethod hel-node-parent ((_producer hel-tree-treesit-producer) node)
  (treesit-node-parent node))

(cl-defmethod hel-node-children ((_producer hel-tree-treesit-producer) node)
  "Return the named children of NODE."
  (treesit-node-children node t))

(cl-defmethod hel-node-sibling ((_producer hel-tree-treesit-producer) node dir)
  "Return the named sibling of NODE in direction DIR."
  (if (< 0 dir)
      (treesit-node-next-sibling node t)
    (treesit-node-prev-sibling node t)))

(cl-defmethod hel-node-enclosing ((_producer hel-tree-treesit-producer) pos)
  "Return the smallest named node with POS inside it, not on its boundary."
  (when-let* ((node (treesit-node-on pos pos nil t)))
    (treesit-parent-until node
                          (lambda (node)
                            (and (treesit-node-check node 'named)
                                 (< (treesit-node-start node) pos (treesit-node-end node))))
                          t)))

;;;; Sexps

(cl-defstruct (hel-tree-sexp-producer
               (:constructor hel-tree-syntax-source)
               (:copier nil))
  "A producer of syntax-table sexps, represented by (BEGIN . END) pairs.
Bracketed forms contain their sexps; the whole buffer is the root.")

(cl-defstruct (hel-tree-lisp-producer
               (:include hel-tree-sexp-producer)
               (:constructor hel-tree-lisp-source)
               (:copier nil))
  "A sexp producer whose outward selections are whole Lisp forms.")

(defun hel-use-lisp-nodes ()
  "Use Lisp sexps for structural selection in the current buffer.
Suitable for Lisp major-mode hooks. Take priority over tree-sitter."
  (add-hook 'hel-node-source-functions #'hel-tree-lisp-source nil t))

(defun hel--sexp-root ()
  "Return the root of the sexp tree: the bounds of the whole buffer."
  (cons (point-min) (point-max)))

(cl-defmethod hel-node-on ((_producer hel-tree-sexp-producer) range)
  "Return the sexp at the start of RANGE, extended to cover RANGE.
The result may span several sexps. Return nil when no sexp is at the start."
  (-let [(begin . end) range]
    (save-excursion
      (goto-char begin)
      (ignore-errors
        (let ((ppss (syntax-ppss)))
          ;; Scan from the opening quote: a closing quote at point belongs
          ;; to this string, not the next one.
          (when (nth 3 ppss)
            (goto-char (nth 8 ppss))))
        (cond (;; A comment is a node of its own. The sexp scan would skip it.
               (and (char-after)
                    (not (hel-blank-p (char-after)))
                    (forward-comment 1))
               (cons begin (max (->> (cons begin (point))
                                     (hel-trim-whitespace-from-range)
                                     (cdr))
                                end)))
              ((and (char-after)
                    (eq ?\) (char-syntax (char-after))))
               (let ((stop (1+ begin)))
                 (cons (hel--sexp-begin stop)
                       (max stop end))))
              (t
               (when (memq (char-syntax (char-after)) '(?w ?_))
                 (skip-syntax-backward "w_"))
               (when-let* ((stop (scan-sexps (point) 1))
                           (start (hel--sexp-begin stop))
                           ((< start end))
                           ((< begin stop)))
                 (cons start (max stop end)))))))))

(cl-defmethod hel-node-bounds ((_producer hel-tree-sexp-producer) node)
  node)

(cl-defmethod hel-node-parent ((_producer hel-tree-sexp-producer) node)
  "Return the innermost bracket pair around NODE, or the whole buffer."
  (or (hel--innermost-bracket-sexp (car node))
      (unless (equal node (hel--sexp-root))
        (hel--sexp-root))))

(cl-defmethod hel-node-children ((_producer hel-tree-sexp-producer) node)
  "Return the sexps inside NODE, excluding NODE itself and its brackets."
  (-let* (((begin . end) node)
          (open (ignore-errors (scan-sexps end -1))))
    (if (and open
             (eq ?\( (char-syntax (char-after open)))
             (eql begin (hel--prefix-begin open)))
        (hel--sexps-in (cons (1+ open) (1- end)))
      ;; else
      (->> (hel--sexps-in node)
           (-remove (-partial #'equal node))))))

(cl-defmethod hel-node-sibling ((_producer hel-tree-sexp-producer) node dir)
  "Return the sexp next to NODE inside the same bracket pair."
  (-let [(begin . end) node]
    (if (< 0 dir)
        (hel--sexp-after end)
      (hel--sexp-before begin))))

(cl-defmethod hel-node-enclosing ((_producer hel-tree-sexp-producer) pos)
  "Return the innermost bracket pair around POS, or the whole buffer."
  (or (hel--innermost-bracket-sexp pos)
      (if (< (point-min) pos (point-max))
          (hel--sexp-root))))

(cl-defmethod hel-node-enclosing-leaf ((_producer hel-tree-sexp-producer) pos)
  "Return the bounds of the symbol, number, string or comment around POS.
POS inside an empty bracket pair does not count."
  (hel--sexp-leaf pos))

(cl-defmethod hel-node-side-child ((_producer hel-tree-sexp-producer) pos side)
  "Return the sexp next to POS on SIDE, inside the same bracket pair."
  (if (< side 0)
      (hel--sexp-before pos)
    (hel--sexp-after pos)))

(cl-defmethod hel-node-expand-steps ((_producer hel-tree-sexp-producer) range)
  "Include words, symbols, strings, comments and bracketed forms.
Also include string and innermost bracket contents, paragraphs, and
sentences in `text-mode'. Use the start of RANGE."
  (save-excursion
    (let* ((pos (car range))
           (on-word (memq (char-syntax (or (char-after pos) ?\s))
                          '(?w ?_))))
      (append (->> `(,@(if on-word '(word))
                     ,@(if (derived-mode-p 'text-mode) '(sentence))
                     paragraph)
                   (-keep (lambda (name)
                            (hel-bounds-of-thing-at name pos))))
              (when-let* ((on-word)
                          (symbol (progn (goto-char pos)
                                         (bounds-of-thing-at-point 'symbol))))
                (list symbol))
              (hel--syntax-ppss-bounds pos)
              ;; The cursor sits on the character after `pos'. When that
              ;; character opens a bracket pair, a string or a comment, the
              ;; scan from the next position finds it.
              (if (< pos (point-max))
                  (hel--syntax-ppss-bounds (1+ pos)))))))

(cl-defmethod hel-node-expand-steps ((_producer hel-tree-lisp-producer) range)
  "Include whole Lisp forms around the start of RANGE.
Do not include the contents of lists or strings without their delimiters."
  (let ((begin (car range)))
    ;; The cursor sits on the character after `begin'. When that
    ;; character opens a list, a string or a comment, or starts a symbol,
    ;; the scan from the next position finds that sexp.
    (cons (or (hel--sexp-leaf begin)
              (if (< begin (point-max))
                  (hel--sexp-leaf (1+ begin))))
          (append (hel--bracket-sexps begin)
                  (if (< begin (point-max))
                      (hel--bracket-sexps (1+ begin)))))))

(defun hel--syntax-ppss-bounds (pos)
  "Return ranges of strings, comments and bracket pairs around POS.
Include string contents and trimmed innermost bracket contents as well
as whole forms. Trim whitespace from comment ranges."
  (let* ((ppss (save-excursion (syntax-ppss pos)))
         ranges)
    (-when-let* ((brackets (hel--bracket-bounds pos))
                 ((beg . end) (car brackets)))
      (setq ranges (cons (hel-trim-whitespace-from-range (cons (1+ beg) (1- end)))
                         brackets)))
    (when-let* ((begin (nth 8 ppss))) ; comment or string
      (if (nth 3 ppss) ; string
          (when-let* ((end (ignore-errors (scan-sexps begin 1))))
            (push (cons begin end) ranges)
            (push (cons (1+ begin) (1- end)) ranges))
        ;; else comment
        (push (-some-> (hel-bounds-of-thing-at 'comment begin)
                (hel-trim-whitespace-from-range))
              ranges)))
    (delq nil ranges)))

(defun hel--prefix-begin (pos)
  "Return POS moved back over any sexp prefix, such as a quote."
  (save-excursion
    (goto-char pos)
    (backward-prefix-chars)
    (point)))

(defun hel--sexp-begin (end)
  "Return the start of the sexp that ends at END, with its prefix characters."
  (hel--prefix-begin (scan-sexps end -1)))

(defun hel--sexp-after (pos)
  "Return the bounds of the first sexp that starts at or after POS, or nil.
The sexp lies in the bracket pair around POS."
  (when-let* ((end (ignore-errors (scan-sexps pos 1)))
              (begin (hel--sexp-begin end))
              ((<= pos begin)))
    (cons begin end)))

(defun hel--sexp-before (pos)
  "Return the bounds of the last sexp that ends at or before POS, or nil.
The sexp lies in the bracket pair around POS."
  (when-let* ((begin (ignore-errors (scan-sexps pos -1)))
              (end   (ignore-errors (scan-sexps begin 1)))
              ((<= end pos)))
    (cons (hel--prefix-begin begin) end)))

(cl-defun hel--sexps-in ((begin . end))
  "Return the bounds of the sexps from BEGIN to END, in buffer order."
  (let ((pos begin)
        sexps)
    (while-let ((sexp (hel--sexp-after pos))
                ((<= (cdr sexp) end)))
      (push sexp sexps)
      (setq pos (cdr sexp)))
    (nreverse sexps)))

(defun hel--bracket-bounds (pos)
  "Return the bounds of the bracket pairs around POS, the innermost first."
  (save-excursion
    (->> (syntax-ppss pos)
         (nth 9)
         (-keep (lambda (begin)
                  (when-let* ((end (ignore-errors (scan-lists begin 1 0))))
                    (cons begin end))))
         (nreverse))))

(defun hel--bracket-sexps (pos)
  "Return the bounds of the bracketed sexps around POS, the innermost first.
The bounds include the prefix characters of each sexp."
  (->> (hel--bracket-bounds pos)
       (-map (-lambda ((begin . end))
               (cons (hel--prefix-begin begin) end)))))

(defun hel--innermost-bracket-sexp (pos)
  "Return the bounds of the innermost bracketed sexp around POS, or nil.
The bounds include the prefix characters of the sexp."
  ;; Stop at the first balanced pair so sibling navigation need not scan
  ;; the outer forms.
  (save-excursion
    (->> (syntax-ppss pos)
         (nth 9)
         (reverse)
         (-some (lambda (begin)
                  (when-let* ((end (ignore-errors (scan-lists begin 1 0))))
                    (cons (hel--prefix-begin begin) end)))))))

(defun hel--sexp-leaf (pos)
  "Return the bounds of the symbol, number, string or comment around POS.
Return nil when POS lies in none of them."
  (save-excursion
    (let ((ppss (syntax-ppss pos)))
      (cond ((nth 3 ppss) ; in string
             (when-let* ((begin (nth 8 ppss))
                         (end (ignore-errors (scan-sexps begin 1)))
                         ((< begin pos end)))
               (cons begin end)))
            ((nth 4 ppss) ; in comment
             (when-let* ((comment (-some-> (hel-bounds-of-thing-at 'comment pos)
                                           (hel-trim-whitespace-from-range)))
                         ((< (car comment) pos (cdr comment))))
               comment))
            (t
             (when-let* ((end (ignore-errors (scan-sexps pos 1)))
                         (begin (hel--sexp-begin end))
                         ((< begin pos)))
               (cons begin end)))))))

;;; Algorithms over trees

(defun hel--node-on-selection (producer selection)
  "Return the smallest node covering SELECTION, ignoring edge whitespace.
For a bare cursor, require its char to touch a node edge or lie inside a
leaf. Return nil if no node qualifies. Among nodes with identical bounds,
return the outermost. PRODUCER supplies the nodes."
  (-when-let* ((selection (hel-nonempty-selection
                          (hel-trimmed-selection selection)))
               ((bounds &as begin . end) (hel-selection-bounds selection))
               (node (if (hel-bare-cursor-p selection)
                         (or (hel-node-enclosing-leaf producer begin)
                             (-when-let* ((node (hel-node-on producer bounds))
                                          ((node-begin . node-end)
                                           (hel-node-bounds producer node)))
                               (unless (< node-begin begin end node-end)
                                 node)))
                       (hel-node-on producer bounds)))
               (range (hel-node-bounds producer node)))
    (while-let ((parent (hel-node-parent producer node))
                ((equal range (hel-node-bounds producer parent))))
      (setq node parent))
    node))

(defun hel--node-beside-selection (producer selection dir)
  "Return the nearest node beside SELECTION on the same level, or nil.
DIR is 1 for forward or -1 for backward."
  (-let [(begin . end) (hel-selection-bounds selection)]
    (hel-node-side-child producer (if (< dir 0) begin end) dir)))

(defun hel--node-all-children (producer node)
  "Return child ranges of NODE in buffer order.
Treat a node and its only child with identical bounds as one node."
  (let ((range (hel-node-bounds producer node))
        (children (hel-node-children producer node)))
    (while (and children
                (null (cdr children))
                (equal range (hel-node-bounds producer (car children))))
      (setq children (hel-node-children producer (car children))))
    (-map (-partial #'hel-node-bounds producer) children)))

(defun hel--node-all-siblings (producer node)
  "Return the bounds of NODE and of all its siblings.
When NODE is an only child, use the nearest parent with more than one
child."
  (cl-loop for parent = (hel-node-parent producer node)
           then (hel-node-parent producer parent)
           while parent
           for children = (hel-node-children producer parent)
           when (cdr children)
           return (-map (-partial #'hel-node-bounds producer)
                        children)))

(defun hel--node-first-child-bounds (producer node)
  "Return the first child range of NODE or its next sibling with children.
Treat a node and its only child with identical bounds as one node.
Return nil if no child is found."
  (let (child)
    (while (and node
                (not (setq child (-> (hel--node-all-children producer node)
                                     (-first-item)))))
      (setq node (hel-node-sibling producer node 1)))
    child))

(defun hel--smallest-larger-range (range ranges)
  "Return the smallest of RANGES that contains RANGE and is larger."
  (-some->> ranges
    (-non-nil)
    (-filter (-partial #'hel-range-strictly-inside-p range))
    (-min-by (-on #'> #'hel-range-length))))

;;; Selecting nodes

(defun hel--tree-select-inward (producer count)
  "Select inward COUNT steps, retracing history when enabled and available.
Otherwise descend to the first child, skipping forward to a node with
children if necessary. Preserve selection direction; select forward at a
bare cursor. COUNT is positive. PRODUCER supplies the nodes."
  (dotimes (_ count)
    (let ((selection (hel-selection)))
      (hel--sync-selection-history selection)
      (unless (and hel-use-selection-history
                   (hel--restore-previous-selection))
        (when-let* ((node (or (hel--node-on-selection producer selection)
                              (hel--node-beside-selection producer selection 1)))
                    (child (hel--node-first-child-bounds producer node))
                    ((not (equal child (hel-selection-bounds selection)))))
          (hel-select child (or (hel-selection-direction selection) 1)))))))

(defun hel--tree-select-outward (producer count side)
  "Select outward COUNT steps, recording selection history.
Each step selects the smallest larger syntax region around the selection.
COUNT is positive. SIDE puts point at the end (1) or beginning (-1).
PRODUCER supplies the nodes."
  (dotimes (_ count)
    (let ((before (hel-selection)))
      (hel--sync-selection-history before)
      (when-let* ((selection (hel-nonempty-selection before))
                  (selection-bounds (hel-selection-bounds selection))
                  (chain-start (or (hel--selection-history-start)
                                   before))
                  ;; The steps come from where this chain of expands began, so
                  ;; the inside of an outer bracket pair never becomes a step.
                  (range (->> (hel-nonempty-selection chain-start)
                              (hel-selection-bounds)
                              (hel-node-expand-steps producer)
                              (hel--smallest-larger-range selection-bounds))))
        (hel--select-with-history range side)))))

(defun hel--node-under-cursor (producer selection)
  "Return the largest node within SELECTION that contains its head, or nil.
Ignore whitespace at the edges of SELECTION."
  (-when-let* ((selection (hel-nonempty-selection
                           (hel-trimmed-selection selection)))
               ((begin . end) (hel-selection-bounds selection))
               (head (hel-selection-head selection))
               (node (hel-node-on producer (hel-char-range head))))
    (while-let ((parent (hel-node-parent producer node))
                (range (-> (hel-node-bounds producer parent)
                           (hel-trim-whitespace-from-range)))
                ((<= begin (car range) (cdr range) end)))
      (setq node parent))
    node))

(defun hel--tree-extend-to-sibling (producer count)
  "Extend or shrink the selection by COUNT sibling steps.
A negative COUNT moves backward. PRODUCER supplies the nodes."
  (hel-motion-loop (dir count)
    (let ((selection (hel-selection)))
      (cl-flet ((near (range) (if (< dir 0) (cdr range) (car range)))
                (far  (range) (if (< dir 0) (car range) (cdr range))))
        (if (null (hel--node-on-selection producer selection))
            (when-let* ((anchor (hel-selection-anchor selection dir))
                        (node (hel--node-beside-selection producer selection dir))
                        (range (hel-range anchor
                                          (far (hel-node-bounds producer node)))))
              (hel-select range dir))
          ;; else
          (when-let* ((node (hel--node-under-cursor producer selection))
                      (range (hel-node-bounds producer node))
                      (sibling (hel-node-sibling producer node dir))
                      (target (hel-node-bounds producer sibling)))
            (-let* (((begin . end) (hel-selection-bounds selection))
                    (anchor (hel-selection-anchor selection dir))
                    (side (or (hel-selection-direction selection) dir)))
              (cond ((= dir side)
                     (hel-select (hel-range anchor (far target))
                                 side))
                    ;; The sibling still overlaps the selection: give back NODE.
                    ((if (< dir 0)
                         (< begin (near target))
                       (< (near target) end))
                     (hel-select (hel-range anchor (near target))
                                 side))
                    ;; NODE is the last one: keep it and pass the other end.
                    (t
                     (hel-select (hel-range (near range) (far target))
                                 dir))))))))))

(defun hel--tree-select-sibling (producer count)
  "Select siblings in COUNT steps, completing the current node first.
Completion counts as one step. Ignore whitespace at the selection edges.
Without a current node, start with the nearest node in the motion direction.
A negative COUNT moves backward. Preserve selection direction; at a bare
cursor, use the motion direction. PRODUCER supplies the nodes."
  (let* ((selection (hel-selection))
         (dir (hel-sign count))
         (selection-dir (or (hel-selection-direction selection) dir))
         (under (hel--node-on-selection producer selection)))
    (when-let* ((node (or under
                          (hel--node-beside-selection producer selection dir))))
      (unless (and under (equal (-> (hel-node-bounds producer node)
                                    (hel-trim-whitespace-from-range))
                                (-> (hel-trimmed-selection selection)
                                    (hel-selection-bounds))))
        (hel-select (hel-node-bounds producer node) selection-dir)
        (cl-callf - count dir))
      (hel-motion-loop (dir count)
        (when-let* ((sibling (hel-node-sibling producer node dir)))
          (setq node sibling)
          (hel-select (hel-node-bounds producer node) selection-dir))))))

;;; The producer of nodes

(defvar hel-node-source-functions '(hel-tree-treesit-source
                                    hel-tree-syntax-source)
  "Functions tried in order to find a node producer for the current buffer.
Each takes no arguments and returns a producer, or nil to try the next.
Major modes can add buffer-local functions with `add-hook'.")

(defun hel-node-producer ()
  "Return the producer of nodes for the current buffer, or nil."
  (run-hook-with-args-until-success 'hel-node-source-functions))

;;; .
(provide 'hel-structural-selection)
;;; hel-structural-selection.el ends here
