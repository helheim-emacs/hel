;;; hel-keybindings.el --- Hel default keybindings -*- lexical-binding: t -*-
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
;; Default Hel keybindings.
;;
;;; Code:

(require 'hel-core)
(require 'hel-text-objects)
(require 'hel-commands)
(require 'hel-scroll)
(require 'pcre2el)

;;; Universal argument

(defun hel--setup-universal-argument-keys-h ()
  "Rebind `universal-argument' to \"M-u\" since \"C-u\" is used for scrolling.
By default \"M-u\" is bound to `upcase-word' for which we have \"gU\", so we can
use it."
  (if hel-mode
      (progn
        (keymap-global-set "M-u" #'universal-argument)
        (keymap-set universal-argument-map "M-u" #'universal-argument-more)
        ;; Unbind "C-u" so that \\[universal-argument] links in help buffers
        ;; are displayed as "M-u".
        (keymap-global-unset "C-u" t)
        (keymap-unset universal-argument-map "C-u" t))
    ;; else
    (keymap-global-set "C-u" #'universal-argument)
    (keymap-set universal-argument-map "C-u" #'universal-argument-more)
    (keymap-global-set "M-u" #'upcase-word)
    (keymap-unset universal-argument-map "M-u" t)))

(add-hook 'hel-mode-hook #'hel--setup-universal-argument-keys-h)

;;; Normal state

(keymap-global-unset "M-<down-mouse-1>")
(hel-keymap-global-set :state 'normal
  "M-<mouse-1>" #'hel-toggle-cursor-on-click)

(hel-keymap-global-set :state 'normal
  ":"   #'execute-extended-command
  "C-:" #'execute-extended-command-for-buffer

  ;; `d' deletes in Normal state.
  "DEL" #'ignore

  ;; Arrows
  "<left>"  #'hel-backward-char
  "<down>"  #'hel-next-line
  "<up>"    #'hel-previous-line
  "<right>" #'hel-forward-char

  ;; Motions
  "h"   #'hel-backward-char
  "j"   #'hel-next-line
  "k"   #'hel-previous-line
  "l"   #'hel-forward-char
  "w"   #'hel-forward-word-start
  "W"   #'hel-forward-WORD-start
  "b"   #'hel-backward-word-start
  "B"   #'hel-backward-WORD-start
  "e"   #'hel-forward-word-end
  "E"   #'hel-forward-WORD-end
  "f"   #'hel-find-char-forward
  "F"   #'hel-find-char-backward
  "t"   #'hel-till-char-forward
  "T"   #'hel-till-char-backward
  "g s" #'hel-first-non-blank
  "g h" #'hel-beginning-of-line-command
  "g l" #'hel-end-of-line-command
  "g g" #'hel-beginning-of-buffer
  "g e" #'hel-end-of-buffer
  "G"   #'hel-end-of-buffer
  "}"   #'hel-forward-paragraph
  "{"   #'hel-backward-paragraph
  "] p" #'hel-forward-paragraph
  "[ p" #'hel-backward-paragraph
  "] s" #'hel-mark-sentence-forward
  "[ s" #'hel-mark-sentence-backward
  "] ." #'hel-mark-sentence-forward
  "[ ." #'hel-mark-sentence-backward
  "] d" #'next-error
  "[ d" #'previous-error
  ;; Because page boudaries are displayed as ^L.
  "] l" #'forward-page
  "[ l" #'backward-page

  ;; Easymotion / Avy
  "g w" #'hel-avy-word-forward
  "g b" #'hel-avy-word-backward
  "g W" #'hel-avy-WORD-forward
  "g B" #'hel-avy-WORD-backward
  "g j" #'hel-avy-next-line
  "g k" #'hel-avy-previous-line

  ;; Changes
  "i"   #'hel-insert
  "a"   #'hel-append
  "I"   #'hel-insert-line
  "A"   #'hel-append-line
  "o"   #'hel-open-below
  "O"   #'hel-open-above
  "c"   #'hel-change
  "d"   #'hel-cut
  "D"   #'hel-delete
  "u"   #'hel-undo
  "U"   #'hel-redo
  "y"   #'hel-copy
  "p"   #'hel-paste-after
  "P"   #'hel-paste-before
  "r"   #'hel-replace-char
  "R"   #'hel-replace-with-kill-ring
  "C-p" #'hel-paste-pop ;; yank-pop
  "C-n" #'hel-paste-undo-pop
  "J"   #'hel-join-line
  "`"   #'hel-downcase
  "M-`" #'hel-upcase
  "~"   #'hel-invert-case
  "g u" #'hel-downcase
  "g U" #'hel-upcase
  "="   #'indent-region
  "<"   #'hel-indent-left
  ">"   #'hel-indent-right

  ;; Selections
  "<escape>" #'hel-normal-state-escape
  "v"   #'hel-extend-selection
  "x"   #'hel-expand-line-selection
  "X"   #'hel-expand-line-selection-backward
  "%"   #'hel-mark-whole-buffer
  "C"   #'hel-copy-selection
  "M-c" #'hel-copy-selection-up
  "s"   #'hel-select-in-selections
  "S"   #'hel-split-selections
  "M-s" #'hel-split-selection-on-newline
  ";"   #'hel-collapse-selection
  "C-;" #'hel-exchange-point-and-mark
  "M-;" #'hel-exchange-point-and-mark
  "g ;" #'hel-exchange-point-and-mark
  "_"   #'hel-trim-whitespace-from-selection
  "g v" #'hel-restore-cursors
  "M-o" #'hel-expand-selection-backward
  "M-i" #'hel-shrink-selection

  ;; Surround
  "m m" #'hel-jump-to-match-item

  ;; Search
  "/"   #'hel-search-forward
  "?"   #'hel-search-backward
  "*"   #'hel-construct-search-pattern
  "M-*" #'hel-construct-search-pattern-no-bounds
  "n"   #'hel-search-next
  "N"   #'hel-search-previous

  ;; Scrolling
  "C-b" #'hel-scroll-page-up
  "C-f" #'hel-scroll-page-down
  "C-d" #'hel-scroll-down
  "C-u" #'hel-scroll-up
  "C-e" #'hel-scroll-line-down
  "C-y" #'hel-scroll-line-up
  "z z" '("scroll to eye level" . hel-scroll-line-to-eye-level)
  "z t" '("scroll to top" . hel-scroll-line-to-top)
  "z b" '("scroll to bottom" . hel-scroll-line-to-bottom)

  ;; Misc
  "."     #'hel-repeat-edit
  "M-."   #'hel-repeat-selection
  "C-s"   #'hel-save-point-to-mark-ring
  "C-o"   #'hel-backward-mark-ring
  "C-<i>" #'hel-forward-mark-ring
  "C-S-o" #'hel-backward-global-mark-ring
  "C-S-i" #'hel-forward-global-mark-ring
  "g a"   #'describe-char
  "g c"   #'comment-dwim
  "g o"   #'imenu
  "g f"   #'find-file-at-point
  "g x"   #'browse-url-at-point
  "g q"   #'fill-paragraph
  "g Q"   #'fill-region-as-paragraph
  "] b"   #'next-buffer
  "[ b"   #'previous-buffer
  "] SPC" #'hel-add-blank-line-below
  "[ SPC" #'hel-add-blank-line-above

  "z x"   #'save-buffer
  "Z Z"   #'save-buffer

  ;; Narrow to region
  "z n" #'hel-narrow-to-region-indirectly
  "z w" #'hel-widen-indirectly-narrowed

  ;; Xref
  "g d" #'xref-find-definitions
  "g r" #'xref-find-references
  "[ x" #'xref-go-back
  "] x" #'xref-go-forward)

(hel-keymap-global-set :state 'normal
  ;; Node selection
  "M-n" #'hel-select-next-sibling
  "M-p" #'hel-select-previous-sibling
  "M-b" #'hel-expand-selection-backward
  "M-e" #'hel-expand-selection-forward
  "M-a" #'hel-select-all-siblings
  "M-I" #'hel-select-all-children
  "M-j" #'hel-select-all-children

  ;; Text objects
  "m f"   #'hel-mark-function
  "m i f" #'hel-mark-function
  "m a f" #'hel-mark-around-function
  "] f"   #'hel-mark-function-forward
  "[ f"   #'hel-mark-function-backward
  "m t"   #'hel-mark-class
  "m i t" #'hel-mark-class
  "m a t" #'hel-mark-around-class
  "] t"   #'hel-mark-class-forward
  "[ t"   #'hel-mark-class-backward
  "m A"   #'hel-mark-argument
  "m i a" #'hel-mark-argument
  "m a a" #'hel-mark-around-argument
  "] a"   #'hel-mark-argument-forward
  "[ a"   #'hel-mark-argument-backward
  "m i e" #'hel-mark-entry
  "m a e" #'hel-mark-around-entry
  "] e"   #'hel-mark-entry-forward
  "[ e"   #'hel-mark-entry-backward
  "m c"   #'hel-mark-comment
  "m i c" #'hel-mark-comment
  "m a c" #'hel-mark-around-comment
  "] c"   #'hel-mark-comment-forward
  "[ c"   #'hel-mark-comment-backward)

(when hel-want-C-hjkl-keys
  (hel-keymap-global-set :state 'normal
    "C-k" #'hel-expand-selection-backward
    "C-j" #'hel-shrink-selection
    "C-l" #'hel-select-next-sibling
    "C-h" #'hel-select-previous-sibling))

;;;; Keys active while there are multiple cursors

(hel-keymap-set hel-multiple-cursors-mode-map :state 'normal
  "K"   #'hel-keep-selections
  "M-K" #'hel-remove-selections
  ","   #'hel-remove-all-secondary-cursors
  "M-," #'hel-remove-main-cursor
  "g g" #'hel-first-selection
  "g e" #'hel-last-selection
  "G"   #'hel-last-selection
  "("   #'hel-rotate-selections-backward
  ")"   #'hel-rotate-selections-forward
  "M-(" #'hel-rotate-selections-content-backward
  "M-)" #'hel-rotate-selections-content-forward
  "M--" #'hel-merge-selections
  "&"   #'hel-align-selections)

;;;; Mark commands

(hel-keymap-global-set :state 'normal
  "m w"    #'hel-mark-word
  "m i w"  #'hel-mark-word
  "m a w"  #'hel-mark-around-word
  "m W"    #'hel-mark-WORD
  "m i W"  #'hel-mark-WORD
  "m a W"  #'hel-mark-around-WORD
  ;; sentence
  "m ."    #'hel-mark-sentence
  "m i ."  #'hel-mark-sentence
  "m a ."  #'hel-mark-around-sentence
  "m i s"  #'hel-mark-sentence
  "m a s"  #'hel-mark-around-sentence
  ;; paragraph
  "m p"    #'hel-mark-paragraph
  "m i p"  #'hel-mark-paragraph
  "m a p"  #'hel-mark-around-paragraph

  "m b"    #'hel-mark-inner-brackets
  "m q"    #'hel-mark-inner-quotes

  "m \""   #'hel-mark-inner-surround
  "m '"    #'hel-mark-inner-surround
  "m `"    #'hel-mark-inner-surround
  "m ("    #'hel-mark-inner-surround
  "m )"    #'hel-mark-inner-surround
  "m ["    #'hel-mark-inner-surround
  "m ]"    #'hel-mark-inner-surround
  "m {"    #'hel-mark-inner-surround
  "m }"    #'hel-mark-inner-surround
  "m <"    #'hel-mark-inner-surround
  "m >"    #'hel-mark-inner-surround
  "m !"    #'hel-mark-inner-surround
  "m @"    #'hel-mark-inner-surround
  "m #"    #'hel-mark-inner-surround
  "m $"    #'hel-mark-inner-surround
  "m %"    #'hel-mark-inner-surround
  "m ^"    #'hel-mark-inner-surround
  "m &"    #'hel-mark-inner-surround
  "m *"    #'hel-mark-inner-surround
  "m ~"    #'hel-mark-inner-surround
  "m ="    #'hel-mark-inner-surround
  "m _"    #'hel-mark-inner-surround
  "m ,"    #'hel-mark-inner-surround

  "m i m"  #'hel-mark-inner-any-pair
  "m i b"  #'hel-mark-inner-brackets
  "m i q"  #'hel-mark-inner-quotes

  "m i \"" #'hel-mark-inner-surround
  "m i '"  #'hel-mark-inner-surround
  "m i `"  #'hel-mark-inner-surround
  "m i ("  #'hel-mark-inner-surround
  "m i )"  #'hel-mark-inner-surround
  "m i ["  #'hel-mark-inner-surround
  "m i ]"  #'hel-mark-inner-surround
  "m i {"  #'hel-mark-inner-surround
  "m i }"  #'hel-mark-inner-surround
  "m i <"  #'hel-mark-inner-surround
  "m i >"  #'hel-mark-inner-surround
  "m i !"  #'hel-mark-inner-surround
  "m i @"  #'hel-mark-inner-surround
  "m i #"  #'hel-mark-inner-surround
  "m i $"  #'hel-mark-inner-surround
  "m i %"  #'hel-mark-inner-surround
  "m i ^"  #'hel-mark-inner-surround
  "m i &"  #'hel-mark-inner-surround
  "m i *"  #'hel-mark-inner-surround
  "m i ~"  #'hel-mark-inner-surround
  "m i ="  #'hel-mark-inner-surround
  "m i _"  #'hel-mark-inner-surround
  "m i ,"  #'hel-mark-inner-surround

  "m a m"  #'hel-mark-around-any-pair
  "m a b"  #'hel-mark-around-brackets
  "m a q"  #'hel-mark-around-quotes

  "m a \"" #'hel-mark-around-surround
  "m a '"  #'hel-mark-around-surround
  "m a `"  #'hel-mark-around-surround
  "m a ("  #'hel-mark-around-surround
  "m a )"  #'hel-mark-around-surround
  "m a ["  #'hel-mark-around-surround
  "m a ]"  #'hel-mark-around-surround
  "m a {"  #'hel-mark-around-surround
  "m a }"  #'hel-mark-around-surround
  "m a <"  #'hel-mark-around-surround
  "m a >"  #'hel-mark-around-surround
  "m a !"  #'hel-mark-around-surround
  "m a @"  #'hel-mark-around-surround
  "m a #"  #'hel-mark-around-surround
  "m a $"  #'hel-mark-around-surround
  "m a %"  #'hel-mark-around-surround
  "m a ^"  #'hel-mark-around-surround
  "m a &"  #'hel-mark-around-surround
  "m a *"  #'hel-mark-around-surround
  "m a ~"  #'hel-mark-around-surround
  "m a ="  #'hel-mark-around-surround
  "m a _"  #'hel-mark-around-surround
  "m a ,"  #'hel-mark-around-surround

  "m -"    #'negative-argument
  "m 0"    #'digit-argument
  "m 1"    #'digit-argument
  "m 2"    #'digit-argument
  "m 3"    #'digit-argument
  "m 4"    #'digit-argument
  "m 5"    #'digit-argument
  "m 6"    #'digit-argument
  "m 7"    #'digit-argument
  "m 8"    #'digit-argument
  "m 9"    #'digit-argument

  "m i -"  #'negative-argument
  "m i 0"  #'digit-argument
  "m i 1"  #'digit-argument
  "m i 2"  #'digit-argument
  "m i 3"  #'digit-argument
  "m i 4"  #'digit-argument
  "m i 5"  #'digit-argument
  "m i 6"  #'digit-argument
  "m i 7"  #'digit-argument
  "m i 8"  #'digit-argument
  "m i 9"  #'digit-argument

  "m a -"  #'negative-argument
  "m a 0"  #'digit-argument
  "m a 1"  #'digit-argument
  "m a 2"  #'digit-argument
  "m a 3"  #'digit-argument
  "m a 4"  #'digit-argument
  "m a 5"  #'digit-argument
  "m a 6"  #'digit-argument
  "m a 7"  #'digit-argument
  "m a 8"  #'digit-argument
  "m a 9"  #'digit-argument)

;;;; Surround maps

(defvar-keymap hel-surround-map
  :doc "Commands that surround the selection."
  :name "Surround"
  "<t>"      #'hel-surround
  "x"        #'hel-surround-with-tag
  "RET"      #'hel-surround-with-newlines
  "<return>" #'hel-surround-with-newlines
  "C-g"      #'keyboard-quit
  "ESC"      #'keyboard-quit
  "<escape>" #'keyboard-quit)

(defvar-keymap hel-surround-delete-map
  :doc "Commands that delete the delimiters at the cursor."
  :name "Delete pair"
  "<t>"      #'hel-surround-delete
  "m"        #'hel-surround-delete-any-pair
  "b"        #'hel-surround-delete-any-brackets
  "q"        #'hel-surround-delete-any-quotes
  "x"        #'hel-surround-delete-tag
  "C-g"      #'keyboard-quit
  "ESC"      #'keyboard-quit
  "<escape>" #'keyboard-quit)

(defvar-keymap hel-surround-replace-map
  :doc "Commands that replace the delimiters at the cursor."
  :name "Replace pair"
  "<t>"      #'hel-surround-replace
  "m"        #'hel-surround-replace-any-pair
  "b"        #'hel-surround-replace-any-brackets
  "q"        #'hel-surround-replace-any-quotes
  "x"        #'hel-surround-replace-tag
  "C-g"      #'keyboard-quit
  "ESC"      #'keyboard-quit
  "<escape>" #'keyboard-quit)

(hel-keymap-global-set :state 'normal
  "m s" hel-surround-map
  "m d" hel-surround-delete-map
  "m r" hel-surround-replace-map)

;;; Emacs state

(hel-keymap-global-set :state 'emacs
  ":"   #'execute-extended-command
  "] b" #'next-buffer
  "[ b" #'previous-buffer
  ;; Scrolling
  "C-b" #'hel-scroll-page-up
  "C-f" #'hel-scroll-page-down
  "C-d" #'hel-scroll-down
  "C-u" #'hel-scroll-up
  "C-e" #'hel-scroll-line-down
  "C-y" #'hel-scroll-line-up
  "z z" '("scroll to eye level" . hel-scroll-line-to-eye-level)
  "z t" '("scroll to top" . hel-scroll-line-to-top)
  "z b" '("scroll to bottom" . hel-scroll-line-to-bottom))

;;; C-w keys

(hel-keymap-global-set :state '(normal emacs)
  "C-w" 'hel-window-map)

(hel-keymap-global-set
  "C-c w" 'hel-window-map)

(hel-keymap-set hel-window-map
  ;; windows
  "RET" '("open next command in same window" . same-window-prefix)
  "n"   '("open next command in other window" . other-window-prefix)
  "s"   '("split window horizontally" . hel-window-split)
  "v"   '("split window vertically" . hel-window-vsplit)
  "S"   '("split root window horizontally" . hel-root-window-split)
  "V"   '("split root window vertically" . hel-root-window-vsplit)
  "c"   '("close window" . hel-window-delete)
  "o"   '("close all other windows" . delete-other-windows)

  "w"   '("goto other window" . other-window)
  "h"   '("goto window left" . windmove-left)
  "j"   '("goto window down" . windmove-down)
  "k"   '("goto window up" . windmove-up)
  "l"   '("goto window right" . windmove-right)

  "H"   '("move window left" . hel-move-window-left)
  "J"   '("move window down" . hel-move-window-down)
  "K"   '("move window up" . hel-move-window-up)
  "L"   '("move window right" . hel-move-window-right)

  ;; buffers
  "r"   #'revert-buffer
  "d"   #'kill-current-buffer
  "q"   '("kill buffer and window" . hel-kill-current-buffer-and-window)
  "b"   '("indirect buffer in other window" . clone-indirect-buffer-other-window)
  "B"   '("indirect buffer in this window" . hel-clone-indirect-buffer-same-window)
  "z"   #'bury-buffer ; mnemonics: "z" is the last letter
  "x"   #'scratch-buffer
  ;; xref
  "g d" #'("find definitions in other window" . xref-find-definitions-other-window)

  ":"   '("execute in other window" . hel-execute-extended-command-other-window)
  "C-:" '("execute for buffer in other window" . hel-execute-extended-command-for-buffer-other-window)
  "M-x" '("execute in other window" . hel-execute-extended-command-other-window)
  "M-X" '("execute for buffer in other window" . hel-execute-extended-command-for-buffer-other-window)

  ;; Duplicate all keys with ctrl prefix.
  "C-n" #'other-window-prefix
  "C-s" #'hel-window-split
  "C-v" #'hel-window-vsplit
  "C-S" #'hel-root-window-split
  "C-V" #'hel-root-window-vsplit
  "C-c" #'hel-window-delete
  "C-o" #'delete-other-windows
  ;; Jump over windows
  "C-w" #'other-window
  "C-h" #'windmove-left
  "C-j" #'windmove-down
  "C-k" #'windmove-up
  "C-l" #'windmove-right
  ;; buffers
  "C-r" #'revert-buffer
  "C-d" #'kill-current-buffer
  "C-q" #'hel-kill-current-buffer-and-window
  "C-b" #'clone-indirect-buffer-other-window
  "C-x" #'scratch-buffer
  "C-z" #'bury-buffer)

(when (fboundp 'toggle-window-dedicated) ;; Emacs 30.1
  (hel-keymap-set hel-window-map
    "p"   '("pin buffer to window" . toggle-window-dedicated)
    "C-p" #'toggle-window-dedicated))

;;; Insert state

(hel-keymap-global-set :state 'insert
  "<escape>" #'hel-normal-state)

;;; Conditional keybindings

(when hel-want-zz-scroll-to-center
  (hel-keymap-global-set :state '(normal emacs)
    "z z" #'hel-scroll-line-to-center))

;;; .
(provide 'hel-keybindings)
;;; hel-keybindings.el ends here
