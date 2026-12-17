;;; hel-core.el --- Core functionality -*- lexical-binding: t -*-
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
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.
;;
;;; Commentary:
;;
;; Hel states are similar to Emacs minor modes, but they are not minor modes
;; in the sense that they are not created with `define-minor-mode' macro.
;;
;; The internal mechanism in general terms is as follows: `hel-mode-map-alist'
;; symbol is stored in `emulation-mode-map-alists' list, and keymap bound to it
;; is changed on every Hel state change.
;;
;; Every state has general globally shared keymap, and "nested" keymaps that are
;; stored in other keymaps (typical example are major-mode maps) under special
;; keys like "<normal-state>" or "<insert-state>", that are associated with
;; particular Hel states and can not be produced by a keyboard. On every Hel
;; state change, the algorithm traverses all currently active keymaps looking
;; for these keys, and activates nested keymaps associated with them.
;;
;;; Code:

(eval-when-compile (require 'hel-macros))
(require 'cl-lib)
(require 'map)
(require 'dash)
(require 'hel-vars)
(require 'hel-lib)
(require 'hel-cursors)
(require 'paren)

;; Declarations
(defvar edebug-mode)
(defvar edebug-mode-map)
(declare-function hel--show-paren-data "hel-integration")

;;; Hel mode

(define-minor-mode hel-local-mode
  "Minor mode for setting up Hel in a current buffer."
  :global nil
  (if hel-local-mode
      (progn
        ;; Just push the symbol into `emulation-mode-map-alists'.
        ;; We will update its content on every Hel state change.
        (cl-pushnew 'hel-mode-map-alist emulation-mode-map-alists)
        (setq-local hel--cursors-table (make-hash-table :test 'eql :weakness t))
        (hel-load-whitelists)
        (add-hook 'pre-command-hook  #'hel--pre-command-hook nil t)
        (add-hook 'post-command-hook #'hel--post-command-hook 90 t)
        (add-hook 'prefix-command-preserve-state-hook #'hel--preserve-prefix-map nil t)
        (add-hook 'kill-buffer-hook  #'hel--repeat-discard-insert-session-recording nil t)
        (add-hook 'after-revert-hook #'hel--repeat-discard-insert-session-recording nil t)
        (add-hook 'after-revert-hook #'hel-disable-multiple-cursors-mode nil t)
        (setq hel-input-method current-input-method)
        (add-hook 'input-method-activate-hook #'hel-activate-input-method 90 t)
        (add-hook 'input-method-deactivate-hook #'hel-deactivate-input-method nil t)
        (hel--check-if-cursor-is-hidden)
        (hel-switch-state (hel-initial-state)))
    ;; else
    (remove-hook 'post-command-hook #'hel--post-command-hook t)
    (remove-hook 'pre-command-hook  #'hel--pre-command-hook t)
    (remove-hook 'prefix-command-preserve-state-hook #'hel--preserve-prefix-map t)
    (remove-hook 'kill-buffer-hook  #'hel--repeat-discard-insert-session-recording t)
    (remove-hook 'after-revert-hook #'hel--repeat-discard-insert-session-recording t)
    (remove-hook 'after-revert-hook #'hel-disable-multiple-cursors-mode t)
    (remove-hook 'input-method-activate-hook #'hel-activate-input-method t)
    (remove-hook 'input-method-deactivate-hook #'hel-deactivate-input-method t)
    (hel--repeat-discard-insert-session-recording)
    (hel--single-undo-step-end)
    (hel-disable-multiple-cursors-mode)
    ;; Normal state hides the cursor of Emacs.
    (unless hel--cursor-hidden?
      (kill-local-variable 'cursor-type))
    (setq hel-this-command nil
          hel--repeat-recording nil
          hel--reader-results nil)
    (hel-disable-current-state)
    (activate-input-method hel-input-method)))

(put 'hel-local-mode 'permanent-local t)

;; On a major-mode change Emacs executes `kill-all-local-variables', which
;; drops this function from the buffer-local `after-revert-hook'. Then it runs
;; the TURN-ON function of every globalized minor mode — `hel--initialize' in
;; our case. But `hel-local-mode' is permanent-local (see above), so it is still
;; non-nil, `hel--initialize' takes the `hel-switch-state' branch, the body
;; of `hel-local-mode' does not re-run, and nothing restores the entry.
;; The `permanent-local-hook' property makes `kill-all-local-variables' keep it.
(put 'hel-disable-multiple-cursors-mode 'permanent-local-hook t)

;;;###autoload (autoload 'hel-mode "hel" nil t)
(define-globalized-minor-mode hel-mode hel-local-mode hel--initialize
  :group 'hel
  (if hel-mode
      (progn
        (setq scroll-conservatively 101
              scroll-margin 0)
        (dolist (fun-how-advice hel--advices)
          (apply #'advice-add fun-how-advice))
        (when hel-want-minibuffer
          (add-hook 'minibuffer-setup-hook #'hel-local-mode))
        (add-hook 'window-buffer-change-functions #'hel--fundamental-mode-hack)
        (add-hook 'change-major-mode-after-body-hook #'hel--check-if-cursor-is-hidden)
        (add-hook 'window-configuration-change-hook #'hel-set-emacs-cursor)
        (add-hook 'window-configuration-change-hook #'hel--delete-dead-main-cursor-overlays)
        (add-hook 'enable-theme-functions  #'hel--on-theme-change)
        (add-hook 'disable-theme-functions #'hel--on-theme-change)
        (add-function :after pre-redisplay-function #'hel--draw-main-cursor)
        ;; A change of focus may redraw only the cursor of Emacs, without
        ;; `pre-redisplay-function', so the box would keep its face.
        (add-function :after after-focus-change-function #'force-window-update)
        (add-function :around show-paren-data-function #'hel--show-paren-data)
        (add-function :before command-error-function #'hel--record-main-cursor-error)
        ;; Setup ESC, C-i and C-m keys
        (-each (frame-list) #'hel-setup-terminal-keys)
        (add-hook 'after-make-frame-functions #'hel-setup-terminal-keys)
        (hel-setup-mode-line))
    ;; else
    (setq scroll-conservatively (custom--standard-value 'scroll-conservatively)
          scroll-margin (custom--standard-value 'scroll-margin))
    (cl-loop for (fun _how advice) in hel--advices
             do (advice-remove fun advice))
    (remove-hook 'minibuffer-setup-hook #'hel-local-mode)
    (remove-hook 'window-buffer-change-functions #'hel--fundamental-mode-hack)
    (remove-hook 'change-major-mode-after-body-hook #'hel--check-if-cursor-is-hidden)
    (remove-hook 'window-configuration-change-hook #'hel-set-emacs-cursor)
    (remove-hook 'window-configuration-change-hook #'hel--delete-dead-main-cursor-overlays)
    (remove-hook 'enable-theme-functions  #'hel--on-theme-change)
    (remove-hook 'disable-theme-functions #'hel--on-theme-change)
    (remove-function pre-redisplay-function #'hel--draw-main-cursor)
    (remove-function after-focus-change-function #'force-window-update)
    (remove-function show-paren-data-function #'hel--show-paren-data)
    (remove-function command-error-function #'hel--record-main-cursor-error)
    (hel--delete-all-main-cursor-overlays)
    (hel-setup-mode-line :remove)))

(defun hel--initialize ()
  "Turn on `hel-local-mode' in current buffer if appropriate."
  (cond (hel-local-mode
         ;; Set Hel state according to new major-mode.
         (hel-switch-state (hel-initial-state)))
        ((not (minibufferp))
         (hel-local-mode 1))))

(defun hel--fundamental-mode-hack (_)
  "Activate `hel-local-mode' in current buffer if it is in `fundamental-mode'.
Emacs sometimes creates random empty buffers in `fundamental-mode'.
For these buffers `after-change-major-mode-hook' is not called, so
they remain invisible to `define-globalized-minor-mode'. This function
ensures `hel-local-mode' is activated in such cases."
  (when (and (eq major-mode 'fundamental-mode)
             (null hel-local-mode))
    (hel-local-mode 1)))

(hel-define-advice select-window (:after (&rest _))
  (hel-set-emacs-cursor))

(hel-advice-add 'use-global-map :after #'hel-update-active-keymaps-a)
(hel-advice-add 'use-local-map  :after #'hel-update-active-keymaps-a)

;;; ESC, C-i and C-m keys

(defun hel-esc (map)
  "Translate `\\e' to `escape' while Hel is active.
In a text terminal, translate only if no further event arrives within
`hel-esc-delay' seconds. In a GUI frame, translate only if
`hel-want-C-left-bracket-esc' is non-nil."
  (if (and (not hel-inhibit-esc)
           (or hel-local-mode
               (active-minibuffer-window))
           (let ((keys (this-single-command-keys)))
             (and (length> keys 0)
                  (= (aref keys (1- (length keys))) ?\e)))
           (if (display-graphic-p)
               hel-want-C-left-bracket-esc
             (sit-for hel-esc-delay)))
      (prog1 [escape]
        (when defining-kbd-macro
          (end-kbd-macro)
          (setq last-kbd-macro (vconcat last-kbd-macro [escape]))
          (start-kbd-macro t t)))
    map))

(defun hel-setup-terminal-keys (frame)
  "Make Emacs correctly handle ESC, and distinguish TAB from C-i and RET
from C-m."
  (with-selected-frame frame
    (if (eq t (terminal-live-p (frame-terminal frame)))
        ;; Text terminal.
        ;; Guard to run only once per terminal: `input-decode-map' is
        ;; terminal-local, but this function runs once per frame.
        (unless (terminal-parameter nil 'hel--terminal-keys-set-up)
          (set-terminal-parameter nil 'hel--terminal-keys-set-up t)
          ;; Kitty keyboard protocol:
          ;; https://sw.kovidgoyal.net/kitty/keyboard-protocol/
          (define-key input-decode-map "\e[105;5u" [C-i])
          (define-key input-decode-map "\e[109;5u" [C-m])
          (keymap-set input-decode-map
                      "ESC" `( menu-item ""
                               ,(keymap-lookup input-decode-map "ESC")
                               :filter hel-esc)))
      ;; GUI Emacs
      (keymap-set input-decode-map "C-i" [C-i])
      (keymap-set input-decode-map "C-m" [C-m])
      (unless (terminal-parameter nil 'hel--terminal-keys-set-up)
        (set-terminal-parameter nil 'hel--terminal-keys-set-up t)
        (keymap-set input-decode-map
                    "ESC" `( menu-item ""
                             ,(keymap-lookup input-decode-map "ESC")
                             :filter hel-esc))))))

;;; Hel states

(defmacro hel-define-state (state doc &rest body)
  "Define new Hel STATE.
DOC is a general description and shows up in all docstrings.
BODY is executed each time the state is enabled or disabled.

Optional KEY keyword arguments:

`:keymap'        Keymap that will be active while Hel is in STATE.
               Can be accessed later via `hel-STATE-state-map' variable
               or `hel-state-property' function.

`:main-cursor'   The face of the main cursor when Hel is in STATE.

`:secondary-cursor'
               The faces of the secondary cursors when Hel is in STATE.

`:input-method'  When non-nil Hel will activate the enabled input method
               on switching to STATE.

`:modes'         A list of major and minor modes for which Hel’s initial
               state is STATE. Use `hel-set-initial-state' to register
               additional modes later.

`:tag'           Mode-line tag shown while Hel is in STATE.  Either a string,
               or a zero-argument function returning a string. Can be accessed
               later via `hel-state-property' function.

Also two hooks are defined which are run each time Hel enter or exit STATE:
- `hel-STATE-state-enter-hook'
- `hel-STATE-state-exit-hook'

\(fn STATE DOC [[KEY VAL]...] BODY...)"
  (declare (indent defun)
           (doc-string 2)
           (debug ( &define name
                    [&optional stringp]
                    [&rest [keywordp sexp]]
                    def-body)))
  (-let* ((state-name (concat (capitalize (symbol-name state)) " state"))
          (symbol     (intern (format "hel-%s-state" state)))
          (variable   symbol)
          (keymap     (intern (format "%s-map" symbol)))
          (enter-hook (intern (format "%s-enter-hook" symbol)))
          (exit-hook  (intern (format "%s-exit-hook" symbol)))
          ;; collect keywords
          ((kwargs . body) (hel-split-keyword-args body))
          ((&plist :keymap keymap-value
                   :main-cursor :secondary-cursor :input-method :modes :tag)
           kwargs))
    ;; macro expansion
    `(progn
       ;; State variable
       (hel-defvar-permanent-local ,variable nil ,(format "Non nil if Hel is in %s." state-name))
       ;; Hooks
       (defvar ,enter-hook nil ,(format "Hooks to run on entry %s." state-name))
       (defvar ,exit-hook  nil ,(format "Hooks to run on exit %s." state-name))
       ;; Keymap
       (defvar ,keymap ,(or keymap-value '(make-sparse-keymap))
         ,(format "Global keymap for Hel %s." state-name))
       ;; Save state properties in `hel-state-properties' for runtime lookup.
       (setf (alist-get ',state hel-state-properties)
             (list :name         ,state-name
                   :variable     ',variable
                   :function     ',symbol
                   :keymap       ,keymap
                   :main-cursor  ,main-cursor
                   :secondary-cursor ,secondary-cursor
                   :input-method ,input-method
                   :modes        ,modes
                   :tag          ,tag))
       ;; State function
       (defun ,symbol (&optional arg)
         ,(format "Switch Hel to %s.
When ARG is non-positive integer and Hel is in %s — disable it.\n\n%s"
                  state-name state-name doc)
         (interactive)
         (if (and (numberp arg) (< arg 1))
             ;; disable STATE
             (when (eq hel-state ',state)
               (setq hel-state nil
                     hel-previous-state ',state
                     ,variable nil)
               ,@body
               (run-hooks ',exit-hook))
           ;; enable STATE
           (unless hel-local-mode (hel-local-mode))
           (hel-disable-current-state)
           (setq hel-state ',state
                 ,variable t)
           (let ((input-method-activate-hook nil)
                 (input-method-deactivate-hook nil))
             ,(if input-method
                  '(activate-input-method hel-input-method)
                '(deactivate-input-method)))
           ,@body
           ;; Switch color and shape of all cursors.
           ;; main cursor
           (setq hel-extend-selection nil)
           (hel-set-emacs-cursor)
           ;; secondary cursors
           (when hel-multiple-cursors-mode
             (hel-save-window-scroll
               (hel-save-main-cursor
                 (dolist (cursor (hel-all-secondary-cursors))
                   (hel-with-secondary-cursor cursor
                     (setq hel-extend-selection nil))))))
           (run-hooks ',enter-hook))
         (hel-update-active-keymaps)
         (force-mode-line-update)))))

(defun hel-state-p (symbol)
  "Return non-nil if SYMBOL corresponds to Hel state."
  (assq symbol hel-state-properties))

(defun hel-switch-state (state)
  "Switch Hel into STATE."
  (if (eq state hel-state)
      (progn
        (hel-update-active-keymaps)
        (hel-set-emacs-cursor))
    ;; else
    (-> (hel-state-property state :function)
        (funcall 1))))

(defun hel-switch-to-initial-state ()
  (hel-switch-state (hel-initial-state)))

(defun hel-disable-current-state ()
  "Disable current Hel state."
  (when hel-state
    (-> (hel-state-property hel-state :function)
        (funcall -1))))

(defun hel-state-property (state property)
  "Return the value of PROPERTY for STATE.
PROPERTY is a keyword as used by `hel-define-state'.
STATE is the state's symbolic name.

`hel-state-property' is a generalized variable, i.e. and you can use it as
PLACE in `setf'."
  (-> (alist-get state hel-state-properties)
      (plist-get property)))

(gv-define-setter hel-state-property (value state property)
  `(setf (-> (alist-get ,state hel-state-properties)
             (plist-get ,property))
         ,value))

(defun hel-initial-state (&optional buffer)
  "Return the state in which Hel should start in BUFFER."
  (with-current-buffer (or buffer (current-buffer))
    (or (if (minibufferp) 'insert)
        ;; Check minor modes
        (cl-loop for (mode) in minor-mode-map-alist
                 when (and (boundp mode)
                           (symbol-value mode))
                 thereis (hel-initial-state-for-mode mode))
        ;; Check major mode
        (hel-initial-state-for-mode major-mode t)
        ;; Temporarily strip Hel's emulation keymaps to inspects the major
        ;; mode's own bindings.
        (let ((hel-mode-map-alist nil))
          (if (hel-letters-are-self-insert-p) 'normal 'emacs)))))

(defun hel-initial-state-for-mode (mode &optional follow-parent checked-modes)
  "Return the Hel state to use for MODE or its alias.
The initial state for MODE should be set beforehand by the
`hel-set-initial-state' function.

If FOLLOW-PARENT is non-nil, also check parent modes of MODE and its alias.

CHECKED-MODES is used internally and should not be set initially."
  (when (memq mode checked-modes)
    (error "Circular reference detected in ancestors of `%s'\n%s"
           major-mode checked-modes))
  (let ((mode-alias (if-let* ((func (symbol-function mode))
                              ((symbolp func)))
                        func)))
    (or (->> hel-state-properties
             (-any (-lambda ((state . properties))
                     (if-let* ((modes (plist-get properties :modes))
                               ((or (memq mode modes)
                                    (if mode-alias
                                        (memq mode-alias modes)))))
                         state))))
        (if-let* ((follow-parent)
                  (parent (get mode 'derived-mode-parent)))
            (hel-initial-state-for-mode parent t (cons mode checked-modes)))
        (if-let* ((follow-parent)
                  (mode-alias)
                  (parent (get mode-alias 'derived-mode-parent)))
            (hel-initial-state-for-mode parent t
                                        (cons mode-alias checked-modes))))))

(defun hel-set-initial-state (mode state)
  "Set the Hel initial STATE for the major MODE.
MODE and STATE should be symbols."
  ;; Remove current settings.
  (-each hel-state-properties
    (-lambda ((_ . plist))
      (cl-symbol-macrolet ((modes (plist-get plist :modes)))
        (setf modes (delq mode modes)))))
  ;; Add new settings.
  (cl-pushnew mode (-> hel-state-properties
                       (map-elt state)
                       (map-elt :modes))))

(defun hel-setup-mode-line (&optional remove?)
  ;; state tag
  (cl-symbol-macrolet
      ((section '(hel-local-mode (:eval (hel-state-mode-line-tag))))
       (modeline (default-value 'mode-line-format)))
    (cond (remove?
           (setq-default mode-line-format (remove section modeline)))
          ((not (member section modeline))
           (setq-default mode-line-format (cons section modeline)))))
  ;; number of cursors, search info
  (let ((section '(hel-local-mode hel-mode-line-info)))
    (if remove?
        (cl-callf2 remove section mode-line-misc-info)
      (add-to-list 'mode-line-misc-info section))))

(cl-defun hel-state-mode-line-tag (&optional (state hel-state))
  "Return the STATE tag for modeline."
  (when state
    (let ((tag (pcase (hel-state-property state :tag)
                 ((and (pred functionp) fun)
                  (funcall fun))
                 (tag tag)))
          (face (let ((face (intern (format "hel-%s-state-tag" state))))
                  (if (facep face)
                      face
                    'mode-line-emphasis))))
      (when (stringp tag)
        (propertize tag
                    'face face
                    'help-echo (hel-state-property state :name)
                    'mouse-face 'mode-line-highlight)))))

;;; Normal, Insert and Emacs states

(hel-define-state normal
  "Normal state."
  :tag " NORMAL"
  :keymap (define-keymap :full t :suppress t)
  :main-cursor 'hel-normal-state-main-cursor
  :secondary-cursor 'hel-normal-state-secondary-cursor)

(hel-define-state insert
  "Insert state."
  :tag " INSERT"
  :main-cursor 'hel-insert-state-main-cursor
  :secondary-cursor 'hel-insert-state-secondary-cursor
  :input-method t
  ;; The text typed in Insert state becomes the selection. The mark of each
  ;; cursor keeps the place where the typing started.
  (if hel-insert-state
      (progn
        (setq hel-undo--previous-command-kind 'other
              hel--insert-tick (buffer-chars-modified-tick))
        (hel-with-each-cursor
          (deactivate-mark)
          (set-marker (mark-marker) (point)))
        (hel--repeat-start-insert-session-recording))
    ;; else
    (hel-push-point)
    (if (and (eql hel--insert-tick (buffer-chars-modified-tick))
             hel--selections-before-insert)
        ;; Nothing was typed, and the command did not change the buffer:
        ;; the selections stay as they were.
        (hel-set-selections hel--selections-before-insert)
      ;; The selection is the way that point went from the start of the
      ;; typing, as for a motion.
      (hel-with-each-cursor
        (let ((start (mark t)))
          (hel-select (hel-range start (point))
                      (if (< start (point)) 1 -1)))))
    (setq hel--selections-before-insert nil
          hel--insert-tick nil)
    (hel--repeat-finish-insert-session-recording)))

(hel-define-state emacs
  "Emacs state."
  :main-cursor 'hel-emacs-state-main-cursor
  (setq hel-extend-selection nil)
  (deactivate-mark)
  ;; Emacs commands know nothing of secondary cursors, so a buffer in
  ;; Emacs state has none.
  (when hel-emacs-state
    (hel-disable-multiple-cursors-mode)))

;; There is no Visual state on `v', but a global flag and a command to switch it.
(hel-define-command hel-extend-selection (&optional arg)
  "Toggle extending the selection.
ARG works as for a minor mode. Interactively, toggle, or with a prefix argument
enable when it is positive and disable otherwise. From Lisp, toggle when ARG is
`toggle', disable when ARG is zero or negative, and enable otherwise, also when
ARG is nil."
  :multiple-cursors t
  (interactive (list (if current-prefix-arg
                         (prefix-numeric-value current-prefix-arg)
                       'toggle)))
  (setq hel-extend-selection (pcase arg
                               ('toggle
                                (not hel-extend-selection))
                               ((pred numberp)
                                (not (< arg 1)))
                               (_ t)))
  (unless hel-executing-command-for-secondary-cursor
    (hel-set-emacs-cursor)))

;;; Keymaps

(defun hel-update-active-keymaps ()
  "Rebuild `hel-mode-map-alist' for the current Hel state.
It is likely that you need `hel-maybe-update-active-keymaps' instead."
  (setq hel-mode-map-alist
        (if-let* ((state hel-state))
            ;; Order matters: the first found binding will be accepted,
            ;; so earlier keymaps has higher priority.
            `(
              ;; Edebug takes precedence over all other keymaps
              ,@(if (bound-and-true-p edebug-mode)
                    (list `(edebug-mode . ,edebug-mode-map)))
              ;; Multiple cursors related keys should take precedence over
              ;; all others when `hel-multiple-cursors-mode' is active.
              ,@(if-let* ((hel-multiple-cursors-mode)
                          (map (hel-get-nested-hel-keymap
                                hel-multiple-cursors-mode-map state)))
                    (list `(hel-multiple-cursors-mode . ,map)))
              ;; Hel buffer local overriding map
              ,@(if-let* ((map (hel-get-nested-hel-keymap
                                hel-overriding-local-map state)))
                    (list `(:hel-overriding-local-map . ,map)))
              ;; Hel keymaps nested in other keymaps
              ,@(-keep (lambda (keymap)
                         ;; Unless already collected above.
                         (unless (eq keymap hel-multiple-cursors-mode-map)
                           (if-let* ((hel-map (hel-get-nested-hel-keymap keymap state)))
                               (cons (hel-minor-mode-for-keymap keymap) hel-map))))
                       (current-active-maps))
              ;; Main state keymap
              ,(cons (hel-state-property state :variable)
                     (hel-state-property state :keymap))))))

(defun hel--keymap-fingerprint-changed-p ()
  "Return non-nil if `hel-mode-map-alist' must be rebuilt."
  (let* ((needed (+ 10 (* 2 (+ (length minor-mode-overriding-map-alist)
                               (length minor-mode-map-alist)))))
         (vec (if (and hel--keymap-fingerprint
                       (<= needed (length hel--keymap-fingerprint)))
                  hel--keymap-fingerprint
                (setq hel--keymap-fingerprint (make-vector needed nil))))
         (i 0)
         (changed nil))
    ;; `record' must be a macro. If we make it a lambda that captures and
    ;; assigns to VEC, I and CHANGED, none of the three can stay in a stack
    ;; slot: the byte compiler moves each one into a cons cell, so that the
    ;; lambda and the code around it share a value. That is three cons cell
    ;; allocations per call, and this runs after every command. A macro
    ;; expands inline with no extra allocations.
    (cl-macrolet ((record (form)
                    `(let ((object ,form))
                       (unless (eq (aref vec i) object)
                         (aset vec i object)
                         (setq changed t))
                       (cl-incf i))))
      ;; Every source `current-active-maps' is built from, plus some extra
      ;; that `hel-update-active-keymaps' reads.
      (record hel-state)
      (record hel-multiple-cursors-mode)
      (record (bound-and-true-p edebug-mode))
      (record hel-overriding-local-map)
      (record overriding-terminal-local-map)
      (record overriding-local-map)
      (record (get-char-property (point) 'keymap))
      (record (get-char-property (point) 'local-map))
      (record (current-local-map))
      (record (current-global-map))
      (cl-loop for (mode . keymap) in minor-mode-overriding-map-alist
               when (and (boundp mode)
                         (symbol-value mode))
               do (record mode)
                  (record keymap))
      (cl-loop for (mode . keymap) in minor-mode-map-alist
               when (and (boundp mode)
                         (symbol-value mode))
               do (record mode)
                  (record keymap)))
    ;; If a minor mode was turned off, `i' will be smaller than the recorded
    ;; count. Comparing the count catches this.
    (unless (= i hel--keymap-fingerprint-length)
      (setq hel--keymap-fingerprint-length i
            changed t))
    changed))

(defun hel-maybe-update-active-keymaps ()
  "Rebuild `hel-mode-map-alist' if anything it is built from has changed."
  (when (hel--keymap-fingerprint-changed-p)
    (hel-update-active-keymaps)))

(defun hel-update-active-keymaps-a (&rest _)
  "Rebuild `hel-mode-map-alist', ignoring the advised function's arguments."
  (hel-update-active-keymaps))

(defun hel-minor-mode-for-keymap (keymap)
  "Return the minor mode associated with KEYMAP or t if it doesn't have one."
  (when (symbolp keymap)
    (cl-callf symbol-value keymap))
  (or (car (rassq keymap minor-mode-overriding-map-alist))
      (car (rassq keymap minor-mode-map-alist))
      t))

(defun hel-get-nested-hel-keymap (keymap state &optional ignore-parent)
  "Get from KEYMAP the nested keymap associated with Hel STATE.
If IGNORE-PARENT is non-nil then Hel STATE keymap nested in KEYMAPs parent
keymap will be ignored."
  (when (and keymap state)
    (let* ((key (vector (intern (format "%s-state" state))))
           (hel-map (lookup-key keymap key)))
      (if (and hel-map
               (hel-nested-keymap-p hel-map)
               (not (and-let* ((ignore-parent)
                               (parent (keymap-parent keymap))
                               ((eq (lookup-key parent key)
                                    hel-map))))))
          hel-map))))

(defun hel-create-nested-hel-keymap (keymap state)
  "Create a nested keymap for Hel STATE inside the given KEYMAP."
  (let ((hel-map (make-sparse-keymap))
        (key (vector (intern (format "%s-state" state))))
        (prompt (format "Hel keymap for %s"
                        (or (hel-state-property state :name)
                            (format "%s state" state)))))
    (hel-set-keymap-prompt hel-map prompt)
    (define-key keymap key hel-map)
    hel-map))

(defun hel-set-keymap-prompt (keymap prompt)
  "Set the prompt-string of the KEYMAP to PROMPT."
  (delq (keymap-prompt keymap) keymap)
  (when prompt
    (setcdr keymap (cons prompt (cdr keymap)))))

(defun hel-nested-keymap-p (keymap)
  "Return non-nil if KEYMAP is a Hel nested keymap."
  (and-let* ((prompt (keymap-prompt keymap))
             ((string-prefix-p "Hel keymap" prompt)))))

;;;###autoload (autoload 'hel-keymap-set "hel" nil t)
(defun hel-keymap-set (keymap &rest args)
  "Bind KEY to DEFINITION in KEYMAP.

STATE is an optional keyword argument that restricts the binding to
a Hel modal state. Can be a symbol or list of symbols.

KEY and DEFINITION arguments are like those in `keymap-set'.
If DEFINITION is nil, the corresponding key binding will be removed from KEYMAP.
Any number of KEY / DEFINITION pairs can be provided.

Without STATE, this function works like `keymap-set' except that multiple
keybindings can be set at once.

Example:

   (hel-keymap-set keymap :state \\='(normal emacs)
      \"f\" \\='foo
      \"b\" nil) ; unbind

\(fn KEYMAP [:state STATE] &rest [KEY DEFINITION]...)"
  (declare (indent defun))
  (-let* ((((&plist :state) . args) (hel-split-keyword-args args))
          (maps (if state
                    (-map (lambda (state)
                            (cl-assert (hel-state-p state) t "Unknown Hel state")
                            (or (hel-get-nested-hel-keymap keymap state t)
                                (hel-create-nested-hel-keymap keymap state)))
                          (ensure-list state))
                  (list keymap)))
          (_ (cl-assert (cl-evenp (length args)) nil
                        "The number of [KEY DEFINITION] pairs is not even"))
          ((bind unbind) (->> args
                              (-partition 2)
                              (-separate #'-second-item)))
          (unbind (-flatten unbind)))
    (dolist (map maps)
      (-each unbind (lambda (key)
                      (keymap-unset map key t)))
      (-each bind (-lambda ((key definition))
                    (keymap-set map key definition)))))
  keymap)

;;;###autoload (autoload 'hel-keymap-global-set "hel" nil t)
(defun hel-keymap-global-set (&rest args)
  "Create keybinding from KEY to DEFINITION in `global-map'.

STATE is an optional keyword argument that restricts the binding to
a Hel modal state. Can be a symbol or list of symbols.

KEY, DEFINITION arguments are like those of `keymap-global-set'.
If DEFINITION is nil, then keybinding will be remove from keymap.
Any number of KEY DEFINITION pairs are accepted.

Without STATE, this function works like `keymap-global-set' except that
multiple keybindings can be set at once.

Example:

   (hel-keymap-global-set :state \\='(normal emacs)
      \"f\" \\='foo
      \"b\" nil) ; unbind

\(fn [:state STATE] &rest [KEY DEFINITION]...)"
  (declare (indent defun))
  (-let* ((((&plist :state) . args) (hel-split-keyword-args args))
          (maps (if state
                    (-map (lambda (state)
                            (cl-assert (hel-state-p state) t "Unknown Hel state")
                            (hel-state-property state :keymap))
                          (ensure-list state))
                  (list (current-global-map)))))
    (cl-assert (cl-evenp (length args)) nil
               "The number of [KEY DEFINITION] pairs is not even")
    (dolist (map maps)
      (cl-loop for (key definition) on args by #'cddr
               do (if definition
                      (keymap-set map key definition)
                    (keymap-unset map key t))))))

(defun hel-keymap-local-set (&rest args)
  "Create keybinding from KEY to DEFINITION in current buffer local keymap.
It is the one that is set with `use-local-map' and in most cases it is the
major-mode keymap — i.e. it is shared with all other buffers in the same
major mode.

STATE is an optional keyword argument that restricts the binding to
a Hel modal state. Can be a symbol or list of symbols.

KEY, DEFINITION arguments are like those of `keymap-set'.
If DEFINITION is nil, then keybinding will be remove from keymap.
Any number of KEY DEFINITION pairs are accepted.

\(fn [:state STATE] &rest [KEY DEFINITION]...)"
  (declare (indent defun))
  (let ((local-map (or (current-local-map)
                       (-doto (make-sparse-keymap)
                         (use-local-map)))))
    (apply #'hel-keymap-set local-map args)))

(defun hel-keymap-overriding-set (&rest args)
  "Create buffer-local keybindings from KEY to DEFINITION for Hel STATE which
take precedence over all others.

STATE is an optional keyword argument that restricts the binding to
a Hel modal state. Can be a symbol or list of symbols.

\(fn [:state STATE] &rest [KEY DEFINITION]...)"
  (declare (indent defun))
  (unless hel-overriding-local-map
    (setq hel-overriding-local-map (make-sparse-keymap)))
  (apply #'hel-keymap-set hel-overriding-local-map args)
  (hel-update-active-keymaps))

;;; Remember reader functions results

(defmacro hel-remember-reader-results (function-symbol)
  "Remember the reader function result to reuse it later.
FUNCTION-SYMBOL names a function that takes a prompt as its first argument,
and return users answer, like `read-char' does.

Calls to the same reader with equal prompts rewrite the saved answer,
so different questions must have distinct prompts."
  `(hel-define-advice ,function-symbol
       (:around (func &rest args) hel-remember-reader-results)
     "Reuse saved answers when sharing or repeating command input."
     (if (or hel-multiple-cursors-mode
             hel--repeat-recording
             hel--repeat-replaying)
         (let* ((prompt (car-safe args))
                (key (list ,(symbol-name function-symbol) prompt)))
           ;; Distinguish a saved nil result from a missing entry.
           (pcase (assoc key hel--reader-results)
             (`(,_ . ,answer) answer)
             (_
              (if hel--repeat-replaying
                  ;; We are replaying but no answer saved.
                  (user-error "No saved input for %s" ,(symbol-name function-symbol))
                ;; Else remember the answer.
                (let ((answer (apply func args)))
                  (push (cons key answer) hel--reader-results)
                  answer)))))
       ;; else
       (apply func args))))

(hel-remember-reader-results read-key)
(hel-remember-reader-results read-char)
(hel-remember-reader-results read-quoted-char)
(hel-remember-reader-results read-string)
(hel-remember-reader-results read-from-kill-ring)
(hel-remember-reader-results read-char-from-minibuffer)
(hel-remember-reader-results read-char-by-name) ; is used by `insert-char'
(hel-remember-reader-results register-read-with-preview)

;;; Command loop hooks

(defun hel--pre-command-hook ()
  "Hook run before each command is executed. See `pre-command-hook'."
  (unless hel-executing-command-for-secondary-cursor
    (setq hel-this-command this-command
          hel--main-cursor-error nil
          hel--default-font-height nil)
    (setq hel--selection-record (list (current-buffer) (mark t) mark-active
                                      hel-extend-selection))
    (hel--repeat-start-recording)
    (cond (hel-normal-state
           (hel--single-undo-step-beginning))
          (hel-insert-state
           (hel--maybe-split-undo-step)))))

(defun hel--post-command-hook ()
  "Hook run after each command is executed. See `post-command-hook'."
  (unless hel-executing-command-for-secondary-cursor
    (when (and hel-multiple-cursors-mode
               (not (eq hel-this-command #'ignore))
               ;; TODO: This condition skips keyboard macros. We need to handle
               ;; them! They will generate actual commands that are also run in
               ;; the command loop.
               (functionp hel-this-command))
      ;; Wrap in `condition-case' to protect this function from being removed
      ;; from `post-command-hook', because the function throwing the error is
      ;; unconditionally removed from it.
      (condition-case err
          (progn
            (when (hel--command-for-all-cursors-p hel-this-command)
              (->> (hel--execute-command-for-all-secondary-cursors hel-this-command)
                   (hel--handle-command-errors (hel--main-cursor-error))))
            (when (hel--merge-cursors-p hel-this-command)
              (hel-merge-overlapping-selections)))
        (error
         (setq hel--repeat-recording nil)
         (hel--repeat-discard-insert-session-recording)
         (message "[Hel] error while executing command for secondary cursor: %s"
                  (error-message-string err)))
        (quit
         (setq hel--repeat-recording nil)
         (hel--repeat-discard-insert-session-recording))))
    (hel--repeat-finish-recording)
    (when hel-normal-state
      (condition-case err
          (hel--single-undo-step-end)
        (error
         (message "[Hel] error while closing the undo step: %s"
                  (error-message-string err)))))
    (unless (eq hel--selection-owner (selected-window))
      (hel--switch-selection-owner))
    (setq hel-this-command nil
          hel--reader-results nil
          hel--selection-record nil)
    (hel-maybe-update-active-keymaps)))

(put 'hel--pre-command-hook 'permanent-local-hook t)
(put 'hel--post-command-hook 'permanent-local-hook t)

(defun hel--preserve-prefix-map ()
  "Keep the invoking prefix keymap active through numeric arguments.
In Normal state, when an argument command follows a prefix key, resume
that keymap so the argument can be entered after the prefix."
  (when-let* ((hel-normal-state)
              (keys (this-single-command-keys))
              ((length> keys 1))
              (map (key-binding (substring keys 0 -1)))
              ((keymapp map)))
    (set-transient-map map (lambda ()
                             (memq this-command '(digit-argument
                                                  negative-argument))))))

;;; Running a command for every cursor
;;
;; Emacs runs a command for the main cursor, and `hel--post-command-hook'
;; runs it for each secondary cursor. The `multiple-cursors' property of
;; the command decides whether it runs for them:
;; - t         for all cursors
;; - nil       property explicitly set: only for the main cursor
;; - no value  property not present: prompt the user and permanently store
;;             the choice in `hel-whitelist-file'

(defun hel--execute-command-for-all-cursors (command)
  "Call COMMAND interactively for each cursor, the main one first.
Then merge the cursors whose selections overlap, when the `merge-selections'
property of COMMAND asks for it. An error of COMMAND at the main cursor is
signalled again at the end, so the caller sees it as the command loop
reports it."
  (setq hel--main-cursor-error nil)
  (condition-case err
      (hel--call-interactively command)
    (error (hel--record-main-cursor-error err)))
  (when (hel--command-for-all-cursors-p command)
    (->> (hel--execute-command-for-all-secondary-cursors command)
         (hel--handle-command-errors (hel--main-cursor-error))))
  (when (hel--merge-cursors-p command)
    (hel-merge-overlapping-selections))
  (-when-let ((condition . data) (hel--main-cursor-error))
    (signal condition data)))

(defun hel--command-for-all-cursors-p (command)
  "Return non-nil when COMMAND runs for the secondary cursors too.
The `multiple-cursors' property of COMMAND decides. For a command without
the property, ask the user and remember the answer. A command that Hel
does not support with multiple cursors runs only for the main cursor, and
the user gets a message."
  (when hel-multiple-cursors-mode
    (cond ((and (symbolp command)
                (get command 'hel-unsupported))
           (message "%S is not supported with multiple cursors" command)
           nil)
          ;; If it's a lambda, we can't know if it's supported or not —
          ;; so go ahead and assume it's ok.
          ((not (symbolp command)))
          ;; If command has `multiple-cursors' property assigned — use it,
          ;; else promt user and permanently store the decision.
          ((if-let* ((val (plist-member (symbol-plist command) 'multiple-cursors)))
               (-second-item val)
             (hel--prompt-for-unknown-command command))))))

(defun hel--execute-command-for-all-secondary-cursors (command)
  "Call COMMAND interactively for each secondary cursor, in buffer order.
An error at one cursor does not stop the others. Return the errors as
a list of (CURSOR . ERROR), in buffer order."
  (let (errors)
    (hel-save-window-scroll
      (hel-save-main-cursor
        ;; `syntax-ppss' reuses an earlier parse only for a position after it.
        ;; In buffer order every cursor finds such a parse; in reverse order
        ;; none does, and each cursor parses the buffer from its start.
        (dolist (cursor (hel-all-secondary-cursors :sort))
          (condition-case err
              (hel-with-secondary-cursor cursor
                (hel--call-interactively command))
            (error
             (push (cons cursor err) errors))))
        ;; After the command, the command loop deactivates the mark of the
        ;; main cursor when any run of the command has set `deactivate-mark',
        ;; as an edit does. The secondary cursors must follow, so that all
        ;; cursors end in one form. Only a cursor with an active mark has
        ;; anything to deactivate, and in Insert state no cursor has one.
        (when deactivate-mark
          (dolist (cursor (hel-all-secondary-cursors))
            (when (overlay-get cursor 'mark-active)
              (hel-with-secondary-cursor cursor
                (deactivate-mark)))))))
    (nreverse errors)))

(defun hel--call-interactively (command)
  "Run COMMAND, simulating the parts of the command loop that makes sense for
secondary cursor."
  (unless (eq command 'ignore)
    (let ((this-command command))
      (call-interactively command))))

(defun hel--merge-cursors-p (command)
  "Return non-nil if regions need to be merged after COMMAND."
  (and hel-multiple-cursors-mode
       (cond ((symbolp command)
              (let ((val (get command 'merge-selections)))
                (cond ((symbolp val)
                       (symbol-value val))
                      ((functionp val)
                       (funcall val)))))
             ((functionp command) ;; COMMAND is a lambda
              t))))

;;; Repeat

(cl-defstruct (hel--repeat-command
               (:constructor hel--repeat-command-create)
               (:copier nil))
  "A command and the input needed to repeat it at the current selections.
Input values are shared and must be treated as read-only."
  (symbol nil :documentation "The interactive command symbol to invoke.")
  (prefix nil :documentation "The command's raw prefix argument.")
  (event nil :documentation "The command's original `last-command-event'.")
  (reader-results nil :documentation "\
See `hel--reader-results' and `hel-remember-reader-results'.")
  (inserted-text nil :documentation "\
The main cursor's final Insert text, or nil for an ordinary command.
A string, including the empty string, means the command is an Insert entry
whose resulting insertion points receive this text when repeated."))

(cl-defstruct (hel--repeat-recording (:constructor hel--repeat-recording-create))
  (depth nil :documentation "The command's recursive-edit depth.")
  (command nil :documentation "The `hel--repeat-command' instance."))

(cl-defstruct (hel--repeat-insert-session
               (:constructor hel--repeat-insert-session-create))
  (command nil :documentation "The `hel--repeat-command' instance.")
  (begin nil :documentation "Marker before the main cursor's inserted text.")
  (end nil :documentation "Marker after the main cursor's inserted text."))

(defun hel--repeat-start-recording ()
  "Start recording a Normal-state command marked for repeat.
Record only commands with `hel-repeat' property set to `edit' or `selection'."
  (setq hel--repeat-recording nil)
  (when (and hel-normal-state
             (not hel--repeat-replaying)
             (symbolp this-command)
             (memq (get this-command 'hel-repeat) '(edit selection)))
    (setq hel--reader-results nil)
    (setq hel--repeat-recording
          (hel--repeat-recording-create
           :depth (recursion-depth)
           :command (hel--repeat-command-create
                     :symbol this-command
                     ;; We run this in pre-command-hook where the incoming
                     ;; argument is still in `prefix-arg', not yet in
                     ;; `current-prefix-arg'.
                     :prefix prefix-arg
                     :event last-command-event)))))

(defun hel--repeat-finish-recording ()
  "Finish the current command's repeat recording."
  (cl-symbol-macrolet
      ((recording hel--repeat-recording)
       (recording-depth   (hel--repeat-recording-depth recording))
       (recording-command (hel--repeat-recording-command recording))
       (command-symbol    (hel--repeat-command-symbol recording-command))
       (command-reader-results (hel--repeat-command-reader-results recording-command)))
    (condition-case err
        (when (and recording
                   (= recording-depth (recursion-depth)))
          (if (hel--main-cursor-error)
              (hel--repeat-discard-insert-session-recording)
            ;; else
            (setf command-reader-results hel--reader-results)
            (unless hel--repeat-insert-session
              (pcase (get command-symbol 'hel-repeat)
                ('edit      (setq hel--last-edit recording-command))
                ('selection (setq hel--last-selection-command recording-command)))))
          (setq recording nil))
      (error
       (setq recording nil)
       (hel--repeat-discard-insert-session-recording)
       (message "[Hel] Cannot record repeat: %s" (error-message-string err))))))

(defun hel--repeat-start-insert-session-recording ()
  "Start recording the Insert state session."
  (hel--repeat-discard-insert-session-recording)
  (when (and hel--repeat-recording
             (not hel--repeat-replaying))
    (setq hel--repeat-insert-session
          (hel--repeat-insert-session-create
           :command (hel--repeat-recording-command hel--repeat-recording)
           :begin (copy-marker (point))
           :end   (copy-marker (point) t)))))

(defun hel--repeat-finish-insert-session-recording ()
  "Finish recording the Insert state session."
  (cl-symbol-macrolet ((insert-session hel--repeat-insert-session)
                       (command (hel--repeat-insert-session-command insert-session))
                       (begin   (hel--repeat-insert-session-begin insert-session))
                       (end     (hel--repeat-insert-session-end insert-session)))
    (when insert-session
      (unwind-protect
          (condition-case err
              (progn
                (setf (hel--repeat-command-inserted-text command)
                      (buffer-substring-no-properties begin end))
                (setq hel--last-edit command))
            (error
             (message "[Hel] Cannot record repeat: %s" (error-message-string err))))
        (hel--repeat-discard-insert-session-recording)))))

(defun hel--repeat-discard-insert-session-recording ()
  "Discard recording the Insert state session."
  (when hel--repeat-insert-session
    (set-marker (hel--repeat-insert-session-begin hel--repeat-insert-session) nil)
    (set-marker (hel--repeat-insert-session-end hel--repeat-insert-session) nil)
    (setq hel--repeat-insert-session nil)))

(defun hel--repeat-play (category count)
  "Repeat the saved command COUNT times on the current selections.
CATEGORY of command to repeat: `selection' or `edit'."
  (unless (< 0 count)
    (user-error "Repeat count must be positive"))
  (let* ((hel--repeat-replaying t)
         (record (or (pcase category
                       ('selection hel--last-selection-command)
                       ('edit hel--last-edit))
                     (user-error "No %s to repeat" category)))
         (command (hel--repeat-command-symbol record))
         (current-prefix-arg (hel--repeat-command-prefix record))
         (last-command-event (hel--repeat-command-event record))
         (hel--reader-results (hel--repeat-command-reader-results record))
         (text (hel--repeat-command-inserted-text record)))
    (dotimes (_ count)
      (hel-with-single-undo-step
        (hel--execute-command-for-all-cursors command)
        (when (and hel-insert-state text)
          (unwind-protect
              (hel-with-each-cursor (insert text))
            ;; Leaving Insert is a separate command when typing normally.
            (setq deactivate-mark nil)
            (hel-normal-state 1)))
        (when deactivate-mark (deactivate-mark))))))

;;; Error handling

(defun hel--record-main-cursor-error (error &rest _)
  "Remember the ERROR that the command loop reports.
The command loop reports the error at the main cursor before
`post-command-hook' runs the command for the secondary cursors.
`hel-mode' adds this function to `command-error-function'."
  (setq hel--main-cursor-error (cons (recursion-depth) error)))

(defun hel--main-cursor-error ()
  "Return the error of the current command at the main cursor, or nil."
  (-let [(depth . error) hel--main-cursor-error]
    (if (eql depth (recursion-depth))
        error)))

(defun hel--handle-command-errors (main-error secondary-errors)
  "Remove cursors that throw an error.
Before deleting, save the cursors positions, so that the user can bring
the deleted ones back with `hel-restore-cursors'.

MAIN-ERROR is the error at the main cursor, or nil. SECONDARY-ERRORS is
a list of (CURSOR . ERROR) for each secondary CURSOR where the command
signalled ERROR, in buffer order."
  ;; There are errors, ...
  (when (and (or main-error secondary-errors)
             ;; ... but not all cursors throw an error.
             (not (and main-error (= (length secondary-errors)
                                     (length (hel-all-secondary-cursors))))))
    (let ((n-removed (+ (length secondary-errors)
                        (if main-error 1 0)))
          (error-message (error-message-string
                          (or main-error
                              (-let [(_ . error) (-first-item secondary-errors)]
                                error)))))
      (setq hel--selections-history (hel-selections))
      (-each secondary-errors (-lambda ((cursor . _error))
                                (hel--delete-secondary-cursor cursor)))
      ;; When the main cursor failed, the nearest secondary cursor becomes the
      ;; main one.
      (when main-error
        (hel-make-cursor-main (or (hel-next-secondary-cursor (point))
                                  (hel-previous-secondary-cursor (point)))))
      (hel-auto-multiple-cursors-mode)
      (message "[Hel] %s: n-removed %d %s, %s restores %s"
               error-message
               n-removed
               (if (= n-removed 1) "cursor" "cursors")
               (substitute-command-keys "\\[hel-restore-cursors]")
               (if (= n-removed 1) "it" "them")))))

;;; Undo

(hel-defvar-permanent-local hel--in-single-undo-step nil
  "Non-nil while we are in the single undo step.")

(defun hel--single-undo-step-beginning ()
  "Open an undo step.
All following buffer modifications are grouped together as a single
action. The step is terminated with `hel--single-undo-step-end'."
  (unless (or hel--in-single-undo-step
              (eq buffer-undo-list t))
    (setq hel--in-single-undo-step t)
    (when (car-safe buffer-undo-list)
      (undo-boundary))
    (setq hel--buffer-undo-list-pointer buffer-undo-list
          hel--undo-selections (hel-selections))))

(defun hel--single-undo-step-end ()
  "Finalize undo step started by `hel--single-undo-step-beginning'."
  (when hel--in-single-undo-step
    (unwind-protect
        (unless (or (eq buffer-undo-list t)
                    (eq buffer-undo-list hel--buffer-undo-list-pointer)
                    ;; Do not record undo step when the command replayed
                    ;; the undo history instead of editing the buffer.
                    ;;
                    ;; Recognises a replay done by `undo'
                    (hel--buffer-undo-list-tip-is-redo-record-p)
                    ;; Recognises a replay done by `undo-redo'
                    (not (hel--buffer-undo-list-pointer-reachable-p)))
          (hel--merge-undo-step))
      (setq hel--in-single-undo-step nil
            hel--buffer-undo-list-pointer nil
            hel--undo-selections nil))))

(defun hel--buffer-undo-list-tip-is-redo-record-p ()
  "Return non-nil if the tip of `buffer-undo-list' was produced by an undo.
Emacs marks such records in `undo-equiv-table'."
  (let ((undo-list buffer-undo-list))
    (while (and (consp undo-list) (null (car undo-list)))
      (setq undo-list (cdr undo-list)))
    (gethash undo-list undo-equiv-table)))

(defun hel--buffer-undo-list-pointer-reachable-p ()
  "Return non-nil if `hel--buffer-undo-list-pointer' is still part of
`buffer-undo-list'."
  (let ((tail buffer-undo-list))
    (while (and (consp tail)
                (not (eq tail hel--buffer-undo-list-pointer)))
      (setq tail (cdr tail)))
    (eq tail hel--buffer-undo-list-pointer)))

(defun hel--merge-undo-step ()
  "Merge everything up to `hel--buffer-undo-list-pointer' in single undo step."
  ;; Remove undo boundaries (nil elements) from `buffer-undo-list' withing
  ;; current undo step. Also remove number entries -- they move point during
  ;; undo, and we handle cursors positions manually to synchronize main cursor
  ;; with secondary ones.
  (let ((undo-list (hel-destructive-filter
                    (lambda (i) (or (numberp i) (null i)))
                    buffer-undo-list
                    hel--buffer-undo-list-pointer)))
    (if (eq undo-list hel--buffer-undo-list-pointer)
        ;; The command recorded nothing in undo list.
        (setq buffer-undo-list undo-list)
      ;; Else put on the both ends of the undo step records that hold the
      ;; positions of every cursor, so that undo can put the cursors back.
      (setq buffer-undo-list
            (cons `(apply hel--undo-step-start ,(hel-selections))
                  undo-list))
      (let ((tail undo-list))
        (while (not (eq (cdr tail) hel--buffer-undo-list-pointer))
          (setq tail (cdr tail)))
        (setcdr tail (cons `(apply hel--undo-step-end ,hel--undo-selections)
                           hel--buffer-undo-list-pointer))))))

(defun hel-commit-undo-checkpoint ()
  "Finish current undo step and starts the new one.
What was edited so far becomes one undo step, and what follows starts
a new one."
  (if hel--in-single-undo-step
      (progn
        (hel--single-undo-step-end)
        (hel--single-undo-step-beginning))
    (undo-boundary)))

(defun hel-commit-undo-checkpoint-a (&rest _)
  "Finish current undo step and starts the new one.
For use as `:before' advice on a function that edits the buffer on its
own, so that its edit becomes an undo step separate from the typing
around it."
  (hel-commit-undo-checkpoint))

(defun hel--undo-split-between-p (previous current)
  "Return non-nil if the undo step must be split between two operations.
PREVIOUS and CURRENT are kinds as returned by `hel-undo--command-kind'."
  (let ((spaces '(typing-first-space typing-consecutive-space))
        (typing '(typing-other typing-first-space typing-consecutive-space)))
    (cond
     ;; Anything that is not typing starts a step of its own.
     ((and (memq previous typing)
           (not (memq current typing)))
      t)
     ;; A single space belongs to the word that follows it, so that one undo
     ;; takes back a whole word:  "abc |d" does not split, "abc  |d" does.
     ((eq previous 'typing-first-space)
      nil)
     ;; Typing, spacing and everything else are three different kinds.
     (t
      (let ((p (if (memq previous spaces) 'space previous))
            (c (if (memq current spaces) 'space current)))
        (not (eq p c)))))))

(defun hel--maybe-split-undo-step ()
  "Split the undo step when the kind of editing changes.
Does nothing when `hel-want-fine-undo' is nil."
  (when hel-want-fine-undo
    (let ((previous hel-undo--previous-command-kind)
          (current (hel-undo--command-kind)))
      (setq hel-undo--previous-command-kind current)
      (when (hel--undo-split-between-p previous current)
        (hel-commit-undo-checkpoint)))))

(defun hel-undo--command-kind ()
  "Classify the command that is about to run, for `hel-want-fine-undo'.
Return one of the symbols:
- `typing-other'
- `typing-first-space'
- `typing-consecutive-space'
- `other'."
  (if (hel-self-insert-command-p this-command)
      (if (eq last-command-event ?\s)
          (if (memq hel-undo--previous-command-kind '(typing-first-space
                                                      typing-consecutive-space))
              'typing-consecutive-space
            'typing-first-space)
        'typing-other)
    'other))

(defun hel--undo-step-start (cursors)
  "This function always called from `buffer-undo-list' during undo by
`primitive-undo' function. It is the first one from a pair of functions:
`hel--undo-step-start' and `hel--undo-step-end', which are executed
at beginning and end of a single undo step and restores main and secondary
cursors selections after undo/redo step.

CURSORS is a list of cursor values, as `hel-selections' returns it."
  (push `(apply hel--undo-step-end ,cursors)
        buffer-undo-list))

(defun hel--undo-step-end (cursors)
  "This function always called from `buffer-undo-list' during undo by
`primitive-undo' function. It is the second one from a pair of functions:
`hel--undo-step-start' and `hel--undo-step-end', which are executed
at beginning and end of a single undo step and restores main and secondary
cursors selections after undo/redo step.

CURSORS is a list of cursor values, as `hel-selections' returns it."
  (hel-set-selections cursors)
  (push `(apply hel--undo-step-start ,cursors)
        buffer-undo-list))

;;; Input-method

(defun hel-activate-input-method ()
  "Enable input method in Hel states with `:input-method' property set."
  (when (and hel-local-mode hel-state)
    (setq hel-input-method current-input-method)
    (unless (hel-state-property hel-state :input-method)
      (let ((input-method-activate-hook nil)
            (input-method-deactivate-hook nil))
        (deactivate-input-method)))))

(defun hel-deactivate-input-method ()
  "Disable input method in all states."
  (setq hel-input-method nil))

(put 'hel-activate-input-method 'permanent-local-hook t)
(put 'hel-deactivate-input-method 'permanent-local-hook t)

(defmacro hel-with-input-method (&rest body)
  "Execute body with current input method active."
  (declare (indent defun))
  `(if hel-input-method
       (unwind-protect
           (progn
             (remove-hook 'input-method-activate-hook #'hel-activate-input-method t)
             (remove-hook 'input-method-deactivate-hook #'hel-deactivate-input-method t)
             (prog2
                 (activate-input-method hel-input-method)
                 (progn ,@body)
               (deactivate-input-method)))
         (add-hook 'input-method-activate-hook #'hel-activate-input-method 90 t)
         (add-hook 'input-method-deactivate-hook #'hel-deactivate-input-method 90 t))
     ;; else
     ,@body))

(defun hel--with-input-method-a (orig-fun &rest args)
  (hel-with-input-method
    (apply orig-fun args)))

(hel-advice-add 'read-char :around #'hel--with-input-method-a)
;; (hel-advice-add 'read-char-from-minibuffer :around #'hel--with-input-method-a)

(defun hel--refresh-input-method-a (orig-fun &rest args)
  "Refresh `hel-input-method'."
  (cond ((not hel-local-mode)
         (apply orig-fun args))
        ((hel-state-property hel-state :input-method)
         (apply orig-fun args))
        (t
         (let ((current-input-method hel-input-method))
           (apply orig-fun args)))))

(hel-advice-add 'toggle-input-method :around #'hel--refresh-input-method-a)

;;; Make a window own the selection
;;
;; `Point' belongs to the window, while `mark' belongs to the buffer.
;; The selection (region) consists of `point' and `mark', so when focus moves
;; into another window `point' jumps, while `mark' stays in place. So we need to
;; manually manage selections per window. The selected window owns the selection
;; in the buffer. The other windows that show the buffer keep theirs in the
;; window parameter `hel--selection' until they are selected again.
;;
;; The owner changes around a command, in three steps:
;;
;; 1. `hel--pre-command-hook' takes a snapshot of the selection of the
;;    current buffer into `hel--selection-record'.
;;
;; 2. The command runs. It may select another window, and it may change the
;;    selection too: a mouse click deactivates the mark.
;;
;; 3. `hel--post-command-hook' checks whether the selected window is still the
;;    owner. If it is not, `hel--switch-selection-owner' saves the snapshot in
;;    the window that the user left. Then it decides which selection the new
;;    window gets:
;;
;;    - The `mark' and `mark-active' are the same as in the snapshot. Then the
;;      command only moved the user into another window and the new window gets
;;      back the selection that it remembers.
;;
;;    - The `mark' or `mark-active' differs from the snapshot. Then the command
;;      made a selection of its own, for example a command that moves into
;;      another window and selects a word there. This selection stays.
;;
;;    Then the new window becomes the owner. The window that the user left
;;    stores the snapshot.

(cl-defstruct (hel--window-selection
               (:constructor hel--window-selection-create)
               (:copier nil))
  "The selection that a window saves while it is not the owner.
BUFFER is the buffer that the selection belongs to. POINT is a marker
at the point of the window, and MARK a marker at the mark. ACTIVE and
EXTENDING are the values of `mark-active' and `hel-extend-selection'."
  buffer point mark active extending)

(defun hel--switch-selection-owner ()
  "Make the selected window the owner of the current buffer's selection.
When ownership changes, save the selection in the previous owner's window
parameter `hel--selection', then restore the selection saved by the newly
selected window.

Do not restore a saved selection if the command has changed the mark or its
active state; this preserves selections made by the command. If the previous
owner is no longer live or no longer displays this buffer, its selection cannot
be saved. A window with no saved selection, or one whose point has moved since,
gets no active selection, and the mark stays where it is. A buffer that has
never had an owner keeps its selection."
  (let ((window (selected-window))
        (owner hel--selection-owner)
        (buffer (current-buffer)))
    (when (eq (window-buffer window) buffer)
      (when owner
        ;; A record of another buffer says nothing about this one: the
        ;; command did not touch the selection of this buffer.
        (-let [(mark active? extending?)
               (if (eq (car hel--selection-record) buffer)
                   (cdr hel--selection-record)
                 (list (mark t) mark-active hel-extend-selection))]
          (when (and (window-live-p owner)
                     (eq (window-buffer owner) buffer))
            (hel--save-window-selection owner mark active? extending?))
          ;; The `mark' and `mark-active' are the same as in the snapshot.
          ;; Then the command only moved the user into another window and the
          ;; new window gets back the selection that it remembers.
          (when (and (eql mark (mark t))
                     (eq active? mark-active))
            (hel--restore-window-selection window))))
      (hel--forget-window-selection window)
      (setq hel--selection-owner window))))

(defun hel--save-window-selection (window mark active? extending?)
  "Save in WINDOW the selection of the current buffer.
The selection is the point of WINDOW and MARK, a position or nil.
ACTIVE? says whether the region is active, and EXTENDING? whether
motions extend the selection."
  (let ((saved (or (window-parameter window 'hel--selection)
                   (set-window-parameter
                    window 'hel--selection
                    (hel--window-selection-create :point (make-marker)
                                                  :mark (make-marker))))))
    (setf (hel--window-selection-buffer saved) (current-buffer))
    (setf (hel--window-selection-active saved) active?)
    (setf (hel--window-selection-extending saved) extending?)
    (set-marker (hel--window-selection-point saved) (window-point window))
    (set-marker (hel--window-selection-mark saved) mark)))

(defun hel--window-selection (window)
  "Return the selection of WINDOW in the current buffer.
WINDOW must show the current buffer. Use the buffer's selection when WINDOW
is selected or owns that selection. Otherwise use WINDOW's saved selection
if it belongs to this buffer and its point matches WINDOW's point. Without
that match, return a bare cursor at WINDOW's point: the saved mark would
describe a selection that the user never made."
  (let ((pos (window-point window))
        (saved (window-parameter window 'hel--selection)))
    (cond ((or (eq window (selected-window))
               (eq window hel--selection-owner))
           (hel--selection-from pos (mark t) (region-active-p)))
          ((and saved
                (eq (hel--window-selection-buffer saved) (current-buffer))
                (eql (marker-position (hel--window-selection-point saved)) pos))
           (hel--selection-from pos
                                (marker-position (hel--window-selection-mark saved))
                                (hel--window-selection-active saved)))
          (t (hel--selection-from pos nil nil)))))

(defun hel--restore-window-selection (window)
  "Give the current buffer the selection saved in WINDOW.
The saved selection is out of date when it belongs to another buffer, or
when the point of WINDOW has moved since it was saved: with the old mark,
the moved point would make a selection that the user never made. Without
an up-to-date saved selection the region is inactive and motions do not
extend, but the mark stays where it is."
  (let* ((saved (window-parameter window 'hel--selection))
         (valid? (and saved
                      (eq (hel--window-selection-buffer saved)
                          (current-buffer))
                      (eql (marker-position (hel--window-selection-point saved))
                           (window-point window))))
         ;; The region of the buffer is the region of another window, so it
         ;; must not become the primary selection.
         (select-active-regions nil)
         (was-extending? hel-extend-selection))
    (deactivate-mark)
    (setq hel-extend-selection nil)
    (when valid?
      (set-marker (mark-marker)
                  (marker-position (hel--window-selection-mark saved)))
      (setq hel-extend-selection (hel--window-selection-extending saved))
      (when (hel--window-selection-active saved)
        (activate-mark)))
    ;; The color of the cursor shows whether motions extend.
    (unless (eq was-extending? hel-extend-selection)
      (hel-set-emacs-cursor))))

(defun hel--forget-window-selection (window)
  "Forget the selection saved in WINDOW."
  ;; A remembered selection holds markers, and every marker slows down the
  ;; edits of its buffer.
  (when-let* ((saved (window-parameter window 'hel--selection)))
    (setf (hel--window-selection-buffer saved) nil)
    (set-marker (hel--window-selection-point saved) nil)
    (set-marker (hel--window-selection-mark saved) nil)))

;;; Multiple-cursor policies
;;;; Defaults

(defun hel-set-unsupported-command (symbol)
  "Prevent command from being executed while there are multiple cursors."
  (hel-advice-add symbol :around #'hel--unsupported-a)
  (put symbol 'hel-unsupported t))

(defun hel--unsupported-a (orig-fun &rest args)
  "Prevent command from being executed while there are multiple cursors."
  (unless (and hel-multiple-cursors-mode
               (called-interactively-p 'any))
    (apply orig-fun args)))

(defun hel-set-multiple-cursors-command (symbol)
  "Mark command to be executed for all cursors."
  (put symbol 'multiple-cursors t))

(defun hel-set-single-cursor-command (symbol)
  "Mark command to be executed only for main cursor."
  (put symbol 'multiple-cursors nil))

;; Execute following commands for ALL cursor.
(mapc #'hel-set-multiple-cursors-command
      '(append-next-kill
        back-to-indentation
        backward-char
        backward-delete-char-untabify
        backward-kill-word
        backward-list
        backward-paragraph
        backward-sexp
        backward-word
        beginning-of-line
        capitalize-word
        comment-dwim             ; gc
        default-indent-new-line
        delete-backward-char
        delete-blank-lines
        delete-char
        delete-forward-char
        downcase-word
        end-of-line
        eval-defun
        eval-expression
        exchange-point-and-mark
        fill-region              ; gq
        forward-char
        forward-list
        forward-paragraph
        forward-sexp
        forward-word
        hippie-expand
        indent-region            ; =
        indent-rigidly-left      ; >
        indent-rigidly-right     ; <
        insert-char              ; C-x 8 RET
        join-line
        just-one-space
        keyboard-quit            ; C-g
        kill-line
        kill-region
        kill-ring-save
        kill-whole-line
        kill-word
        left-char
        left-word
        move-beginning-of-line
        move-end-of-line
        newline
        newline-and-indent
        next-line
        org-cycle
        org-delete-backward-char
        org-force-self-insert
        org-indent-region
        org-metaup
        org-return
        org-self-insert-command
        previous-line
        quoted-insert            ; C-q
        repeat
        right-char
        right-word
        self-insert-command
        set-mark-command
        transpose-chars
        transpose-lines
        transpose-paragraphs
        transpose-regions
        transpose-sexps
        upcase-word
        yank
        yank-pop
        zap-to-char))

;; Execute following commands only for MAIN cursor.
(mapc #'hel-set-single-cursor-command
      '(browse-url-at-point      ; gx
        delete-other-windows
        describe-bindings
        describe-function
        describe-mode
        describe-prefix-bindings
        digit-argument
        edebug-next-mode
        eval-buffer
        exit-minibuffer
        find-file-at-point       ; gf
        hel-normal-state         ; <escape>
        kill-buffer-and-window
        minibuffer-complete-and-exit
        mouse-drag-region
        mouse-set-point
        mwheel-scroll
        negative-argument
        other-window
        quit-window
        repeat-complex-command
        save-buffer
        scroll-down-command
        scroll-up-command
        split-window-below
        split-window-right
        tab-bar-mouse-down-1
        tab-next
        tab-previous
        toggle-frame-fullscreen
        toggle-input-method
        top-level
        undefined
        undo
        undo-redo
        undo-fu-only-redo
        undo-fu-only-undo
        undo-tree-redo
        undo-tree-undo
        universal-argument
        universal-argument-more
        view-echo-area-messages
        windmove-down
        windmove-left
        windmove-right
        windmove-up))

;;;; User choices

(defun hel--prompt-for-unknown-command (command)
  "Ask the user whether the COMMAND should be executed for all cursors or not,
and remember the choice.

Return t if COMMMAND should be executed for all cursors."
  (let ((for-all? (ignore-error quit ;; treat "C-g" as answer "no"
                    (y-or-n-p (format "Do %S for all cursors?" command)))))
    (put command 'multiple-cursors for-all?)
    (if for-all?
        (push command hel-commands-to-run-for-all-cursors)
      (push command hel-commands-to-run-once))
    (hel-save-whitelists-into-file)
    for-all?))

(defun hel-load-whitelists ()
  "Load `hel-whitelist-file' file if not yet."
  (unless hel--whitelist-file-loaded
    (load hel-whitelist-file 'noerror 'nomessage)
    (setq hel--whitelist-file-loaded t)
    (-each hel-commands-to-run-for-all-cursors #'hel-set-multiple-cursors-command)
    (-each hel-commands-to-run-once #'hel-set-single-cursor-command)))

(defun hel--dump-whitelist (list-symbol)
  "Insert (setq \\='LIST-SYMBOL LIST-VALUE) into current buffer."
  (cl-symbol-macrolet ((value (symbol-value list-symbol)))
    (insert "(setq " (symbol-name list-symbol) "\n"
            "      '(")
    (newline-and-indent)
    (set list-symbol (-> value (sort (lambda (x y)
                                       (string< (symbol-name x)
                                                (symbol-name y))))))
    (-each value (lambda (cmd)
                   (insert (format "%S" cmd))
                   (newline-and-indent)))
    (insert "))")
    (newline)))

(defun hel-save-whitelists-into-file ()
  "Save users preferences which commands to execute for one cursor
and which for all to `hel-whitelist-file' file."
  (with-temp-file hel-whitelist-file
    (emacs-lisp-mode)
    (insert ";; -*- mode: emacs-lisp; lexical-binding: t -*-")
    (newline)
    (insert ";; This file is automatically generated by Hel.")
    (newline)
    (insert ";; It keeps track of your preferences for running commands with multiple cursors.")
    (newline)
    (newline)
    (hel--dump-whitelist 'hel-commands-to-run-for-all-cursors)
    (newline)
    (hel--dump-whitelist 'hel-commands-to-run-once)))

;;; .
(provide 'hel-core)
;;; hel-core.el ends here
