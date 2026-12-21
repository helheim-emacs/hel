;;; hel-repeat-tests.el --- Repeat contracts -*- lexical-binding: t -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'hel-test-helpers
         (expand-file-name "hel-test-helpers"
                           (file-name-directory (or load-file-name buffer-file-name))))

(defmacro hel-repeat-test-with (input &rest body)
  "Run BODY with INPUT and no saved repeat operations."
  (declare (indent 1))
  `(let ((hel--last-edit nil)
         (hel--last-selection-command nil))
     (hel-test-with #'fundamental-mode ,input ,@body)))

(ert-deftest hel-repeat-replace-char ()
  (hel-repeat-test-with "|abc def"
    (hel-test-press! "rxw")
    (hel-test-goto "def")
    (hel-test-press! ".")
    (should (equal (buffer-string) "xbc xef"))))

(ert-deftest hel-repeat-change-search ()
  (hel-repeat-test-with "|old old old"
    (hel-test-press! "miw*cnew<escape>n.n.")
    (should (equal (buffer-string) "new new new"))
    (should (hel--repeat-command-p hel--last-edit))
    (should (eq (hel--repeat-command-symbol hel--last-edit) 'hel-change))
    (should (equal (hel--repeat-command-inserted-text hel--last-edit) "new"))))

(ert-deftest hel-repeat-delete-quotes ()
  (hel-repeat-test-with "\"|one\" \"two\""
    (hel-test-press! "md\"")
    (hel-test-goto "two")
    (hel-test-press! ".")
    (should (equal (buffer-string) "one two"))))

(ert-deftest hel-repeat-replace-brackets ()
  (hel-repeat-test-with "[|one] [two]"
    (hel-test-press! "mr]}")
    (let ((answers (hel--repeat-command-reader-results hel--last-edit)))
      (should (eq (hel--repeat-command-event hel--last-edit) ?\]))
      (should (eq (alist-get '("read-key" "With pair: ")
                             answers nil nil #'equal)
                  ?})))
    (hel-test-goto "two")
    (hel-test-press! ".")
    (should (equal (buffer-string) "{one} {two}"))))

(ert-deftest hel-repeat-replacement-newlines-and-tags ()
  (hel-repeat-test-with "[|one] [two]"
    (hel-test-press! "m r ] RET")
    (hel-test-goto "two")
    (hel-test-press! ".")
    (should (equal (buffer-string) "\none\n\ntwo\n")))
  (hel-repeat-test-with "<a>|one</a> <a>two</a>"
    (hel-test-press! "m r x a RET b RET")
    (hel-test-goto "two")
    (hel-test-press! ".")
    (should (equal (buffer-string) "<b>one</b> <b>two</b>"))))

(ert-deftest hel-repeat-replacement-shares-input-across-cursors ()
  (hel-repeat-test-with "[|one] [two]"
    (hel-test-add-secondary-cursor 8)
    (hel-test-press! "m r ] }")
    (should (equal (buffer-string) "{one} {two}"))))

(ert-deftest hel-repeat-add-surround ()
  (hel-repeat-test-with "|one two"
    (hel-test-press! "miwms\"")
    (hel-test-goto "two")
    (hel-test-press! "miw.")
    (should (equal (buffer-string) "\"one\" \"two\""))))

(ert-deftest hel-repeat-tag-input ()
  (hel-repeat-test-with "|one two"
    (hel-test-press! "miwmsxbRET")
    (hel-test-goto "two")
    (hel-test-press! "miw.")
    (should (equal (buffer-string) "<b>one</b> <b>two</b>"))))

(ert-deftest hel-repeat-independent-histories ()
  (hel-repeat-test-with "|one two three"
    (hel-test-press! "miwgUw")
    (should (hel--repeat-command-p hel--last-edit))
    (should (hel--repeat-command-p hel--last-selection-command))
    (should (eq (hel--repeat-command-symbol hel--last-edit) 'hel-upcase))
    (should (eq (hel--repeat-command-symbol hel--last-selection-command)
                'hel-mark-word))
    (should-not (hel--repeat-command-inserted-text hel--last-edit))
    (should-not (hel--repeat-command-inserted-text hel--last-selection-command))
    (hel-test-press! "M-.")
    (should (equal (hel-test-selection) "two"))
    (hel-test-press! ".")
    (should (equal (buffer-string) "ONE TWO three"))))

(ert-deftest hel-repeat-surround-selection-commands ()
  (pcase-dolist (`(,key ,input ,inner ,around ,suffix)
                 '(("\"" "\"|one\" \"two\"" "two" "\"two\"" surround)
                   ("'" "'|one' 'two'" "two" "'two'" surround)
                   ("`" "`|one` `two`" "two" "`two`" surround)
                   ("(" "(|one) (two)" "two" "(two)" surround)
                   ("]" "[|one] [two]" "two" "[two]" surround)
                   ("}" "{|one} {two}" "two" "{two}" surround)
                   (">" "<|one> <two>" "two" "<two>" surround)
                   ("b" "(|one) [two]" "two" "[two]" brackets)
                   ("q" "'|one' \"two\"" "two" "\"two\"" quotes)
                   ("m" "(|one) \"two\"" "two" "\"two\"" any-pair)
                   ("!" "!|one! !two!" "two" "!two!" surround)))
    (dolist (kind '(inner around))
      (ert-info ((format "%s selection for %s" kind key))
        (hel-repeat-test-with input
          (hel-test-press! (concat (if (eq kind 'inner) "m i " "m a ") key))
          (let ((record hel--last-selection-command))
            (should (eq (hel--repeat-command-symbol record)
                        (intern (format "hel-mark-%s-%s" kind suffix))))
            (should (eq (hel--repeat-command-event record) (aref key 0)))
            (hel-test-goto "two")
            (hel-test-press! "M-.")
            (should (equal (hel-test-selection) (if (eq kind 'inner) inner around)))
            (should (eq hel--last-selection-command record))))))))

(ert-deftest hel-repeat-selection-original-event ()
  (hel-repeat-test-with "!|one! !two!"
    (hel-test-press! "mi!")
    (hel-test-goto "two")
    (hel-test-press! "M-.")
    (should (equal (hel-test-selection) "two"))))

(ert-deftest hel-repeat-insert-entry-placement ()
  (dolist (case '(("i" . "Xone Xtwo") ("a" . "oneX twoX")
                  ("c" . "X X")))
    (hel-repeat-test-with "|one two"
      (hel-test-press! (concat "miw" (car case) "X<escape>"))
      (hel-test-goto "two")
      (hel-test-press! "miw.")
      (should (equal (buffer-string) (cdr case)))
      (should (eq hel-state 'normal)))))

(ert-deftest hel-repeat-final-text-after-correction-and-movement ()
  (hel-repeat-test-with "|one two"
    (hel-test-press! "miwcabcDELd<left><escape>")
    (hel-test-goto "two")
    (hel-test-press! "miw.")
    (should (equal (buffer-string) "abd abd"))))

(ert-deftest hel-repeat-empty-change ()
  (hel-repeat-test-with "|one two"
    (hel-test-press! "miwc<escape>")
    (should (equal (hel--repeat-command-inserted-text hel--last-edit) ""))
    (hel-test-goto "two")
    (hel-test-press! "miw.")
    (should (equal (buffer-string) " "))
    (should (eq hel-state 'normal))))

(ert-deftest hel-repeat-multiple-cursors ()
  (hel-repeat-test-with "|abc def ghi jkl"
    (hel-test-add-secondary-cursor 5)
    (hel-test-press! "rx")
    (should (equal (buffer-string) "xbc xef ghi jkl"))
    (hel-test-press! ",")
    (hel-test-goto "ghi")
    (hel-test-add-secondary-cursor 13)
    (hel-test-press! ".")
    (should (equal (buffer-string) "xbc xef xhi xkl"))))

(ert-deftest hel-repeat-insert-multiple-cursors ()
  (hel-repeat-test-with "|one two three four"
    (hel-test-add-secondary-cursor 5)
    (hel-test-press! "miwcX<escape>")
    (hel-test-press! ",")
    (hel-test-goto "three")
    (hel-test-add-secondary-cursor 11)
    (hel-test-press! "miw.")
    (should (equal (buffer-string) "X X X X"))))

(ert-deftest hel-repeat-count-and-undo ()
  (hel-repeat-test-with "|abcdef"
    (hel-test-press! "d2.")
    (should (equal (buffer-string) "cdef"))
    (hel-test-press! "u")
    (should (equal (buffer-string) "bcdef"))
    (hel-test-press! "u")
    (should (equal (buffer-string) "abcdef"))))

(ert-deftest hel-repeat-insert-undo ()
  (hel-repeat-test-with "|one two"
    (hel-test-press! "miwcX<escape>")
    (hel-test-goto "two")
    (hel-test-press! "miw3.u")
    (should (equal (buffer-string) "X two"))
    (should (equal (hel-test-selection) "two"))))

(ert-deftest hel-repeat-missing-history ()
  (hel-repeat-test-with "|abc"
    (should-error (hel-repeat-edit) :type 'user-error)
    (should-error (hel-repeat-selection) :type 'user-error)))

(ert-deftest hel-repeat-cross-buffer ()
  (let ((hel--last-edit nil)
        (hel--last-selection-command nil))
    (hel-test-with #'fundamental-mode "|abc"
      (hel-test-press! "rx"))
    (hel-test-with #'fundamental-mode "|def"
      (hel-test-press! ".")
      (should (equal (buffer-string) "xef")))))

(ert-deftest hel-repeat-input-answers ()
  (dolist (multiple? '(nil t))
    (let ((hel-multiple-cursors-mode multiple?)
          (hel--repeat-replaying nil)
          (hel--repeat-recording
           (unless multiple? (hel--repeat-recording-create)))
          (hel--reader-results nil)
          (calls 0))
      (let ((reader (lambda (&rest _) (cl-incf calls) nil)))
        (should-not (read-char@hel-remember-reader-results reader "prompt"))
        (should-not (read-char@hel-remember-reader-results reader "prompt"))
        (should (= calls 1))
        (setq hel--repeat-replaying t)
        (should-not (read-char@hel-remember-reader-results reader "prompt"))
        (should-error (read-char@hel-remember-reader-results reader "missing")
                      :type 'user-error)
        (should (= calls 1))))))

(ert-deftest hel-repeat-input-answers-keeps-nested-answers ()
  (let ((hel--reader-results nil)
        (hel--repeat-recording (hel--repeat-recording-create))
        (hel--repeat-replaying nil))
    (should
     (equal
      (read-string@hel-remember-reader-results
       (lambda (&rest _)
         (read-from-kill-ring@hel-remember-reader-results
          (lambda (&rest _) "inside") "Inner: ")
         "outside")
       "Outer: ")
      "outside"))
    (setq hel--repeat-replaying t)
    (should (equal (read-string@hel-remember-reader-results #'ignore "Outer: ")
                   "outside"))
    (should (equal (read-from-kill-ring@hel-remember-reader-results #'ignore "Inner: ")
                   "inside"))))

(ert-deftest hel-repeat-discards-original-count ()
  (hel-repeat-test-with "|one two three four five six"
    (hel-test-press! "2miw")
    (hel-test-goto "three")
    (hel-test-press! "M-.")
    (should (equal (hel-test-selection) "three"))))

(ert-deftest hel-repeat-preserves-backward-direction ()
  (hel-repeat-test-with "one two |three four five six"
    (hel-test-press! "-2miw")
    (should (equal (hel-test-selection) "two three"))
    (hel-test-goto "five")
    (hel-test-press! "M-.")
    (should (equal (hel-test-selection) "five"))
    (hel-test-press! "M-.")
    (should (equal (hel-test-selection) "four five"))))

(ert-deftest hel-repeat-prefix-override ()
  (dolist (case '(("1M-." "three")
                  ("3M-." "three four five")))
    (-let [(keys expected) case]
      (hel-repeat-test-with "|one two three four five six"
        (hel-test-press! "2miw")
        (let ((record hel--last-selection-command))
          (hel-test-goto "three")
          (hel-test-press! keys)
          (should (equal (hel-test-selection) expected))
          (should (eq hel--last-selection-command record))
          (should-not (hel--repeat-command-prefix record))
          (hel-test-goto "one")
          (hel-test-press! "M-.")
          (should (equal (hel-test-selection) "one")))))))

(ert-deftest hel-repeat-raw-prefix-at-all-cursors ()
  (dolist (case '(("rx" "." nil)
                  ("2rx" "." nil)
                  ("0rx" "." nil)
                  ("-rx" "." -)
                  ("-2rx" "." -)
                  ("M-u r x" "." (4))
                  ("M-u M-u r x" "." (16))
                  ("2rx" "1." 1)
                  ("2rx" "0." 0)
                  ("2rx" "-." -)
                  ("2rx" "-2." -2)
                  ("-2rx" "2." 2)
                  ("M-u r x" "1." 1)
                  ("M-u r x" "M-u M-u ." (16))
                  ("2rx" "M-u ." (4))
                  ("2rx" "M-u M-u ." (16))))
    (-let [(record-keys repeat-keys expected) case]
      (hel-repeat-test-with "|abc\ndef"
        (hel-test-press! record-keys)
        (hel-test-add-secondary-cursor
         (save-excursion (forward-line 1) (point)))
        (let ((prefixes nil))
          (cl-letf (((symbol-function 'hel-replace-char)
                     (lambda (arg)
                       (interactive "P")
                       (push arg prefixes))))
            (hel-test-press! repeat-keys))
          (should (equal prefixes (list expected expected))))))))

(ert-deftest hel-repeat-object-growth ()
  (hel-repeat-test-with "(one (|two))"
    (hel-test-press! "mi(M-.")
    (should (equal (hel-test-selection) "one (two)"))))

(ert-deftest hel-repeat-count-after-prefix ()
  (hel-repeat-test-with "|one two three four five"
    (hel-test-press! "mi2w")
    (hel-test-goto "three")
    (hel-test-press! "M-.")
    (should (equal (hel-test-selection) "three")))
  (hel-repeat-test-with "(((|one))) (((two)))"
    (hel-test-press! "mi2(")
    (hel-test-goto "two")
    (hel-test-press! "M-.")
    (should (equal (hel-test-selection) "two"))))

(ert-deftest hel-repeat-discards-count-at-all-cursors ()
  (hel-repeat-test-with "|one two three four\nfive six seven eight"
    (hel-test-add-secondary-cursor (save-excursion (forward-line 1) (point)))
    (hel-test-press! "mi2w")
    (should (equal (hel-test-selections) '("one two" "five six")))
    (hel-test-press! "M-.")
    (should (equal (hel-test-selections)
                   '("one two three" "five six seven")))))

(ert-deftest hel-repeat-edit-variants ()
  (dolist (case '(("gU" "ONE TWO") ("gu" "one two") ("~" "one two")
                  ("d" " ")))
    (hel-repeat-test-with "|ONE TWO"
      (hel-test-press! (concat "miw" (car case)))
      (hel-test-goto "TWO")
      (hel-test-press! "miw.")
      (should (equal (buffer-string) (cadr case))))))

(ert-deftest hel-repeat-join-line ()
  (hel-repeat-test-with "|one\ntwo\nthree\nfour\n"
    (hel-test-press! "J")
    (hel-test-goto "three")
    (hel-test-press! ".")
    (should (equal (buffer-string) "one two\nthree four\n"))))

(ert-deftest hel-repeat-additional-edits ()
  (dolist (case '(("|one two" "miwD" "two" "miw." " ")
                  ("|one two" "p" "two" "miw." "oXne twoX")
                  ("|one two" "P" "two" "miw." "Xone Xtwo")
                  ("|one\ntwo\n" "] SPC" "two" "." "one\n\ntwo\n\n")
                  ("|one\ntwo\n" "[ SPC" "two" "." "\none\n\ntwo\n")))
    (-let [(input keys target replay expected) case]
      (hel-repeat-test-with input
        (kill-new "X")
        (hel-test-press! keys)
        (hel-test-goto target)
        (hel-test-press! replay)
        (should (equal (buffer-string) expected))))))

(ert-deftest hel-repeat-indent ()
  (dolist (key '("<" ">"))
    (hel-repeat-test-with "  |one\n  two\n"
      (hel-test-press! key)
      (hel-test-goto "two")
      (hel-test-press! ".")
      (should (= (save-excursion (goto-char (point-min)) (current-indentation))
                 (current-indentation)))
      (should (/= (current-indentation) 2)))))

(ert-deftest hel-repeat-rotate-content ()
  (dolist (case '(("M-)" "b c a") ("M-(" "c a b")))
    (hel-repeat-test-with "|a b c"
      (hel-test-add-secondary-cursor 3)
      (hel-test-add-secondary-cursor 5)
      (hel-test-press! (car case))
      (hel-test-press! ".")
      (should (equal (buffer-string) (cadr case))))))

(ert-deftest hel-repeat-align ()
  (hel-repeat-test-with "a|b\nccd\nefg\nhijkl"
    (hel-test-add-secondary-cursor 6)
    (hel-test-press! "&")
    (hel-disable-multiple-cursors-mode)
    (hel-test-goto "fg")
    (hel-test-add-secondary-cursor (point-max))
    (hel-test-press! ".")
    (should (equal (buffer-string) "a b\nccd\ne    fg\nhijkl"))))

(ert-deftest hel-repeat-comint-insert-entries ()
  (require 'comint)
  (dolist (case '(("i" hel-comint-insert "Xone Xtwo")
                  ("a" hel-comint-append "oXne tXwo")
                  ("I" hel-comint-insert-line "XXone two")
                  ("A" hel-comint-append-line "one twoXX")
                  ("c" hel-comint-change "Xne Xwo")))
    (-let [(key command expected) case]
      (let ((hel--last-edit nil))
        (hel-test-with #'comint-mode "|one two"
          (cl-letf (((symbol-function 'comint-after-pmark-p) (lambda () t)))
            (hel-test-press! (concat key "X<escape>"))
            (should (eq (hel--repeat-command-symbol hel--last-edit) command))
            (hel-test-goto "two")
            (hel-test-press! ".")
            (should (equal (buffer-string) expected))))))))

(ert-deftest hel-repeat-comint-change-from-output ()
  (require 'comint)
  (let ((hel--last-edit nil))
    (hel-test-with #'comint-mode "|output\n"
      (cl-letf (((symbol-function 'comint-after-pmark-p) (lambda () nil))
                ((symbol-function 'hel-comint--goto-process-mark)
                 (lambda () (hel-set-cursor (point-max)))))
        (hel-test-press! "cX<escape>")
        (should (eq (hel--repeat-command-symbol hel--last-edit)
                    'hel-comint-change))
        (hel-test-goto "output")
        (hel-test-press! ".")
        (should (equal (buffer-string) "output\nXX"))))))

(ert-deftest hel-repeat-builtin-indent ()
  (let ((hel--last-edit nil))
    (hel-test-with #'emacs-lisp-mode "(a\n|bb)\n(c\ndd)\n"
      (hel-test-press! "miw=")
      (should (eq (hel--repeat-command-symbol hel--last-edit) 'indent-region))
      (hel-test-goto "dd)")
      (hel-test-press! "miw.")
      (should (equal (buffer-string) "(a\n bb)\n(c\n dd)\n")))))

(ert-deftest hel-repeat-builtin-comment ()
  (let ((hel--last-edit nil))
    (hel-test-with #'emacs-lisp-mode "|one\ntwo\n"
      (hel-test-press! "miwgc")
      (should (eq (hel--repeat-command-symbol hel--last-edit) 'comment-dwim))
      (hel-test-goto "two")
      (hel-test-press! "miw.")
      (should (equal (buffer-string) ";; one\n;; two\n")))))

(ert-deftest hel-repeat-builtin-fill ()
  (dolist (case '(("gq" fill-paragraph) ("gQ" fill-region-as-paragraph)))
    (hel-repeat-test-with "|one two three four five six\n\none two three four five six\n"
      (setq-local fill-column 12)
      (hel-test-select "one two three four five six")
      (hel-test-press! (car case))
      (should (eq (hel--repeat-command-symbol hel--last-edit) (cadr case)))
      (hel-test-select "one two three four five six")
      (hel-test-press! ".")
      (should (equal (buffer-string)
                     "one two\nthree four\nfive six\n\none two\nthree four\nfive six\n")))))

(ert-deftest hel-repeat-line-entry-variants ()
  (dolist (case '(("I" "Xone\nXtwo\n") ("A" "oneX\ntwoX\n")
                  ("o" "one\nX\ntwo\nX\n")
                  ("O" "X\none\nX\ntwo\n")))
    (hel-repeat-test-with "|one\ntwo\n"
      (hel-test-press! (concat (car case) "X<escape>"))
      (hel-test-goto "two")
      (hel-test-press! ".")
      (should (equal (buffer-string) (cadr case))))))

(ert-deftest hel-repeat-linewise-change ()
  (hel-repeat-test-with "|old\nsecond\n"
    (hel-test-press! "miwcnew<escape>")
    (hel-test-goto "second")
    (hel-test-press! "x.")
    (should (equal (buffer-string) "new\nnew\n"))))

(ert-deftest hel-repeat-append-before-newline ()
  (hel-repeat-test-with "|one\ntwo\n"
    (hel-test-press! "xaX<escape>")
    (hel-test-goto "two")
    (hel-test-press! "x.")
    (should (equal (buffer-string) "oneX\ntwoX\n"))))

(ert-deftest hel-repeat-empty-insert-and-destination ()
  (hel-repeat-test-with "|abc"
    (hel-test-press! "i<escape>")
    (hel-test-press! ".")
    (should (equal (buffer-string) "abc"))
    (hel-test-press! "cX<escape>")
    (hel-test-goto "bc")
    (goto-char (point-max))
    (hel-set-cursor (point))
    (hel-test-press! ".")
    (should (equal (buffer-string) "XbcX"))))

(ert-deftest hel-repeat-insert-expansion-result ()
  (hel-repeat-test-with "|one two"
    (let ((expansions 0))
      (local-set-key (kbd "<f34>")
                     (lambda ()
                       (interactive)
                       (cl-incf expansions)
                       (delete-region (- (point) 2) (point))
                       (insert "expanded text")))
      (hel-test-press! "miwcxp<f34><escape>")
      (hel-test-goto "two")
      (hel-test-press! "miw.")
      (should (equal (buffer-string) "expanded text expanded text"))
      (should (= expansions 1)))))

(ert-deftest hel-repeat-insert-main-result-at-all-cursors ()
  (hel-repeat-test-with "|one two three four"
    (hel-test-add-secondary-cursor 5)
    (hel-test-press! "miwcX")
    ;; A completion can produce different text at different cursors.
    (insert "main")
    (hel-test-press! "<escape>,")
    (hel-test-goto "three")
    (hel-test-add-secondary-cursor 15)
    (hel-test-press! "miw.")
    (should (equal (buffer-string) "Xmain X Xmain Xmain"))))

(ert-deftest hel-repeat-failure-retains-history ()
  (hel-repeat-test-with "|abc def"
    (hel-test-press! "rx")
    (let ((before hel--last-edit))
      (cl-letf (((symbol-function 'read-char)
                 (lambda (&rest _) (signal 'quit nil))))
        (hel-test-press "r"))
      (should (equal before hel--last-edit))
      (hel-test-goto "def")
      (hel-test-press! ".")
      (should (equal (buffer-string) "xbc xef")))))

(ert-deftest hel-repeat-replay-error-cleans-context ()
  (hel-repeat-test-with "|abc def"
    (hel-test-press! "rx")
    (let ((before hel--last-edit))
      (setq buffer-read-only t)
      (should (hel-test-press "."))
      (setq buffer-read-only nil)
      (should (equal before hel--last-edit))
      (should-not hel--repeat-replaying)
      (hel-test-goto "def")
      (hel-test-press! ".")
      (should (equal (buffer-string) "xbc xef")))))

(ert-deftest hel-repeat-command-disappears ()
  (hel-repeat-test-with "|abc"
    (hel-test-press! "rx")
    (cl-letf (((symbol-function 'hel-replace-char) nil))
      (should-error (hel-repeat-edit)))
    (should (equal (buffer-string) "xbc"))))

(ert-deftest hel-repeat-input-sharing-policies ()
  (dolist (case '((nil nil 2) (t nil 1) (nil t 1)))
    (-let* (((multiple? recording? expected) case)
            (hel-multiple-cursors-mode multiple?)
            (hel--repeat-recording
             (and recording? (hel--repeat-recording-create)))
            (hel--repeat-replaying nil)
            (hel--reader-results nil)
            (calls 0)
            (reader (lambda (&rest _) (cl-incf calls) "answer")))
      (should (equal (read-string@hel-remember-reader-results reader "p") "answer"))
      (should (equal (read-string@hel-remember-reader-results reader "p") "answer"))
      (should (= calls expected)))))

(ert-deftest hel-repeat-disabling-discards-pending-insert ()
  (hel-repeat-test-with "|abc"
    (hel-test-press! "rx")
    (let ((before hel--last-edit))
      (hel-test-press! "iNEW")
      (let ((begin (hel--repeat-insert-session-begin hel--repeat-insert-session))
            (end (hel--repeat-insert-session-end hel--repeat-insert-session)))
        (hel-local-mode -1)
        (should-not (marker-buffer begin))
        (should-not (marker-buffer end))
        (should-not hel--repeat-insert-session)
        (should (equal before hel--last-edit))))))

(ert-deftest hel-repeat-read-only-recording-retains-history ()
  (hel-repeat-test-with "|abc def"
    (hel-test-press! "rx")
    (setq buffer-read-only t)
    (should (hel-test-press "r"))
    (setq buffer-read-only nil)
    (hel-test-goto "def")
    (hel-test-press! ".")
    (should (equal (buffer-string) "xbc xef"))))

(ert-deftest hel-repeat-newline-only-recording-needs-no-input ()
  (hel-repeat-test-with "|\nabc"
    (hel-test-press! "r")
    (let ((command hel--last-edit))
      (should command)
      (hel-test-press! ".")
      (should (equal (buffer-string) "\nabc"))
      (hel-test-goto "abc")
      (should (string-match-p "No saved input" (hel-test-press ".")))
      (should (equal command hel--last-edit))
      (should (equal (buffer-string) "\nabc")))))

(ert-deftest hel-repeat-surround-missing-pair-is-a-no-op ()
  (hel-repeat-test-with "[|one] bare [two]"
    (hel-test-press! "mr]}")
    (hel-test-goto "two")
    (hel-test-add-secondary-cursor 7)
    (hel-test-press! ".")
    (should (equal (buffer-string) "{one} bare {two}"))
    (should hel-multiple-cursors-mode)))

(ert-deftest hel-repeat-surround-no-pairs-retains-cursors ()
  (hel-repeat-test-with "[|one] bare two"
    (hel-test-press! "mr]}")
    (hel-test-goto "bare")
    (hel-test-add-secondary-cursor 12)
    (let ((selections (hel-selections))
          (command hel--last-edit))
      (hel-test-press! ".")
      (should (equal (hel-selections) selections))
      (should (equal command hel--last-edit))
      (should (equal (buffer-string) "{one} bare two")))))

(ert-deftest hel-repeat-sentence-edge ()
  (hel-repeat-test-with "|One.  Two.  Three."
    (hel-test-press! "]s")
    (hel-test-goto "Two")
    (hel-test-press! "M-.")
    (should (equal (hel-test-selection) "Two."))))

(ert-deftest hel-repeat-paragraph-edge ()
  (hel-repeat-test-with "|one\n\ntwo\n\nthree\n"
    (hel-test-press! "]p")
    (let ((before (point)))
      (hel-test-press! "M-.")
      (should (> (point) before)))))

(ert-deftest hel-repeat-count-does-not-leak-to-next-recording ()
  (hel-repeat-test-with "|one two three four"
    (hel-test-press! "2miw")
    (hel-test-goto "three")
    (hel-test-press! "miw")
    (hel-test-goto "one")
    (hel-test-press! "M-.")
    (should (equal (hel-test-selection) "one"))))

(ert-deftest hel-repeat-completion-result ()
  (hel-repeat-test-with "|one two"
    (let ((completions 0)
          (completion-at-point-functions
           (list (lambda ()
                   (list (- (point) 3) (point) '("expanded"))))))
      (local-set-key (kbd "<f34>")
                     (lambda ()
                       (interactive)
                       (cl-incf completions)
                       (completion-at-point)))
      (hel-test-press! "miwcexp<f34><escape>")
      (hel-test-goto "two")
      (hel-test-press! "miw.")
      (should (equal (buffer-string) "expanded expanded"))
      (should (= completions 1)))))

(ert-deftest hel-repeat-partial-error-deletes-only-failed-cursor ()
  (hel-repeat-test-with "|\nabc"
    (hel-test-press! "r")
    (hel-test-add-secondary-cursor 2)
    (hel-test-press! ".")
    (should-not hel-multiple-cursors-mode)
    (should (equal (buffer-string) "\nabc"))))

(ert-deftest hel-repeat-all-errors-retain-cursors ()
  (hel-repeat-test-with "|\nabc def"
    (hel-test-press! "r")
    (hel-test-goto "abc")
    (hel-test-add-secondary-cursor 6)
    (let ((before (hel-selections)))
      (should (hel-test-press "."))
      (should (equal (hel-selections) before))
      (should (equal (buffer-string) "\nabc def")))))

(ert-deftest hel-repeat-change-selects-result ()
  (hel-repeat-test-with "|one two"
    (hel-test-press! "miwcreplacement<escape>")
    (should (equal (hel-test-selections) '("replacement")))
    (should (eq (char-before) ?t))
    (hel-test-goto "two")
    (hel-test-press! "miw.")
    (should (equal (hel-test-selections) '("replacement")))
    (should (eq (char-before) ?t))))

(ert-deftest hel-repeat-change-places-and-undoes-all-cursors ()
  (hel-repeat-test-with "|one two three four"
    (hel-test-add-secondary-cursor 5)
    (hel-test-press! "miwcreplacement<escape>,")
    (hel-test-goto "three")
    (hel-test-add-secondary-cursor
     (save-excursion
       (goto-char (point-min))
       (search-forward "four")
       (match-beginning 0)))
    (hel-test-press! "miw.")
    (should (equal (hel-test-selections) '("replacement" "replacement")))
    (hel-test-press! "u")
    (should (equal (buffer-string) "replacement replacement three four"))
    (should (equal (hel-test-selections) '("three" "four")))))

(ert-deftest hel-repeat-main-error-promotes-successful-cursor ()
  (hel-repeat-test-with "|\nabc"
    (hel-test-press! "r")
    (hel-test-goto "abc")
    (hel-test-add-secondary-cursor 1)
    (should (hel-test-press "."))
    (should-not hel-multiple-cursors-mode)
    (should (= (point) 1))
    (should (equal (buffer-string) "\nabc"))))

(ert-deftest hel-repeat-emacs-state-finishes-pending-insert ()
  (hel-repeat-test-with "|abc"
    (hel-test-press! "rx")
    (let ((before hel--last-edit))
      (hel-test-press! "iNEW")
      (hel-emacs-state 1)
      (should-not hel--repeat-insert-session)
      (should-not (eq before hel--last-edit))
      (should (equal (hel--repeat-command-inserted-text hel--last-edit) "NEW"))
      (hel-normal-state 1)
      (hel-test-goto "bc")
      (hel-test-press! ".")
      (should (equal (buffer-string) "NEWxNEWbc")))))

(ert-deftest hel-repeat-insert-exit-before-command-error ()
  (hel-repeat-test-with "|abc"
    (local-set-key (kbd "<f34>")
                   (lambda ()
                     (interactive)
                     (hel-normal-state 1)
                     (user-error "Failure after Insert exit")))
    (hel-test-press! "iNEW")
    (should (hel-test-press "<f34>"))
    (should-not hel--repeat-insert-session)
    (should (equal (hel--repeat-command-inserted-text hel--last-edit) "NEW"))
    (hel-test-goto "abc")
    (hel-test-press! ".")
    (should (equal (buffer-string) "NEWNEWabc"))))

(ert-deftest hel-repeat-insert-capture-error-retains-history ()
  (hel-repeat-test-with "|abc"
    (hel-test-press! "rx")
    (let ((before hel--last-edit))
      (hel-test-press! "iNEW")
      (let* ((session hel--repeat-insert-session)
             (begin (hel--repeat-insert-session-begin session))
             (end (hel--repeat-insert-session-end session)))
        (cl-letf (((symbol-function 'buffer-substring-no-properties)
                   (lambda (&rest _) (error "Capture failed"))))
          (hel-normal-state 1))
        (should hel-normal-state)
        (should-not hel--repeat-insert-session)
        (should-not (marker-buffer begin))
        (should-not (marker-buffer end))
        (should (eq before hel--last-edit))))))

(provide 'hel-repeat-tests)
;;; hel-repeat-tests.el ends here
