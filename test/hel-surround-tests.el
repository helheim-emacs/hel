;;; hel-surround-tests.el --- Tests for surround -*- lexical-binding: t -*-
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;;; Commentary:
;;
;; The texts of the tests use the notation of `hel-test-helpers.el'.
;;
;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'hel)
(require 'hel-test-helpers
         (expand-file-name "hel-test-helpers"
                           (file-name-directory (or load-file-name buffer-file-name))))

(defvar-local hel-surround-tests-producer nil)

(hel-define-command hel-surround-tests-mark-inner (count)
  "Select inside the test producer's pair, COUNT levels outward."
  :multiple-cursors t
  :merge-selections t
  :repeat selection
  (interactive "p")
  (hel-surround-select-pair (hel-selection) hel-surround-tests-producer :inner count))

(hel-define-command hel-surround-tests-mark-around (count)
  "Select around the test producer's pair, COUNT levels outward."
  :multiple-cursors t
  :merge-selections t
  :repeat selection
  (interactive "p")
  (hel-surround-select-pair (hel-selection) hel-surround-tests-producer :around count))

(defun hel-surround-tests-bind-producer (key producer)
  "Bind KEY to PRODUCER in this test buffer's pair-selection maps."
  (setq-local hel-surround-tests-producer producer)
  (use-local-map (if (current-local-map)
                     (copy-keymap (current-local-map))
                   (make-sparse-keymap)))
  (hel-keymap-set (current-local-map) :state 'normal
    (concat "m i " key) #'hel-surround-tests-mark-inner
    (concat "m a " key) #'hel-surround-tests-mark-around)
  (hel-maybe-update-active-keymaps))

(defun hel-surround-tests--check (cases)
  "Check CASES, a list of (MODE TEXT COMMAND EXPECTED).
COMMAND is a key sequence.
EXPECTED is the text that COMMAND selects, or nil when COMMAND finds no
pair and leaves the selection as it is."
  (pcase-dolist (`(,mode ,text ,command ,expected) cases)
    (ert-info ((format "%S in %S" command text))
      (hel-test-with mode text
        (let ((before (hel-selection)))
          (hel-test-press! command)
          (if expected
              (should (equal (hel-test-selection) expected))
            (should (equal (hel-selection) before))))))))

(ert-deftest hel-surround-command-arguments-are-user-facing ()
  (hel-test-with #'text-mode "|text"
    (-each '((hel-surround 2 . 3)
             (hel-surround-delete 0 . 0)
             (hel-surround-replace 0 . 0)
             (hel-mark-inner-surround 1 . 1)
             (hel-mark-around-surround 1 . 1))
      (-lambda ((command . arity))
        (should (commandp command))
        (should (equal (func-arity command) arity))))))

(ert-deftest hel-surround-selection-bindings ()
  "Surround selection keys select inside or around their pair."
  (pcase-dolist (`(,text ,keys ,inner ,around)
                 '(("( fo|o )" "()b" "foo" "( foo )")
                   ("[ fo|o ]" "[]" "foo" "[ foo ]")
                   ("{ fo|o }" "{}" "foo" "{ foo }")
                   ("< fo|o >" "<>" "foo" "< foo >")
                   ("\"fo|o\"" "\"" "foo" "\"foo\"")
                   ("'fo|o'" "'" "foo" "'foo'")
                   ("`fo|o`" "`" "foo" "`foo`")
                   ("/fo|o/" "/" "foo" "/foo/")
                   ("zfo|oz" "z" "foo" "zfooz")))
    (-each (string-to-list keys)
      (lambda (key)
        (hel-surround-tests--check
         (list (list 'text-mode text (format "m %c" key) inner)
               (list 'text-mode text (format "m i %c" key) inner)
               (list 'text-mode text (format "m a %c" key) around)))))))

(ert-deftest hel-surround-selection-cancellation-keeps-text ()
  (-each '("m" "m i" "m a")
    (lambda (prefix)
      (-each '("ESC" "<escape>" "C-g")
        (lambda (key)
          (hel-test-with #'text-mode "(fo|o)"
            (should (equal (hel-test-press (concat prefix " " key)) "Quit"))
            (should (equal (hel-test-render) "(fo|o)"))))))))

(ert-deftest hel-surround-quoted ()
  "`mi\"' and `ma\"' in code, in a string and in a comment."
  (hel-surround-tests--check
   '((emacs-lisp-mode "(foo \"a|b\" c)" "m i \"" "ab")
     (emacs-lisp-mode "(foo \"a|b\" c)" "m a \"" "\"ab\"")
     (emacs-lisp-mode ";; say \"o|ne\" end\n" "m i \"" "one")
     (emacs-lisp-mode ";; say \"o|ne\" end\n" "m a \"" "\"one\"")
     (emacs-lisp-mode "(foo) a|b\n" "m i \"" nil))))

(ert-deftest hel-surround-brackets ()
  "`mi(' and `ma(' in code, in a string and in a comment."
  (hel-surround-tests--check
   '((emacs-lisp-mode "(a (b|) c)" "m i (" "b")
     (emacs-lisp-mode "(a (b|) c)" "m a (" "(b)")
     (emacs-lisp-mode "(foo \"a|b\" c)" "m i (" "foo \"ab\" c")
     (emacs-lisp-mode "(foo \"a|b\" c)" "m a (" "(foo \"ab\" c)")
     (emacs-lisp-mode ";; (a| b) end\n" "m i (" "a b")
     (emacs-lisp-mode ";; (a| b) end\n" "m a (" "(a b)")
     ;; At the end of an inline comment, search the surrounding code.
     (emacs-lisp-mode "(x ;; b|\n y)" "m a (" "(x ;; b\n y)")
     (emacs-lisp-mode "(foo ;; (x)|\n 1)" "m a (" "(foo ;; (x)\n 1)"))))

(ert-deftest hel-surround-comment-limits ()
  "A comment of several lines is the limit of the search inside it."
  (hel-surround-tests--check
   '(;; The pair spans two lines of a run.
     (emacs-lisp-mode ";; say \"o|ne\n;; two\" end\n"
                      "m i \"" "one\n;; two")
     (emacs-lisp-mode ";; say \"o|ne\n;; two\" end\n"
                      "m a \"" "\"one\n;; two\"")
     (emacs-lisp-mode ";; (a|\n;; b) end\n"
                      "m a (" "(a\n;; b)")
     ;; The newline belongs to the run, but not to the pair ending before it.
     (emacs-lisp-mode ";; (a b)|\n;; c\n" "m a (" nil)
     (emacs-lisp-mode ";; (a b|)\n;; c\n" "m a (" "(a b)")
     ;; A blank line ends a run.
     (emacs-lisp-mode ";; \"o|ne\n\n;; two\" end\n"
                      "m i \"" nil))))

(ert-deftest hel-surround-comment-needs-point-inside ()
  "A run limits the search only when the run itself holds point."
  (hel-surround-tests--check
   '(;; Point on the code right after a run, at the end edge of the run.
     (emacs-lisp-mode ";; (a)\n|(b)\n" "m a (" "(b)")
     ;; Point on a blank line in the gap after a run.
     (emacs-lisp-mode ";; (a)\n\n|\n;; (c)\n" "m a (" nil))))

(ert-deftest hel-surround-pair-contains-cursor-char ()
  "Section \"Finding a pair\": a pair holds both delimiters but no gap."
  (hel-surround-tests--check
   '((emacs-lisp-mode "(progn (foo|) (bar))" "m a (" "(foo)")
     (emacs-lisp-mode "(progn (foo)| (bar))" "m a (" "(progn (foo) (bar))")
     (emacs-lisp-mode "(progn (foo) |(bar))" "m a (" "(bar)")
     (emacs-lisp-mode "(progn (foo)|(bar))" "m a (" "(bar)")
     (emacs-lisp-mode "(progn (foo)|)" "m a (" "(progn (foo))")
     (emacs-lisp-mode "(a)|(" "m a (" nil))))

(ert-deftest hel-surround-backtick-before-double-quote ()
  "A backtick pair ends before the double quote in either case."
  (hel-surround-tests--check
   '((fundamental-mode "`a`|\"b" "m a `" nil)
     (fundamental-mode "`a`|\"b\"" "m a `" nil))))

(ert-deftest hel-surround-unmatched-bracket-in-string-or-comment ()
  "A bracket without its pair inside a string or a comment does not pair
up with a bracket outside: the search finds the pair around the string
or the comment."
  (hel-surround-tests--check
   '((emacs-lisp-mode "(foo \"(|\" 1)" "m a (" "(foo \"(\" 1)")
     (emacs-lisp-mode "(foo \"(\"| 1)" "m a (" "(foo \"(\" 1)")
     (emacs-lisp-mode "(foo \")|\" 1)" "m a (" "(foo \")\" 1)")
     (emacs-lisp-mode "(foo ;; (|\n 1)" "m a (" "(foo ;; (\n 1)")
     (c-mode "f(a, \"[|\", b);" "m i (" "a, \"[\", b"))))

;;; The laws of the pair producers

(defun hel-surround-tests--law-failures (producer)
  "Return the positions where PRODUCER breaks a law of the pair protocol.
Each result must contain and enlarge the query range. Querying a result's
outer bounds must return a larger pair or nil, so outward traversal advances.
An empty query must return nil because it contains no text."
  (let (failures found)
    (cl-loop
     for pos from (point-min) to (point-max)
     for pair = (hel-surround-pair-on producer (hel-char-range pos))
     do (when (hel-surround-pair-on producer (cons pos pos))
          (push (list 'empty-range pos) failures))
     when pair
     do (push pair found)
        (unless (hel-char-in-range-p pos (hel-surround-pair-outer-bounds pair))
          (push (list 'holds pos) failures))
        (unless (hel-range-strictly-inside-p
                 (hel-char-range pos) (hel-surround-pair-outer-bounds pair))
          (push (list 'enlarges pos) failures))
        (when-let* ((parent (hel-surround-pair-on
                            producer (hel-surround-pair-outer-bounds pair))))
          (unless (hel-range-strictly-inside-p (hel-surround-pair-outer-bounds pair)
                                               (hel-surround-pair-outer-bounds parent))
            (push (list 'parent-holds pos) failures))))
    ;; A text with no pairs would prove nothing.
    (unless found
      (push 'no-pairs failures))
    (nreverse failures)))

(ert-deftest hel-surround-quotes-pair-up-from-the-paragraph ()
  "Section \"Quotes\": in a buffer without defuns, the quotes pair up from
the start of the paragraph, so the apostrophe of the first paragraph does
not break the pair of the second."
  (hel-surround-tests--check
   '((text-mode "don't\n\nsay 'h|i' end" "m i '" "hi")
     (text-mode "don't\n\nsay 'hi|' end" "m a '" "'hi'")
     (text-mode "say 'h|i' end" "m i '" "hi"))))

(ert-deftest hel-angle-brackets-pair-up-in-the-paragraph ()
  "Explicit angle matching keeps the paragraph or code scope of its origin."
  (pcase-dolist (`(,mode ,text ,expected)
                 '((text-mode "x <a b|c> y" (3 . 9))
                   (text-mode "x <a\n\nb|c> y" nil)
                   (text-mode "x |<a\n\nbc> y" nil)
                   (emacs-lisp-mode "(foo <a ; >\n x|>)" (6 . 16))))
    (hel-test-with mode text
      (let* ((producer (funcall (hel-surround-asymmetric-source ?< ?>) (point)))
             (pair (hel-surround-pair-on producer (hel-char-range (point)))))
        (should (equal (and pair (hel-surround-pair-outer-bounds pair)) expected))))))

(ert-deftest hel-surround-factories-return-producer-values ()
  (hel-test-with #'text-mode "(\"fo|o\")"
    (-each (list (funcall (hel-surround-asymmetric-source ?\( ?\)) (point))
                 (hel-surround-symmetric-producer ?\")
                 (hel-surround-code-producer (point))
                 (hel-surround-any-quote-producer (point))
                 (hel-surround-any-pair-producer (point))
                 (hel-surround-raw-search-producer-create :left "(" :right ")")
                 (hel-surround-function-producer-create (lambda () nil)))
      (lambda (producer)
        (should (recordp producer))
        (should-not (functionp producer))))))

(ert-deftest hel-surround-pair-producer-laws ()
  "Every producer keeps the range-enclosure laws of `hel-surround-pair-on'."
  (pcase-dolist (`(,mode ,text ,make-producer)
                 `((emacs-lisp-mode "(a (b \"(x)\" [c]) ;; (d)\n (e))"
                                    ,(hel-surround-asymmetric-source ?\( ?\)))
                   (emacs-lisp-mode "(a (b \"(x)\" [c]) ;; (d)\n (e))"
                                    ,(hel-surround-asymmetric-source ?\[ ?\]))
                   (emacs-lisp-mode "(a (b \"(x)\" [c]) ;; (d)\n (e))"
                                    hel-surround-code-producer)
                   (c-mode "f(a, g(b), \"(\"); { x[1]; }"
                           ,(hel-surround-asymmetric-source ?\( ?\)))
                   (text-mode "x <a <b> c> y"
                              ,(hel-surround-asymmetric-source ?< ?>))
                   (emacs-lisp-mode "(foo \"a\" \"b c\")\n"
                                    ,(lambda (_pos) (hel-surround-symmetric-producer ?\")))
                   (emacs-lisp-mode ";; \"d\" and \"e\"\n"
                                    ,(lambda (_pos) (hel-surround-symmetric-producer ?\")))
                   (text-mode "say \"one\" and \"two\""
                              ,(lambda (_pos) (hel-surround-symmetric-producer ?\")))
                   (text-mode "x << a << b >> c >> y"
                              ,(lambda (_pos) (hel-surround-raw-search-producer-create
                                              :left "<<" :right ">>" :balanced t)))
                   (text-mode "x <== a >== y"
                              ,(lambda (_pos) (hel-surround-raw-search-producer-create
                                              :left "<=+" :right ">=+" :regexp t)))
                   (text-mode "x *a* b *c* y"
                              ,(lambda (_pos) (hel-surround-raw-search-producer-create
                                              :left "*" :right "*")))
                   (text-mode "<a><b>x</b> <c/>y</a>"
                              ,(lambda (_pos) (hel-surround-tag-producer-create "")))
                   (emacs-lisp-mode "\"text\""
                                    ,(lambda (_pos)
                                       (hel--surround-string-producer-create)))
                   (text-mode "(text)"
                              ,(lambda (_pos)
                                 (hel-surround-function-producer-create
                                  (lambda () '(1 2 6 7)))))))
    (ert-info ((format "%S in %S" make-producer text))
      (hel-test-with mode (concat "|" text)
        (should (equal (hel-surround-tests--law-failures
                        (funcall make-producer (point))) nil))))))

(ert-deftest hel-surround-pair-on-contains-the-whole-range ()
  "Pair lookup contains the whole range and excludes a pair's exact bounds."
  (-each (list (cons #'text-mode (lambda (_pos)
                                  (hel-surround-raw-search-producer-create
                                   :left "(" :right ")" :balanced t)))
               (cons #'text-mode
                     (lambda (pos)
                       (hel-surround-syntax-asymmetric-producer-create
                        :syntax-table hel--surround-text-syntax-table
                        :limits (hel--surround-text-limits pos))))
               (cons #'emacs-lisp-mode
                     (lambda (pos)
                       (hel-surround-syntax-asymmetric-producer-create
                        :limits (hel--surround-code-limits pos))))
               (cons #'text-mode #'hel-surround-any-pair-producer)
               (when (treesit-language-available-p 'c)
                 (cons #'c-ts-mode
                       (lambda (_pos) (hel-surround-treesit-producer-create nil)))))
    (-lambda ((mode . make-producer))
      (when mode
        (hel-test-with mode "((a|)(b)) tail"
          (let ((producer (funcall make-producer (point))))
            (-each '(((2 . 5) . (1 . 9))
                     ((2 . 4) . (2 . 5))
                     ((3 . 5) . (2 . 5))
                     ((3 . 7) . (1 . 9))
                     ((1 . 8) . (1 . 9))
                     ((1 . 9) . nil)
                     ((1 . 10) . nil)
                     ((4 . 4) . nil)
                     ((9 . 9) . nil))
              (-lambda ((range . expected))
                (ert-info ((format "%S with %S" producer range))
                  (let ((pair (hel-surround-pair-on producer range)))
                    (should (equal (and pair (hel-surround-pair-outer-bounds pair))
                                   expected))))))))))))

(ert-deftest hel-surround-pair-on-respects-terminal-and-tag-bounds ()
  "A range must fit one quotation, string, function result or enclosing tag."
  (hel-test-with #'text-mode "\"o|ne\" \"two\""
    (let ((producer (hel--surround-symmetric-producer-create ?\")))
      (should (equal (hel-surround-pair-outer-bounds
                      (hel-surround-pair-on producer '(2 . 5)))
                     '(1 . 6)))
      (should-not (hel-surround-pair-on producer '(1 . 6)))
      (should-not (hel-surround-pair-on producer '(2 . 9)))))
  (hel-test-with #'emacs-lisp-mode "\"o|ne\" \"two\""
    (let ((producer (hel--surround-string-producer-create ?\")))
      (should (hel-surround-pair-on producer '(2 . 5)))
      (should-not (hel-surround-pair-on producer '(1 . 6)))
      (should-not (hel-surround-pair-on producer '(2 . 9)))))
  (hel-test-with #'text-mode "<a><b>x|</b>y</a>"
    (let ((producer (hel-surround-tag-producer-create "")))
      (should (equal (hel-surround-pair-outer-bounds
                      (hel-surround-pair-on producer '(7 . 13)))
                     '(1 . 17)))
      (should-not (hel-surround-pair-on producer '(7 . 18)))))
  (hel-test-with #'text-mode "<o|ne> rest"
    (let ((producer (hel-surround-function-producer-create
                     (lambda () '(1 2 5 6)))))
      (should (hel-surround-pair-on producer '(2 . 5)))
      (should-not (hel-surround-pair-on producer '(1 . 6)))
      (should-not (hel-surround-pair-on producer '(2 . 7))))))

(ert-deftest hel-delimiter-pair-contains-cursor-char ()
  "Every char of a multi-char delimiter counts, including with regexps."
  (dolist (producer (list (hel-surround-raw-search-producer-create
                          :left "<==" :right ">==" :balanced t)
                         (hel-surround-raw-search-producer-create
                          :left "<=+" :right ">=+" :regexp t)))
    (hel-test-with #'text-mode "x <== a >==|<=="
      (dolist (pos (number-sequence 3 11))
        (should (equal (hel-surround-pair-on producer (hel-char-range pos))
                       (hel-surround-pair-create 3 6 9 12))))
      (should-not (hel-surround-pair-on producer (hel-char-range (point))))
      (should-not (hel-surround-pair-on producer (hel-char-range (point-max)))))))

(ert-deftest hel-delimiter-pair-uses-local-limits-by-default ()
  "Section \"Finding a pair\": both delimiters must lie in the search scope."
  (let ((local (hel-surround-raw-search-producer-create :left "<<" :right ">>"))
        (whole-buffer (hel-surround-raw-search-producer-create
                       :left "<<" :right ">>" :limits nil)))
    (hel-test-with #'text-mode "<<a\nb|c>>"
      (should (hel-surround-pair-on local (hel-char-range (point)))))
    (hel-test-with #'text-mode "<<a\n\nb|c>>"
      (should-not (hel-surround-pair-on local (hel-char-range (point))))
      (should (hel-surround-pair-on whole-buffer (hel-char-range (point)))))
    (hel-test-with #'emacs-lisp-mode "(one <<a)\n(two b|c>>)\n"
      (should-not (hel-surround-pair-on local (hel-char-range (point))))
      (should (hel-surround-pair-on whole-buffer (hel-char-range (point)))))))

(ert-deftest hel-surround-pair-falls-back-to-accessible-buffer ()
  "Raw search retains buffer fallback; asymmetric sources return ordinary pairs."
  (hel-test-with #'text-mode "<<a\n|\nbc>>"
    (let ((producer (hel-surround-raw-search-producer-create :left "<<" :right ">>")))
      (should (equal (hel-surround-pair-on producer (hel-char-range (point)))
                     (hel-surround-pair-create 1 3 8 10)))))
  (hel-test-with #'text-mode "<a\n|\nbc>"
    (let* ((producer (funcall (hel-surround-asymmetric-source ?< ?>) (point)))
           (pair (hel-surround-pair-on producer (hel-char-range (point)))))
      (should (equal (hel-surround-pair-outer-bounds pair) '(1 . 8)))
      (should (equal (hel-surround-pair-inner-bounds pair) '(2 . 7))))))

(ert-deftest hel-surround-round-trip ()
  "Section \"Surround\": matching insertion and lookup recover the text."
  (dolist (mode '(fundamental-mode emacs-lisp-mode))
    (dolist (key '("(" ")" "[" "]" "{" "}" "<" ">" "\"" "'" "`" "*" "x"))
      (dolist (select '("w " "x "))
        (ert-info ((format "%s, key %s, selection %S" mode key select))
          (hel-test-with mode "|foo\nbar\n"
            (let ((before (buffer-string))
                  (input (if (equal key "x") "x b RET" key)))
              (hel-test-press! (concat select "m s " input))
              (should-not (equal (buffer-string) before))
              (hel-test-press! (concat "m d " input))
              (should (equal (buffer-string) before)))))))))

(ert-deftest hel-surround-replace-string-keeps-the-selection ()
  (hel-test-with #'emacs-lisp-mode "[\"^fo|o\"]"
    (hel-test-expect "m r \" (" "[(^fo|o)]")))

(ert-deftest hel-surround-replace-brackets ()
  (dolist (mode '(fundamental-mode text-mode emacs-lisp-mode))
    (hel-test-with mode "[a|bc]"
      (hel-test-expect "m r ] }" "{a|bc}"))))

(ert-deftest hel-surround-quote-group-balances-prose ()
  (dolist (quote-pair '((?\" . ?\") (?' . ?') (?` . ?`)
                   (?“ . ?”) (?‘ . ?’) (?« . ?») (?「 . ?」)))
    (let ((open (car quote-pair))
          (close (cdr quote-pair)))
      (hel-test-with #'text-mode (format "%cfo|o%c" open close)
        (hel-test-press! "m a q")
        (should (equal (hel-test-selection) (format "%cfoo%c" open close))))))
  (hel-test-with #'text-mode "\"first\" ga|p \"second\""
    (let ((before (hel-selection)))
      (hel-test-press! "m a q")
      (should (equal (hel-selection) before))))
  (hel-test-with #'text-mode "«first «in|ner» last»"
    (hel-test-press! "m i q")
    (should (equal (hel-test-selection) "inner"))
    (hel-test-press! "m i q")
    (should (equal (hel-test-selection) "first «inner» last"))))

(ert-deftest hel-surround-quote-group-respects-context ()
  (hel-surround-tests--check
   '((text-mode "“fo|o\n\nbar”" "m i q" nil)
     (text-mode "“fo|o”" "m i \"" nil)
     (org-mode "Read «fo|o» here.\n" "m i q" "foo")
     (emacs-lisp-mode ";; say “fo|o”\n" "m i q" "foo")
     (emacs-lisp-mode "\"say “fo|o”\"" "m i q" "foo")
     (emacs-lisp-mode ";; “fo|o\n\n;; bar”" "m i q" nil)
     (emacs-lisp-mode "\"“fo|o\" \"bar”\"" "m i q" "“foo")
     (emacs-lisp-mode "(“fo|o”)" "m i q" nil)
     (emacs-lisp-mode "(‘foo’ `fo|o`)" "m i q" "foo"))))

(ert-deftest hel-surround-quotes-handle-escaped-delimiters ()
  (dolist (text '("\"say |\\\"hello\\\".\"" "\"say \\|\"hello\\\".\""
                  "\"say \\\"hello|\\\".\"" "\"say \\\"hello\\|\".\""))
    (hel-test-with #'emacs-lisp-mode text
      (hel-test-press! "m a q")
      (should (equal (hel-test-selection) "\\\"hello\\\""))))
  (dolist (key '(?q ?\"))
    (hel-test-with #'emacs-lisp-mode "\"say \\\"hel|lo\\\".\""
      (hel-test-press! (format "m i %c" key))
      (should (equal (hel-test-selection) "hello"))
      (hel-test-press! (format "m i %c" key))
      (should (equal (hel-test-selection) "say \\\"hello\\\"."))))
  (hel-test-with #'emacs-lisp-mode "\"say \\\"hel|lo\\\\\""
    (hel-test-press! "m a q")
    (should (equal (hel-test-selection) "\"say \\\"hello\\\\\""))))

(ert-deftest hel-surround-quote-group-keeps-complete-tree-sitter-delimiters ()
  (skip-unless (and (treesit-language-available-p 'python)
                    (<= 31 emacs-major-version)))
  (hel-test-with #'python-ts-mode "a = |\"\"\"bar\"\"\"\n"
    (hel-test-press! "m a q")
    (should (equal (hel-test-selection) "\"\"\"bar\"\"\"")))
  (hel-test-with #'python-ts-mode "a = f|\"bar\"\n"
    (hel-test-press! "m a q")
    (should (equal (hel-test-selection) "f\"bar\"")))
  (hel-test-with #'python-ts-mode "a = f\"\"\"say \\\"hel|lo\\\"\"\"\"\n"
    (hel-test-press! "m a q")
    (should (equal (hel-test-selection) "\\\"hello\\\""))
    (hel-test-press! "m a q")
    (should (equal (hel-test-selection) "f\"\"\"say \\\"hello\\\"\"\"\""))))

(ert-deftest hel-surround-native-brackets-use-declared-mates ()
  "Section \"The innermost brackets or quotes\": depth alone is not a match."
  (hel-test-with #'text-mode "«fo|o»"
    (with-syntax-table (copy-syntax-table)
      (modify-syntax-entry ?« "(»")
      (modify-syntax-entry ?» ")«")
      (hel-test-press! "m i b")
      (should (equal (hel-test-render) "«^foo|»"))))
  (hel-test-with #'text-mode "(«fo|o»)"
    (with-syntax-table (copy-syntax-table)
      (modify-syntax-entry ?« "(")
      (modify-syntax-entry ?» ")")
      (hel-test-press! "m i b")
      (should (equal (hel-test-render) "(^«foo»|)"))))
  (hel-test-with #'text-mode "«fo|o]"
    (with-syntax-table (copy-syntax-table)
      (modify-syntax-entry ?« "(»")
      (hel-test-press! "m i b")
      (should (equal (hel-test-render) "«fo|o]")))))

(ert-deftest hel-surround-native-brackets-skip-comment-closers ()
  "Section \"The innermost brackets or quotes\": skip closers in comments."
  (hel-test-with #'emacs-lisp-mode "(head ( ; )\n |x))"
    (let ((parse-sexp-ignore-comments nil))
      (-each '(?b ?\()
        (lambda (key)
          (let* ((producer (if (eq key ?b)
                               (hel-surround-code-producer (point))
                             (funcall (hel-surround-asymmetric-source ?\( ?\))
                                      (point))))
                 (pair (hel-surround-pair-on producer (hel-char-range (point)))))
            (should (equal (hel-surround-pair-outer-bounds pair) '(7 . 16)))
            (should (equal (hel-surround-pair-outer-bounds
                            (hel-surround-pair-on producer (hel-surround-pair-outer-bounds pair)))
                           '(1 . 17)))))))))

(ert-deftest hel-surround-explicit-text-brackets-use-configured-mates ()
  "Section \"Finding a pair\": explicit text brackets use the requested shape."
  (hel-test-with #'text-mode "(fo|o)"
    (with-syntax-table (copy-syntax-table (syntax-table))
      (modify-syntax-entry ?\( "(]")
      (hel-test-press! "m a (")
      (should (equal (hel-test-selection) "(foo)")))))

(ert-deftest hel-surround-quote-group-ignores-individual-quote-bindings ()
  "Section \"The innermost brackets or quotes\": changing a quote key leaves q alone."
  (hel-test-with #'emacs-lisp-mode "\"@ f|oo @\""
    (hel-surround-tests-bind-producer "\""
                                    (hel-surround-raw-search-producer-create :left "@" :right "@"))
    (hel-test-press! "m i q")
    (should (equal (hel-test-render) "\"^@ foo @|\""))))

(ert-deftest hel-surround-native-brackets-ignore-individual-key-overrides ()
  "Section \"The innermost brackets or quotes\": changing [ does not change b."
  (hel-test-with #'text-mode "([ fo|o ])"
    (hel-surround-tests-bind-producer "["
                                    (hel-surround-raw-search-producer-create :left "<<" :right ">>"))
    (hel-test-press! "m i b")
    (should (equal (hel-test-render) "([ ^foo| ])"))))

(ert-deftest hel-surround-native-brackets-ignore-brackets-in-strings ()
  "Section \"The innermost brackets or quotes\": only explicit keys search strings."
  (hel-test-with #'emacs-lisp-mode "(foo \"[x|y]\")"
    (hel-test-press! "m a [")
    (should (equal (hel-test-selection) "[xy]")))
  (hel-test-with #'emacs-lisp-mode "(foo \"[x|y]\")"
    (hel-test-press! "m a b")
    (should (equal (hel-test-selection) "(foo \"[xy]\")"))))

(ert-deftest hel-surround-pair-on-walks-outward ()
  "Querying each pair's outer bounds walks outward, the innermost first."
  (hel-test-with #'emacs-lisp-mode "(a (b (c|) d) e)"
    (let ((producer (funcall (hel-surround-asymmetric-source ?\( ?\)) 1)))
      (should (equal (cl-loop for pair = (hel-surround-pair-on producer (hel-char-range (point)))
                              then (hel-surround-pair-on
                                    producer (hel-surround-pair-outer-bounds pair))
                              while pair
                              collect (hel-surround-pair-outer-bounds pair))
                     '((7 . 10) (4 . 13) (1 . 16))))))
  (hel-test-with #'text-mode "<a><b>x|</b></a>"
    (let* ((producer (hel-surround-tag-producer-create ""))
           (pair (hel-surround-pair-on producer (hel-char-range (point))))
           (parent (hel-surround-pair-on producer (hel-surround-pair-outer-bounds pair))))
      (should (equal (hel-surround-pair-outer-bounds pair) '(4 . 12)))
      (should (equal (hel-surround-pair-outer-bounds parent) '(1 . 16)))
      (should-not (hel-surround-pair-on producer (hel-surround-pair-outer-bounds parent)))))
  (-each '(("<<a <<b|>> c>>" "<<" ">>" nil)
           ("<=a <=b|>= c>=" "<=+" ">=+" t))
    (-lambda ((text left right regexp?))
      (hel-test-with #'text-mode text
        (let ((producer (hel-surround-raw-search-producer-create
                         :left left :right right :regexp regexp? :balanced t)))
          (should (equal (cl-loop for pair = (hel-surround-pair-on
                                             producer (hel-char-range (point)))
                                  then (hel-surround-pair-on
                                        producer (hel-surround-pair-outer-bounds pair))
                                  while pair
                                  collect (hel-surround-pair-outer-bounds pair))
                         '((5 . 10) (1 . 14)))))))))

(ert-deftest hel-surround-function-producer-finds-pair ()
  "A function that returns four positions gives a pair without a parent."
  (hel-test-with #'text-mode "a [[b|]] c"
    (let* ((producer (hel-surround-function-producer-create
                      (lambda () (list 3 5 6 8))))
           (pair (hel-surround-pair-on producer (hel-char-range (point)))))
      (should (equal pair (hel-surround-pair-create 3 5 6 8)))
      (should-not (hel-surround-pair-on producer (hel-char-range 8)))
      (should-not (hel-surround-pair-on producer (hel-surround-pair-outer-bounds pair))))))

(ert-deftest hel-tag-pair-contains-cursor-char ()
  "An HTML tag belongs to its pair, but the text after it does not."
  (hel-test-with #'text-mode "<a class=\"x\">\n\ny</a> z|"
    (let ((producer (hel-surround-tag-producer-create "a")))
      (dolist (pos '(1 10 13 14 16 17 19 20))
        (should (equal (hel-surround-pair-outer-bounds (hel-surround-pair-on producer (hel-char-range pos)))
                       '(1 . 21))))
      (should-not (hel-surround-pair-on producer (hel-char-range 21))))))

;;; Strings of the syntax tree

(ert-deftest hel-surround-treesit-strings ()
  "With a parser, a string is one pair, with its whole delimiters: the
three quotes of a Python docstring, and the prefix of an f-string. Where
the query finds no string of the mark, as in a comment, the syntax table
finds the pair."
  (skip-unless (and (treesit-language-available-p 'python)
                    (<= 31 emacs-major-version)))
  (hel-test-with #'python-ts-mode "a = \"\"\"bar\"\"\"\n"
    (skip-unless (hel-treesit-text-objects-p (point))))
  (hel-surround-tests--check
   '((python-ts-mode "a = |\"\"\"bar\"\"\"\n" "m i \"" "bar")
     (python-ts-mode "a = \"\"\"bar\"\"|\"\n" "m i \"" "bar")
     (python-ts-mode "a = \"\"\"bar\"\"\"|\n" "m i \"" nil)
     (python-ts-mode "a = \"\"\"b|ar\"\"\"\n" "m a \""
                     "\"\"\"bar\"\"\"")
     (python-ts-mode "a = f\"b|ar\"\n" "m a \"" "f\"bar\"")
     (python-ts-mode "a = \"|\"\n" "m a \"" "\"\"")
     (python-ts-mode "a = \"\"|\n" "m a \"" nil)
     ;; The string of another mark, and a comment.
     (python-ts-mode "a = 'b|ar'\n" "m i \"" nil)
     (python-ts-mode "a = \"it|'s\"\n" "m i '" nil)
     (python-ts-mode "# say \"o|ne\"\n" "m i \"" "one"))))

(ert-deftest hel-surround-quote-group-keeps-raw-string-delimiters ()
  (skip-unless (<= 31 emacs-major-version))
  (let ((cases '((rust rust-ts-mode "fn f() { let s = r#\"fo|o\"#; }" "r#\"foo\"#")
                 (cpp c++-ts-mode "auto s = R\"tag(fo|o)tag\";" "R\"tag(foo)tag\""))))
    (skip-unless (-some (lambda (case) (treesit-language-available-p (car case))) cases))
    (pcase-dolist (`(,language ,mode ,text ,literal) cases)
      (when (treesit-language-available-p language)
        (hel-test-with mode text
          (hel-test-press! "m i q")
          (should (equal (hel-test-selection) "foo"))
          (hel-test-press! "m a q")
          (should (equal (hel-test-selection) literal)))
        (hel-test-with mode (string-replace "fo|o" "|" text)
          (let* ((pos (point))
                 (thing (hel-find-thing-at 'string pos))
                 (edges (hel-string-delimiter-bounds thing)))
            (should (= (nth 1 edges) pos (nth 2 edges)))
            (hel-test-press! "m a q")
            (should (equal (hel-test-selection) (string-replace "foo" "" literal)))))))))

;;; Surround key settings

(ert-deftest hel-surround-lookup-binding-does-not-change-insertion ()
  (hel-test-with #'text-mode "<<fo|o>>"
    (hel-surround-tests-bind-producer
     "!" (hel-surround-raw-search-producer-create :left "<<" :right ">>"))
    (hel-test-press! "m i !")
    (should (equal (hel-test-selection) "foo"))
    (hel-test-press! "m s !")
    (should (equal (buffer-string) "<<!foo!>>"))))

(ert-deftest hel-surround-producer-inputs-are-explicit ()
  (let ((last-command-event ?!))
    (hel-test-with #'text-mode "*fo|o*"
      (let ((producer (hel-find-surround-producer ?* (point))))
        (should (equal (hel-surround-pair-outer-bounds
                        (hel-surround-pair-on producer (hel-char-range (point))))
                       '(1 . 6)))))
    (hel-test-with #'text-mode "[fo|o]"
      (let ((producer (hel-find-surround-producer ?\] (point))))
        (should (equal (hel-surround-pair-outer-bounds
                        (hel-surround-pair-on producer (hel-char-range (point))))
                       '(1 . 6)))))))

(ert-deftest hel-surround-event-character-conversion ()
  (should (eq (hel--surround-event-char ?!) ?!))
  (let ((event (make-symbol "surround-key")))
    (put event 'ascii-character ?!)
    (should (eq (hel--surround-event-char event) ?!))
    (put event 'ascii-character ?\C-a)
    (should-error (hel--surround-event-char event) :type 'user-error))
  (should-error (hel--surround-event-char 'f5) :type 'user-error))

(ert-deftest hel-surround-delimiter-values ()
  (-each '((?\( . ?\)) (?\[ . ?\]) (?{ . ?}) (?< . ?>))
    (-lambda ((left . right))
      (let ((expected (cons (string left) (string right))))
        (should (equal (hel--surround-delimiters left) expected))
        (should (equal (hel--surround-delimiters right) expected)))))
  (should (equal (hel--surround-delimiters ?<) '("<" . ">")))
  (should (equal (hel--surround-delimiters ?>) '("<" . ">")))
  (should (equal (hel--surround-delimiters ?b) '("b" . "b")))
  (should (equal (hel--surround-delimiters ?q) '("q" . "q")))
  (should (equal (hel--surround-delimiters ?!) '("!" . "!")))
  (should-error (hel--surround-event-char ?\C-a) :type 'user-error))

(ert-deftest hel-surround-replacement-keeps-contents ()
  (pcase-dolist (`(,input ,keys ,expected)
                 '(("( fo|o )" "m r ( [" "[ fo|o ]")
                   ("( fo|o )" "m r ( ]" "[ fo|o ]")
                   ("*fo|o*" "m r * _" "_fo|o_")
                   ("[fo|o]" "m r ] b" "bfo|ob")
                   ("[fo|o]" "m r ] q" "qfo|oq")
                   ("[fo|o]" "m r ] x" "xfo|ox")))
    (hel-test-with #'text-mode input
      (hel-test-expect keys expected)))
  (hel-test-with #'text-mode "(|)tail"
    (hel-test-press! "m r ( [")
    (should (equal (buffer-string) "[]tail"))))

(ert-deftest hel-surround-replacement-newlines ()
  (-each '("RET" "<return>")
    (lambda (key)
      (hel-test-with #'emacs-lisp-mode "(progn [fo|o] bar)"
        (hel-test-press! (concat "m r ] " key))
        (should (equal (buffer-string) "(progn \n  foo\n  bar)"))
        (should (equal (hel-test-selection) "o")))))
  (hel-test-with #'text-mode "(|)"
    (hel-test-press! "m r ( RET")
    (should (equal (buffer-string) "\n\n"))))

(ert-deftest hel-surround-replacement-cancellation-keeps-text ()
  (-each '("ESC" "<escape>" "C-g" "<f5>" "C-a" "C-j")
    (lambda (key)
      (hel-test-with #'text-mode "[fo|o]"
        (let ((result (hel-test-press (concat "m r ] " key))))
          (when (member key '("ESC" "<escape>" "C-g"))
            (should (equal result "Quit"))))
        (should (equal (hel-test-render) "[fo|o]")))))
  (hel-test-with #'text-mode "[fo|o]"
    (cl-letf (((symbol-function 'indent-region)
               (lambda (&rest _) (error "Cannot indent"))))
      (should (equal (hel-test-press "m r ] RET") "Cannot indent")))
    (should (equal (hel-test-render) "[fo|o]"))))

(ert-deftest hel-surround-replacement-reader-failure-keeps-text ()
  (hel-test-with #'text-mode "<a>fo|o</a>"
    (cl-letf (((symbol-function 'hel-surround-read-tag)
               (lambda (_prompt) (user-error "No replacement"))))
      (should (equal (hel-test-press "m r x RET") "No replacement")))
    (should (equal (hel-test-render) "<a>fo|o</a>"))))

(ert-deftest hel-surround-selection-uses-alist-source ()
  (-each '("!" "[" "\"" "|")
    (lambda (key)
      (-each '(("m " . "foo")
               ("m i " . "foo")
               ("m a " . "{foo}"))
        (-lambda ((prefix . expected))
          (hel-test-with #'text-mode "{a {fo|o} b}"
            (setq-local hel-surround-alist
                        (cons (list (aref key 0) :source
                                    (hel-surround-asymmetric-source ?{ ?}))
                              hel-surround-alist))
            (hel-test-press! (concat prefix key))
            (should (equal (hel-test-selection) expected)))))
      (hel-test-with #'text-mode "{a {fo|o} b}"
        (setq-local hel-surround-alist
                    (cons (list (aref key 0) :source
                                (hel-surround-asymmetric-source ?{ ?}))
                          hel-surround-alist))
        (hel-test-press! (concat "2 m a " key))
        (should (equal (hel-test-selection) "{a {foo} b}"))))))

(ert-deftest hel-surround-emacs-lisp-legacy-quotes ()
  (let ((defaults (copy-tree (default-value 'hel-surround-alist))))
    (-each '("`" "'")
      (lambda (key)
        (-each '(("m " . "foo")
                 ("m i " . "foo")
                 ("m a " . "`foo'"))
          (-lambda ((prefix . expected))
            (hel-test-with #'emacs-lisp-mode ";; `fo|o'"
              (hel-test-press! (concat prefix key))
              (should (equal (hel-test-selection) expected)))))
        (hel-test-with #'emacs-lisp-mode ";; |foo"
          (hel-test-press! (concat "m i w m s " key))
          (should (equal (buffer-string) ";; `foo'")))
        (hel-test-with #'emacs-lisp-mode ";; ` fo|o '"
          (hel-test-press! (concat "m d " key))
          (should (equal (buffer-string) ";; foo")))
        (hel-test-with #'emacs-lisp-mode ";; `fo|o'"
          (hel-test-press! (concat "m r " key " ]"))
          (should (equal (buffer-string) ";; [foo]")))
        (hel-test-with #'emacs-lisp-mode ";; [fo|o]"
          (hel-test-press! (concat "m r ] " key))
          (should (equal (buffer-string) ";; `foo'")))))
    (should (equal (default-value 'hel-surround-alist) defaults))
    (hel-test-with #'text-mode "|foo"
      (hel-test-press! "m i w m s `")
      (should (equal (buffer-string) "`foo`")))))

(ert-deftest hel-surround-deletion-ignores-insertion-padding ()
  (-each '(nil t)
    (lambda (padding)
      (hel-test-with #'text-mode "< \tfo|o\t >"
        (setq-local hel-surround-alist
                    (cons (list ?! :delimiters '("<" . ">") :padding padding)
                          hel-surround-alist))
        (hel-test-press! "m d !")
        (should (equal (buffer-string) "foo"))))))

(ert-deftest hel-surround-ordinary-alist-settings ()
  (hel-test-with #'text-mode "|foo"
    (setq-local hel-surround-alist
                (cons (list ?! :source (hel-surround-asymmetric-source ?< ?>)
                            :delimiters '("<" . ">") :padding t)
                      hel-surround-alist))
    (hel-test-expect "m i w m s !" "< ^foo| >")
    (hel-test-expect "m r ! ]" "[ ^foo| ]")
    (hel-test-expect "m r ] !" "< ^foo| >")
    (hel-test-expect "m d !" "^foo|"))
  (-each '("b" "q" "m")
    (lambda (key)
      (hel-test-with #'text-mode "|foo"
        (hel-test-press! (concat "m i w m s " key))
        (should (equal (buffer-string) (concat key "foo" key))))))
  (-each '(?m ?b ?q ?x ?\r)
    (lambda (char) (should-not (assq char hel-surround-alist))))
  (-each hel-surround-alist
    (lambda (entry)
      (should (memq (plist-get (cdr entry) :padding) '(nil t))))))

;;; Closest pairs and the syntax-aware sources

(ert-deftest hel-surround-closest-pairs ()
  "Section \"The closest pair\": all supported pair kinds compete."
  (hel-surround-tests--check
   '((text-mode "f(“wo|rd”)" "m a m" "“word”")
     (text-mode "“see (he|re)”" "m a m" "(here)")
     (text-mode "f('wo|rd')" "m a m" "'word'")
     (text-mode "“ ( fo|o ) ”" "m i m" "foo")
     (text-mode "(“ fo|o ”)" "m i m" "foo")
     (text-mode "（fo|o）" "m a m" "（foo）")
     (text-mode "<fo|o>" "m a m" nil)
     (emacs-lisp-mode "(“fo|o”)" "m a m" "(“foo”)")
     (emacs-lisp-mode "(x ;; “fo|o”\n y)" "m a m" "“foo”")
     (emacs-lisp-mode "(x \"say (fo|o)\")" "m a m" "(foo)")
     (c-mode "if (a < b| && c > d) {}" "m a m" "(a < b && c > d)"))))

(ert-deftest hel-surround-closest-count-and-repeat ()
  "Section \"Going outward\": counts and repeats cross pair kinds."
  (hel-surround-tests--check
   '((text-mode "(“wo|rd”)" "2 m a m" "(“word”)")
     (text-mode "(“wo|rd”)" "m a m m a m" "(“word”)")
     (text-mode "“(wo|rd)”" "2 m a m" "“(word)”")
     (text-mode "(“c|”)" "m i m m i m" "“c”")
     (text-mode "(“wo|rd”)" "9 m a m" "(“word”)")
     (emacs-lisp-mode "(\"say 'wo|rd'\")" "3 m a m" "(\"say 'word'\")")
     (text-mode "(“wo|rd”)" "m a m m i m" "word"))))

(ert-deftest hel-surround-growth-switches-keys-and-selection-kinds ()
  "Section \"Going outward\": the current range determines the next step."
  (hel-surround-tests--check
   '((text-mode "(a [wo|rd] z)" "m i m m i m" "a [word] z")
     (text-mode "(a [wo|rd] z)" "m i m m a m" "[word]")
     (text-mode "(a [wo|rd] z)" "m i m m a m m i m" "a [word] z")
     (text-mode "(a [wo|rd] z)" "m i [ m a [ m i (" "a [word] z")
     (text-mode "(a [wo|rd] z)" "m a [ m a (" "(a [word] z)"))))

(ert-deftest hel-surround-closest-selection-and-scope ()
  "Closest-pair selection can shrink inward and stays within its text scope."
  (hel-surround-tests--check
   '((text-mode "\"a|b\"" "m a m m i m" "ab")
     (text-mode "\"first\" ga|p \"second\"" "m a m" nil)
     (text-mode "“a|\n\nb”" "m a m" nil))))

(ert-deftest hel-surround-asymmetric-marks-share-nesting ()
  "Section \"The closest pair\": local asymmetric marks cannot cross."
  (hel-surround-tests--check
   '((text-mode "“a «b|» c”" "m a m" "«b»")
     (text-mode "“a «b|» c”" "2 m a m" "“a «b» c”")
     (text-mode "“a «b|” c»" "m a m" nil)
     (text-mode "“a «b|” c»" "m a q" nil)
     (text-mode "‘don|’t’" "m a m" "‘don’")
     (text-mode "‘don’|t’" "m a m" nil)
     (text-mode "“(b|” c)" "m a m" nil)
     (text-mode "(fo|o]" "m a m" nil)
     (text-mode "“fo|o" "m a m" nil))))

(ert-deftest hel-surround-code-producer-keeps-native-bounds ()
  "Native bracket construction supplies delimiter and text bounds."
  (hel-test-with #'emacs-lisp-mode "(fo|o)"
    (let* ((producer (hel-surround-code-producer (point)))
           (pair (hel-surround-pair-on producer (hel-char-range (point)))))
      (should (equal pair (hel-surround-pair-create 1 2 5 6)))
      (should (equal (hel-surround-pair-text-bounds pair) '(2 . 5)))
      (should-not (hel-surround-pair-on producer (hel-char-range (point-max)))))))

(ert-deftest hel-surround-symmetric-producer-keeps-native-literals ()
  "The symmetric producer composes local matching and complete string bounds."
  (hel-test-with #'emacs-lisp-mode "\"say 'fo|o'\""
    (let* ((producer (hel-surround-symmetric-producer ?\"))
           (pair (hel-surround-pair-on producer (hel-char-range (hel-selection-head)))))
      (should (equal (hel-surround-pair-outer-bounds pair) '(1 . 12)))
      (should (equal (hel-surround-pair-text-bounds pair) '(2 . 11))))))

(ert-deftest hel-surround-wrapper-returns-ordinary-pairs ()
  "A wrapper returns an ordinary pair with the winning member's delimiters."
  (hel-test-with #'text-mode "( fo|o )"
    (let* ((brackets (hel-surround-code-producer (point)))
           (literal (hel-surround-raw-search-producer-create :left "(" :right ")"))
           (wrapper (hel-surround-or-producer-create brackets literal))
           (pair (hel-surround-pair-on wrapper (hel-char-range (hel-selection-head)))))
      (should (equal pair (hel-surround-pair-create 1 2 7 8)))
      (should (equal (hel-surround-pair-text-bounds pair) '(3 . 6)))
      (should-not (hel-surround-pair-on wrapper (hel-surround-pair-outer-bounds pair)))
      (hel-surround-tests-bind-producer "!" wrapper)
      (hel-test-press! "m i !")
      (should (equal (hel-test-selection) "foo")))))

(ert-deftest hel-surround-pair-copies-adjust-delimiter-bounds ()
  "Padding and deletion adjustments leave the original pair unchanged."
  (hel-test-with #'text-mode "( fo|o )"
    (let* ((pair (hel-surround-pair-create 1 2 7 8))
           (padded (hel-surround-pair-padded pair))
           (widened (hel-surround-widen pair)))
      (should (equal padded (hel-surround-pair-create 1 3 6 8)))
      (should (equal widened (hel-surround-pair-create 1 3 6 8)))
      (should (equal pair (hel-surround-pair-create 1 2 7 8))))))

(ert-deftest hel-surround-pair-text-bounds-trims-whitespace ()
  "Text bounds exclude padding and leave an empty range after the opener."
  (-each '(("( fo|o )" . (3 . 6))
           ("(| \n )" . (2 . 2))
           ("(|)" . (2 . 2)))
    (-lambda ((text . expected))
      (hel-test-with #'text-mode text
        (let ((pair (hel-surround-pair-create
                     1 2 (1- (point-max)) (point-max))))
          (should (equal (hel-surround-pair-text-bounds pair) expected)))))))

(ert-deftest hel-surround-nested-groups-grow-across-members ()
  "Section \"Going outward\": nested groups compare eligible member pairs."
  (let* ((parentheses (hel-surround-raw-search-producer-create
                       :left "(" :right ")" :balanced t))
         (squares (hel-surround-raw-search-producer-create
                   :left "[" :right "]" :balanced t))
         (braces (hel-surround-raw-search-producer-create
                  :left "{" :right "}" :balanced t))
         (wrapper (hel-surround-or-producer-create
                   parentheses (hel-surround-or-producer-create braces squares))))
    (hel-test-with #'text-mode "(a [b|] c)"
      (hel-surround-tests-bind-producer "!" wrapper)
      (let* ((pair (hel-surround-pair-on wrapper (hel-char-range (hel-selection-head))))
             (parent (hel-surround-pair-on wrapper (hel-surround-pair-outer-bounds pair))))
        (should (equal pair (hel-surround-pair-create 4 5 6 7)))
        (should (equal parent (hel-surround-pair-create 1 2 9 10)))
        (should (equal (hel-surround-pair-on wrapper '(4 . 7)) parent))
        (should (equal (hel-surround-pair-on wrapper '(4 . 9)) parent))
        (should-not (hel-surround-pair-on wrapper '(1 . 10)))
        (should-not (hel-surround-pair-on wrapper (hel-surround-pair-outer-bounds parent))))
      (hel-test-press! "m a !")
      (should (equal (hel-test-selection) "[b]"))
      (hel-test-press! "m a !")
      (should (equal (hel-test-selection) "(a [b] c)")))
    (hel-test-with #'text-mode "(a [^b] c|)"
      (hel-surround-tests-bind-producer "!" wrapper)
      (hel-test-press! "m a !")
      (should (equal (hel-test-selection) "(a [b] c)")))
    (hel-test-with #'text-mode "(a [b|] c)"
      (hel-surround-tests-bind-producer "!" wrapper)
      (hel-test-press! "9 m a !")
      (should (equal (hel-test-selection) "(a [b] c)")))
    (hel-test-with #'text-mode "|word"
      (should-not (hel-surround-pair-on wrapper (hel-char-range (point))))
      (should-not (hel-surround-pair-on
                   (hel-surround-or-producer-create)
                   (hel-char-range (point)))))))

(ert-deftest hel-surround-closest-edit-keeps-raw-spans-and-insertion ()
  "Section \"Surround\": edits use the head and preserve insertion rules."
  (hel-test-with #'text-mode "(“fo|o”)"
    (hel-test-press! "m d m")
    (should (equal (buffer-string) "(foo)")))
  (hel-test-with #'text-mode "(^foo “ba|r”)"
    (hel-test-press! "m r m ]")
    (should (equal (buffer-string) "(foo [bar])")))
  (hel-test-with #'text-mode "( fo|o )"
    (hel-test-press! "m d m")
    (should (equal (buffer-string) "foo")))
  (hel-test-with #'text-mode "wo|rd"
    (hel-test-press! "m s m")
    (should (equal (buffer-string) "womrmd")))
  (hel-test-with #'text-mode "“fo|o"
    (hel-test-press! "m d m")
    (should (equal (buffer-string) "“foo"))
    (hel-test-press! "m r m")
    (should (equal (buffer-string) "“foo"))))

(ert-deftest hel-surround-closest-does-not-use-individual-overrides ()
  "Section \"The closest pair\": individual key settings do not change m."
  (hel-test-with #'text-mode "(“fo|o”)"
    (hel-surround-tests-bind-producer "\""
                                    (hel-surround-raw-search-producer-create :left "@" :right "@"))
    (hel-surround-tests-bind-producer "("
                                    (hel-surround-raw-search-producer-create :left "<<" :right ">>"))
    (hel-test-press! "m a m")
    (should (equal (hel-test-selection) "“foo”"))))

(ert-deftest hel-surround-explicit-producer-miss-leaves-selection ()
  "A custom producer that misses does not select another kind of pair."
  (hel-test-with #'text-mode "[fo|o]"
    (hel-surround-tests-bind-producer
     "!" (hel-surround-raw-search-producer-create :left "<<" :right ">>"))
    (hel-test-press! "m i !")
    (should (equal (hel-test-render) "[fo|o]"))))

(ert-deftest hel-surround-wrapper-owns-membership ()
  "Changing the input list does not change a wrapper's membership."
  (hel-test-with #'text-mode "(fo|o)"
    (let* ((member (hel-surround-code-producer (point)))
           (members (list member))
           (wrapper (apply #'hel-surround-or-producer-create members)))
      (setcar members (hel-surround-raw-search-producer-create :left "[" :right "]"))
      (should (equal (hel-surround-pair-outer-bounds
                      (hel-surround-pair-on wrapper (hel-char-range (point)))) '(1 . 6)))
      (should-not (boundp 'hel--surround-context)))))

(ert-deftest hel-surround-local-brackets-do-not-require-code-mates ()
  "Section \"Finding a pair\": local marks use the requested pair shape."
  (hel-test-with #'emacs-lisp-mode ";; (fo|o)"
    (with-syntax-table (copy-syntax-table (syntax-table))
      (modify-syntax-entry ?\( "(]")
      (hel-test-press! "m a (")
      (should (equal (hel-test-selection) "(foo)")))))

(ert-deftest hel-surround-asymmetric-delimiters-do-not-take-escapes ()
  "Section \"Quotes\": asymmetric delimiter spans contain only their marks."
  (hel-test-with #'text-mode "\\“fo|o\\”"
    (hel-test-press! "m a m")
    (should (equal (hel-test-selection) "“foo\\”"))
    (hel-test-press! "m d m")
    (should (equal (buffer-string) "\\foo\\"))))

(ert-deftest hel-surround-closest-keeps-language-delimiters ()
  "Section \"The closest pair\": native prefixes and raw fences stay whole."
  (skip-unless (<= 31 emacs-major-version))
  (let ((cases '((python python-ts-mode "a = f|\"foo\"" "f\"foo\"")
                 (rust rust-ts-mode "fn f() { let s = r#\"fo|o\"#; }" "r#\"foo\"#")
                 (cpp c++-ts-mode "auto s = R\"tag(fo|o)tag\";" "R\"tag(foo)tag\""))))
    (skip-unless (-some (lambda (case) (treesit-language-available-p (car case))) cases))
    (-each cases
      (-lambda ((language mode text expected))
        (when (treesit-language-available-p language)
          (hel-test-with mode text
            (hel-test-press! "m a m")
            (should (equal (hel-test-selection) expected))))))))

(ert-deftest hel-surround-group-uses-one-grammar ()
  "One grouped matcher handles all asymmetric kinds, including a miss."
  (-each '("(“fo|o”)" "fo|o")
    (lambda (text)
      (hel-test-with #'text-mode text
        (let ((pair-on (symbol-function 'hel-surround-pair-on))
              (calls 0))
          (cl-letf (((symbol-function 'hel-surround-pair-on)
                     (lambda (producer range)
                       (when (hel-surround-syntax-asymmetric-producer-p producer)
                         (cl-incf calls))
                       (funcall pair-on producer range))))
            (hel-test-press! "m a m"))
          (should (= calls 1))
          (should-not (boundp 'hel--surround-context)))))))

(ert-deftest hel-surround-asymmetric-producer-accepts-quotation-marks ()
  "The asymmetric producer accepts quotation marks as delimiters."
  (hel-test-with #'text-mode "«fo|o»"
    (let* ((producer (funcall (hel-surround-asymmetric-source ?« ?») (point)))
           (pair (hel-surround-pair-on producer (hel-char-range (point)))))
      (should (equal (hel-surround-pair-outer-bounds pair) '(1 . 6)))
      (should (equal (hel-surround-pair-text-bounds pair) '(2 . 5))))))

(ert-deftest hel-surround-prose-scope-is-at-most-two-paragraphs ()
  "Use one prose paragraph, or the two adjacent ones when the cursor is in a gap."
  (hel-surround-tests--check
   '((text-mode "(first\n|\nsecond)" "m a m" "(first\n\nsecond)")
     (text-mode "(first\n\n|\n\nsecond)" "m a m" "(first\n\n\n\nsecond)")
     (text-mode "(first\n | \nsecond)" "m a m" "(first\n  \nsecond)")
     (text-mode "(first\n\nse|cond)" "m a m" nil)
     (text-mode "(earlier\n\nfirst\n|\nsecond)" "m a m" nil)
     (text-mode "(first\n|\nsecond)\n\nlater" "m a m" "(first\n\nsecond)")
     (org-mode "(first\n#+begin_src text\nfoo\n#+end_src\n|\nsecond)"
               "m a m" "(first\n#+begin_src text\nfoo\n#+end_src\n\nsecond)"))))

(ert-deftest hel-surround-ppss-keeps-buffer-and-lookup-state ()
  "A temporary grammar preserves the buffer, point, syntax table and match data."
  (hel-test-with #'text-mode "‘don|’t (stop)’"
    (put-text-property (point-min) (point-max) 'read-only t)
    (let* ((producer (funcall (hel-surround-asymmetric-source ?‘ ?’) (point)))
           (table (syntax-table))
           (pos (point))
           (text (buffer-string))
           (tick (buffer-modified-tick)))
      (string-match "keep" "keep")
      (let ((match (match-data)))
        (should (hel-surround-pair-on producer (hel-char-range pos)))
        (should (equal (match-data) match)))
      (should (eq (syntax-table) table))
      (should (= (point) pos))
      (should (= (buffer-modified-tick) tick))
      (should (equal (buffer-string) text)))))

(ert-deftest hel-surround-asymmetric-parent-query-keeps-its-scope ()
  "Querying a pair's outer bounds finds its parent within the same text scope."
  (-each (list (cons #'text-mode hel--surround-text-syntax-table)
               (cons #'emacs-lisp-mode nil))
    (-lambda ((mode . table))
      (-each '("preamble\n\n[(x|)]" "preamble\n\n[(x|) ]")
        (lambda (text)
          (hel-test-with mode text
            (let* ((limits (if table
                               (hel--surround-text-limits (point))
                             (hel--surround-code-limits (point))))
                   (producer (hel-surround-syntax-asymmetric-producer-create
                              :syntax-table table :limits limits))
                   (pair (hel-surround-pair-on producer (hel-char-range (point))))
                   (parent (hel-surround-pair-on producer (hel-surround-pair-outer-bounds pair))))
              (should (equal (buffer-substring-no-properties
                              (hel-surround-pair-open-begin pair)
                              (hel-surround-pair-close-end pair))
                             "(x)"))
              (should (= (char-after (hel-surround-pair-open-begin parent)) ?\[))
              (should (= (hel-surround-pair-close-end parent) (point-max)))
              (should-not (hel-surround-pair-on producer (hel-surround-pair-outer-bounds parent)))))))))
  (hel-test-with #'text-mode "‘first\n\n(x|)’"
    (let* ((producer (hel-surround-syntax-asymmetric-producer-create
                     :syntax-table hel--surround-text-syntax-table
                     :limits (hel--surround-text-limits (point))))
           (pair (hel-surround-pair-on producer (hel-char-range (point)))))
      (should pair)
      (should-not (hel-surround-pair-on producer (hel-surround-pair-outer-bounds pair))))))

(ert-deftest hel-surround-code-keeps-native-syntax-properties ()
  "Python's string syntax properties keep quoted brackets out of code matching."
  (hel-test-with #'python-mode
      "prefix = 0\n\nresult = (\n    \"\"\"a ) \" b\"\"\"\n    + value|)"
    (syntax-propertize (point-max))
    (let* ((producer (hel-surround-code-producer (point)))
           (pair (hel-surround-pair-on producer (hel-char-range (point)))))
      (should (equal (buffer-substring-no-properties
                      (hel-surround-pair-open-begin pair)
                      (hel-surround-pair-close-end pair))
                     "(\n    \"\"\"a ) \" b\"\"\"\n    + value)")))))

(ert-deftest hel-surround-syntax-producer-uses-explicit-limits ()
  "Syntax matching uses its stored bounds independently of the search position."
  (hel-test-with #'text-mode "(first)\n\n(se|cond)"
    (let ((producer (hel-surround-syntax-asymmetric-producer-create :limits '(10 . 18))))
      (cl-letf (((symbol-function 'hel--surround-text-limits)
                 (lambda (_pos) (ert-fail "Unexpected scope lookup")))
                ((symbol-function 'hel--surround-code-limits)
                 (lambda (_pos) (ert-fail "Unexpected scope lookup"))))
        (should (equal (hel-surround-pair-on producer '(11 . 12))
                       (hel-surround-pair-create 10 11 17 18)))
        (should-not (hel-surround-pair-on producer '(2 . 3)))
        (save-restriction
          (narrow-to-region 11 17)
          (should-not (hel-surround-pair-on producer '(11 . 12))))))))

(ert-deftest hel-surround-code-producer-prepares-explicit-angles ()
  "An explicit angle source supplies bracket syntax for comparison operators."
  (hel-test-with #'python-mode "a < b| > c;"
    (let ((explicit (hel-surround-code-producer (point) '((?< . ?>))))
          (general (hel-surround-code-producer (point))))
      (should (equal (hel-surround-pair-on explicit (hel-char-range (point)))
                     (hel-surround-pair-create 3 4 7 8)))
      (should-not (hel-surround-pair-on general (hel-char-range (point)))))))

(ert-deftest hel-surround-text-keeps-point-and-restriction ()
  "Text matching preserves point and the accessible buffer bounds."
  (hel-test-with #'text-mode "prefix «fo|o» suffix"
    (let ((pos (point))
          (producer (hel-surround-syntax-asymmetric-producer-create
                     :syntax-table hel--surround-text-syntax-table
                     :limits (cons (point-min) (point-max)))))
      (save-restriction
        (narrow-to-region 8 13)
        (let ((pair (hel-surround-pair-on producer (hel-char-range pos))))
          (should pair)
          (should (equal (hel-surround-pair-outer-bounds pair) '(8 . 13)))
          (should (= (point) pos))
          (should (= (point-min) 8))
          (should (= (point-max) 13)))))))

(ert-deftest hel-surround-angle-bracket-contexts ()
  "Explicit angles and markup qualify; general prose and comparisons do not."
  (hel-surround-tests--check
   '((text-mode "<fo|o>" "m i <" "foo")
     (text-mode "<fo|o>" "m a m" nil)
     (c++-mode "f(a < b| && c > d);" "m a m" "(a < b && c > d)")
     (c++-mode "f(a < b|);" "m a m" "(a < b)")
     (c++-mode "a < b| > c;" "m a m" nil)
     (c++-mode "a < b| > c;" "m a <" "< b >")
     (html-mode "<di|v>text</div>" "m a m" "<div>"))))

(ert-deftest hel-surround-cpp-comparisons-keep-enclosing-pair ()
  (hel-test-with #'c++-mode
      "bool compare(int a, int b, int c, int d) {\n  return (a < b| && c > d);\n}\n"
    (hel-test-press! "m a m")
    (should (equal (hel-test-selection) "(a < b && c > d)"))
    (hel-test-goto "b &&")
    (hel-test-press! "m d m")
    (should (equal (buffer-string)
                   (concat "bool compare(int a, int b, int c, int d) {\n"
                           "  return a < b && c > d;\n}\n")))))

(ert-deftest hel-surround-curly-apostrophes-at-query-boundaries ()
  "Section \"Quotes\": a curly apostrophe closes a quotation inside a word."
  (hel-surround-tests--check
   '((text-mode "‘don|’t’" "m a m" "‘don’")
     (text-mode "‘don’|t’" "m a m" nil)
     (text-mode "‘don’t (st|op)’" "m a m" "(stop)"))))

(ert-deftest hel-surround-treesit-code-pairs ()
  "Code pairs come from delimiter tokens, not arbitrary node bounds."
  (skip-unless (treesit-language-available-p 'c))
  (hel-test-with #'c-ts-mode "void f() { g(a + b|); }"
    (let* ((producer (hel-surround-code-producer (point)))
           (pair (hel-surround-pair-on producer (hel-char-range (point)))))
      (should (hel-surround-treesit-producer-p producer))
      (should (equal (buffer-substring-no-properties
                      (hel-surround-pair-open-begin pair)
                      (hel-surround-pair-close-end pair)) "(a + b)"))
      (should-not (hel-surround-tests--law-failures producer))))
  (hel-surround-tests--check
   '((c-ts-mode "void f() { g(a + b|); }" "m a m" "(a + b)")
     (c-ts-mode "void f() { g(a + b|); }" "2 m a m" "{ g(a + b); }")
     (c-ts-mode "void f() { g(\"say «fo|o»\"); }" "3 m a m" "(\"say «foo»\")")
     (c-ts-mode "void f() { g(|); }" "m a m" "()")
     (c-ts-mode "void f() { g(a)|; }" "m a m" "{ g(a); }")
     (c-ts-mode "int x = a + b|;" "m a m" nil))))

(ert-deftest hel-surround-treesit-statement-delimiters ()
  "Find brackets that occupy only part of a syntax-tree node."
  (hel-surround-tests--check
   '((c-ts-mode "void f() { for (int i=0; i|<10; ++i) {} }" "m a b"
                "(int i=0; i<10; ++i)")
     (c-ts-mode "void f() { for (int i=0; i|<10; ++i) {} }" "2 m a b"
                "{ for (int i=0; i<10; ++i) {} }")
     (c-ts-mode "void f() { for (int i=0; i|<10; ++i) {} }" "m a b m a b"
                "{ for (int i=0; i<10; ++i) {} }")
     (c-ts-mode "void f() { int x = (in|t)value; }" "m a b" "(int)")
     (c-ts-mode "void f() { int x = sizeof(in|t); }" "m a b" "(int)")
     (c-ts-mode "void f() { int x = sizeof(in|t); }" "m a {"
                "{ int x = sizeof(int); }"))))

(ert-deftest hel-surround-treesit-boundary-delimiters ()
  "Find node-boundary brackets and skip operators and incomplete pairs."
  (hel-surround-tests--check
   '((c-ts-mode "void f() { g((val|ue)); }" "m a b" "(value)")
     (c-ts-mode "void f() { g((val|ue)); }" "2 m a b" "((value))")
     (c-ts-mode "void f() { g(|value); }" "m a b" "(value)")
     (c-ts-mode "void f() { g(value|); }" "m a b" "(value)")
     (c-ts-mode "void f() { g(value)|; }" "m a b" "{ g(value); }")
     (c-ts-mode "void f() { g(val|ue" "m a b" nil)
     (c++-ts-mode "std::array<int, (1 < |2)> value;" "m a b" "(1 < 2)")
     (c++-ts-mode "std::array<int, (1 < |2)> value;" "2 m a b"
                   "<int, (1 < 2)>")
     (c++-ts-mode "bool f() { return a < |b > c; }" "m a b"
                   "{ return a < b > c; }"))))

(ert-deftest hel-surround-treesit-markup-angles ()
  "Tree-delimited HTML tags keep their angle brackets, including slash tokens."
  (skip-unless (treesit-language-available-p 'html))
  (-each '("<di|v>text</div>" "<div>text</di|v>" "<im|g/>")
    (lambda (text)
      (hel-test-with #'html-mode text
        (treesit-parser-create 'html)
        (hel-test-press! "m a m")
        (should (equal (hel-test-selection)
                       (cond ((string-match-p "im" text) "<img/>")
                             ((string-match-p "</di|" text) "</div>")
                             (t "<div>"))))))))

(ert-deftest hel-surround-treesit-respects-narrowing ()
  "A syntax-tree pair must keep both delimiters inside the accessible buffer."
  (skip-unless (treesit-language-available-p 'c))
  (hel-test-with #'c-ts-mode "void f() { g(fo|o); }"
    (let* ((producer (hel-surround-code-producer (point)))
           (pair (hel-surround-pair-on producer (hel-char-range (point)))))
      (narrow-to-region (hel-surround-pair-open-end pair)
                        (hel-surround-pair-close-begin pair))
      (should-not (hel-surround-pair-on producer (hel-char-range (point)))))))

(ert-deftest hel-surround-treesit-template-angles ()
  "Only tree-delimited angles participate in general C++ pair lookup."
  (skip-unless (treesit-language-available-p 'cpp))
  (hel-surround-tests--check
   '((c++-ts-mode "std::vector<in|t> x;" "m a m" "<int>")
     (c++-ts-mode "std::vector<std::vector<in|t>> x;" "2 m a m"
                   "<std::vector<int>>")
     (c++-ts-mode "bool f() { return a < b| > c; }" "m a m"
                   "{ return a < b > c; }")
     (c++-ts-mode "bool f() { return a < b| > c; }" "m a <" "< b >"))))

(ert-deftest hel-surround-string-boundary-does-not-scan-code-quotes ()
  "A string delimiter is not bare code for a different quotation kind."
  (hel-test-with #'emacs-lisp-mode "|\"foo\""
    (let ((producer (hel--surround-symmetric-producer-create ?')))
      (cl-letf (((symbol-function 'hel--scan-symmetric-pair)
                 (lambda (&rest _) (ert-fail "A native string boundary is not code"))))
        (should-not (hel-surround-pair-on producer (hel-char-range (point))))))))

(ert-deftest hel-surround-tree-producer-miss-is-not-syntax-fallback ()
  "A tree lookup with no delimiter pair does not try syntax-table matching."
  (skip-unless (treesit-language-available-p 'c))
  (hel-test-with #'c-ts-mode "int x = a + b|;"
    (let ((producer (hel-surround-code-producer (point)))
          (pair-on (symbol-function 'hel-surround-pair-on)))
      (should (hel-surround-treesit-producer-p producer))
      (cl-letf (((symbol-function 'hel-surround-pair-on)
                 (lambda (producer range)
                   (when (hel-surround-syntax-asymmetric-producer-p producer)
                     (ert-fail "Unexpected syntax-table fallback"))
                   (funcall pair-on producer range))))
        (should-not (hel-surround-pair-on producer (hel-char-range (point))))))))

(ert-deftest hel-surround-matching-uses-public-things ()
  "Matching obtains string bounds and delimiters through public operations."
  (with-temp-buffer
    (emacs-lisp-mode)
    (insert "(\"«x»\")")
    (let ((string (hel-thing-create 'string 'test '(2 . 7))))
      (cl-letf (((symbol-function 'hel-treesit-active-p) (lambda () nil))
                ((symbol-function 'hel-find-thing-at)
                 (lambda (name pos)
                   (when (and (eq name 'string) (<= 2 pos) (< pos 7)) string)))
                ((symbol-function 'hel-string-delimiter-bounds)
                 (lambda (thing)
                   (should (eq thing string))
                   '(2 3 6 7)))
                ((symbol-function 'hel-bounds-of-thing-at)
                 (lambda (name pos)
                   (pcase name
                     ('function '(1 . 8))
                     ('string (when (and (<= 2 pos) (< pos 7)) '(2 . 7))))))
                ((symbol-function 'hel--bounds-of-syntax-string-at)
                 (lambda (&rest _) (ert-fail "Surround called private string helper"))))
        (let* ((producer (hel-surround-any-pair-producer 4))
               (pair (hel-surround-pair-on producer (hel-char-range 4)))
               (parent (hel-surround-pair-on producer (hel-surround-pair-outer-bounds pair)))
               (outer (hel-surround-pair-on producer (hel-surround-pair-outer-bounds parent))))
          (should (equal (hel-surround-pair-outer-bounds pair) '(3 . 6)))
          (should (equal (hel-surround-pair-outer-bounds parent) '(2 . 7)))
          (should (equal (hel-surround-pair-outer-bounds outer) '(1 . 8)))
          (should-not (hel-surround-pair-on producer (hel-surround-pair-outer-bounds outer))))))))

;;; hel-surround-tests.el ends here
