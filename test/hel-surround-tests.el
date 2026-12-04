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

(defun hel-surround-tests--check (cases)
  "Check CASES, a list of (MODE TEXT COMMAND EXPECTED).
COMMAND is a selection function or a key sequence.
EXPECTED is the text that COMMAND selects, or nil when COMMAND finds no
pair and leaves the selection as it is."
  (pcase-dolist (`(,mode ,text ,command ,expected) cases)
    (ert-info ((format "%S in %S" command text))
      (hel-test-with mode text
        (let ((before (hel-selection)))
          (if (stringp command)
              (hel-test-press! command)
            (funcall command 1))
          (if expected
              (should (equal (hel-test-selection) expected))
            (should (equal (hel-selection) before))))))))

(ert-deftest hel-surround-quoted ()
  "`mi\"' and `ma\"' in code, in a string and in a comment."
  (hel-surround-tests--check
   '((emacs-lisp-mode "(foo \"a|b\" c)" hel-mark-inner-double-quoted "ab")
     (emacs-lisp-mode "(foo \"a|b\" c)" hel-mark-a-double-quoted "\"ab\"")
     (emacs-lisp-mode ";; say \"o|ne\" end\n" hel-mark-inner-double-quoted "one")
     (emacs-lisp-mode ";; say \"o|ne\" end\n" hel-mark-a-double-quoted "\"one\"")
     (emacs-lisp-mode "(foo) a|b\n" hel-mark-inner-double-quoted nil))))

(ert-deftest hel-surround-brackets ()
  "`mi(' and `ma(' in code, in a string and in a comment."
  (hel-surround-tests--check
   '((emacs-lisp-mode "(a (b|) c)" hel-mark-inner-paren "b")
     (emacs-lisp-mode "(a (b|) c)" hel-mark-a-paren "(b)")
     (emacs-lisp-mode "(foo \"a|b\" c)" hel-mark-inner-paren "foo \"ab\" c")
     (emacs-lisp-mode "(foo \"a|b\" c)" hel-mark-a-paren "(foo \"ab\" c)")
     (emacs-lisp-mode ";; (a| b) end\n" hel-mark-inner-paren "a b")
     (emacs-lisp-mode ";; (a| b) end\n" hel-mark-a-paren "(a b)")
     ;; At the end of an inline comment, search the surrounding code.
     (emacs-lisp-mode "(x ;; b|\n y)" hel-mark-a-paren "(x ;; b\n y)")
     (emacs-lisp-mode "(foo ;; (x)|\n 1)" hel-mark-a-paren "(foo ;; (x)\n 1)"))))

(ert-deftest hel-surround-comment-limits ()
  "A comment of several lines is the limit of the search inside it."
  (hel-surround-tests--check
   '(;; The pair spans two lines of a run.
     (emacs-lisp-mode ";; say \"o|ne\n;; two\" end\n"
                      hel-mark-inner-double-quoted "one\n;; two")
     (emacs-lisp-mode ";; say \"o|ne\n;; two\" end\n"
                      hel-mark-a-double-quoted "\"one\n;; two\"")
     (emacs-lisp-mode ";; (a|\n;; b) end\n"
                      hel-mark-a-paren "(a\n;; b)")
     ;; The newline belongs to the run, but not to the pair ending before it.
     (emacs-lisp-mode ";; (a b)|\n;; c\n" hel-mark-a-paren nil)
     (emacs-lisp-mode ";; (a b|)\n;; c\n" hel-mark-a-paren "(a b)")
     ;; A blank line ends a run.
     (emacs-lisp-mode ";; \"o|ne\n\n;; two\" end\n"
                      hel-mark-inner-double-quoted nil))))

(ert-deftest hel-surround-comment-needs-point-inside ()
  "A run limits the search only when the run itself holds point."
  (hel-surround-tests--check
   '(;; Point on the code right after a run, at the end edge of the run.
     (emacs-lisp-mode ";; (a)\n|(b)\n" hel-mark-a-paren "(b)")
     ;; Point on a blank line in the gap after a run.
     (emacs-lisp-mode ";; (a)\n\n|\n;; (c)\n" hel-mark-a-paren nil))))

(ert-deftest hel-surround-pair-contains-cursor-char ()
  "Section \"Finding a pair\": a pair holds both delimiters but no gap."
  (hel-surround-tests--check
   '((emacs-lisp-mode "(progn (foo|) (bar))" hel-mark-a-paren "(foo)")
     (emacs-lisp-mode "(progn (foo)| (bar))" hel-mark-a-paren "(progn (foo) (bar))")
     (emacs-lisp-mode "(progn (foo) |(bar))" hel-mark-a-paren "(bar)")
     (emacs-lisp-mode "(progn (foo)|(bar))" hel-mark-a-paren "(bar)")
     (emacs-lisp-mode "(progn (foo)|)" hel-mark-a-paren "(progn (foo))")
     (emacs-lisp-mode "(a)|(" hel-mark-a-paren nil))))

(ert-deftest hel-surround-backtick-before-double-quote ()
  "A backtick pair ends before the double quote in either case."
  (hel-surround-tests--check
   '((fundamental-mode "`a`|\"b" hel-mark-a-back-quoted nil)
     (fundamental-mode "`a`|\"b\"" hel-mark-a-back-quoted nil))))

(ert-deftest hel-surround-unmatched-bracket-in-string-or-comment ()
  "A bracket without its pair inside a string or a comment does not pair
up with a bracket outside: the search finds the pair around the string
or the comment."
  (hel-surround-tests--check
   '((emacs-lisp-mode "(foo \"(|\" 1)" hel-mark-a-paren "(foo \"(\" 1)")
     (emacs-lisp-mode "(foo \"(\"| 1)" hel-mark-a-paren "(foo \"(\" 1)")
     (emacs-lisp-mode "(foo \")|\" 1)" hel-mark-a-paren "(foo \")\" 1)")
     (emacs-lisp-mode "(foo ;; (|\n 1)" hel-mark-a-paren "(foo ;; (\n 1)")
     (c-mode "f(a, \"[|\", b);" hel-mark-inner-paren "a, \"[\", b"))))

;;; The laws of the pair producers

(defun hel-surround-tests--law-failures (producer &optional same-delimiters?)
  "Return the positions where PRODUCER breaks a law of the pair protocol.
The laws: the pair at a position holds the position; the pair at the
start of a pair is that pair; the parent of a pair holds it, is larger,
and is the pair at its own start. With SAME-DELIMITERS? non-nil, the
delimiters are the same text, and the second law does not apply."
  (let (failures found)
    (cl-loop
     for pos from (point-min) to (point-max)
     for pair = (hel-surround-pair-at producer pos)
     when pair
     do (push pair found)
        (unless (hel-char-in-range-p pos (hel-surround-pair-outer-bounds pair))
          (push (list 'holds pos) failures))
        (unless (or same-delimiters?
                    (equal pair (hel-surround-pair-at producer (hel-surround-pair-open-begin pair))))
          (push (list 'start pos) failures))
        (when-let* ((parent (hel-surround-pair-parent producer pair)))
          (unless (hel-range-strictly-inside-p (hel-surround-pair-outer-bounds pair)
                                                (hel-surround-pair-outer-bounds parent))
            (push (list 'parent-holds pos) failures))
          (unless (equal parent (hel-surround-pair-at producer (hel-surround-pair-open-begin parent)))
            (push (list 'parent-start pos) failures))))
    ;; A text with no pairs would prove nothing.
    (unless found
      (push 'no-pairs failures))
    (nreverse failures)))

(ert-deftest hel-surround-quotes-pair-up-from-the-paragraph ()
  "Section \"Quotes\": in a buffer without defuns, the quotes pair up from
the start of the paragraph, so the apostrophe of the first paragraph does
not break the pair of the second."
  (hel-surround-tests--check
   '((text-mode "don't\n\nsay 'h|i' end" hel-mark-inner-single-quoted "hi")
     (text-mode "don't\n\nsay 'hi|' end" hel-mark-a-single-quoted "'hi'")
     (text-mode "say 'h|i' end" hel-mark-inner-single-quoted "hi"))))

(ert-deftest hel-angle-brackets-pair-up-in-the-paragraph ()
  "Section \"Finding a pair\": where the syntax table does not make `<' and `>'
brackets, they pair up from the start of the defun or of the paragraph,
so a pair does not cross a blank line in a buffer without defuns."
  (let ((producer (hel-surround-brackets-producer-create '(?< . ?>))))
    (hel-test-with #'text-mode "x <a b|c> y"
      (should (equal (hel-surround-pair-outer-bounds (hel-surround-pair-at producer (point)))
                     '(3 . 9))))
    (hel-test-with #'text-mode "x <a\n\nb|c> y"
      (should-not (hel-surround-pair-at producer (point))))
    (hel-test-with #'text-mode "x |<a\n\nbc> y"
      (should-not (hel-surround-pair-at producer (point))))
    (hel-test-with #'emacs-lisp-mode "(foo <a ; >\n x|>)"
      (let ((pair (hel-surround-pair-at producer (point))))
        (should (equal (hel-surround-pair-outer-bounds pair) '(6 . 16)))))))

(ert-deftest hel-surround-pair-producer-laws ()
  "Every producer keeps the laws of `hel-surround-pair-at' and `hel-surround-pair-parent'."
  (pcase-dolist (`(,mode ,text ,producer ,same-delimiters?)
                 `((emacs-lisp-mode "(a (b \"(x)\" [c]) ;; (d)\n (e))"
                                    ,(hel-surround-brackets-producer-create '(?\( . ?\))))
                   (emacs-lisp-mode "(a (b \"(x)\" [c]) ;; (d)\n (e))"
                                    ,(hel-surround-brackets-producer-create '(?\[ . ?\])))
                   (emacs-lisp-mode "(a (b \"(x)\" [c]) ;; (d)\n (e))"
                                    ,(hel-surround-brackets-producer-create nil))
                   (c-mode "f(a, g(b), \"(\"); { x[1]; }"
                           ,(hel-surround-brackets-producer-create '(?\( . ?\))))
                   (text-mode "x <a <b> c> y"
                              ,(hel-surround-brackets-producer-create '(?< . ?>)))
                   (emacs-lisp-mode "(foo \"a\" \"b c\")\n"
                                    ,(hel-surround-quote-producer-create ?\"))
                   (emacs-lisp-mode ";; \"d\" and \"e\"\n"
                                    ,(hel-surround-quote-producer-create ?\"))
                   (text-mode "say \"one\" and \"two\""
                              ,(hel-surround-quote-producer-create ?\"))
                   (text-mode "x << a << b >> c >> y"
                              ,(hel-surround-text-pair-producer-create
                                :left "<<" :right ">>" :balanced t))
                   (text-mode "x <== a >== y"
                              ,(hel-surround-text-pair-producer-create
                                :left "<=+" :right ">=+" :regexp t))
                   (text-mode "x *a* b *c* y"
                              ,(hel-surround-text-pair-producer-create
                                :left "*" :right "*")
                              t)
                   (text-mode "<a><b>x</b> <c/>y</a>"
                              ,(hel-surround-tag-producer-create ""))))
    (ert-info ((format "%S in %S" producer text))
      (hel-test-with mode (concat "|" text)
        (should (equal (hel-surround-tests--law-failures producer same-delimiters?)
                       nil))))))

(ert-deftest hel-delimiter-pair-contains-cursor-char ()
  "Every char of a multi-char delimiter counts, including with regexps."
  (dolist (producer (list (hel-surround-text-pair-producer-create
                          :left "<==" :right ">==" :balanced t)
                         (hel-surround-text-pair-producer-create
                          :left "<=+" :right ">=+" :regexp t)))
    (hel-test-with #'text-mode "x <== a >==|<=="
      (dolist (pos (number-sequence 3 11))
        (should (equal (hel-surround-pair-at producer pos)
                       (hel-surround-pair-create 3 6 9 12))))
      (should-not (hel-surround-pair-at producer (point)))
      (should-not (hel-surround-pair-at producer (point-max))))))

(ert-deftest hel-delimiter-pair-uses-local-limits-by-default ()
  "Section \"Finding a pair\": both delimiters must lie in the search scope."
  (let ((local (hel-surround-text-pair-producer-create :left "<<" :right ">>"))
        (whole-buffer (hel-surround-text-pair-producer-create
                       :left "<<" :right ">>" :limits nil)))
    (hel-test-with #'text-mode "<<a\nb|c>>"
      (should (hel-surround-pair-at local (point))))
    (hel-test-with #'text-mode "<<a\n\nb|c>>"
      (should-not (hel-surround-pair-at local (point)))
      (should (hel-surround-pair-at whole-buffer (point))))
    (hel-test-with #'emacs-lisp-mode "(one <<a)\n(two b|c>>)\n"
      (should-not (hel-surround-pair-at local (point)))
      (should (hel-surround-pair-at whole-buffer (point))))))

(ert-deftest hel-surround-pair-falls-back-to-accessible-buffer ()
  "Section \"Finding a pair\": without a local scope, search the accessible buffer."
  (hel-test-with #'text-mode "<<a\n|\nbc>>"
    (let ((producer (hel-surround-text-pair-producer-create :left "<<" :right ">>")))
      (should (equal (hel-surround-pair-at producer (point))
                     (hel-surround-pair-create 1 3 8 10)))))
  (hel-test-with #'text-mode "<a\n|\nbc>"
    (let ((producer (hel-surround-brackets-producer-create '(?< . ?>))))
      (should (equal (hel-surround-pair-at producer (point))
                     (hel-surround-pair-create 1 2 7 8))))))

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

(ert-deftest hel-surround-change-string-keeps-the-selection ()
  (hel-test-with #'emacs-lisp-mode "[\"^fo|o\"]"
    (hel-test-expect "m r \" (" "[(^fo|o)]")))

(ert-deftest hel-surround-quote-group-filters-before-ranking ()
  (hel-test-with #'emacs-lisp-mode ";; ' `^foo' \"wi|der\" still`"
    (hel-test-press! "m a q")
    (should (equal (hel-test-selection) "`foo' \"wider\" still`"))))

(ert-deftest hel-surround-quote-group-balances-prose ()
  (dolist (marks '((?\" . ?\") (?' . ?') (?` . ?`)
                   (?“ . ?”) (?‘ . ?’) (?« . ?») (?「 . ?」)))
    (let ((open (car marks))
          (close (cdr marks)))
      (hel-test-with #'text-mode (format "%cfo|o%c" open close)
        (hel-surround-select-pair ?q :around 1)
        (should (equal (hel-test-selection) (format "%cfoo%c" open close))))))
  (hel-test-with #'text-mode "\"first\" ga|p \"second\""
    (let ((before (hel-selection)))
      (hel-surround-select-pair ?q :around 1)
      (should (equal (hel-selection) before))))
  (hel-test-with #'text-mode "«first «in|ner» last»"
    (hel-surround-select-pair ?q :inner 1)
    (should (equal (hel-test-selection) "inner"))
    (hel-surround-select-pair ?q :inner 1)
    (should (equal (hel-test-selection) "first «inner» last"))))

(ert-deftest hel-surround-quote-group-respects-context ()
  (hel-surround-tests--check
   '((text-mode "“fo|o\n\nbar”" "m i q" nil)
     (text-mode "“fo|o”" hel-mark-inner-double-quoted nil)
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
      (hel-surround-select-pair ?q :around 1)
      (should (equal (hel-test-selection) "\\\"hello\\\""))))
  (dolist (mark '(?q ?\"))
    (hel-test-with #'emacs-lisp-mode "\"say \\\"hel|lo\\\".\""
      (hel-surround-select-pair mark :inner 1)
      (should (equal (hel-test-selection) "hello"))
      (hel-surround-select-pair mark :inner 1)
      (should (equal (hel-test-selection) "say \\\"hello\\\"."))))
  (hel-test-with #'emacs-lisp-mode "\"say \\\"hel|lo\\\\\""
    (hel-surround-select-pair ?q :around 1)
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
    (hel-surround-select-pair ?q :around 1)
    (should (equal (hel-test-selection) "\\\"hello\\\""))
    (hel-surround-select-pair ?q :around 1)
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
          (let* ((producer (hel-surround-pair-producer key (point)))
                 (pair (hel-surround-pair-at producer (point))))
            (should (equal (hel-surround-pair-outer-bounds pair) '(7 . 16)))
            (should (equal (hel-surround-pair-outer-bounds
                            (hel-surround-pair-parent producer pair))
                           '(1 . 17)))))))))

(ert-deftest hel-surround-explicit-brackets-require-declared-mates ()
  "Section \"Finding a pair\": a key in code cannot override native mates."
  (hel-test-with #'text-mode "(fo|o)"
    (with-syntax-table (copy-syntax-table (syntax-table))
      (modify-syntax-entry ?\( "(]")
      (hel-test-press! "m a (")
      (should (equal (hel-test-render) "(fo|o)")))))

(ert-deftest hel-surround-native-quotes-use-syntax-properties ()
  "Native string fences are editable, but are not quotation marks."
  (hel-test-with #'text-mode "x fo|o y"
    (setq-local parse-sexp-lookup-properties t)
    (put-text-property (point-min) (1+ (point-min))
                       'syntax-table (string-to-syntax "|"))
    (put-text-property (1- (point-max)) (point-max)
                       'syntax-table (string-to-syntax "|"))
    (hel-test-press! "m i q")
    (should (equal (hel-test-render) "x fo|o y"))
    (hel-test-press! "m d q")
    (should (equal (buffer-string) " foo"))))

(ert-deftest hel-surround-quote-group-ignores-individual-quote-sources ()
  "Section \"The innermost brackets or quotes\": changing a quote key leaves q alone."
  (hel-test-with #'emacs-lisp-mode "\"@ f|oo @\""
    (setq-local hel-surround-alist
                `((?\" :source ,(hel-surround-delimiter-source "@" "@"))
                  ,@hel-surround-alist))
    (hel-test-press! "m i q")
    (should (equal (hel-test-render) "\"^@ foo @|\""))))

(ert-deftest hel-surround-native-brackets-ignore-individual-key-overrides ()
  "Section \"The innermost brackets or quotes\": changing [ does not change b."
  (hel-test-with #'text-mode "([ fo|o ])"
    (setq-local hel-surround-alist
                `((?\[ :source ,(hel-surround-delimiter-source "<<" ">>"))
                  ,@hel-surround-alist))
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

(ert-deftest hel-surround-pair-parent-walks-outward ()
  "The parents of a pair are the pairs around it, the innermost first."
  (hel-test-with #'emacs-lisp-mode "(a (b (c|) d) e)"
    (let ((producer (hel-surround-brackets-producer-create '(?\( . ?\)))))
      (should (equal (cl-loop for pair = (hel-surround-pair-at producer (point))
                              then (hel-surround-pair-parent producer pair)
                              while pair
                              collect (hel-surround-pair-outer-bounds pair))
                     '((7 . 10) (4 . 13) (1 . 16))))))
  (hel-test-with #'text-mode "<a><b>x|</b></a>"
    (let* ((producer (hel-surround-tag-producer-create ""))
           (pair (hel-surround-pair-at producer (point))))
      (should (equal (hel-surround-pair-outer-bounds pair) '(4 . 12)))
      (should (equal (hel-surround-pair-outer-bounds (hel-surround-pair-parent producer pair))
                     '(1 . 16))))))

(ert-deftest hel-surround-function-producer-finds-pair ()
  "A function that returns four positions gives a pair without a parent."
  (hel-test-with #'text-mode "a [[b|]] c"
    (let ((producer (hel-surround-function-producer-create
                     (lambda () (list 3 5 6 8)))))
      (should (equal (hel-surround-pair-at producer (point))
                     (hel-surround-pair-create 3 5 6 8)))
      (should-not (hel-surround-pair-at producer 8))
      (should-not (hel-surround-pair-parent producer (hel-surround-pair-at producer (point)))))))

(ert-deftest hel-tag-pair-contains-cursor-char ()
  "An HTML tag belongs to its pair, but the text after it does not."
  (hel-test-with #'text-mode "<a class=\"x\">\n\ny</a> z|"
    (let ((producer (hel-surround-tag-producer-create "a")))
      (dolist (pos '(1 10 13 14 16 17 19 20))
        (should (equal (hel-surround-pair-outer-bounds (hel-surround-pair-at producer pos))
                       '(1 . 21))))
      (should-not (hel-surround-pair-at producer 21)))))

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
   '((python-ts-mode "a = |\"\"\"bar\"\"\"\n" hel-mark-inner-double-quoted "bar")
     (python-ts-mode "a = \"\"\"bar\"\"|\"\n" hel-mark-inner-double-quoted "bar")
     (python-ts-mode "a = \"\"\"bar\"\"\"|\n" hel-mark-inner-double-quoted nil)
     (python-ts-mode "a = \"\"\"b|ar\"\"\"\n" hel-mark-a-double-quoted
                     "\"\"\"bar\"\"\"")
     (python-ts-mode "a = f\"b|ar\"\n" hel-mark-a-double-quoted "f\"bar\"")
     (python-ts-mode "a = \"|\"\n" hel-mark-a-double-quoted "\"\"")
     (python-ts-mode "a = \"\"|\n" hel-mark-a-double-quoted nil)
     ;; The string of another mark, and a comment.
     (python-ts-mode "a = 'b|ar'\n" hel-mark-inner-double-quoted nil)
     (python-ts-mode "a = \"it|'s\"\n" hel-mark-inner-single-quoted nil)
     (python-ts-mode "# say \"o|ne\"\n" hel-mark-inner-double-quoted "one"))))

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

(ert-deftest hel-surround-alist-defaults-are-independent ()
  "The insertion and lookup rules of a key fall back independently."
  (hel-test-with #'text-mode "!y<<fo|o>>y!"
    (setq-local hel-surround-alist
                `((?! :delimiters ("[" . "]") :padding t)
                  (?x :source ,(hel-surround-delimiter-source "<<" ">>"))
                  (?y :source ,(lambda (_pos) nil))
                  ,@hel-surround-alist))
    (should (equal (hel-surround--delimiters ?!) '(("[" . "]") . t)))
    (should (equal (hel-surround-pair-at (hel-surround-pair-producer ?! (point)) (point))
                   (hel-surround-pair-create 1 2 11 12)))
    (should (equal (hel-surround--delimiters ?x) '(("x" . "x"))))
    (should (equal (hel-surround-pair-at (hel-surround-pair-producer ?x (point)) (point))
                   (hel-surround-pair-create 3 5 8 10)))
    ;; A source that declines the position is not an absent source.
    (should-not (hel-surround-pair-producer ?y (point)))))

(ert-deftest hel-surround-alist-source-list ()
  "Try sources in order, stopping at the first producer."
  (hel-test-with #'text-mode "<<fo|o>>"
    (let ((unavailable '(lambda (_pos) nil))
          (source (hel-surround-delimiter-source "<<" ">>"))
          (unexpected (lambda (_pos) (ert-fail "Tried a later source"))))
      (setq-local hel-surround-alist
                  `((?x :source (,unavailable ,source ,unexpected))
                    (?y :source (,unavailable ignore))
                    (?z :source ,unavailable)))
      (should (equal (hel-surround-pair-at (hel-surround-pair-producer ?x (point)) (point))
                     (hel-surround-pair-create 1 3 6 8)))
      (should-not (hel-surround-pair-producer ?y (point)))
      ;; A literal lambda is a single source even though it is a list.
      (should-not (hel-surround-pair-producer ?z (point))))))

(ert-deftest hel-surround-alist-rejects-legacy-entries ()
  "Neither insertion nor lookup silently ignores a legacy entry."
  (hel-test-with #'text-mode "|word"
    (setq-local hel-surround-alist '((?x :insert ("<" . ">"))
                                   (?y :remove ("<" . ">"))))
    (should-error (hel-surround--delimiters ?x) :type 'user-error)
    (should-error (hel-surround-pair-producer ?y (point)) :type 'user-error)))

;;; hel-surround-tests.el ends here
