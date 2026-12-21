;;; hel-behaviour-tests.el --- Behaviour tests for Hel -*- lexical-binding: t -*-
;;
;;; Commentary:
;;
;; These tests describe what a Hel user observes: they press keys through the
;; real keymaps and look at the text, the selection, the cursors and the state.
;;
;; Run them from the root of a checkout:
;;
;;   timeout 300 emacs -Q --batch -l test/hel-test-setup.el \
;;     -l test/hel-behaviour-tests.el -f ert-run-tests-batch-and-exit
;;
;; The texts of the tests use the notation of `hel-test-helpers.el'.  A
;; table row
;;
;;   ("foo |bar baz" "w" "foo ^bar |baz")
;;
;; reads: with the cursor before "bar", press `w', and "bar " becomes selected
;; with the cursor on its right side.
;;
;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'python)
(require 'cc-mode)
(require 'outline)
(require 'hel)
(require 'hel-test-helpers
         (expand-file-name "hel-test-helpers"
                           (file-name-directory (or load-file-name buffer-file-name))))

;;; Reading the state of Hel

(defun hel-test-search-register ()
  "Return the content of the register `/' that holds the search pattern."
  (get-register '/))

(defun hel-test-search-highlights ()
  "Return the number of search matches that are highlighted in the buffer."
  (cl-count-if (lambda (overlay)
                 (eq (overlay-get overlay 'face) 'hel-search-highlight))
               (overlays-in (point-min) (point-max))))

;;; Tables of test cases

(cl-defun hel-test--check-row (mode input keys expected
                                    &key state error kill yank text-only)
  "Check one row of a table.
Press KEYS in a buffer in major MODE with marked text INPUT, and compare the
buffer with the marked text EXPECTED.

STATE is the expected Hel state, Normal by default.
ERROR is a regexp for the message of the error that the keys must signal.
KILL is the expected top of the `kill-ring', and YANK is put on it before.
TEXT-ONLY non-nil means that the row compares only the text and ignores the
cursors and selections; EXPECTED then has no marks."
  (hel-test-with mode input
    (when yank (kill-new yank))
    (let ((failure (hel-test-press keys)))
      (cond (error
             (should (stringp failure))
             (should (string-match-p error failure)))
            (t
             (should (equal failure nil)))))
    (if text-only
        (should (equal (buffer-substring-no-properties (point-min) (point-max))
                       expected))
      (should (equal (hel-test-render) expected)))
    (should (eq (hel-test-state) (or state 'normal)))
    (when kill
      (should (equal (substring-no-properties (or (car kill-ring) "")) kill)))))

(defmacro hel-test-table (group &rest args)
  "Define one ERT test for each row of a table of cases.
GROUP is the part of the test name after the prefix `hel-behaviour-'.
ARGS starts with an optional :mode MODE, `text-mode' by default.
Each remaining element is a row (INPUT KEYS EXPECTED [KEYWORD VALUE]...),
see `hel-test--check-row'.  A row can start with the keyword :mode to replace
MODE: (:mode MODE INPUT KEYS EXPECTED...)."
  (declare (indent 1))
  (let ((mode 'text-mode)
        (index 0)
        forms)
    (when (eq (car args) :mode)
      (setq mode (cadr args)
            args (cddr args)))
    (dolist (row args)
      (cl-incf index)
      (let ((row-mode mode))
        (when (eq (car row) :mode)
          (setq row-mode (cadr row)
                row (cddr row)))
        (push `(ert-deftest ,(intern (format "hel-behaviour-%s-%02d" group index)) ()
                 ,(format "%s: `%s' in %s on %S." group (nth 1 row) row-mode (car row))
                 (hel-test--check-row ',row-mode
                                      ,@(mapcar (lambda (x) (list 'quote x)) row)))
              forms)))
    `(progn ,@(nreverse forms))))

;;; Environment

(ert-deftest hel-behaviour-environment-loads-this-checkout ()
  "The Hel under test comes from `load-path', and not from an Elpaca build."
  (should-not (string-match-p "/elpaca/builds/hel" (locate-library "hel"))))

(ert-deftest hel-behaviour-environment-is-isolated ()
  "The test session writes only into its temporary directory."
  (should (file-in-directory-p user-emacs-directory hel-test--tmp-dir))
  (should (file-in-directory-p hel-whitelist-file hel-test--tmp-dir)))

(ert-deftest hel-behaviour-environment-starts-in-normal-state ()
  "A text buffer starts in Normal state with one cursor and no selection."
  (hel-test-with 'text-mode "foo|"
    (should (eq (hel-test-state) 'normal))
    (should (equal (hel-test-secondary-cursors) nil))
    (should-not (use-region-p))))

(ert-deftest hel-behaviour-environment-prompt-is-reported ()
  "A key sequence that ends inside a prompt is an error and does not block."
  (hel-test-with 'text-mode "foo|"
    (should (hel-test-press "f"))))

;;; Motions: characters and lines

(hel-test-table motion-char
  ("foo |bar" "l" "foo b|ar")
  ("foo |bar" "h" "foo| bar")
  ("foo |bar" "<right>" "foo b|ar")
  ("foo |bar" "<left>" "foo| bar")
  ("|foobar" "3l" "foo|bar")
  ("foobar|" "3h" "foo|bar")
  ;; A character motion drops the selection.
  ("^foo| bar" "l" "foo| bar")
  ("^foo| bar" "h" "f|oo bar")
  ;; Point crosses the end of a line.
  ("foo|\nbar" "l" "foo\n|bar")
  ("foo\n|bar" "h" "foo|\nbar")
  ;; At the end of the buffer the motion fails and nothing moves.
  ("foo|" "l" "foo|" :error "End of buffer")
  ("|foo" "h" "|foo" :error "Beginning of buffer"))

(hel-test-table motion-line
  ("ab|c\ndef" "j" "abc\nde|f")
  ("abc\nde|f" "k" "ab|c\ndef")
  ("ab|c\ndef" "<down>" "abc\nde|f")
  ("abc\nde|f" "<up>" "ab|c\ndef")
  ("a|\nb\nc\nd" "3j" "a\nb\nc\nd|")
  ("a\nb\nc\nd|" "3k" "a|\nb\nc\nd")
  ;; Vertical motion remembers the goal column over a short line.
  ("abcde|f\nab\nabcdef" "jj" "abcdef\nab\nabcde|f")
  ("abcde|f\nab\nabcdef" "j" "abcdef\nab|\nabcdef")
  ;; A line motion drops the selection.
  ("^abc|\ndef" "j" "abc\nde|f")
  ;; After `gl' point sticks to the ends of lines.
  ("a|b\nabcd\nabc" "glj" "ab\nabcd|\nabc")
  ("a|b\nabcd\nabc" "gljj" "ab\nabcd\nabc|")
  ;; There is no line to go to.
  ("abc\nde|f" "j" "abc\ndef|" :error "End of buffer"))

(ert-deftest hel-behaviour-motion-line-first-line-logical ()
  (let ((line-move-visual nil))
    (hel-test--check-row 'text-mode "a|bc\ndef" "k" "|abc\ndef"
                         :error "Beginning of buffer")))

(ert-deftest hel-behaviour-motion-line-first-line-visual ()
  (skip-unless (not noninteractive))
  (let ((line-move-visual t))
    (hel-test--check-row 'text-mode "a|bc\ndef" "k" "a|bc\ndef"
                         :error "Beginning of buffer")))

(hel-test-table motion-line-sticky-end
  ("ab\nabcd\na|bc" "glk" "ab\nabcd|\nabc")
  ("ab\nabcd\na|bc" "glkk" "ab|\nabcd\nabc")
  ("a|b\n\nabcdef" "gljj" "ab\n\nabcdef|")
  ("abcdef\n\na|b" "glkk" "abcdef|\n\nab")
  ;; A horizontal motion ends the sticky end-of-line sequence.
  ("a|b\nabcdef" "glhj" "ab\n|abcdef"))

;;; The cursor character

;; Without an active region, a command acts on the cursor character: one
;; character next to point.  A marked text shows only point, so these tests
;; also read the cursor character with `hel-test-cursor-chars'.

(defun hel-test-expect-chars (keys expected chars)
  "Press KEYS, then check the buffer against EXPECTED and the selections.
CHARS is the value that `hel-test-cursor-chars' must return."
  (hel-test-expect keys expected)
  (should (equal (hel-test-cursor-chars) chars)))

(ert-deftest hel-behaviour-cursor-char-steady-motion ()
  "`h' and `l' move the cursor character by one, and point stays before it."
  (hel-test-with 'text-mode "|abcde"
    (hel-test-expect-chars "l" "a|bcde" '(("b" nil)))
    (hel-test-expect-chars "l" "ab|cde" '(("c" nil))))
  (hel-test-with 'text-mode "abc|de"
    (hel-test-expect-chars "h" "ab|cde" '(("c" nil)))
    (hel-test-expect-chars "h" "a|bcde" '(("b" nil)))
    (hel-test-expect-chars "h" "|abcde" '(("a" nil)))))

(ert-deftest hel-behaviour-cursor-char-reversal ()
  "On a reversal the cursor character and point move together."
  (hel-test-with 'text-mode "|abcde"
    (hel-test-expect-chars "ll" "ab|cde" '(("c" nil)))
    (hel-test-expect-chars "h" "a|bcde" '(("b" nil)))
    (hel-test-expect-chars "l" "ab|cde" '(("c" nil)))))

(ert-deftest hel-behaviour-cursor-char-count ()
  "A count moves the cursor character COUNT characters."
  (hel-test-with 'text-mode "abc|def"
    (hel-test-expect-chars "3h" "|abcdef" '(("a" nil))))
  (hel-test-with 'text-mode "abc|def"
    (hel-test-expect-chars "h" "ab|cdef" '(("c" nil)))
    (hel-test-expect-chars "3l" "abcde|f" '(("f" nil)))))

(ert-deftest hel-behaviour-cursor-char-line-boundary ()
  "A cursor character on a newline has point before it, on its line."
  (hel-test-with 'text-mode "xyz\n|abc"
    (hel-test-expect-chars "h" "xyz|\nabc" '(("\n" nil)))
    (hel-test-expect-chars "h" "xy|z\nabc" '(("z" nil)))
    (hel-test-expect-chars "l" "xyz|\nabc" '(("\n" nil)))
    (hel-test-expect-chars "l" "xyz\n|abc" '(("a" nil)))))

(ert-deftest hel-behaviour-cursor-char-buffer-ends ()
  "A step past the last character leaves point at the end of the buffer,
where the cursor character is empty.  No step goes further."
  (hel-test-with 'text-mode "ab|c"
    (hel-test-expect-chars "l" "abc|" '(("" nil)))
    (should (equal (hel-test-press "l") "End of buffer"))
    (should (equal (hel-test-cursor-chars) '(("" nil))))
    (hel-test-expect-chars "h" "ab|c" '(("c" nil))))
  (hel-test-with 'text-mode "a|bc"
    (hel-test-expect-chars "h" "|abc" '(("a" nil)))
    (should (equal (hel-test-press "h") "Beginning of buffer"))
    (should (equal (hel-test-cursor-chars) '(("a" nil))))))

(ert-deftest hel-behaviour-cursor-char-for-each-cursor ()
  "Each cursor moves its own cursor character."
  (hel-test-with 'text-mode "ab|cd\nefgh\nijkl"
    (hel-test-expect-chars "Ch" "a¦bcd\ne|fgh\nijkl" '(("b" nil) ("f" nil)))
    (hel-test-expect-chars "j" "abcd\ne¦fgh\ni|jkl" '(("f" nil) ("j" nil)))
    (hel-test-expect-chars "l" "abcd\nef¦gh\nij|kl" '(("g" nil) ("k" nil)))))

;; Point stands before the cursor character, so a vertical motion keeps the
;; column of the character, and the character comes back to its column on
;; the next line that is long enough.

(ert-deftest hel-behaviour-cursor-char-j-over-a-short-line ()
  (hel-test-with 'text-mode "ab|cd\nx\nefgh"
    (hel-test-expect-chars "j" "abcd\nx|\nefgh" '(("\n" nil)))
    (hel-test-expect-chars "j" "abcd\nx\nef|gh" '(("g" nil))))
  (hel-test-with 'text-mode "abc|d\nx\nefgh"
    (hel-test-expect-chars "j" "abcd\nx|\nefgh" '(("\n" nil)))
    (hel-test-expect-chars "j" "abcd\nx\nefg|h" '(("h" nil)))))

(ert-deftest hel-behaviour-cursor-char-k-over-a-short-line ()
  (hel-test-with 'text-mode "abcd\nx\nef|gh"
    (hel-test-expect-chars "kk" "ab|cd\nx\nefgh" '(("c" nil))))
  (hel-test-with 'text-mode "abcd\nx\nefg|h"
    (hel-test-expect-chars "hkk" "ab|cd\nx\nefgh" '(("c" nil)))))

(ert-deftest hel-behaviour-cursor-char-j-over-an-empty-line ()
  "An empty line shows its newline, and the column passes over it."
  (hel-test-with 'text-mode "ab|cd\n\nefgh"
    (hel-test-expect-chars "j" "abcd\n|\nefgh" '(("\n" nil)))
    (hel-test-expect-chars "j" "abcd\n\nef|gh" '(("g" nil))))
  (hel-test-with 'text-mode "abc|d\n\nefgh"
    (hel-test-expect-chars "j" "abcd\n|\nefgh" '(("\n" nil)))
    (hel-test-expect-chars "j" "abcd\n\nefg|h" '(("h" nil)))))

(ert-deftest hel-behaviour-cursor-char-k-over-an-empty-line ()
  (hel-test-with 'text-mode "abcd\n\nef|gh"
    (hel-test-expect-chars "kk" "ab|cd\n\nefgh" '(("c" nil))))
  (hel-test-with 'text-mode "abcd\n\nefg|h"
    (hel-test-expect-chars "hk" "abcd\n|\nefgh" '(("\n" nil)))
    (hel-test-expect-chars "k" "ab|cd\n\nefgh" '(("c" nil)))))

(ert-deftest hel-behaviour-cursor-char-j-collapses-a-selection ()
  "A vertical motion first collapses a selection onto its head character."
  (hel-test-with 'text-mode "^ab|cd\nefgh"
    (hel-test-expect-chars "j" "abcd\ne|fgh" '(("f" nil))))
  (hel-test-with 'text-mode "a|bc^d\nefgh"
    (hel-test-expect-chars "j" "abcd\ne|fgh" '(("f" nil)))))

(ert-deftest hel-behaviour-cursor-char-collapse ()
  "`;' leaves the cursor character on the character at the head of the
selection."
  (hel-test-with 'text-mode "^foo| bar"
    (hel-test-expect-chars ";" "fo|o bar" '(("o" nil))))
  (hel-test-with 'text-mode "|foo^ bar"
    (hel-test-expect-chars ";" "|foo bar" '(("f" nil)))))

(ert-deftest hel-behaviour-cursor-char-match-bracket ()
  "`mm' moves the cursor character to the matching bracket.  From
inside a pair it goes to the closing bracket."
  (hel-test-with 'text-mode "|(count)"
    (hel-test-expect-chars "mm" "(count|)" '((")" nil)))
    (hel-test-expect-chars "mm" "|(count)" '(("(" nil))))
  (hel-test-with 'text-mode "(co|unt)"
    (hel-test-expect-chars "mm" "(count|)" '((")" nil))))
  (hel-test-with 'text-mode "(a (b) |c)"
    (hel-test-expect-chars "mm" "(a (b) c|)" '((")" nil))))
  (hel-test-with 'text-mode "|foo"
    (hel-test-expect-chars "mm" "|foo" '(("f" nil))))
  ;; An active region starts from its head character.
  (hel-test-with 'text-mode "^foo (bar)|"
    (hel-test-expect-chars "mm" "foo |(bar)" '(("(" nil)))))

(ert-deftest hel-behaviour-extend-match-bracket ()
  "When extending, `mm' moves the head character and keeps the anchor."
  (hel-test-with 'text-mode "|(count)"
    (hel-test-expect "vmm" "^(count)|"))
  (hel-test-with 'text-mode "(count|)"
    (hel-test-expect "vmm" "|(count)^")))

(ert-deftest hel-behaviour-cursor-char-after-insert ()
  "Insert keeps the selected text; append extends it through the typed text."
  (hel-test-with 'text-mode "fo|o"
    (hel-test-expect-chars "ix<escape>" "fox|o" '(("o" nil))))
  (hel-test-with 'text-mode "fo|o bar"
    (hel-test-expect-chars "ax<escape>" "fo^ox| bar" '(("ox" 1))))
  (hel-test-with 'text-mode "|foo\nbar"
    (hel-test-expect-chars "Ax<escape>" "foo|x\nbar" '(("x" nil))))
  (hel-test-with 'text-mode "fo|o\nbar"
    (hel-test-expect-chars "ox<escape>" "foo\n|x\nbar" '(("x" nil))))
  (hel-test-with 'text-mode "foo|"
    (hel-test-expect-chars "ax<escape>" "foo|x" '(("x" nil))))
  (hel-test-with 'text-mode "foo|\nbar"
    (hel-test-expect-chars "ax<escape>" "foo^x\n|bar" '(("x\n" 1))))
  (hel-test-with 'text-mode "fo|o\nbar"
    (hel-test-expect "vlax<escape>" "fo^ox\n|bar"))
  (hel-test-with 'text-mode "fo|o"
    (hel-test-expect-chars "ixyz<escape>" "foxyz|o" '(("o" nil))))
  (hel-test-with 'text-mode "foo\n|bar"
    (hel-test-expect-chars "i<escape>" "foo\n|bar" '(("b" nil)))))

(ert-deftest hel-behaviour-cursor-char-after-insert-continues ()
  "Repeated insertion precedes the selection; repeated append extends it."
  (hel-test-with 'text-mode "|abc"
    (hel-test-expect "ix<escape>iy<escape>" "xy|abc"))
  (hel-test-with 'text-mode "|abc"
    (hel-test-expect "ax<escape>ay<escape>" "^axy|bc")))

(ert-deftest hel-behaviour-cursor-char-after-empty-insert ()
  "Leaving Insert state with nothing typed restores the cursor character."
  (pcase-dolist (`(,input ,motion ,key)
                 '(("fo|o" "" "i") ("fo|o" "" "a")
                   ("f|oo" "h" "i") ("f|oo" "h" "a")
                   ("foo|\nbar" "" "i") ("foo|\nbar" "" "a")
                   ("|foo" "" "i") ("|foo" "" "a")
                   ("foo|" "" "i") ("foo|" "" "a")))
    (hel-test-with 'text-mode input
      (hel-test-press motion)
      (let ((before (hel-selection-bounds)))
        (hel-test-press (concat key "<escape>"))
        (should (equal (list input motion key (hel-selection-bounds))
                       (list input motion key before)))))))

(ert-deftest hel-behaviour-cursor-char-after-insert-for-each-cursor ()
  (hel-test-with 'text-mode "fo|o\nbar"
    (hel-test-expect-chars "Cix<escape>" "fox¦o\nbax|r" '(("o" nil) ("r" nil))))
  (hel-test-with 'text-mode "fo|o\nbar"
    (hel-test-expect-chars "Cax<escape>" "fo¬ox¦\nba^rx|"
                           '(("ox" 1) ("rx" 1)))))

;; The structural commands and the text objects start from the selection, so
;; at a bare point they start from the cursor character.  In each row the
;; text has no mark, so the cursor character is the character after `|',
;; and `h' first moves it to the character before `|'.

(hel-test-table cursor-char-structural
  ;; M-o selects the smallest node that holds the cursor character and is
  ;; larger than it.
  (:mode emacs-lisp-mode "(foo| bar)" "hM-o" "(|foo^ bar)")
  (:mode emacs-lisp-mode "(foo| bar)" "M-o" "|(foo bar)^")
  (:mode emacs-lisp-mode "(foo| bar)" "lM-o" "(foo |bar^)")
  ;; On a one-character node, M-o selects its parent.
  (:mode emacs-lisp-mode "(a| b)" "hM-o" "|(a b)^")
  ;; M-n and M-p take the siblings of the node under the cursor character.
  (:mode emacs-lisp-mode "(a b| c)" "hM-n" "(a b |c)")
  (:mode emacs-lisp-mode "(a b| c)" "hM-p" "(|a b c)")
  ;; On whitespace no node is under the cursor character, so they take the
  ;; nearest node on their side.
  (:mode emacs-lisp-mode "(a b| c)" "M-n" "(a b |c)")
  (:mode emacs-lisp-mode "(a b| c)" "M-p" "(a |b c)")
  ;; A text object takes the object under the cursor character.
  ("foo|." "miw" "foo|.")
  ("foo|." "hmiw" "^foo|.")
  ;; At the end of the buffer, M-o and `miw' start from the character
  ;; before point, unless it is a newline.
  (:mode emacs-lisp-mode "(a) foo|" "M-o" "(a) |foo^")
  ("foo bar|" "miw" "foo ^bar|")
  (:mode emacs-lisp-mode "foo\n|" "M-o" "foo\n|")
  ("foo\n|" "miw" "foo\n|" :error "No word here"))

(ert-deftest hel-behaviour-cursor-char-shrink-to-bare-cursor ()
  "M-i back to the oldest entry of a chain of M-o that started at a bare
cursor leaves the cursor bare, on the cursor character where it started."
  (hel-test-with 'emacs-lisp-mode "(x (foo| bar))"
    (hel-test-expect-chars "hM-oM-o" "(x |(foo bar)^)" '(("(foo bar)" -1)))
    (hel-test-expect-chars "M-iM-i" "(x (fo|o bar))" '(("o" nil)))
    (should-not (region-active-p)))
  (hel-test-with 'emacs-lisp-mode "(x (foo| bar))"
    (hel-test-expect-chars "M-oM-i" "(x (foo| bar))" '((" " nil)))
    (should-not (region-active-p))))

(ert-deftest hel-behaviour-cursor-char-shrink-to-one-character-region ()
  "A chain of M-o that starts at a region of one character returns to a
bare cursor on that character: the two are the same selection."
  (hel-test-with 'emacs-lisp-mode "(x (f^o|o bar))"
    (hel-test-expect-chars "M-oM-i" "(x (f|oo bar))" '(("o" nil)))))

;;; Motions: words

(hel-test-table motion-w
  ("|foo bar" "w" "^foo |bar")
  ("foo |bar baz" "w" "foo ^bar |baz")
  ("f|oo bar" "w" "f^oo |bar")
  ;; From spaces the motion selects only the spaces.
  ("foo|  bar" "w" "foo^  |bar")
  ;; A word ends at punctuation.
  ("|foo.bar" "w" "^foo|.bar")
  ;; The cursor character counts as passed, unless a word or a gap ends
  ;; right past it: then the motion goes on after it.
  ("foo|.bar" "w" "foo.^bar|")
  ("foo| bar baz" "w" "foo ^bar |baz")
  ("fo|o bar" "w" "foo| bar")
  ;; Helix selects "h " here: it takes the head character in.
  ("^oh| oh" "w" "oh| oh")
  ("- |helix   Cursor" "ew" "- helix^   |Cursor")
  ("fo|o  bar" "W" "foo^  |bar")
  ("|foo-bar baz" "w" "^foo|-bar baz")
  ;; The motion starts on the next line when point is at the end of a line.
  ("foo|\nbar baz" "w" "foo\n^bar |baz")
  ("foo|\n\nbar baz" "w" "foo\n\n^bar |baz")
  ;; The last word of a line stops at the end of the line.
  ("foo |bar\nbaz" "w" "foo ^bar|\nbaz")
  ;; At the end of the buffer there is nothing to select.
  ("foo |bar" "w" "foo ^bar|")
  ("foo bar|" "w" "foo bar|")
  ;; Count.
  ("|aa b c d e" "3w" "^aa b c |d e")
  ("|aa b c d e" "2w" "^aa b |c d e")
  ;; A word of one letter ends right past the cursor character.
  ("|a b c d e" "2w" "a^ b |c d e")
  ;; A second motion starts a new selection from the end of the first.
  ("|foo bar baz" "ww" "foo ^bar |baz")
  ("|foo bar baz" "www" "foo bar ^baz|"))

(hel-test-table motion-W
  ("|foo-bar baz" "W" "^foo-bar |baz")
  ("foo|-bar baz" "W" "foo^-bar |baz")
  ("|a.b c.d e.f" "2W" "^a.b c.d |e.f")
  ("foo|  bar" "W" "foo^  |bar")
  ("|foo-bar" "W" "^foo-bar|")
  ("foo|\nbar-baz qux" "W" "foo\n^bar-baz |qux"))

(hel-test-table motion-b
  ("foo bar|" "b" "foo |bar^")
  ;; The cursor character counts as passed, so `b' takes it in.
  ("foo ba|r" "b" "foo |bar^")
  ("foo |bar" "b" "|foo ^bar")
  ("foo |bar" "b" "|foo ^bar")
  ("foo.bar|" "b" "foo.|bar^")
  ("foo.|bar" "b" "foo|.bar")
  ;; The motion starts on the previous line when point is at a line start.
  ("foo bar\n|baz" "b" "foo |bar^\nbaz")
  ("a b c d e|" "3b" "a b |c d e^")
  ("foo bar baz|" "bb" "foo |bar ^baz")
  ("|foo" "b" "|foo"))

(hel-test-table motion-B
  ("a-b c-d|" "B" "a-b |c-d^")
  ("a-b c-|d" "B" "a-b |c-d^")
  ("a-b |c-d" "B" "|a-b ^c-d")
  ("a.b c.d e.f|" "2B" "a.b |c.d e.f^")
  ("a-b\n|c-d" "B" "|a-b^\nc-d"))

(hel-test-table motion-e
  ("|foo bar" "e" "^foo| bar")
  ("f|oo bar" "e" "f^oo| bar")
  ;; From the blank before a word, `e' leaves the blank out.
  ("foo| bar" "e" "foo ^bar|")
  ("foo|  bar" "e" "foo^  bar|")
  ("|foo.bar" "e" "^foo|.bar")
  ;; The cursor character is a word of its own, so `e' goes on after it.
  ("foo|.bar" "e" "foo.^bar|")
  ("|a b c d" "2e" "a^ b c| d")
  ("|foo bar baz" "ee" "foo^ bar| baz")
  ("foo|\nbar baz" "e" "foo\n^bar| baz")
  ("foo bar|" "e" "foo bar|"))

(hel-test-table motion-E
  ("|foo-bar baz" "E" "^foo-bar| baz")
  ("foo-bar| baz" "E" "foo-bar ^baz|")
  ("|a.b c.d e" "2E" "^a.b c.d| e")
  ("foo|\nbar-baz qux" "E" "foo\n^bar-baz| qux"))

;; Word motions in programming modes follow the syntax of the mode.
(hel-test-table motion-word-modes
  ;; A word is a run of characters with word syntax, so `_' ends a word.
  (:mode c-mode "|foo_bar baz;" "w" "^foo|_bar baz;")
  (:mode c-mode "|foo_bar baz;" "W" "^foo_bar |baz;")
  (:mode c-mode "foo_bar |baz;" "w" "foo_bar ^baz|;")
  (:mode python-mode "|foo_bar = 1" "e" "^foo|_bar = 1")
  (:mode python-mode "|foo_bar = 1" "E" "^foo_bar| = 1")
  (:mode emacs-lisp-mode "|foo-bar baz" "w" "^foo|-bar baz")
  (:mode emacs-lisp-mode "|foo-bar baz" "W" "^foo-bar |baz"))

;;; Motions: find a character

(hel-test-table motion-find
  ;; `f' goes after the character, `t' goes before it.
  ("|foo bar" "f b" "^foo b|ar")
  ("|foo bar" "t b" "^foo |bar")
  ("foo bar|" "F o" "fo|o bar^")
  ("foo bar|" "T o" "foo| bar^")
  ;; The search crosses lines.
  ("|foo\nbar" "f r" "^foo\nbar|")
  ("foo\nbar|" "F f" "|foo\nbar^")
  ;; A new motion starts a new selection from the head character, and the
  ;; search starts after it.
  ("^foo| bar" "f a" "fo^o ba|r")
  ("|foo^ bar" "f a" "^foo ba|r")
  ("|aoo^ bar" "f a" "^aoo ba|r")
  ("|foo^ bar" "f f" "|foo^ bar")
  ;; From a bare cursor the search starts after the cursor character, and
  ;; the selection takes it in, as in Helix.  So `t' does not stop before
  ;; the character right after the cursor.
  ("|aab" "f a" "^aa|b")
  ("aa|b" "F a" "a|ab^")
  ("|a*b" "t *" "|a*b")
  ;; A selection of one character works as a bare cursor, in both
  ;; directions.
  ("^a|ab" "f a" "^aa|b")
  ("|a^ab" "f a" "^aa|b")
  ("aa^b|" "F a" "a|ab^")
  ("aa|b^" "F a" "a|ab^")
  ;; No target: nothing is selected.
  ("|foo" "f z" "|foo")
  ("foo|" "F z" "foo|")
  ;; Lower case finds both cases, upper case finds only upper case.
  ("|xBx" "f b" "^xB|x")
  ("|xbxB" "f B" "^xbxB|")
  ;; Special characters are literal.
  ("|a.b" "f ." "^a.|b")
  ("|ab*c" "t *" "^ab|*c")
  ("|foo\nbar" "f RET" "^foo\n|bar")
  ;; `n' and `N' repeat the motion while the hints are active, and the
  ;; selection keeps its start.
  ("|a b a b a" "f a f a" "a b ^a b a|")
  ("|xa b a b a" "f a n" "^xa b a| b a")
  ("|xa b a b a" "f a n n" "^xa b a b a|")
  ("|xa b a b a" "f a n N" "^xa| b a b a")
  ("|xa b a b ax" "t a n" "^xa b a b |ax")
  ("xa b a b ax|" "F a n" "xa b |a b ax^")
  ("xa b a b ax|" "T a n" "xa b a| b ax^")
  ;; `v' extends the selection with a find motion.
  ("|foo bar" "v f b" "^foo b|ar")
  ("|foo bar" "w v f a" "^foo ba|r"))

;;; Motions: line ends and buffer ends

(hel-test-table motion-line-ends
  ;; Inside a word the cursor character goes into the selection.
  ("  foo b|ar\nbaz" "gh" "|  foo ba^r\nbaz")
  ("  foo b|ar\nbaz" "gl" "  foo b^ar|\nbaz")
  ("  foo b|ar\nbaz" "gs" "  |foo ba^r\nbaz")
  ;; A word that ends right past the cursor character keeps it.
  ("  foo |bar\nbaz" "gh" "|  foo ^bar\nbaz")
  ("  foo ba|r x\nbaz" "gl" "  foo bar^ x|\nbaz")
  ;; A forward selection gives what a bare cursor on its head gives.
  ("  foo ^ba|r\nbaz" "gh" "|  foo ba^r\nbaz")
  ("^xx| abc yy" "gl" "xx^ abc yy|")
  ("x|x abc yy" "gl" "xx^ abc yy|")
  ;; On the last character of the line the cursor stays.
  ("foo ba|r\nbaz" "gl" "foo ba|r\nbaz")
  ("|  foo" "gs" "^  |foo")
  ;; Already at the target there is no selection.
  ("|foo" "gh" "|foo")
  ("foo|" "gl" "foo|")
  ;; `v' keeps the start of the selection.
  ("fo|o bar" "v l gl" "fo^o bar|")
  ("foo b|ar" "v h gh" "|foo ba^r"))

(hel-test-table motion-line-singletons
  ;; A complete one-char word or punctuation step stays in the selection.
  ("|A preview selection." "gl" "^A preview selection.|")
  ("A preview selection|." "gh" "|A preview selection.^")
  ("A preview selection|." "gs" "|A preview selection.^")
  ("foo |a bar" "gl" "foo ^a bar|")
  ("foo |a bar" "gh" "|foo a^ bar")
  ("foo|, bar" "gl" "foo^, bar|")
  ("foo|, bar" "gh" "|foo,^ bar")
  ("foo|. bar" "gl" "foo^. bar|")
  ("foo|. bar" "gh" "|foo.^ bar")
  ("foo| bar" "gl" "foo^ bar|")
  ("foo| bar" "gh" "|foo ^bar")
  ;; The same head character gives the same result with a selection.
  ("^A| preview selection." "gl" "^A preview selection.|")
  ("foo^,| bar" "gh" "|foo,^ bar")
  ;; Extending still preserves the original anchor.
  ("foo |a bar" "v gl" "foo ^a bar|")
  ("foo |a bar" "v gh" "|foo a^ bar"))

(hel-test-table motion-line-head
  ;; Point after a selected newline belongs to a different line than the head.
  ("^abc\n|  def" "gh" "|abc\n^  def")
  ("^  abc\n|  def" "gs" "  |abc\n^  def")
  ("^abc\n|  def" "gl" "abc|\n  def"))

(hel-test-table motion-buffer-ends
  ("a\nb|\nc" "gg" "|a\nb\nc")
  ("a\nb|\nc" "ge" "a\nb\nc|")
  ("a\nb|\nc" "G" "a\nb\nc|")
  ;; The motions drop the selection.
  ("a\n^b|\nc" "gg" "|a\nb\nc")
  ("a\n^b|\nc" "G" "a\nb\nc|")
  ;; With `v' the selection extends.
  ("a\nb|\nc" "vG" "a\nb^\nc|")
  ("a\nb|\nc" "vgg" "|a\nb\n^c")
  ;; `G' with a number goes to that line.
  ("|a\nb\nc\nd" "3G" "a\nb\n|c\nd")
  ("a\nb\nc|\nd" "1G" "|a\nb\nc\nd")
  ("|a\nb\nc\nd" "3ge" "a\nb\n|c\nd")
  ;; `gg' with a number goes N/10 of the way, then to the start of the next line.
  ("|0\n1\n2\n3\n4\n5\n6\n7\n8\n9\n" "5gg" "0\n1\n2\n3\n4\n5\n|6\n7\n8\n9\n"))

;;; Motions: paragraphs

(hel-test-table motion-paragraph
  ("|aa\nbb\n\ncc\ndd\n" "}" "^aa\nbb\n\n|cc\ndd\n")
  ("a|a\nbb\n\ncc\ndd\n" "}" "a^a\nbb\n\n|cc\ndd\n")
  ("aa\nbb\n\ncc\nd|d\n" "{" "aa\nbb\n\n|cc\ndd^\n")
  ("aa\nbb\n\n|cc\ndd\n" "{" "|aa\nbb\n\n^cc\ndd\n")
  ("|a\n\nb\n\nc\n" "2}" "^a\n\nb\n\n|c\n")
  ("a\n\nb\n\nc|\n" "2{" "a\n\n|b\n\nc\n^")
  ;; `]p' and `[p' run the same commands as `}' and `{'.
  ("|aa\nbb\n\ncc\ndd\n" "]p" "^aa\nbb\n\n|cc\ndd\n")
  ("aa\nbb\n\ncc\nd|d\n" "[p" "aa\nbb\n\n|cc\ndd^\n")
  ;; `v' keeps the start of the selection.
  ("|a\n\nb\n\nc\n" "v}}" "^a\n\nb\n\n|c\n")
  ;; At the edge of the buffer the cursor stays.
  ("aa\nbb\n|" "}" "aa\nbb\n|")
  ("|aa\nbb\n" "{" "|aa\nbb\n"))

;;; Motions: functions and sentences

(hel-test-table motion-function
  :mode emacs-lisp-mode
  ;; The selection ends after the newline that closes the function.
  ("(defun a ()\n  |1)\n\n(defun b ()\n  2)\n"
   "]f" "(defun a ()\n  ^1)\n|\n(defun b ()\n  2)\n")
  ("(defun a ()\n  1)\n\n(defun b ()\n  |2)\n"
   "[f" "(defun a ()\n  1)\n\n|(defun b ()\n  2^)\n")
  ("|\n(defun a ()\n  1)\n" "]f" "\n^(defun a ()\n  1)\n|")
  ;; On the newline that ends a function, that newline is a step of its
  ;; own, so the motion goes on to the next function.
  ("(defun a ()\n  1)|\n\n(defun b ()\n  2)\n"
   "]f" "(defun a ()\n  1)\n\n^(defun b ()\n  2)\n|")
  (:mode c-mode "int foo(void)\n{\n  |return 1;\n}\n\nint bar(void)\n{\n  return 2;\n}\n"
         "]f" "int foo(void)\n{\n  ^return 1;\n}\n|\nint bar(void)\n{\n  return 2;\n}\n")
  (:mode python-mode "def a():\n    |return 1\n\n\ndef b():\n    return 2\n"
         "]f" "def a():\n    ^return 1\n|\n\ndef b():\n    return 2\n"))

(hel-test-table motion-sentence
  ("|One two.  Three four.  Five." "]s" "^One two.|  Three four.  Five.")
  ("One |two.  Three four.  Five." "]s" "One ^two.|  Three four.  Five.")
  ("One two.  Three |four.  Five." "[s" "One two.  |Three f^our.  Five.")
  ("|One two.  Three four.  Five." "2]s" "^One two.  Three four.|  Five.")
  ("|One two.  Three four.  Five." "].]." "One two.  ^Three four.|  Five.")
  ("One two.  Three |four.  Five." "[." "One two.  |Three f^our.  Five."))

(hel-test-table motion-page
  ("|a\n\f\nb\n\f\nc" "]l" "a\n\f|\nb\n\f\nc")
  ("a\n\f\nb\n\f\n|c" "[l" "a\n\f\nb\n\f|\nc"))

;; With one cursor `(' and `)' go over sentences in text modes and over
;; functions in programming modes.
(hel-test-table motion-paren
  ("|One two.  Three four.  Five." ")" "^One two.|  Three four.  Five.")
  ("One two.  Three |four.  Five." "(" "One two.  |Three f^our.  Five.")
  (:mode emacs-lisp-mode "(defun a ()\n  |1)\n\n(defun b ()\n  2)\n"
         ")" "(defun a ()\n  ^1)\n|\n(defun b ()\n  2)\n")
  (:mode emacs-lisp-mode "(defun a ()\n  1)\n\n(defun b ()\n  |2)\n"
         "(" "(defun a ()\n  1)\n\n|(defun b ()\n  2^)\n")
  (:mode c-mode "int a(void)\n{\n  |return 1;\n}\n"
         ")" "int a(void)\n{\n  ^return 1;\n}\n|")
  (:mode python-mode "def a():\n    |return 1\n"
         ")" "def a():\n    ^return 1\n|"))

;;; Motions: hints

;; The hints use the keys of `avy-keys'.  The first candidate is on `a', the
;; second is on `s'.
(hel-test-table motion-hint
  ("|foo bar baz" "gwa" "^foo| bar baz")
  ("|foo bar baz" "gws" "foo ^bar| baz")
  ("foo bar baz|" "gba" "foo bar ^baz|")
  ("foo bar baz|" "gbs" "foo ^bar| baz")
  ("|foo-a bar-b baz" "gWs" "foo-a ^bar-b| baz")
  ("foo-a bar-b baz|" "gBs" "foo-a ^bar-b| baz")
  ("|a\nb\nc\nd" "gja" "a\n|b\nc\nd")
  ("|a\nb\nc\nd" "gjs" "a\nb\n|c\nd")
  ("a\nb\nc\n|d" "gka" "a\nb\n|c\nd")
  ;; The cursor keeps the column of the head character of a selection.
  ("^ab|\ncd\nef" "gja" "ab\nc|d\nef"))

;;; The minibuffer

(hel-test-table minibuffer
  ;; `:' runs a command by name, for all cursors too.
  ("|foo" ":forward-char RET" "f|oo")
  ;; In the minibuffer `Esc' goes to Normal state, and Hel keys edit the input.
  ("|foo bar foo" "/fooo<escape>hdRET" "^foo| bar foo")
  ;; The second `Esc' cancels the search.
  ("|foo bar" "/bar<escape><escape>" "|foo bar"))

;;; Folds

(defmacro hel-test-with-fold (&rest body)
  "Evaluate BODY in an `outline-minor-mode' buffer with a closed first section."
  `(hel-test-with 'text-mode "|* a\nbody\nmore\n* b\nbody b\n"
     (outline-minor-mode 1)
     (outline-hide-subtree)
     ,@body))

(ert-deftest hel-behaviour-fold-line-selection-takes-the-fold ()
  "`x' on a closed section selects the whole section."
  (hel-test-with-fold
   (hel-test-expect "x" "|* a\nbody\nmore\n^* b\nbody b\n")))

(ert-deftest hel-behaviour-fold-line-motion-skips-the-fold ()
  "`j' goes over a closed section to the next visible line."
  (hel-test-with-fold
   (hel-test-press! "j")
   (should (= (line-number-at-pos) 4))))

(ert-deftest hel-behaviour-fold-search-opens-the-fold ()
  "A search match in a closed section opens the section."
  (hel-test-with-fold
   (should (invisible-p (+ (point-min) 8)))
   (hel-test-expect "/more RET" "* a\nbody\n^more|\n* b\nbody b\n")
   (should-not (invisible-p (+ (point-min) 8)))))

(ert-deftest hel-behaviour-fold-split-lines-on-newlines ()
  "`M-s' splits a closed section on its newlines too."
  (hel-test-with 'text-mode "^* a\nbody\n* b|\n"
    (outline-minor-mode 1)
    (save-excursion
      (goto-char (point-min))
      (outline-hide-subtree))
    (hel-test-expect "M-s" "¬* a¦\n¬body¦\n^* b|\n")))

(ert-deftest hel-behaviour-fold-next-opens-the-fold ()
  "`n' to a match in a closed section opens the section."
  (hel-test-with 'text-mode "^more|\n* a\nbody\nmore\n* b\n"
    (outline-minor-mode 1)
    (hel-test-press! "*")
    (goto-char 6)
    (outline-hide-subtree)
    (should (invisible-p 15))
    (hel-test-press! "<escape>n")
    (should (equal (hel-test-render) "more\n* a\nbody\n^more|\n* b\n"))
    (should-not (invisible-p 15))))

;;; Selections

(hel-test-table select-extend
  ;; `v' makes motions extend the selection.
  ("|foo bar baz" "vw" "^foo |bar baz")
  ("|foo bar baz" "vww" "^foo bar |baz")
  ("|foo bar" "vll" "^foo| bar")
  ("foo bar|" "vb" "foo |bar^")
  ("foo bar|" "vbb" "|foo bar^")
  ("|a\nb\nc" "vj" "^a\nb|\nc")
  ("|a\nb\nc\nd" "v3j" "^a\nb\nc\nd|")
  ;; The cursor keeps its column.
  ("ab|c\nabc" "vj" "ab^c\nabc|")
  ("abc\nab|c" "vk" "ab|c\nabc^")
  ;; A second `v' stops extending and keeps the selection.
  ("|foo bar baz" "vwvw" "foo ^bar |baz")
  ("|foobar" "vllvl" "foo|bar")
  ;; `v' keeps an existing selection and extends it.
  ("^foo| bar" "vl" "^foo |bar")
  ("|foo bar^" "vl" "f|oo bar^")
  ;; Motions shrink the selection when they go toward its other end.
  ("|foobar" "vlllh" "^foo|bar"))

;; `v' activates the selection at once: at a bare point, the cursor
;; character becomes a selection of one character.
(hel-test-table select-extend-cursor-char
  ("ab|cd" "v" "ab|cd")
  ("abc|d" "hv" "ab|cd")
  ;; `h' and `l' move the head character, and the anchor character, where
  ;; the cursor character was, stays in the selection.
  ("ab|cd" "vh" "a|bc^d")
  ("ab|cd" "vl" "ab^cd|")
  ("abc|d" "hvh" "a|bc^d")
  ("abc|d" "hvl" "ab^cd|")
  ;; The head steps onto the anchor character, and past it.
  ("a|bcd" "vh" "|ab^cd")
  ("a|bcd" "vhl" "a|bcd")
  ("a|bcd" "vhll" "a^bc|d")
  ;; A selection of one character keeps its character under a word motion,
  ;; on either side of the bar.
  ("a|bc def" "vw" "a^bc |def")
  ("a|bc def" "vb" "|ab^c def")
  ("ab|c def" "hvw" "a^bc |def")
  ("ab|c def" "hvb" "|ab^c def")
  ("  abc|d" "hvgs" "  |abc^d")
  ;; The motion starts past that character, so a first `w' on a word of one
  ;; character takes the next word, and does not only turn the selection.
  ("|-if-let" "vw" "^-if|-let")
  ("foo|-bar" "vlhb" "|foo-^bar")
  ;; A motion does not stop on the anchor, where the selection would be
  ;; empty, so `b' gives back what `w' took across the anchor.
  ("|Lorem ^ipsum dolor sit" "vw" "Lorem ^ipsum |dolor sit")
  ("|Lorem ^ipsum dolor sit" "vwb" "|Lorem ^ipsum dolor sit")
  ("Lorem ^ipsum |dolor sit" "vb" "|Lorem ^ipsum dolor sit")
  ("Lorem ^ipsum |dolor sit" "vbw" "Lorem ^ipsum |dolor sit"))

(ert-deftest hel-behaviour-select-extend-after-deactivation ()
  "An edit outside Hel deactivates the region.  The next motion extends the
cursor character, so extending goes on."
  (hel-test-with 'text-mode "|foo bar baz"
    (local-set-key (kbd "C-c x")
                   (lambda ()
                     (interactive)
                     (save-excursion
                       (goto-char (point-max))
                       (insert "!"))))
    (hel-test-expect "vw" "^foo |bar baz")
    (hel-test-press! "C-c x")
    (should hel-extend-selection)
    (should-not (region-active-p))
    (hel-test-expect "w" "foo ^bar |baz!")
    (hel-test-press! "C-c x")
    (should-not (region-active-p))
    (hel-test-expect "l" "foo bar ^ba|z!!")))

(hel-test-table select-escape
  ("^foo| bar" "<escape>" "fo|o bar")
  ("|foo bar" "<escape>" "|foo bar")
  ;; The first `Esc' stops extending and keeps the selection, the second one
  ;; collapses the selection onto its head character, as `;' does.
  ("|foo bar" "vll<escape>" "^foo| bar")
  ("|foo bar" "vll<escape><escape>" "fo|o bar")
  ;; `w' starts at the head character of the selection.
  ("|foo bar baz" "vl<escape>w" "f^oo |bar baz"))

(hel-test-table select-collapse
  ("^foo| bar" ";" "fo|o bar")
  ("|foo^ bar" ";" "|foo bar")
  ("foo| bar" ";" "foo| bar")
  ;; A region of one character is a bare cursor already.
  ("f^o|o bar" ";" "f|oo bar")
  ("f|o^o bar" ";" "f|oo bar")
  ;; With `v' the selection collapses and motions still extend.
  ("|foo bar baz" "vw;" "foo| bar baz")
  ("|foo bar baz" "vw;w" "foo^ bar |baz"))

(hel-test-table select-exchange
  ("^foo| bar" "M-;" "|foo^ bar")
  ("|foo^ bar" "M-;" "^foo| bar")
  ("^foo| bar" "C-;" "|foo^ bar")
  ("^foo| bar" "g;" "|foo^ bar")
  ;; A bare cursor has no other end, also as a region of one character.
  ("fo|o bar" "M-;" "fo|o bar")
  ("f^o|o bar" "M-;" "f|oo bar")
  ("f|o^o bar" "M-;" "f|oo bar")
  ;; The side of the cursor decides which end of the selection `v' moves.
  ("^foo bar| baz" "M-;vl" "f|oo bar^ baz"))

(hel-test-table select-line
  ;; A one-line selection has the cursor at its start.
  ("fo|o\nbar\nbaz\n" "x" "|foo\n^bar\nbaz\n")
  ;; More lines put the cursor at the end, and each `x' adds a line.
  ("fo|o\nbar\nbaz\n" "xx" "^foo\nbar\n|baz\n")
  ("fo|o\nbar\nbaz\n" "xxx" "^foo\nbar\nbaz\n|")
  ;; `x' on the last line selects up to the end of the buffer.
  ("foo\nb|ar\n" "x" "foo\n|bar\n^")
  ;; A last line without a newline gets one, also when `x' reaches it
  ;; from the line above, and when `%' selects every line.
  ("foo\nb|ar" "x" "foo\n|bar\n^")
  ("fo|o\nbar" "xx" "^foo\nbar\n|")
  ("fo|o\nbar" "%" "|foo\nbar\n^")
  ;; A count selects that many lines.
  ("|a\nb\nc\nd\n" "2x" "^a\nb\n|c\nd\n")
  ("|a\nb\nc\nd\n" "3x" "^a\nb\nc\n|d\n")
  ;; A partial selection grows to full lines.
  ("f^oo\nb|ar\nbaz\n" "x" "^foo\nbar\n|baz\n")
  ("f|oo\nb^ar\nbaz\n" "x" "^foo\nbar\n|baz\n")
  ;; `X' contracts the selection from the end of the cursor.
  ("|a\nb\nc\n" "xxX" "|a\n^b\nc\n")
  ("|a\nb\nc\nd\n" "xxxX" "^a\nb\n|c\nd\n")
  ;; With the cursor at the start `X' extends up and `x' contracts.
  ("a\nb\n|c\nd\n" "X" "a\nb\n|c\n^d\n")
  ("a\nb\n|c\nd\n" "XX" "a\n|b\nc\n^d\n")
  ("a\nb\n|c\nd\n" "XXX" "|a\nb\nc\n^d\n")
  ("a\nb\n|c\nd\n" "XXx" "a\nb\n|c\n^d\n")
  ;; Line selection keeps its ends through a `v'.
  ("|a\nb\nc\nd\n" "xxvj" "^a\nb\nc\n|d\n")
  ("|a\nb\nc\nd\n" "xxvjk" "^a\nb\n|c\nd\n"))

(hel-test-table select-whole-buffer
  ("fo|o\nbar\n" "%" "|foo\nbar\n^")
  ("^fo|o\nbar\n" "%" "|foo\nbar\n^")
  ("|" "%" "|"))

(hel-test-table select-trim
  ("^  foo  |bar" "_" "  ^foo|  bar")
  ("|  foo  ^bar" "_" "  |foo^  bar")
  ("^\n foo \n|x" "_" "\n ^foo| \nx")
  ("foo| bar" "_" "foo| bar")
  ;; A blank under a bare cursor stays, also as a region of one character.
  ("foo^ |bar" "_" "foo| bar")
  ;; A selection of whitespace only stays, also between blanks.
  ("a ^  | b" "_" "a ^  | b")
  ;; The line selection of an empty line stays.
  ("a\n|\n^b" "_" "a\n|\n^b"))

;;; Editing: cut, delete, change

(hel-test-table edit-cut
  ("^foo| bar" "d" "| bar" :kill "foo")
  ("|foo^ bar" "d" "| bar" :kill "foo")
  ;; The cursor stays in place, on the character after the deleted text.
  ("x ^foo| bar" "d" "x | bar" :kill "foo")
  ("a\nb|ar\nc\n" "xd" "a\n|c\n" :kill "bar\n")
  ;; One character, such as a bare cursor, stays out of the kill ring.
  ("foo| bar" "d" "foo|bar" :yank "kept" :kill "kept")
  ("foo| bar" "hd" "fo| bar" :yank "kept" :kill "kept")
  ("^f|oo" "d" "|oo" :yank "kept" :kill "kept")
  ("ab|cd" "dd" "ab|" :yank "kept" :kill "kept")
  ("|foo" "d" "|oo" :yank "kept" :kill "kept")
  ;; A newline under the cursor joins the lines.
  ("foo|\nbar" "d" "foo|bar" :yank "kept" :kill "kept")
  ;; At the end of the buffer there is nothing to kill.
  ("foo|" "d" "foo|" :yank "kept" :kill "kept")
  ;; An empty region made by `C-SPC' is no selection.
  ("fo|o bar" "C-SPC d" "fo| bar" :yank "kept" :kill "kept")
  ;; Linewise.
  ("fo|o\nbar\n" "xd" "|bar\n" :kill "foo\n")
  ("|a\nb\nc\n" "xxd" "|c\n" :kill "a\nb\n"))

(hel-test-table edit-delete
  ("^foo| bar" "D" "| bar" :yank "kept" :kill "kept")
  ("|foo^ bar" "D" "| bar" :yank "kept" :kill "kept")
  ;; The cursor stays in place, on the character after the deleted text.
  ("x ^foo| bar" "D" "x | bar" :yank "kept" :kill "kept")
  ;; On one character, such as a bare cursor, `D' works like Backspace:
  ;; the cursor goes onto the character before the deleted one.
  ("foo| bar" "D" "fo|obar" :yank "kept" :kill "kept")
  ("foo| bar" "hD" "f|o bar" :yank "kept" :kill "kept")
  ("ab|cd" "DD" "|ad" :yank "kept" :kill "kept")
  ;; At the beginning of the buffer the cursor goes onto the first character.
  ("^f|oo" "D" "|oo" :yank "kept" :kill "kept")
  ("foo|\nbar" "D" "fo|obar")
  ("foo|" "D" "foo|")
  ("fo|o bar" "C-SPC D" "f|o bar")
  ;; `DEL' does nothing in Normal state, because `d' deletes.
  ("foo|" "DEL" "foo|")
  ("^foo| bar" "DEL" "^foo| bar"))

(hel-test-table edit-change
  ("^foo| bar" "c" "| bar" :state insert :kill "foo")
  ("|foo^ bar" "c" "| bar" :state insert :kill "foo")
  ;; Change selects the typed text.
  ("^foo| bar" "cbaz<escape>" "^baz| bar")
  ;; One character, such as a bare cursor, is deleted and stays out of the
  ;; kill ring.
  ("foo| bar" "c" "foo|bar" :state insert :yank "kept" :kill "kept")
  ("|foo" "c" "|oo" :state insert :yank "kept" :kill "kept")
  ("^f|oo" "c" "|oo" :state insert :yank "kept" :kill "kept")
  ;; A single typed character becomes the cursor character.
  ("fo|o" "cx<escape>" "fo|x")
  ("f^o|o" "cx<escape>" "f|xo")
  ("f|o^o" "cx<escape>" "f|xo")
  ;; With nothing typed, the cursor stays where the text was deleted.
  ("fo|o" "c<escape>" "fo|")
  ;; A newline under the cursor joins the lines.
  ("foo|\nbar" "c" "foo|bar" :state insert :yank "kept" :kill "kept")
  ;; At the end of the buffer there is nothing to delete.
  ("foo|" "c" "foo|" :state insert :yank "kept" :kill "kept")
  ;; A linewise selection leaves an empty line.
  ("fo|o\nbar\n" "xc" "|\nbar\n" :state insert :kill "foo\n")
  ;; On an empty line `c' inserts the indentation.
  (:mode c-mode "{\n|\n}\n" "c" "{\n  |\n}\n" :state insert)
  (:mode python-mode "def a():\n|\n" "c" "def a():\n    |\n" :state insert)
  ;; A linewise change keeps the indentation of the mode.
  (:mode c-mode "{\n  fo|o;\n}\n" "xc" "{\n  |\n}\n" :state insert))

;;; Editing: copy and paste

(hel-test-table edit-copy
  ("^foo| bar" "y" "^foo| bar" :kill "foo")
  ("|foo^ bar" "y" "|foo^ bar" :kill "foo")
  ;; One character, such as a bare cursor, is copied.
  ("foo| bar" "y" "foo| bar" :kill " ")
  ("^f|oo" "y" "|foo" :kill "f")
  ;; At the end of the buffer there is nothing to copy.
  ("foo|" "y" "foo|" :yank "kept" :kill "kept")
  ("fo|o\nbar\n" "xy" "|foo\n^bar\n" :kill "foo\n")
  ;; `y' stops extending.
  ("|foo bar" "vlly" "^foo| bar" :kill "foo")
  ("|foo bar" "vllyl" "foo| bar" :kill "foo")
  ;; With the universal argument the selection goes to the last kill.
  ("^foo| bar" "M-uy" "^foo| bar" :yank "first" :kill "first foo"))

(hel-test-table edit-paste
  ;; The pasted text becomes the selection.  Without a region `p' pastes
  ;; after the cursor character and `P' before it, but `p' on a newline
  ;; keeps to its line.
  ("foo| bar" "p" "foo ^xx|bar" :yank "xx")
  ("foo| bar" "P" "foo^xx| bar" :yank "xx")
  ("^foo| bar" "p" "foo^xx| bar" :yank "xx")
  ("^foo| bar" "P" "^xx|foo bar" :yank "xx")
  ;; The selection direction is kept.
  ("|foo^ bar" "p" "foo|xx^ bar" :yank "xx")
  ("|foo^ bar" "P" "|xx^foo bar" :yank "xx")
  ;; A region of one character pastes as a bare cursor does.
  ("f|o^o" "p" "fo^xx|o" :yank "xx")
  ("foo|\nbar" "p" "foo^xx|\nbar" :yank "xx")
  ("foo^\n|bar" "p" "foo^xx|\nbar" :yank "xx")
  ;; A text with a newline loses it on a selection that is not linewise.
  ("^foo| bar" "p" "foo^xx| bar" :yank "xx\n")
  ;; Only the last newline goes: a blank line in the text is text.
  ("^foo| bar" "p" "foo^xx\n| bar" :yank "xx\n\n")
  ;; The selection decides alone, also at the end of a buffer without
  ;; a final newline: there `vl' selects characters, and not a line.
  ("foo\nb|ar" "vlp" "foo\nbar^xx|" :yank "xx\n")
  ("foo\nb|ar" "vlP" "foo\nb^xx|ar" :yank "xx\n")
  ("foo\nb|ar\n" "vlp" "foo\nbar^xx|\n" :yank "xx\n")
  ;; A linewise selection pastes on separate lines.
  ("fo|o\nbar\n" "xp" "foo\n|xx\n^bar\n" :yank "xx\n")
  ("fo|o\nbar\n" "xP" "|xx\n^foo\nbar\n" :yank "xx\n")
  ("fo|o\nbar\n" "xp" "foo\n|xx\n^bar\n" :yank "xx")
  ("foo\nb|ar" "xp" "foo\nbar\n|xx\n^" :yank "xx")
  ;; Copy and paste together.
  ("^foo| bar" "yp" "foo^foo| bar")
  ("fo|o\nbar\n" "xyp" "foo\n|foo\n^bar\n")
  ;; Without a selection a text with a newline loses it.
  ("fo|o\nbar\n" "xdp" "b^foo|ar\n" :kill "foo\n")
  ;; Paste in programming modes indents the pasted lines.
  (:mode c-mode "{\n  a;|\n}\n" "p" "{\n  a;^xx|\n}\n" :yank "xx")
  (:mode c-mode "{\n|  a;\n}\n" "xp" "{\n  a;\n|  xx\n^}\n" :yank "xx\n")
  (:mode c-mode "{\n|  a;\n}\n" "xp C-p" "{\n  a;\n|  yy\n^}\n" :yank "yy\n"))

(ert-deftest hel-behaviour-edit-paste-pop ()
  "`C-p' and `C-n' replace the pasted text with other kills."
  (hel-test-with 'text-mode "foo| bar"
    (kill-new "one")
    (kill-new "two")
    (kill-new "three")
    (hel-test-expect "p" "foo ^three|bar")
    (hel-test-expect "C-p" "foo ^two|bar")
    (hel-test-expect "C-p" "foo ^one|bar")
    (hel-test-expect "C-n" "foo ^two|bar")))

(ert-deftest hel-behaviour-cursors-paste-pop-keeps-each-shape ()
  "`C-p' gives each cursor the shape of its own paste.
The main cursor pastes on a line of its own, and the secondary cursor,
which runs last, pastes into its line."
  (hel-test-with 'text-mode "a|a\nbb\ncc\n"
    (kill-new "yy")
    (kill-new "xx")
    (hel-test-press! "x")
    (hel-test-add-secondary-cursor 8 8)
    (hel-test-expect "p" "aa\n|xx\n^bb\ncc¬xx¦\n")
    (hel-test-expect "C-p" "aa\n|yy\n^bb\ncc¬yy¦\n")))

(hel-test-table edit-replace-char
  ;; With a selection `r' replaces each character.
  ("^foo| bar" "rx" "^xxx| bar")
  ("|foo^ bar" "rx" "|xxx^ bar")
  ("^a\nb|c" "rx" "^x\nx|c")
  ("|abc" "r RET" "|\nbc")
  ("|abc" "r C-j" "|\nbc")
  ("^a\nb|c" "r RET" "^\n\n\n|c")
  ;; Without a selection `r' replaces the cursor character.
  ("foo| bar" "rx" "foo|xbar")
  ("foo| bar" "hrx" "fo|x bar")
  ("fo|o bar" "C-SPC rx" "fo|x bar")
  ;; `r' reads no character for a newline, which stays, nor at the end of
  ;; the buffer.
  ("foo|\nbar" "r" "foo|\nbar")
  ("foo|" "r" "foo|"))

(hel-test-table edit-replace-with-kill
  ("^foo| bar" "R" "^xx| bar" :yank "xx" :kill "xx")
  ("|foo^ bar" "R" "|xx^ bar" :yank "xx" :kill "xx")
  ("fo|o\nbar\n" "xR" "|xx\n^bar\n" :yank "xx")
  ;; Without a selection `R' replaces the cursor character, and the pasted
  ;; text becomes a forward selection, so the cursor ends on its last
  ;; character.
  ("foo| bar" "R" "foo^xx|bar" :yank "xx")
  ("foo| bar" "hR" "fo^xx| bar" :yank "xx")
  ("fo|o bar" "C-SPC R" "fo^xx| bar" :yank "xx")
  ("f|o^o bar" "R" "f^xx|o bar" :yank "xx")
  ("foo|" "R" "foo|" :yank "xx"))

;;; Editing: lines

(hel-test-table edit-join
  ("fo|o\n  bar\nbaz" "J" "fo|o bar\nbaz")
  ;; The cursor stays on the space that replaces the newline.
  ("foo|\nbar" "J" "foo| bar")
  ;; The last line has no next line, so `J' joins nothing there.
  ("foo\nb|ar" "J" "foo\nb|ar")
  ("foo\nb|ar\n" "J" "foo\nb|ar\n")
  ;; A selection that ends on the last line joins the lines in it.
  ("f^oo\nb|ar" "J" "f^oo b|ar")
  ;; An empty last line is a line, and joins.
  ("b|ar\n\n" "J" "b|ar\n")
  ;; A selection joins all of its lines.
  ("^a\nb\nc\n|d" "J" "^a b c\n|d")
  ("^a\nb\nc|\nd" "J" "^a b c|\nd")
  ;; Comment starters of the joined lines are removed.
  (:mode emacs-lisp-mode "|;; a\n;; b\n" "J" "|;; a b\n")
  (:mode python-mode "|# a\n# b\n" "J" "|# a b\n")
  (:mode c-mode "|// a\n// b\n" "J" "|// a b\n")
  ;; A line of code that is not a comment keeps its next line as it is.
  (:mode emacs-lisp-mode "|(a)\n  ;; b\n" "J" "|(a) ;; b\n"))

(hel-test-table edit-open
  ("fo|o\nbar" "o" "foo\n|\nbar" :state insert)
  ("foo\nb|ar" "O" "foo\n|\nbar" :state insert)
  ("foo|" "o" "foo\n|" :state insert)
  ("|foo" "O" "|\nfoo" :state insert)
  ("fo|o\nbar" "ox<escape>" "foo\n|x\nbar")
  ;; A selection: the new line goes outside of its end.
  ("^a\nb|\nc" "o" "a\nb\n|\nc" :state insert)
  ("^a\nb|\nc" "O" "|\na\nb\nc" :state insert)
  ;; A line selection: the same.
  ("|a\nb\nc\n" "xo" "a\n|\nb\nc\n" :state insert)
  ("|a\nb\nc\n" "xxo" "a\nb\n|\nc\n" :state insert)
  ("a\n|b\nc\n" "xO" "a\n|\nb\nc\n" :state insert)
  ;; The new line has the indentation of the mode.
  (:mode c-mode "{\n  fo|o;\n}\n" "o" "{\n  foo;\n  |\n}\n" :state insert)
  (:mode c-mode "{\n  fo|o;\n}\n" "O" "{\n  |\n  foo;\n}\n" :state insert)
  (:mode python-mode "def a():|\n" "o" "def a():\n    |\n" :state insert)
  (:mode emacs-lisp-mode "(foo|\n bar)\n" "o" "(foo\n |\n bar)\n" :state insert))

(hel-test-table edit-blank-line
  ("fo|o\nbar" "]SPC" "fo|o\n\nbar")
  ("fo|o\nbar" "[SPC" "\nfo|o\nbar")
  ("fo|o\nbar" "2]SPC" "fo|o\n\n\nbar")
  ("fo|o\nbar" "2[SPC" "\n\nfo|o\nbar")
  ;; The selection keeps its text.
  ("^foo| bar\nbaz" "]SPC" "^foo| bar\n\nbaz")
  ("^foo| bar\nbaz" "[SPC" "\n^foo| bar\nbaz")
  ;; The blank lines go above the first line of a forward selection.
  ("a\n^b\nc|d" "[SPC" "a\n\n^b\nc|d"))

(hel-test-table edit-indent
  ;; Without a selection the current line moves by one column.
  ("fo|o" ">" " fo|o")
  ("  fo|o" "<" " fo|o")
  ("fo|o" "3>" "   fo|o")
  ("   fo|o" "2<" " fo|o")
  ;; A partial selection moves all of its lines and stays on its text.
  ("f^oo\nb|ar\nbaz" ">" " f^oo\n b|ar\nbaz")
  ("  f^oo\n  b|ar\nbaz" "<" " f^oo\n b|ar\nbaz")
  ;; An indent of the last line leaves the buffer without a final newline.
  ("foo\n^ba|r" ">" "foo\n ^ba|r")
  ;; A line selection stays linewise.
  ("^a\nb\n|c" ">" "^ a\n b\n|c")
  ("^ a\n b\n|c" "<" "^a\nb\n|c")
  (:mode c-mode "fo|o" ">" " fo|o"))

(hel-test-table edit-reindent
  (:mode c-mode "^{\nfoo;\n}\n|" "=" "^{\n  foo;\n}\n|")
  (:mode emacs-lisp-mode "^(foo\nbar)\n|" "=" "^(foo\n bar)\n|")
  (:mode python-mode "^if a:\nb\n|" "=" "^if a:\n    b\n|"))

(hel-test-table edit-comment
  (:mode emacs-lisp-mode "^foo\n|bar\n" "gc" "^;; foo\n|bar\n")
  (:mode c-mode "^foo\n|bar\n" "gc" "^/* foo */\n|bar\n")
  (:mode python-mode "^foo\n|bar\n" "gc" "^# foo\n|bar\n")
  ;; A second press removes the comment.
  (:mode emacs-lisp-mode "^foo\n|bar\n" "gcgc" "^foo\n|bar\n")
  (:mode python-mode "^foo\n|bar\n" "gcgc" "^foo\n|bar\n")
  ;; Without a selection a comment is added at the end of the line.
  (:mode python-mode "fo|o\n" "gc" "foo                             # |\n"))

(hel-test-table edit-case
  ("^Foo BAR| baz" "`" "^foo bar| baz")
  ("^Foo bar| baz" "gu" "^foo bar| baz")
  ("^Foo bar| baz" "M-`" "^FOO BAR| baz")
  ("^Foo bar| baz" "gU" "^FOO BAR| baz")
  ("^Foo bAr| baz" "~" "^fOO BaR| baz")
  ("|Foo^ bar" "~" "|fOO^ bar")
  ;; Without a selection they change the cursor character, and the cursor
  ;; stays.
  ("|foo" "gU" "|Foo")
  ("fo|o" "hgU" "f|Oo")
  ("|FOO" "gu" "|fOO")
  ("|foo" "~" "|Foo")
  ("|foo" "~~" "|foo")
  ("fo|o" "h~" "f|Oo")
  ("fo|o bar" "C-SPC ~" "fo|O bar")
  ("fo|O bar" "C-SPC `" "fo|o bar")
  ("fo|o bar" "C-SPC M-`" "fo|O bar"))

(hel-test-table edit-fill
  ("|aaa bbb\nccc\n" "gq" "|aaa bbb ccc\n")
  ("^aaa\nbbb\n\nccc\nddd\n|" "gq" "^aaa bbb\n\nccc ddd\n|")
  ("^aaa\nbbb\n\nccc\n|" "gQ" "^aaa bbb ccc\n|"))

(ert-deftest hel-behaviour-edit-repeat ()
  "`.' repeats the last command."
  (hel-test-with 'text-mode "|abcd"
    (hel-test-expect "D." "|cd")))

;;; The line selection of an empty line
;;
;; On an empty line `x' and a bare cursor cover the same newline, and the
;; user means different things by them.  A marked text shows the line
;; selection as an active region: "a\n|\n^b\n".

(hel-test-table empty-line
  ;; `x' selects the empty line, and the next `x' adds the next line.
  ("a\n|\nb\n" "x" "a\n|\n^b\n")
  ("a\n|\nb\n" "x x" "a\n^\nb\n|")
  ("a\n|\nb\n" "x X" "|a\n\n^b\n")
  ;; Paste fills the empty line from a bare cursor.  A line selection
  ;; pastes on separate lines, after it with `p' and before it with `P'.
  ("a\n|\nb\n" "p" "a\n^foo|\nb\n" :yank "foo\n")
  ("a\n|\nb\n" "p" "a\n^foo|\nb\n" :yank "foo")
  ("a\n|\n^b\n" "p" "a\n\n^foo\n|b\n" :yank "foo\n")
  ("a\n|\n^b\n" "p" "a\n\n^foo\n|b\n" :yank "foo")
  ("a\n|\nb\n" "P" "a\n^foo|\nb\n" :yank "foo")
  ("a\n|\n^b\n" "P" "a\n^foo\n|\nb\n" :yank "foo")
  ;; `R' replaces the empty line with the text.
  ("a\n|\nb\n" "R" "a\n^foo|b\n" :yank "foo")
  ("a\n|\n^b\n" "R" "a\n^foo\n|b\n" :yank "foo")
  ;; `C-p' replaces the text and keeps the line-paste shape.
  ("a\n|\n^b\n" "p C-p" "a\n\n^bar\n|b\n" :yank "bar")
  ("a\n|\n^b\n" "p C-p" "a\n\n^\nbar\n\n|b\n" :yank "\nbar\n\n")
  ("a\n|\n^\nb\n" "p C-p" "a\n\n^\nbar\n\n|\nb\n" :yank "\nbar\n\n")
  ;; Newlines in the pasted text stay as they are.
  ("a\n|\n^b\n" "p" "a\n\n^\n\nfoo\n\n|b\n" :yank "\n\nfoo\n\n")
  ("a\n|\n^b\n" "P" "a\n^foo\n\nbar\n|\nb\n" :yank "foo\n\nbar\n")
  ("a\n|\n^b\n" "p" "a\n\n^\n\n|b\n" :yank "\n\n")
  ;; The same rules apply at the edges of the buffer.
  ("|\n^b\n" "p" "\n^foo\n|b\n" :yank "foo")
  ("a\n|\n^" "P" "a\n^foo\n|\n" :yank "foo")
  ;; Two empty lines are whole lines, and a line of blanks is not empty.
  ("a\n|\n\nb\n" "xxp" "a\n\n\n^foo\n|b\n" :yank "foo")
  ("a\n|  \n^b\n" "p" "a\n  \n|foo\n^b\n" :yank "foo")
  ;; Surround puts the delimiters on lines of their own around the line.
  ("a\n|\nb\n" "m s (" "a\n( |\n )b\n")
  ("a\n|\n^b\n" "m s (" "a\n(\n|\n^)\nb\n")
  ;; These keys give one result on both forms.
  ("a\n|\nb\n" "c <escape>" "a\n|\nb\n" :kill "")
  ("a\n|\n^b\n" "c <escape>" "a\n|\nb\n" :kill "\n")
  ("a\n|\nb\n" "o <escape>" "a\n\n|\nb\n")
  ("a\n|\n^b\n" "o <escape>" "a\n\n|\nb\n")
  ("a\n|\nb\n" "] SPC" "a\n|\n\nb\n")
  ("a\n|\n^b\n" "] SPC" "a\n|\n^\nb\n")
  ;; The line selection is a line: `d' and `c' put it in the kill ring.
  ;; A bare cursor deletes a character, and `D' then works like Backspace.
  ("a\n|\nb\n" "d" "a\n|b\n" :kill "")
  ("a\n|\n^b\n" "d" "a\n|b\n" :kill "\n")
  ("a\n|\nb\n" "D" "a|\nb\n")
  ("a\n|\n^b\n" "D" "a\n|b\n")
  ;; `;' collapses the line selection to a bare cursor.
  ("a\n|\n^b\n" ";" "a\n|\nb\n")
  ;; A motion that lands on the newline of an empty line selects
  ;; characters, never the line.
  ("a\n\n|b\n" "T RET" "a\n|\nb^\n")
  ("a\n\n|b\n" "F RET N" "a\n\nb|\n")
  ;; The line selection survives the commands that keep the selection,
  ;; undo, and a walk back through the selection history.
  ("a\n|\n^b\n" ">" "a\n|\n^b\n")
  ("a\n|\n^b\n" "y" "a\n|\n^b\n")
  ("a\n|\n^b\n" "d u" "a\n|\n^b\n")
  ("a\n|\n^b\n" "] SPC u" "a\n|\n^b\n")
  (:mode emacs-lisp-mode "(a\n|\n^b)" "M-o M-i" "(a\n|\n^b)"))

;;; Undo and redo

(hel-test-table undo
  ("^foo| bar" "du" "^foo| bar")
  ("^foo| bar" "duU" "| bar")
  ("|foo" "Du" "|foo")
  ("|foo" "DDDuu" "|oo")
  ("|foo" "DDDuuU" "|o")
  ;; `D' twice and `u' twice bring back all the text.
  ("|ab" "DDuu" "|ab")
  ;; There is nothing to undo.
  ("|foo" "u" "|foo" :error "No further undo")
  ;; Undo works over the whole buffer, and not in the selection.
  ("^foo| bar\n" "D%u" "^foo| bar\n")
  ;; An insert session with one word is one step.
  ("|foo" "ibar<escape>u" "|foo")
  ;; Words typed in Insert state are separate steps.
  ("|" "ifoo SPC bar SPC baz<escape>u" "foo bar|")
  ("|" "ifoo SPC bar SPC baz<escape>uu" "foo|"))

;;; Insert state

(hel-test-table insert
  ;; Without a selection `i' inserts before the cursor character and `a'
  ;; after it.
  ("foo| bar" "i" "foo| bar" :state insert)
  ("foo| bar" "a" "foo |bar" :state insert)
  ("foo| bar" "ix" "foox| bar" :state insert)
  ("foo| bar" "ax<escape>" "foo^ x|bar")
  ("foo| bar" "hi" "fo|o bar" :state insert)
  ("foo| bar" "ha" "foo| bar" :state insert)
  ("fo|o bar" "C-SPC i" "fo|o bar" :state insert)
  ("fo|o bar" "C-SPC a" "foo| bar" :state insert)
  ;; `i' goes to the start of the selection, `a' to its end.
  ("^foo| bar" "i" "|foo bar" :state insert)
  ("|foo^ bar" "a" "foo| bar" :state insert)
  ;; `i' preserves the text with a backward selection. `a' extends it forward.
  ("^foo| bar" "ix<escape>" "x|foo^ bar")
  ("^foo| bar" "ixy<escape>" "xy|foo^ bar")
  ("^foo| bar" "ax<escape>" "^foox| bar")
  ("|foo^ bar" "ax<escape>" "^foox| bar")
  ("f|oo bar" "ix<escape>" "fx|oo bar")
  ("f^o|o bar" "ix<escape>" "fx|oo bar")
  ("f|oo bar" "ax<escape>" "f^ox|o bar")
  ("f|o^o bar" "ax<escape>" "f^ox|o bar")
  ;; `I' and `A' go to the ends of the line.
  ("  fo|o bar\nbaz" "I" "  |foo bar\nbaz" :state insert)
  ("  fo|o bar\nbaz" "A" "  foo bar|\nbaz" :state insert)
  ("  ^foo| bar\nbaz" "I" "  |foo bar\nbaz" :state insert)
  ("  ^foo| bar\nbaz" "A" "  foo bar|\nbaz" :state insert)
  ("fo|o" "Ix<escape>" "xfoo" :text-only t)
  ("fo|o" "Ax<escape>" "foo|x")
  ;; Entry sets the direction even when nothing is typed.
  ("^foo| bar" "i<escape>" "|foo^ bar")
  ("|foo^ bar" "a<escape>" "^foo| bar")
  ("fo|o" "a<escape>" "fo|o")
  ("fo|o" "A<escape>" "foo|")
  ;; Emacs movement in Insert state keeps the selection anchor.
  ("fo|o" "ix<left><left><escape>" "f|oxo^")
  ("fo|o" "ix<left><left><left><escape>" "|foxo^")
  ("f|oo" "ix<right><right><escape>" "fxo|o")
  ;; Keys insert their own text in Insert state.
  ("|" "ihjkl SPC wbe" "hjkl wbe|" :state insert)
  ("fo|o" "iRET" "fo\n|o" :state insert)
  ("foo|" "iDEL" "fo|" :state insert)
  ;; Emacs keys work in Insert state.
  ("fo|o" "iC-a" "|foo" :state insert)
  ("fo|o" "iC-e" "foo|" :state insert)
  ("foo bar|" "iC-w" "foo |" :state insert)
  ;; A line in a programming mode keeps its indentation.
  (:mode c-mode "{\n  fo|o;\n}\n" "I" "{\n  |foo;\n}\n" :state insert)
  (:mode python-mode "def a():\n    fo|o\n" "I" "def a():\n    |foo\n" :state insert))

(hel-test-table insert-exit
  ;; The direction is set by the entry command, not by typing.
  ("|foo^ bar" "i<escape>" "|foo^ bar")
  ("^foo| bar" "a<escape>" "^foo| bar")
  ;; Typing at the anchor selects the inserted text, including at EOF.
  ("|" "ixy<escape>" "^xy|")
  ("|" "axy<escape>" "^xy|")
  ("|foo" "cxy<escape>" "^xy|oo")
  ("^foo| bar" "cxy<escape>" "^xy| bar")
  ("  ^foo| bar" "Ixy<escape>" "  ^xy|foo bar")
  ("^foo| bar" "Axy<escape>" "foo bar^xy|")
  ("|foo\nbar" "oxy<escape>" "foo\n^xy|\nbar")
  ("|foo\nbar" "Oxy<escape>" "^xy|\nfoo\nbar")
  ;; `a' keeps the selected newline and inserts before it.
  ("^foo\n|bar" "a<escape>" "^foo\n|bar")
  ("^foo\n|bar" "axy<escape>" "^fooxy\n|bar")
  ("foo|\nbar" "axy<escape>" "foo^xy\n|bar")
  ;; Deleting the selected char leaves the mark before the replacement text.
  ("f|oo" "i<deletechar>xy<escape>" "f^xy|o")
  ;; At the anchor, insertion leaves the mark before the inserted text.
  ("|foo^ bar" "i<right><right><right>xy<escape>" "foo^xy| bar"))

(hel-test-table insert-exit-on-empty-line
  ("Some text|" "iRET RET<escape>" "Some text\n\n|")
  ("Some text|" "iRET<escape>" "Some text\n|")
  ("|" "iRET RET<escape>" "\n\n|")
  ("Some text\n\n|" "i<escape>" "Some text\n\n|")
  ("Some text|" "iRET RET x<escape>" "Some text^\n\nx|")
  ("Some text|\nend" "iRET RET<escape>" "Some text\n\n|\nend")
  ("Some text|\nend" "aRET RET<escape>" "Some text\n\n|\nend")
  ("Some text|\n\nend" "aRET RET<escape>" "Some text\n\n|\n\nend")
  (:mode org-mode "Some text|\n\n\n" "aRET RET<escape>"
         "Some text\n\n|\n\n\n"))

(ert-deftest hel-behaviour-insert-exit-secondary-final-empty-line ()
  "A secondary cursor at the final empty line stays there on Insert exit."
  (hel-test-with 'text-mode "|foo\nbar"
    (hel-test-add-secondary-cursor (point-max))
    (hel-test-press! "iRET RET<escape>")
    (hel-with-each-cursor
      (when (eobp)
        (should (bolp))
        (should (hel-selection-empty-p (hel-selection)))))
    (should (equal (hel-test-selections) '("f" "")))))

(hel-test-table insert-exit-extend
  ;; `v I' and `v A' move the head while keeping the anchor char.
  ("fo|o bar\n" "vIxy<escape>" "xy|foo^ bar\n")
  ("f|oo bar\n" "vAxy<escape>" "f^oo barxy\n|")
  ;; Reaching the same anchor char still preserves it through typing.
  ("|foo" "vIxy<escape>" "xy|foo")
  ;; At EOF there is no char to include after point.
  ("f|oo bar" "vAxy<escape>" "f^oo barxy|")
  ;; A backward selection keeps the char at its opposite end.
  ("f|oo^ bar\n" "vAxy<escape>" "fo^o barxy\n|"))

(ert-deftest hel-behaviour-insert-exit-secondary-selections ()
  "Each cursor selects from its mark to the end of its inserted text."
  (hel-test-with 'text-mode "|foo\nbar"
    (hel-test-expect "Ccxy<escape>" "¬xy¦oo\n^xy|ar"))
  (hel-test-with 'text-mode "|foo\nbar"
    (hel-test-expect "CIxy<escape>" "¬xy¦foo\n^xy|bar"))
  (hel-test-with 'text-mode "|foo\nbar"
    (hel-test-expect "Cxaxy<escape>" "¬fooxy\n¦^barxy\n|")))

(ert-deftest hel-behaviour-insert-exit-keeps-native-mark-insertion-type ()
  "Insert state does not change the native mark's insertion type."
  (dolist (key '("i" "a" "c" "I" "A" "o" "O"))
    (dolist (insertion-type '(nil t))
      (hel-test-with 'text-mode "|foo\nbar"
        (set-marker-insertion-type (mark-marker) insertion-type)
        (hel-test-press! (concat key "xy"))
        (should (eq (marker-insertion-type (mark-marker)) insertion-type))
        (hel-test-press! "<escape>")
        (should (eq (marker-insertion-type (mark-marker)) insertion-type))))))

(ert-deftest hel-behaviour-insert-exit-adjacent-newline-anchors ()
  "Each mark stays before text inserted at its position."
  (hel-test-with 'text-mode "|a\n"
    (hel-test-add-secondary-cursor 3)
    (hel-test-add-secondary-cursor 2)
    (hel-test-press! "aX<escape>")
    (should (equal (hel-test-selections) '("aXX" "XX\n" "X")))))

(ert-deftest hel-behaviour-insert-exit-completion-replacement-selection ()
  "Completion replacement text remains between the mark and point."
  (hel-test-with 'text-mode "|foo"
    (hel-test-press! "cabc")
    (delete-region (point-min) (point))
    (insert "replacement")
    (hel-test-expect "<escape>" "^replacement|oo")))

(ert-deftest hel-behaviour-insert-exit-empty-line-becomes-bare-cursor ()
  "An empty-line selection returns as a bare cursor after Insert."
  (dolist (key '("i" "a"))
    (hel-test-with 'text-mode "|\nfoo"
      (hel-test-press! (concat "x" key "<escape>"))
      (should (hel-bare-cursor-p (hel-selection))))
    (hel-test-with 'text-mode "|\nfoo"
      (hel-test-press! (concat key "<escape>"))
      (should (hel-bare-cursor-p (hel-selection))))))

;;; Text objects: words

(hel-test-table object-word
  ("foo b|ar baz" "miw" "foo ^bar| baz")
  ("foo b|ar baz" "mw" "foo ^bar| baz")
  ("foo |bar baz" "miw" "foo ^bar| baz")
  ;; The cursor character is the space, a gap before baz.
  ("foo bar| baz" "miw" "foo bar ^baz|")
  ("foo b|ar baz" "maw" "foo ^bar |baz")
  ;; At the end of a line `maw' takes the space before the word.
  ("foo b|ar" "maw" "foo^ bar|")
  ("foo b|ar\nbaz" "maw" "foo^ bar|\nbaz")
  ("f|oo" "maw" "^foo|")
  ;; Punctuation is a separate word.
  ("foo.b|ar.baz" "miw" "foo.^bar|.baz")
  ("foo-b|ar baz" "miw" "foo-^bar| baz")
  ;; On the blanks between two words `miw' takes the word after them.
  ("foo |  bar" "miw" "foo   ^bar|")
  ;; A selected character right after a comment finds that comment, as
  ;; a cursor without a selection does.
  (:mode emacs-lisp-mode ";; note\n|foo" "mic" "|;; note\n^foo")
  (:mode emacs-lisp-mode ";; note\n^f|oo" "mic" "|;; note\n^foo")
  ;; A count adds the next words.
  ("foo b|ar baz qux" "2miw" "foo ^bar baz| qux")
  ("foo b|ar baz qux" "m2iw" "foo ^bar baz| qux")
  ("foo b|ar baz qux" "mi2w" "foo ^bar baz| qux")
  ("foo b|ar baz qux" "2mw" "foo ^bar baz| qux")
  ("foo b|ar baz qux" "m2w" "foo ^bar baz| qux")
  ;; A negative count goes backward.
  ("foo b|ar baz qux" "-2miw" "|foo bar^ baz qux")
  ;; A word in programming modes.
  (:mode c-mode "int fo|o_bar;" "miw" "int ^foo|_bar;")
  (:mode c-mode "int fo|o_bar;" "miW" "int ^foo_bar|;")
  (:mode python-mode "fo|o = 1" "maw" "^foo |= 1"))

(hel-test-table object-WORD
  ("a-b c|-d e-f" "miW" "a-b ^c-d| e-f")
  ("a-b c|-d e-f" "mW" "a-b ^c-d| e-f")
  ("a-b c|-d e-f" "maW" "a-b ^c-d |e-f")
  ("a-b c|-d" "maW" "a-b^ c-d|")
  ("a-b c|-d e-f g-h" "2miW" "a-b ^c-d e-f| g-h"))

;;; Text objects: sentences

(hel-test-table object-sentence
  ("One two.  Th|ree four.  Five." "mis" "One two.  ^Three four.|  Five.")
  ("One two.  Th|ree four.  Five." "m." "One two.  ^Three four.|  Five.")
  ("One two.  Th|ree four.  Five." "mi." "One two.  ^Three four.|  Five.")
  ("One two.  Th|ree four.  Five." "mas" "One two.  ^Three four.  |Five.")
  ("One two.  Th|ree four.  Five." "ma." "One two.  ^Three four.  |Five.")
  ;; The last sentence takes the space before it.
  ("One two.  Three fo|ur." "mas" "One two.^  Three four.|")
  ("One two.  Th|ree four.  Five.  Six." "2mis" "One two.  ^Three four.  Five.|  Six."))

;;; Text objects: paragraphs

(hel-test-table object-paragraph
  ("aa\nb|b\n\ncc\n" "mip" "|aa\nbb\n^\ncc\n")
  ("aa\nb|b\n\ncc\n" "mp" "|aa\nbb\n^\ncc\n")
  ("aa\nb|b\n\ncc\n" "map" "|aa\nbb\n\n^cc\n")
  ;; The last paragraph takes the blank lines before it.
  ("aa\n\ncc\nd|d\n" "map" "aa\n|\ncc\ndd\n^")
  ("aa\nb|b\n\ncc\n\ndd\n" "2mip" "^aa\nbb\n\ncc\n|\ndd\n")
  ("aa\nb|b\n\ncc\n\ndd\n" "m2ip" "^aa\nbb\n\ncc\n|\ndd\n")
  ("aa\nb|b\n\ncc\n\ndd\n" "mi2p" "^aa\nbb\n\ncc\n|\ndd\n")
  ("aa\nb|b\n\ncc\n\ndd\n" "2map" "^aa\nbb\n\ncc\n\n|dd\n")
  (:mode c-mode "int a;\nin|t b;\n\nint c;\n" "mip" "|int a;\nint b;\n^\nint c;\n"))

;;; Text objects: functions

(hel-test-table object-function
  ;; `mif' puts the cursor at the start of the function.
  (:mode emacs-lisp-mode "(defun a ()\n  |1)\n\n(defun b ()\n  2)\n"
         "mif" "|(defun a ()\n  1)\n^\n(defun b ()\n  2)\n")
  (:mode emacs-lisp-mode "(defun a ()\n  |1)\n\n(defun b ()\n  2)\n"
         "mf" "|(defun a ()\n  1)\n^\n(defun b ()\n  2)\n")
  (:mode emacs-lisp-mode "(defun a ()\n  |1)\n\n(defun b ()\n  2)\n"
         "maf" "|(defun a ()\n  1)\n\n^(defun b ()\n  2)\n")
  ;; The last function takes the space before it.
  (:mode emacs-lisp-mode "(defun a ()\n  1)\n\n(defun b ()\n  |2)\n"
         "maf" "(defun a ()\n  1)\n|\n(defun b ()\n  2)\n^")
  ;; `maf' takes the comments that belong to the function.
  (:mode emacs-lisp-mode ";; doc a\n(defun a ()\n  |1)\n\n;; doc b\n(defun b ()\n  2)\n"
         "maf" "|;; doc a\n(defun a ()\n  1)\n\n^;; doc b\n(defun b ()\n  2)\n")
  ;; A count.
  (:mode emacs-lisp-mode "(defun a ()\n  |1)\n\n(defun b ()\n  2)\n\n(defun c ()\n  3)\n"
         "2mif" "^(defun a ()\n  1)\n\n(defun b ()\n  2)\n|\n(defun c ()\n  3)\n")
  (:mode c-mode "int a(void)\n{\n  |return 1;\n}\n\nint b(void)\n{\n  return 2;\n}\n"
         "mif" "|int a(void)\n{\n  return 1;\n}\n^\nint b(void)\n{\n  return 2;\n}\n")
  (:mode c-mode "int a(void)\n{\n  |return 1;\n}\n\nint b(void)\n{\n  return 2;\n}\n"
         "maf" "|int a(void)\n{\n  return 1;\n}\n\n^int b(void)\n{\n  return 2;\n}\n")
  (:mode python-mode "def a():\n    |return 1\n\n\ndef b():\n    return 2\n"
         "mif" "|def a():\n    return 1\n^\n\ndef b():\n    return 2\n")
  (:mode python-mode "def a():\n    |return 1\n\n\ndef b():\n    return 2\n"
         "maf" "|def a():\n    return 1\n\n\n^def b():\n    return 2\n"))

;;; Text objects: quotes

(hel-test-table object-quote
  ("foo \"b|ar\" baz" "mi\"" "foo \"^bar|\" baz")
  ("foo \"b|ar\" baz" "m\"" "foo \"^bar|\" baz")
  ("foo \"b|ar\" baz" "ma\"" "foo ^\"bar\"| baz")
  ("foo 'b|ar' baz" "mi'" "foo '^bar|' baz")
  ("foo 'b|ar' baz" "m'" "foo '^bar|' baz")
  ("foo 'b|ar' baz" "ma'" "foo ^'bar'| baz")
  ("foo `b|ar` baz" "mi`" "foo `^bar|` baz")
  ("foo `b|ar` baz" "m`" "foo `^bar|` baz")
  ("foo `b|ar` baz" "ma`" "foo ^`bar`| baz")
  ;; Point at the delimiters.
  ("foo |\"bar\" baz" "mi\"" "foo \"^bar|\" baz")
  ;; The space after the closing quote is outside the pair.
  ("foo \"bar\"| baz" "mi\"" "foo \"bar\"| baz")
  ;; Nothing to select.
  ("fo|o bar" "mi\"" "fo|o bar")
  ;; Strings in programming modes.
  (:mode c-mode "char *a = \"b|ar\";" "mi\"" "char *a = \"^bar|\";")
  (:mode c-mode "char *a = \"b|ar\";" "ma\"" "char *a = ^\"bar\"|;")
  (:mode python-mode "a = 'b|ar'" "mi'" "a = '^bar|'")
  (:mode python-mode "a = \"b|ar\"" "ma\"" "a = ^\"bar\"|")
  (:mode emacs-lisp-mode "(foo \"b|ar\")" "mi\"" "(foo \"^bar|\")")
  ;; The cursor on a quote of a string, in programming modes.
  (:mode emacs-lisp-mode "(foo |\"bar\")" "mi\"" "(foo \"^bar|\")")
  (:mode emacs-lisp-mode "(foo |\"bar\")" "ma\"" "(foo ^\"bar\"|)")
  (:mode emacs-lisp-mode "(foo \"bar|\")" "ma\"" "(foo ^\"bar\"|)")
  (:mode c-mode "f(|\"bar\");" "mi\"" "f(\"^bar|\");")
  (:mode c++-ts-mode "f(|\"bar\");" "mi\"" "f(\"^bar|\");")
  ;; Right after the closing quote.
  (:mode emacs-lisp-mode "(foo \"bar\"| x)" "mi\"" "(foo \"bar\"| x)")
  (:mode c-mode "f(\"bar\"|, x);" "ma\"" "f(\"bar\"|, x);")
  ;; A selection: the cursor is on its last character when it is forward.
  (:mode emacs-lisp-mode "(foo ^\"bar\"| x)" "mi\"" "(foo \"^bar|\" x)")
  (:mode emacs-lisp-mode "(foo |\"bar\"^ x)" "mi\"" "(foo \"^bar|\" x)")
  (:mode emacs-lisp-mode "(foo \"b|ar\")" "ma\" mi\"" "(foo \"^bar|\")")
  ;; An empty string.
  (:mode emacs-lisp-mode "(foo |\"\")" "ma\"" "(foo ^\"\"|)")
  ;; Not touching any quote.
  (:mode emacs-lisp-mode "(foo| \"bar\")" "mi\"" "(foo| \"bar\")"))

;;; Text objects: brackets

(hel-test-table object-bracket
  ("(foo b|ar) baz" "mi(" "(^foo bar|) baz")
  ("(foo b|ar) baz" "mi)" "(^foo bar|) baz")
  ("(foo b|ar) baz" "m(" "(^foo bar|) baz")
  ("(foo b|ar) baz" "m)" "(^foo bar|) baz")
  ("(foo b|ar) baz" "ma(" "^(foo bar)| baz")
  ("(foo b|ar) baz" "ma)" "^(foo bar)| baz")
  ("[foo b|ar] baz" "mi[" "[^foo bar|] baz")
  ("[foo b|ar] baz" "mi]" "[^foo bar|] baz")
  ("[foo b|ar] baz" "m[" "[^foo bar|] baz")
  ("[foo b|ar] baz" "m]" "[^foo bar|] baz")
  ("[foo b|ar] baz" "ma[" "^[foo bar]| baz")
  ("[foo b|ar] baz" "ma]" "^[foo bar]| baz")
  ("{foo b|ar} baz" "mi{" "{^foo bar|} baz")
  ("{foo b|ar} baz" "mi}" "{^foo bar|} baz")
  ("{foo b|ar} baz" "m{" "{^foo bar|} baz")
  ("{foo b|ar} baz" "m}" "{^foo bar|} baz")
  ("{foo b|ar} baz" "ma{" "^{foo bar}| baz")
  ("{foo b|ar} baz" "ma}" "^{foo bar}| baz")
  ("<foo b|ar> baz" "mi<" "<^foo bar|> baz")
  ("<foo b|ar> baz" "mi>" "<^foo bar|> baz")
  ("<foo b|ar> baz" "m<" "<^foo bar|> baz")
  ("<foo b|ar> baz" "m>" "<^foo bar|> baz")
  ("<foo b|ar> baz" "ma<" "^<foo bar>| baz")
  ("<foo b|ar> baz" "ma>" "^<foo bar>| baz")
  ;; Nested brackets: the innermost pair around point.
  ("(a (b|) c)" "mi(" "(a (|b) c)")
  ("(a (b) |c)" "mi(" "(^a (b) c|)")
  ("(a [b|] c)" "mi(" "(^a [b] c|)")
  ;; Point next to a bracket.
  ("|(foo)" "mi(" "(^foo|)")
  ("(foo)|" "mi(" "(^foo|)")
  ("|(foo)" "ma(" "^(foo)|")
  ;; Across lines.
  ("(foo\n b|ar\n baz)" "mi(" "(^foo\n bar\n baz|)")
  ;; `mi(' leaves out the spaces next to the brackets.
  ("( fo|o )" "mi(" "( ^foo| )")
  ;; Nothing to select.
  ("fo|o" "mi(" "fo|o")
  ("fo|o" "ma[" "fo|o")
  ;; Brackets in strings do not count outside of the string.
  (:mode c-mode "a(\")\", b|);" "mi(" "a(^\")\", b|);")
  (:mode c-mode "a[fo|o];" "ma[" "a^[foo]|;")
  (:mode c-mode "{ fo|o; }" "ma{" "^{ foo; }|")
  (:mode emacs-lisp-mode "(foo (ba|r))" "ma(" "(foo ^(bar)|)")
  (:mode python-mode "a = [1, |2]" "mi[" "a = [^1, 2|]"))

;;; Text objects: other delimiters

(hel-test-table object-delimiter
  ("x !fo|o! bar" "mi!" "x !^foo|! bar")
  ("x @fo|o@ bar" "mi@" "x @^foo|@ bar")
  ("x #fo|o# bar" "mi#" "x #^foo|# bar")
  ("x $fo|o$ bar" "mi$" "x $^foo|$ bar")
  ("x %fo|o% bar" "mi%" "x %^foo|% bar")
  ("x ^^fo|o^^ bar" "mi^" "x ^^^foo|^^ bar")
  ("x &fo|o& bar" "mi&" "x &^foo|& bar")
  ("x *fo|o* bar" "mi*" "x *^foo|* bar")
  ("x ~fo|o~ bar" "mi~" "x ~^foo|~ bar")
  ("x =fo|o= bar" "mi=" "x =^foo|= bar")
  ("x _fo|o_ bar" "mi_" "x _^foo|_ bar")
  ("x !fo|o! bar" "m!" "x !^foo|! bar")
  ("x @fo|o@ bar" "m@" "x @^foo|@ bar")
  ("x #fo|o# bar" "m#" "x #^foo|# bar")
  ("x $fo|o$ bar" "m$" "x $^foo|$ bar")
  ("x %fo|o% bar" "m%" "x %^foo|% bar")
  ("x ^^fo|o^^ bar" "m^" "x ^^^foo|^^ bar")
  ("x &fo|o& bar" "m&" "x &^foo|& bar")
  ("x *fo|o* bar" "m*" "x *^foo|* bar")
  ("x ~fo|o~ bar" "m~" "x ~^foo|~ bar")
  ("x =fo|o= bar" "m=" "x =^foo|= bar")
  ("x _fo|o_ bar" "m_" "x _^foo|_ bar")
  ("x !fo|o! bar" "ma!" "x ^!foo!| bar")
  ("x @fo|o@ bar" "ma@" "x ^@foo@| bar")
  ("x #fo|o# bar" "ma#" "x ^#foo#| bar")
  ("x $fo|o$ bar" "ma$" "x ^$foo$| bar")
  ("x %fo|o% bar" "ma%" "x ^%foo%| bar")
  ("x ^^fo|o^^ bar" "ma^" "x ^^^foo^^| bar")
  ("x &fo|o& bar" "ma&" "x ^&foo&| bar")
  ("x *fo|o* bar" "ma*" "x ^*foo*| bar")
  ("x ~fo|o~ bar" "ma~" "x ^~foo~| bar")
  ("x =fo|o= bar" "ma=" "x ^=foo=| bar")
  ("x _fo|o_ bar" "ma_" "x ^_foo_| bar")
  ("fo|o bar" "mi*" "fo|o bar"))

;;; Text objects: pairs walk outward

(hel-test-table object-pair-levels
  ;; A repeated key grows outward one pair per press.
  ("(a (b (c|) d) e)" "mi(" "(a (b (|c) d) e)")
  ("(a (b (c|) d) e)" "mi(mi(" "(a (^b (c) d|) e)")
  ("(a (b (c|) d) e)" "mi(mi(mi(" "(^a (b (c) d) e|)")
  ;; At the outermost pair the selection stays.
  ("(a (b (c|) d) e)" "mi(mi(mi(mi(" "(^a (b (c) d) e|)")
  ("(a (b (c|) d) e)" "ma(ma(" "(a ^(b (c) d)| e)")
  ;; After ma(, mi( selects inside the next pair outward.
  ("(a (b (c|) d) e)" "ma(mi(" "(a (^b (c) d|) e)")
  ;; A count goes outward.
  ("(a (b (c|) d) e)" "2mi(" "(a (^b (c) d|) e)")
  ("(a (b (c|) d) e)" "3ma(" "^(a (b (c) d) e)|")
  ("(a (b (c|) d) e)" "9mi(" "(^a (b (c) d) e|)")
  ;; M-i returns to the selection before.
  ("(a (b (c|) d) e)" "mi(mi(M-i" "(a (b (|c) d) e)")
  ;; With a selection, the pair around the selection.
  ("(foo ^bar|)" "mi(" "(^foo bar|)")
  ;; On `(' the pair that it opens, also from a region of one character.
  ("(|(a))" "mi(" "((|a))")
  ("(^(|a))" "mi(" "((|a))")
  ;; The closest brackets of any shape.
  ("(a [b {c|} d] e)" "mib" "(a [b {|c} d] e)")
  ("(a [b {c|} d] e)" "mb" "(a [b {|c} d] e)")
  ("(a [b {c|} d] e)" "mibmib" "(a [^b {c} d|] e)")
  ("(a [b {c|} d] e)" "mab" "(a [b ^{c}| d] e)")
  ("(a [b {c|} d] e)" "2mab" "(a ^[b {c} d]| e)")
  ("(foo)|[bar]" "mab" "(foo)^[bar]|")
  ("(a < fo|o > b)" "mib" "(^a < foo > b|)")
  ("<fo|o>" "mib" "<fo|o>")
  ("<fo|o>" "mi<" "<^foo|>")
  (:mode html-mode "<fo|o>" "mib" "<^foo|>")
  (:mode c-mode "if (a < b| && c > d)" "mib" "if (^a < b && c > d|)")
  (:mode emacs-lisp-mode "(a \"[fo|o]\")" "mib" "(^a \"[foo]\"|)")
  ("fo|o" "mib" "fo|o"))

(hel-test-table object-quote-edges
  ;; A string includes both quote chars. Between adjacent strings,
  ;; the opening quote belongs to the second string.
  (:mode emacs-lisp-mode "(foo |\"bar\" x)" "ma\"" "(foo ^\"bar\"| x)")
  (:mode emacs-lisp-mode "(foo \"bar|\" x)" "ma\"" "(foo ^\"bar\"| x)")
  (:mode emacs-lisp-mode "(foo \"a\"|\"b\")" "ma\"" "(foo \"a\"^\"b\"|)")
  ;; ma" then mi" selects the inside of the same string.
  (:mode emacs-lisp-mode "(foo \"b|ar\" x)" "ma\"mi\"" "(foo \"^bar|\" x)")
  ("say \"one\" and \"t|wo\"" "ma\"mi\"" "say \"one\" and \"^two|\""))

(hel-test-table object-any-quote
  ("\" fo|o \"" "miq" "\" ^foo| \"")
  ("'fo|o'" "maq" "^'foo'|")
  ("`fo|o`" "mq" "`^foo|`")
  ("\"outer 'in|ner' text\"" "maq" "\"outer ^'inner'| text\"")
  ("\"outer 'in|ner' text\"" "2maq" "^\"outer 'inner' text\"|")
  ;; The legacy Lisp quote pair belongs to the individual quote keys.
  (:mode emacs-lisp-mode ";; `fo|o'\n" "miq" ";; `fo|o'\n")
  (:mode python-ts-mode "a = \"\"\" fo|o \"\"\"" "maq" "a = ^\"\"\" foo \"\"\"|")
  ("fo|o" "miq" "fo|o"))

;;; Match brackets

(hel-test-table match
  ("|(foo)" "mm" "(foo|)")
  ("(foo|)" "mm" "|(foo)")
  ("|[foo]" "mm" "[foo|]")
  ("[foo|]" "mm" "|[foo]")
  ("|{foo}" "mm" "{foo|}")
  ("{foo|}" "mm" "|{foo}")
  ;; Inside of brackets `mm' goes to the closing one.
  ("(f|oo)" "mm" "(foo|)")
  ("(a (b|) c)" "mm" "(a |(b) c)")
  ("(a |(b) c)" "mm" "(a (b|) c)")
  ;; Nesting and lines.
  ("|(a (b)\n c)" "mm" "(a (b)\n c|)")
  ("(a (b)\n c|)" "mm" "|(a (b)\n c)")
  ;; `mm' drops the selection and starts from its head character.
  ("^(foo)|" "mm" "|(foo)")
  ;; Nothing to match, and the empty selection at the end of the buffer.
  ("fo|o" "mm" "fo|o")
  ("(foo)|" "mm" "(foo)|")
  (:mode c-mode "|{ a(b); }" "mm" "{ a(b); |}")
  (:mode emacs-lisp-mode "|(a \")\" b)" "mm" "(a \")\" b|)"))

;;; Surround

(hel-test-table surround-add
  ;; The selection stays on the surrounded text.
  ;; Left brackets add spaces, right brackets do not.
  ("^foo| bar" "ms(" "( ^foo| ) bar")
  ("^foo| bar" "ms)" "(^foo|) bar")
  ;; A bare cursor wraps its cursor character, also a blank one.
  ("a| b" "ms)" "a(| )b")
  ("a^ |b" "ms)" "a(| )b")
  ("^foo| bar" "ms[" "[ ^foo| ] bar")
  ("^foo| bar" "ms]" "[^foo|] bar")
  ("^foo| bar" "ms{" "{ ^foo| } bar")
  ("^foo| bar" "ms}" "{^foo|} bar")
  ("^foo| bar" "ms<" "< ^foo| > bar")
  ("^foo| bar" "ms>" "<^foo|> bar")
  ;; Quotes and other characters surround without spaces.
  ("^foo| bar" "ms\"" "\"^foo|\" bar")
  ("^foo| bar" "ms'" "'^foo|' bar")
  ("^foo| bar" "ms`" "`^foo|` bar")
  ("^foo| bar" "ms*" "*^foo|* bar")
  ("^foo| bar" "msm" "m^foo|m bar")
  ("^foo| bar" "msb" "b^foo|b bar")
  ("^foo| bar" "msq" "q^foo|q bar")
  ;; The selection direction is kept.
  ("|foo^ bar" "ms)" "(|foo^) bar")
  ;; Spaces at the ends of the selection stay outside of the delimiters.
  ("x^ foo |bar" "ms)" "x (^foo|) bar")
  ("x^ foo |bar" "ms(" "x ( ^foo| ) bar")
  ("x^  |y" "ms)" "x(^  |)y")
  ;; A bare cursor surrounds its character and stays on it.
  ("f|oo bar" "ms)" "f(|o)o bar")
  ("f|oo bar" "ms(" "f( |o )o bar")
  ("f|oo bar" "ms\"" "f\"|o\"o bar")
  ;; At the end of the buffer no character is under the cursor to wrap.
  ("foo|" "ms)" "foo|")
  ;; A line selection puts the delimiters of left brackets on separate lines.
  ("|foo\nbar\n" "xms(" "(\n|foo\n^)\nbar\n")
  ("|foo\nbar\n" "xms{" "{\n|foo\n^}\nbar\n")
  ;; A right bracket removes the newline from the selection and is tight.
  ("|foo\nbar\n" "xms)" "(|foo^)\nbar\n")
  ;; Programming modes indent the result.
  (:mode c-mode "|foo;\n" "xms{" "{\n  |foo;\n^}\n")
  ;; Tags.
  ("^foo| bar" "msxdiv RET" "<div>^foo|</div> bar")
  ("^foo| bar" "msxdiv SPC class=\"box\" RET" "<div class=\"box\">^foo|</div> bar")
  ("|foo\nbar\n" "xmsxdiv RET" "<div>\n|foo\n^</div>\nbar\n"))

(ert-deftest hel-behaviour-surround-empty-selection ()
  "Surround insertion leaves an empty selection unchanged without prompting."
  (-each '("|" "foo|" "foo\n|")
    (lambda (text)
      (-each '("ms)" "ms(" "msx" "ms RET")
        (lambda (keys)
          (hel-test-with 'text-mode text
            (hel-test-press! keys)
            (should (equal (hel-test-render) text))))))))

(ert-deftest hel-behaviour-surround-prefix-prompt ()
  (hel-test-with 'text-mode "a^foo|b"
    (should (equal (keymap-prompt (key-binding (kbd "m s"))) "Surround"))))

(ert-deftest hel-behaviour-surround-cancel ()
  (dolist (key '("C-g" "ESC" "<escape>"))
    (dolist (multiple? '(nil t))
      (hel-test-with 'text-mode "a^foo|b\nbar\n"
        (hel-test-press! "ms)")
        (when multiple?
          (hel-test-add-secondary-cursor 10))
        (let ((text (buffer-string))
              (cursor-count (length (hel-selections)))
              (edit hel--last-edit))
          (should (eq (key-binding (kbd (concat "m s " key)))
                      #'keyboard-quit))
          (let ((failure (hel-test-press (concat "ms " key))))
            (should (member failure '(nil "Quit"))))
          (should (equal (buffer-string) text))
          (should (= (length (hel-selections)) cursor-count))
          (should (eq hel--last-edit edit)))))))

(ert-deftest hel-behaviour-surround-rejects-function-key ()
  (hel-test-with 'text-mode "a^foo|b"
    (should (equal (hel-test-press "ms <f5>")
                   "Not a surround character: <f5>"))
    (should (equal (hel-test-render) "a^foo|b"))))

(ert-deftest hel-behaviour-surround-newline-direct-binding ()
  (hel-test-with 'text-mode "a^foo|b"
    (should (eq (key-binding (kbd "m s RET")) #'hel-surround-with-newlines))
    (should (eq (key-binding (kbd "m s <return>")) #'hel-surround-with-newlines))
    (cl-letf (((symbol-function 'read-char)
               (lambda (&rest _) (ert-fail "Newline surround read a character"))))
      (hel-test-press! "ms RET"))
    (should (equal (hel-test-render) "a\n^foo|\nb"))))

(hel-test-table surround-newline
  ("a^foo|b" "ms RET" "a\n^foo|\nb")
  ("a^foo|b" "ms <return>" "a\n^foo|\nb")
  ("a|foo^b" "ms RET" "a\n|foo^\nb")
  ("a^ foo |b" "ms RET" "a\n^foo |\nb")
  ("f|oo" "ms RET" "f\n|o\no")
  ("a| b" "ms RET" "a\n|\nb")
  ("|foo\nbar\n" "xms RET" "\n|foo\n^\nbar\n")
  ("|  foo\nbar\n" "xms RET" "\n|foo\n^\nbar\n")
  ("|foo" "xms RET" "\n|foo\n^\n")
  ("|\nbar\n" "xms RET" "\n|\n^\nbar\n")
  (:mode c-mode "int main() {\n  |foo();\n}\n" "xms RET"
         "int main() {\n\n|  foo();\n^\n}\n")
  (:mode c-mode "int main() {^foo();|}\n" "ms RET"
         "int main() {\n  ^foo();|\n}\n")
  (:mode c-mode "int main() {|foo();^}\n" "ms RET"
         "int main() {\n  |foo();^\n}\n")
  (:mode c-mode "int main() {\n|foo();\n}\n" "xms RET"
         "int main() {\n\n  |foo();\n^\n}\n")
  ("foo|" "ms RET" "foo|")
  ("a^foo|b" "ms RET u" "a^foo|b")
  ("a^foo|b" "ms RET ." "a\n\n^foo|\n\nb")
  ("|foo\nbar\n" "C x ms RET" "\n¦foo\n¬\n\n|bar\n^\n"))

(hel-test-table surround-delete
  ("(fo|o) bar" "md(" "fo|o bar")
  ("(fo|o) bar" "md)" "fo|o bar")
  ("[fo|o] bar" "md[" "fo|o bar")
  ("{fo|o} bar" "md{" "fo|o bar")
  ("<fo|o> bar" "md<" "fo|o bar")
  ("\"fo|o\" bar" "md\"" "fo|o bar")
  ("*fo|o* bar" "md*" "fo|o bar")
  ;; The innermost pair goes away.
  ("(a (b|) c)" "md(" "(a b| c)")
  ;; No pair: nothing changes.
  ("fo|o" "md(" "fo|o")
  ;; A selection stays on its text.
  ("(^foo|) bar" "md(" "^foo| bar")
  ("(^foo|(bar))" "md(" "^foo|(bar)")
  ;; Tags.
  ("<div>fo|o</div>" "mdxdiv RET" "fo|o")
  ("<div class=\"box\">fo|o</div>" "mdxdiv RET" "fo|o")
  ("<a><b>fo|o</b></a>" "mdxa RET" "<b>fo|o</b>")
  ("<a><b>fo|o</b></a>" "mdxRET" "<a>fo|o</a>"))

(hel-test-table surround-delete-padding
  ;; Every deletion key removes adjacent inner blanks.
  ("( fo|o ) bar" "md(" "fo|o bar")
  ("( fo|o ) bar" "md)" "fo|o bar")
  ("\" fo|o \" bar" "md\"" "fo|o bar")
  ("* fo|o * bar" "md*" "fo|o bar")
  ("<a> fo|o </a> bar" "mdxa RET" "fo|o bar")
  ;; mr keeps the spaces, whatever the key.
  ("( fo|o ) bar" "mr(]" "[ fo|o ] bar")
  ("( fo|o ) bar" "mr)]" "[ fo|o ] bar")
  ;; The closest brackets of any shape.
  ("(a [fo|o] b)" "mdb" "(a fo|o b)")
  ("' fo|o ' bar" "mdq" "fo|o bar")
  ;; The legacy quotes of Emacs Lisp.
  (:mode emacs-lisp-mode ";; ^foo| here\n" "ms`" ";; `^foo|' here\n")
  (:mode emacs-lisp-mode ";; ^foo| here\n" "ms'" ";; `^foo|' here\n")
  (:mode emacs-lisp-mode ";; see `fo|o' here\n" "md`" ";; see fo|o here\n")
  (:mode emacs-lisp-mode ";; see `fo|o' here\n" "mi`" ";; see `^foo|' here\n")
  (:mode emacs-lisp-mode ";; see `fo|o' here\n" "mr`\"" ";; see \"fo|o\" here\n"))

(hel-test-table surround-layout
  ;; A delimiter alone on its line goes with its line, for every key, and
  ;; a programming mode indents the text again.
  (:mode c-mode "if (x)\n  {\n    re|turn;\n  }\n" "md{" "if (x)\n  re|turn;\n")
  (:mode c-mode "if (x)\n  {\n    re|turn;\n  }\n" "md}" "if (x)\n  re|turn;\n")
  ;; No blanks stay at the end of a line.
  (:mode c-mode "if (x) {\n    re|turn;\n}\n" "md{" "if (x)\n  re|turn;\n")
  ("x {\n  b|\n}\n" "md{" "x\n  b|\n")
  ;; Outside a programming mode the text keeps its indentation.
  ("(\n    fo|o\n)\nbar\n" "md(" "    fo|o\nbar\n")
  ("<div>\nfo|o\n</div>\n" "mdxdiv RET" "fo|o\n")
  ;; A linewise ms puts the delimiter lines at the least indentation of
  ;; the text and leaves the text as it is.
  ("^  a\n    b\n|" "ms(" "  (\n^  a\n    b\n|  )\n")
  ("^  a\n    b\n|" "msxdiv RET" "  <div>\n^  a\n    b\n|  </div>\n")
  ;; mr keeps delimiters on lines of their own.
  (:mode c-mode "if (x)\n  {\n    re|turn;\n  }\n" "mr{("
         "if (x)\n  (\n    re|turn;\n  )\n"))

(hel-test-table surround-replace
  ;; Only the delimiters change, the layout stays.
  ("(fo|o) bar" "mr([" "[fo|o] bar")
  ("(fo|o) bar" "mr(]" "[fo|o] bar")
  ("[fo|o] bar" "mr])" "(fo|o) bar")
  ("{fo|o} bar" "mr{(" "(fo|o) bar")
  ("\"fo|o\" bar" "mr\"'" "'fo|o' bar")
  ("(fo|o) bar" "mr(\"" "\"fo|o\" bar")
  ("*fo|o* bar" "mr*_" "_fo|o_ bar")
  ;; The innermost pair changes.
  ("(a (b|b) c)" "mr(]" "(a [b|b] c)")
  ;; A selection stays on its text.
  ("(^foo|) bar" "mr(]" "[^foo|] bar")
  ("(^foo|(bar))" "mr(]" "[^foo|(bar)]")
  ("(a [fo|o] b)" "mrb}" "(a {fo|o} b)")
  ("`fo|o`" "mrq\"" "\"fo|o\"")
  ("[ fo|o ]" "mr[b" "b fo|o b")
  ("[ fo|o ]" "mr[q" "q fo|o q")
  ;; Tags.
  ("<a>fo|o</a>" "mrxa RET b RET" "<b>fo|o</b>")
  ("<a>fo|o</a>" "mrxRET b RET" "<b>fo|o</b>")
  ("<a>fo|o</a>" "mrxRET b SPC c=\"d\" RET" "<b c=\"d\">fo|o</b>"))

;;; Multiple cursors: creating

(hel-test-table cursors-copy
  ("|foo\nbar\nbaz" "C" "¦foo\n|bar\nbaz")
  ("|foo\nbar\nbaz" "CC" "¦foo\n¦bar\n|baz")
  ("|foo\nbar\nbaz" "2C" "¦foo\n¦bar\n|baz")
  ("foo\nbar\n|baz" "M-c" "foo\n|bar\n¦baz")
  ("foo\nbar\n|baz" "M-cM-c" "|foo\n¦bar\n¦baz")
  ("foo\nbar\n|baz" "2M-c" "|foo\n¦bar\n¦baz")
  ;; A line that is too short gets no cursor.
  ("abc|\nd\nabc" "C" "abc¦\nd\nabc|")
  ;; No line below: nothing changes.
  ("foo\nb|ar" "C" "foo\nb|ar")
  ;; A selection is copied with its shape.
  ("^fo|o\nbar" "C" "¬fo¦o\n^ba|r")
  ("|fo^o\nbar" "C" "¦fo¬o\n|ba^r")
  ("foo\n^ba|r" "M-c" "^fo|o\n¬ba¦r")
  ;; A selection over two lines is copied over the next two lines.
  ("^a\nb|\nc\nd\n" "C" "¬a\nb¦\n^c\nd|\n"))

(hel-test-table cursors-split-lines
  ("^ab\ncd\nef|" "M-s" "¬ab¦\n¬cd¦\n^ef|")
  ("^ab\ncd\n|" "M-s" "¬ab¦\n^cd|\n")
  ("a^b\nc|d" "M-s" "a¦b\n|cd")
  ("^abc|" "M-s" "^abc|")
  ("a|b" "M-s" "a|b")
  ;; A backward selection splits the same way.
  ("|ab\ncd^" "M-s" "¬ab¦\n^cd|"))

(hel-test-table cursors-select
  ;; `s' selects all matches of a regexp inside the selection.
  ("^foo bar foo|" "sfoo RET" "^foo| bar ¬foo¦")
  ("^foo bar foo| foo" "sfoo RET" "^foo| bar ¬foo¦ foo")
  ("^a1 b22 c333|" "s\\d+ RET" "a|1 b¬22¦ c¬333¦")
  ;; Each match of a group selects only the group.
  ("^foo=1 bar=2|" "s(\\w+)= RET" "^foo|=1 ¬bar¦=2")
  ;; PCRE syntax.
  ("^aa bb|" "s[ab]{2} RET" "^aa| ¬bb¦")
  ("^foo FOO|" "sfoo RET" "^foo| ¬FOO¦")
  ;; No match or no input keeps the selection.
  ("^foo|" "szzz RET" "^foo|")
  ("^foo|" "sRET" "^foo|")
  ;; Without a selection `s' does nothing and does not prompt.
  ("foo|" "s" "foo|")
  ("f^o|o" "s" "f|oo")
  ;; `S' selects the text between the matches.
  ("^a,b,c|" "S, RET" "|a,¦b,¦c")
  ("^a, b, c|" "S,\\s* RET" "|a, ¦b, ¦c")
  ("^abc|" "Szzz RET" "^abc|")
  ;; `%' and then `s' work on the whole buffer.
  ("|foo\nbar\nfoo\n" "%sfoo RET" "^foo|\nbar\n¬foo¦\n")
  ;; `s' works inside of each selection.
  ("|ab ab\nab ab\n" "wC" "¬ab ¦ab\n^ab |ab\n"))

;;; Multiple cursors: keys active with several cursors

(hel-test-table cursors-remove
  ;; `,' keeps only the main cursor.
  ("|a\nb\nc" "C," "a\n|b\nc")
  ("|a\nb\nc" "CC," "a\nb\n|c")
  ;; `M-,' removes the main cursor, and the next cursor becomes the main one.
  ("|a\nb\nc" "CCM-," "|a\n¦b\nc")
  ("|a\nb\nc" "CCggM-," "a\n|b\n¦c")
  ("|a\nb" "CM-," "|a\nb")
  ;; `Esc' and `;' drop selections and keep the cursors.
  ("^fo|o\nbar" "C<escape>" "f¦oo\nb|ar")
  ("^fo|o\nbar" "C;" "f¦oo\nb|ar"))

(hel-test-table cursors-main
  ;; `gg', `ge' and `G' choose the first and the last cursor.
  ("|a\nb\nc" "CCgg" "|a\n¦b\n¦c")
  ("|a\nb\nc" "CCggG" "¦a\n¦b\n|c")
  ("|a\nb\nc" "CCggge" "¦a\n¦b\n|c")
  ;; `(' and `)' rotate the main cursor.  The cursors are in the middle of the
  ;; buffer, because a cursor at the very start of the buffer behaves
  ;; differently.
  ("x\n|a\nb\nc\ny" "CC(" "x\n¦a\n|b\n¦c\ny")
  ("x\n|a\nb\nc\ny" "CC((" "x\n|a\n¦b\n¦c\ny")
  ("x\n|a\nb\nc\ny" "CC(((" "x\n¦a\n¦b\n|c\ny")
  ("x\n|a\nb\nc\ny" "CC2(" "x\n|a\n¦b\n¦c\ny")
  ("x\n|a\nb\nc\ny" "CC)" "x\n|a\n¦b\n¦c\ny")
  ("x\n|a\nb\nc\ny" "CC))" "x\n¦a\n|b\n¦c\ny")
  ("x\n|a\nb\nc\ny" "CC)))" "x\n¦a\n¦b\n|c\ny")
  ("x\n|a\nb\nc\ny" "CC2)" "x\n¦a\n|b\n¦c\ny")
  ;; A forward selection has its point after its last character.
  ("^foo bar baz|" "s\\w+ RET )" "¬foo¦ ^bar| ¬baz¦")
  ("^foo bar baz|" "s\\w+ RET ))" "¬foo¦ ¬bar¦ ^baz|")
  ("^foo bar baz|" "s\\w+ RET )))" "^foo| ¬bar¦ ¬baz¦")
  ("^foo bar baz|" "s\\w+ RET (" "¬foo¦ ¬bar¦ ^baz|")
  ("^foo bar baz|" "s\\w+ RET ((" "¬foo¦ ^bar| ¬baz¦")
  ("^foo bar baz|" "s\\w+ RET (((" "^foo| ¬bar¦ ¬baz¦"))

(ert-deftest hel-behaviour-cursors-restore ()
  "`gv' restores the cursors that `,' removed."
  (hel-test-with 'text-mode "|a\nb\nc"
    (hel-test-expect "CC," "a\nb\n|c")
    (hel-test-expect "gv" "¦a\n¦b\n|c")))

(ert-deftest hel-behaviour-cursors-keys-need-several-cursors ()
  "The keys of multiple cursors do nothing with one cursor."
  (dolist (keys '("K" "," "&"))
    (hel-test-with 'text-mode "fo|o"
      (hel-test-press keys)
      (should (equal (hel-test-render) "fo|o"))
      (should (eq (hel-test-state) 'normal))))
  ;; `gg', `ge' and `G' keep their usual meaning.
  (hel-test-with 'text-mode "a\n|b\nc"
    (hel-test-expect "G" "a\nb\nc|")
    (hel-test-expect "gg" "|a\nb\nc")))

(hel-test-table cursors-filter
  ;; `K' keeps the selections that match, `M-K' removes them.
  ("^foo bar baz|" "s\\w+ RET Kba RET" "foo ^bar| ¬baz¦")
  ("^foo bar baz|" "s\\w+ RET M-Kba RET" "^foo| bar baz")
  ("^foo bar baz|" "s\\w+ RET Kzzz RET" "^foo| ¬bar¦ ¬baz¦")
  ("^foo bar baz|" "s\\w+ RET KRET" "^foo| ¬bar¦ ¬baz¦"))

(hel-test-table cursors-align
  ("^a=1\nbbb=2|" "s= RET &" "a  |=1\nbbb¦=2")
  ("^aaa=1\nb=2|" "s= RET &" "aaa|=1\nb  ¦=2")
  ;; Each column of cursors aligns separately.
  ("^a,b\nccc,ddd,|" "s, RET &" "a  |,b\nccc¦,ddd¦,")
  ;; A forward selection gets the spaces before it, not inside it.
  ("^a=x\nbbb=y|" "s=. RET &" "a  ^=x|\nbbb¬=y¦"))

(hel-test-table cursors-merge
  ("^a,b,c|" "s\\w RET M--" "^a,b,c|")
  ;; The merged selection takes in the cursor character of the last cursor.
  ("|a\nb\nc" "CC M--" "^a\nb\nc|")
  ;; The selections merge when their lines meet.
  ("|a\nb\nc\n" "Cxx" "^a\nb\nc\n|"))

(hel-test-table cursors-rotate-content
  ("^a b c|" "s\\w RET M-)" "|c ¦a ¦b")
  ("^a b c|" "s\\w RET M-(" "|b ¦c ¦a")
  ("^aa b ccc|" "s\\w+ RET M-)" "^ccc| ¬aa¦ ¦b")
  ("^a b c|" "s\\w RET 2M-)" "|b ¦c ¦a")
  ("^a b c|" "s\\w RET M-)M-(" "|a ¦b ¦c")
  ;; Bare cursors rotate their cursor characters.
  ("|ab\ncd" "CM-)" "¦cb\n|ad"))

(ert-deftest hel-behaviour-cursors-align-head-characters ()
  "`&' lines up the head characters: a forward region of one character
lines up as a bare cursor on that character does."
  (hel-test-with 'text-mode "a^b|\nccd"
    (hel-test-add-secondary-cursor 6)       ; "d"
    (hel-test-expect "&" "a |b\ncc¦d")))

(ert-deftest hel-behaviour-cursors-merge-ignores-a-stale-mark ()
  "`M--' merges the selections, not the inactive mark of a bare cursor."
  (hel-test-with 'text-mode "|ab\ncd"
    (let ((mark-active nil))
      (hel-test-add-secondary-cursor 2 6))  ; "b", with the mark after "d"
    (hel-test-expect "M--" "^ab|\ncd")))

(ert-deftest hel-behaviour-cursors-select-skips-bare-cursors ()
  "`s' searches only inside the selections that are not bare cursors, and
a bare cursor disappears."
  (hel-test-with 'text-mode "a|b\ncd"
    (let ((mark-active t))
      (hel-test-add-secondary-cursor 6 4))  ; region "cd"
    (hel-test-expect "s[bd] RET" "ab\nc|d")))

;;; Multiple cursors: every command runs for all cursors

(hel-test-table cursors-edit
  ("|foo\nbar" "CD" "¦oo|\nar")
  ("^fo|o\nbar" "Cd" "¦o\n|r")
  ("fo|o\nbar" "Cd" "fo¦\nba|")
  ("fo|o\nbar" "Chd" "f¦o\nb|r")
  ("fo|o\nbar" "ChrX" "f¦Xo\nb|Xr")
  ("^fo|o\nbar" "CD" "¦o\n|r")
  ("^fo|o\nbar" "Cc" "¦o\n|r" :state insert)
  ("|foo\nbar" "Cix<escape>" "x¦foo\nx|bar")
  ("|foo\nbar" "Cax<escape>" "¬fx¦oo\n^bx|ar")
  ("^fo|o\nbar" "Cax<escape>" "¬fox¦o\n^bax|r")
  ("^fo|o\nbar" "Cix<escape>" "x¦fo¬o\nx|ba^r")
  ("^fo|o\nbar" "Cixy<escape>" "xy¦fo¬o\nxy|ba^r")
  ("f|oo\nbar" "Cox<escape>" "foo\n¦x\nbar\n|x")
  ("f|oo\nbar" "COx<escape>" "¦x\nfoo\n|x\nbar")
  ("f|oo\nbar" "CAx<escape>" "foo¦x\nbar|x")
  ("f|oo\nbar" "CIx<escape>" "xfoo\nxbar" :text-only t)
  ("^fo|o\nbar" "CrX" "¬XX¦o\n^XX|r")
  ("^fo|o\nbar" "C~" "¬FO¦o\n^BA|r")
  ("^fo|o\nbar" "CgU" "¬FO¦o\n^BA|r")
  ("f|oo\nbar\nbaz\nqux\n" "CJ" "f¦oo b|ar baz\nqux\n")
  ("^fo|o\nbar\n" "C>" " ¬fo¦o\n ^ba|r\n")
  ("f|oo\nbar" "C]SPC" "f¦oo\n\nb|ar\n")
  ("^fo|o\nbar" "Cms)" "(¬fo¦)o\n(^ba|)r")
  ("^fo|o\nbar" "CmsX" "X¬fo¦Xo\nX^ba|Xr")
  ("(a|)\n(b)" "Cmd(" "a¦\nb|")
  ("(a|)\n(b)" "Cmr(]" "[a¦]\n[b|]")
  ("^foo bar| baz" "s\\w+ RET mi\"" "^foo| ¬bar¦ baz"))

(hel-test-table cursors-motion
  ("|foo\nbar" "Cl" "f¦oo\nb|ar")
  ("fo|o\nbar" "Ch" "f¦oo\nb|ar")
  ("|foo\nbar\nbaz" "Cj" "foo\n¦bar\n|baz")
  ("|foo a\nbar b" "Cw" "¬foo ¦a\n^bar |b")
  ("|foo a\nbar b" "Ce" "¬foo¦ a\n^bar| b")
  ("fo|o a\nbar b" "Cgh" "¦foo¬ a\n|bar^ b")
  ("fo|o\nbar" "Cgl" "fo¦o\nba|r")
  ("|foo\nbar\nbaz\n" "Cx" "¦foo\n|¬bar\n^baz\n")
  ("|foo bar\nfoo bar" "Cfa" "¬foo ba¦r\n^foo ba|r")
  ("|(a)\n(b)" "Cmm" "(a¦)\n(b|)")
  ("f|oo\nbar" "Cmiw" "¬foo¦\n^bar|")
  ("(|a)\n(b)" "Cmi(" "(¦a)\n(|b)")
  ;; Cursors that meet merge into one.
  ("foo\n|bar" "M-c l" "f|oo\nb¦ar"))

(hel-test-table cursors-commands-that-reset
  ;; `%' keeps one cursor.
  ("|foo\nbar\n" "C%" "|foo\nbar\n^"))

(ert-deftest hel-behaviour-cursors-copy-paste ()
  "Each cursor has its own kill ring."
  (hel-test-with 'text-mode "^foo bar|"
    (hel-test-expect "s\\w+ RET" "^foo| ¬bar¦")
    (hel-test-expect "y" "^foo| ¬bar¦")
    (hel-test-expect "<escape>" "fo|o ba¦r")
    (hel-test-expect "p" "foo^foo| bar¬bar¦")))

(ert-deftest hel-behaviour-cursors-same-text-pastes-for-all ()
  "A text that the main cursor copied before the cursors exist goes to all."
  (hel-test-with 'text-mode "^x| a\nb c"
    (hel-test-press! "y;")
    (hel-test-expect "l C p" "x ¦xa\nb |xc")))

(ert-deftest hel-behaviour-cursors-paste-rectangle ()
  "`M-u p' pastes the texts of all selections on separate lines."
  (hel-test-with 'text-mode "^foo bar|\nz"
    (hel-test-press! "s\\w+ RET y,G")
    (hel-test-press! "M-u p")
    (should (equal (buffer-substring-no-properties (point-min) (point-max))
                   "foo bar\nzfoo\n bar"))))

(ert-deftest hel-behaviour-cursors-undo-is-one-step ()
  "One undo reverts the change of all cursors and brings back their selections."
  (hel-test-with 'text-mode "^afoo bfoo|"
    (hel-test-expect "sfoo RET" "a^foo| b¬foo¦")
    (hel-test-expect "d" "a| b¦")
    (hel-test-expect "u" "a^foo| b¬foo¦")
    (hel-test-redisplay)
    (should (equal (hel-test-drawn-secondary-cursors)
                   '((9 10 hel-normal-state-secondary-cursor nil))))
    (hel-test-expect "U" "a| b¦")
    (hel-test-redisplay)
    (should (equal (hel-test-drawn-secondary-cursors)
                   '((4 4 nil hel-normal-state-secondary-cursor))))))

(ert-deftest hel-behaviour-cursors-undo-restores-cursor-chars ()
  "Undo brings back the cursor character of each cursor."
  (hel-test-with 'text-mode "ab|c\nabc"
    (hel-set-cursor 2)                      ; "b"
    (hel-test-add-secondary-cursor 6)       ; "b"
    (should (equal (hel-test-cursor-chars) '(("b" nil) ("b" nil))))
    (hel-test-press! "d")
    (should (equal (hel-test-cursor-chars) '(("c" nil) ("c" nil))))
    (hel-test-press! "u")
    (should (equal (buffer-string) "abc\nabc"))
    (should (equal (hel-test-cursor-chars) '(("b" nil) ("b" nil))))
    (hel-test-redisplay)
    (should (equal (hel-test-drawn-secondary-cursors)
                   '((6 7 hel-normal-state-secondary-cursor nil))))
    (hel-test-press! "U")
    (hel-test-redisplay)
    (should (equal (hel-test-drawn-secondary-cursors)
                   '((5 6 hel-normal-state-secondary-cursor nil))))))

(ert-deftest hel-behaviour-cursors-emacs-state-has-none ()
  "Entering Emacs state removes the secondary cursors."
  (hel-test-with 'text-mode "|a\nb"
    (hel-test-press! "C")
    (should (hel-test-secondary-cursors))
    (hel-emacs-state)
    (should-not (hel-test-secondary-cursors))))

(defvar magit-blame-mode)

(ert-deftest hel-behaviour-cursors-magit-blame-leaves-one ()
  "The hook of `magit-blame-mode' enters Emacs state, so one cursor stays."
  (hel-test-with 'text-mode "|a\nb"
    (hel-test-press! "C")
    (let ((magit-blame-mode t))
      (run-hooks 'magit-blame-mode-hook))
    (should (eq (hel-test-state) 'emacs))
    (should-not (hel-test-secondary-cursors))))

(ert-deftest hel-behaviour-cursors-wdired-finish-leaves-one ()
  "The end of a wdired edit returns to Dired in Emacs state with one cursor."
  (require 'wdired)
  (let* ((dir (make-temp-file "hel-test-wdired" t))
         (inhibit-message t))
    (unwind-protect
        (progn
          (dolist (name '("a" "b"))
            (write-region "" nil (expand-file-name name dir)))
          (save-window-excursion
            (let ((buffer (dired dir)))
              (unwind-protect
                  (progn
                    (wdired-change-to-wdired-mode)
                    (should (eq (hel-test-state) 'normal))
                    (hel-test-add-secondary-cursor (point) (point))
                    (should (hel-test-secondary-cursors))
                    (wdired-finish-edit)
                    (should (eq major-mode 'dired-mode))
                    (should (eq (hel-test-state) 'emacs))
                    (should-not (hel-test-secondary-cursors)))
                (kill-buffer buffer)))))
      (delete-directory dir t))))

(ert-deftest hel-behaviour-wdired-escape-collapses-to-the-head ()
  "`Esc' in wdired collapses a forward selection to its head character."
  (require 'wdired)
  (let* ((dir (make-temp-file "hel-test-wdired" t))
         (inhibit-message t))
    (unwind-protect
        (progn
          (write-region "" nil (expand-file-name "abc" dir))
          (save-window-excursion
            (let ((buffer (dired dir)))
              (unwind-protect
                  (progn
                    (wdired-change-to-wdired-mode)
                    (goto-char (point-min))
                    (search-forward "abc")
                    (let ((begin (match-beginning 0)))
                      (hel-select (cons begin (+ begin 2)) 1)
                      (hel-test-press! "<escape>")
                      (should (hel-bare-cursor-p))
                      (should (equal (hel-selection-bounds)
                                     (cons (1+ begin) (+ begin 2))))))
                (kill-buffer buffer)))))
      (delete-directory dir t))))

(hel-define-command hel-behaviour--append-x-to-e-lines ()
  "Insert x at the end of the line when the line starts with e.
The command edits without writing the selection, as an Emacs command does."
  :multiple-cursors t
  (interactive)
  (save-excursion
    (beginning-of-line)
    (when (eq (char-after) ?e)
      (end-of-line)
      (insert "x"))))

(ert-deftest hel-behaviour-cursors-deactivate-together ()
  "An edit that deactivates the mark makes every cursor bare.
This holds also when the command edits at a secondary cursor only."
  (dolist (text '("ebc\nebc\n" "abc\nebc\n"))
    (hel-test-with 'text-mode text
      (hel-select (cons 1 3) 1)
      (hel-test-add-secondary-cursor 7 5)
      (hel-test-press! ":hel-behaviour--append-x-to-e-lines RET")
      (should (equal (list text (-map (-lambda ((_id . selection))
                                        (hel-bare-cursor-p selection))
                                      (hel-selections)))
                     (list text '(t t)))))))

(ert-deftest hel-behaviour-cursors-insert-undo-is-one-step ()
  "One undo reverts a word typed with all cursors."
  (hel-test-with 'text-mode "|foo\nbar"
    (hel-test-expect "Cix<escape>" "x¦foo\nx|bar")
    (hel-test-expect "u" "¦foo\n|bar")
    (hel-test-redisplay)
    (should (equal (hel-test-drawn-secondary-cursors)
                   '((1 2 hel-normal-state-secondary-cursor nil))))))

(ert-deftest hel-behaviour-cursors-unknown-command-needs-a-choice ()
  "A command that Hel does not know asks once whether to run for all cursors.
In this test the question is the guard of the test setup, which fails on it."
  (defalias 'hel-test--unknown-command (lambda () (interactive)))
  (global-set-key [f34] 'hel-test--unknown-command)
  (unwind-protect
      (hel-test-with 'text-mode "|a\nb"
        (hel-test-press! "C")
        (should-error (hel-test-press "<f34>") :type 'ert-test-failed)
        (should (equal hel-test--unexpected-prompts
                       '("Do hel-test--unknown-command for all cursors?"))))
    (global-unset-key [f34])))

;;; Search

(hel-test-table search
  ;; `/' selects the next match.
  ("|foo bar foo bar" "/bar RET" "foo ^bar| foo bar")
  ("foo |bar foo bar" "/bar RET" "foo ^bar| foo bar")
  ("foo bar| foo bar" "/bar RET" "foo bar foo ^bar|")
  ;; `?' selects the previous match, with the cursor at its end.
  ("foo bar foo bar|" "?foo RET" "foo bar ^foo| bar")
  ;; The search wraps around the buffer.
  ("foo bar|" "/foo RET" "^foo| bar")
  ("|foo bar" "?bar RET" "foo ^bar|")
  ;; PCRE syntax.
  ("|a1 b22 c" "/\\d\\d RET" "a1 b^22| c")
  ("|foo(bar)" "/\\(b RET" "foo^(b|ar)")
  ("|ab abab" "/(ab){2} RET" "ab ab^ab|")
  ;; A group selects only the group.
  ("|foo=1" "/(\\w+)=1 RET" "^foo|=1")
  ;; Lower case input finds both cases.
  ("|x FOO" "/foo RET" "x ^FOO|")
  ;; No match: the cursor stays.
  ("foo |bar" "/zzz RET" "foo |bar")
  ;; An empty input and a cancel change nothing.
  ("foo |bar" "/RET" "foo |bar")
  ("foo |bar" "/bar C-g" "foo |bar")
  ("foo |bar" "?foo C-g" "foo |bar")
  ;; A new search replaces the selection.
  ("^foo| bar" "/bar RET" "foo ^bar|"))

(ert-deftest hel-behaviour-search-preview-in-minibuffer ()
  "The search preview keeps its selected text and cursor in the source window."
  (skip-unless (not noninteractive))
  (hel-test-with #'fundamental-mode "|foo bar"
    (let* ((window (selected-window))
           (buffer (current-buffer))
           preview exit-timer watchdog
           (minibuffer-setup-hook
            (list (lambda ()
                    (insert "bar")
                    (with-current-buffer buffer
                      (hel-test-redisplay)
                      (setq preview
                            (list (hel-selection)
                                  (hel-test-drawn-cursor-char window)
                                  highlight-nonselected-windows)))
                    (setq exit-timer (run-at-time 0 nil #'exit-minibuffer))))))
      (hel--switch-selection-owner)
      (unwind-protect
          ;; Run the preview immediately: startup has not necessarily entered
          ;; an idle period when this display test opens its minibuffer.
          (cl-letf (((symbol-function 'run-with-idle-timer)
                     (lambda (_seconds _repeat function &rest args)
                       (apply function args)
                       nil)))
            (setq watchdog (run-at-time 2 nil #'abort-recursive-edit))
            (hel-search-forward)
            (should (equal preview
                           '(((5 . 8) 1) (7 8 hel-other-window-cursor nil) t)))
            (should (equal (hel-selection) '((5 . 8) 1))))
        (-some-> exit-timer (cancel-timer))
        (-some-> watchdog (cancel-timer))
        (hel-search-stop)))))

(ert-deftest hel-behaviour-search-accept-keeps-preview-scroll ()
  "Accepting a search keeps the match where the preview displayed it."
  (skip-unless (not noninteractive))
  (-each '(hel-search-forward hel-search-backward)
    (lambda (command)
      (hel-test-with #'fundamental-mode
          (concat "|" (make-string 80 ?\n) "target\n" (make-string 80 ?\n))
        (when (eq command 'hel-search-backward)
          (goto-char (point-max)))
        (let* ((window (selected-window))
               (scroll-conservatively 101)
               preview-start exit-timer watchdog
               (minibuffer-setup-hook
                (list (lambda ()
                        (insert "target")
                        (hel-test-redisplay)
                        (setq preview-start (window-start window)
                              exit-timer (run-at-time 0 nil #'exit-minibuffer))))))
          (unwind-protect
              (cl-letf (((symbol-function 'run-with-idle-timer)
                         (lambda (_seconds _repeat function &rest args)
                           (apply function args)
                           nil)))
                (setq watchdog (run-at-time 2 nil #'abort-recursive-edit))
                (funcall command)
                (hel-test-redisplay)
                (should (equal (hel-selection-bounds) '(81 . 87)))
                (should (= (window-start window) preview-start)))
            (-some-> exit-timer (cancel-timer))
            (-some-> watchdog (cancel-timer))
            (hel-search-stop)))))))

(hel-test-table search-next
  ("|a a a a" "/a RET n" "a |a a a")
  ("|a a a a" "/a RET nn" "a a |a a")
  ("|a a a a" "/a RET 2n" "a a |a a")
  ("|a a a a" "/a RET nnN" "a |a a a")
  ;; `n' wraps around the buffer.
  ("|a b a" "/a RET nn" "|a b a")
  ("|a b a" "/a RET N" "a b |a")
  ;; After `?' the keys `n' and `N' are swapped.
  ("a b a c a|" "?a RET" "a b a c |a")
  ("a b a c a|" "?a RET n" "a b |a c a")
  ("a b a c a|" "?a RET nn" "|a b a c a")
  ("a b a c a|" "?a RET nN" "a b a c |a")
  ;; After another command `n' goes forward from the cursor.
  ("a b a c a|" "?a RET hn" "a b a c |a")
  ("|x a b a" "/a RET lln" "x a b |a")
  ;; With `v' `n' adds a cursor at each match.
  ("|a b a c a" "/a RET vn" "¦a b |a c a")
  ("|a b a c a" "/a RET vnn" "¦a b ¦a c |a")
  ;; An empty register is an error.
  ("fo|o" "n" "fo|o" :error "Register / is empty")
  ("fo|o" "N" "fo|o" :error "Register / is empty"))

(hel-test-table search-from-selection
  ;; `*' takes the selection as the pattern, with word boundaries for a word.
  ("^foo| foobar foo" "*n" "foo foobar ^foo|")
  ("^foo| foobar foo" "*nn" "^foo| foobar foo")
  ;; `M-*' has no word boundaries.
  ("^foo| foobar foo" "M-*n" "foo ^foo|bar foo")
  ("^foo| foobar foo" "M-*nn" "foo foobar ^foo|")
  ;; A part of a word has no boundaries.
  ("^fo|o foobar" "*n" "foo ^fo|obar")
  ;; Special characters are literal.
  ("^a.b| axb a.b" "*n" "a.b axb ^a.b|")
  ("^a.b| axb a.b" "M-*n" "a.b axb ^a.b|")
  ;; Selections of all cursors go to the pattern.
  ("^foo bar| baz bar foo" "s\\w+ RET*,n" "foo ^bar| baz bar foo")
  ("^foo bar| baz bar foo" "s\\w+ RET*,nn" "foo bar baz ^bar| foo")
  ("^foo bar| baz bar foo" "s\\w+ RET*,nnn" "foo bar baz bar ^foo|")
  ;; One character, such as a bare cursor, gives no pattern.
  ("fo|o" "*" "fo|o")
  ("fo|o" "*n" "fo|o" :error "Register / is empty")
  ("f^o|o" "*n" "f|oo" :error "Register / is empty")
  ("f^o|o" "M-*n" "f|oo" :error "Register / is empty"))

(ert-deftest hel-behaviour-search-register ()
  "`*' and `/' fill the `/' register, so that `n' works in any buffer."
  (hel-test-with 'text-mode "^foo| bar foo"
    (hel-test-press! "*")
    (should (equal (hel-test-search-register) "\\bfoo\\b"))
    (hel-test-press! ";/bar RET")
    (should (equal (hel-test-search-register) "bar"))))

(ert-deftest hel-behaviour-search-esc-keeps-pattern ()
  "`Esc' drops the selection and the highlights, and `n' still works."
  (hel-test-with 'text-mode "|a b a b"
    (hel-test-expect "/b RET" "a |b a b")
    (hel-test-expect "<escape>" "a |b a b")
    (hel-test-expect "<escape>" "a |b a b")
    (hel-test-expect "n" "a b a |b")))

(ert-deftest hel-behaviour-search-highlights ()
  "A search highlights its matches, and the second `Esc' removes them."
  (hel-test-with 'text-mode "^foo| bar foo"
    (hel-test-press! "*")
    ;; Timers scan the buffer, so the highlights need a short wait.
    (let ((tries 200))
      (while (and (< (hel-test-search-highlights) 2) (< 0 tries))
        (sleep-for 0.01)
        (cl-decf tries)))
    (should (= (hel-test-search-highlights) 2))
    (hel-test-press! "<escape><escape>")
    (should (= (hel-test-search-highlights) 0))))

;;; Mark ring and jumps

(ert-deftest hel-behaviour-jump-back-from-buffer-end ()
  "Jumps push the position, and `C-o' and `C-<i>' walk over the positions."
  (hel-test-with 'text-mode "a|b\nc\nd"
    (hel-test-expect "G" "ab\nc\nd|")
    (hel-test-expect "C-o" "a|b\nc\nd")))

(hel-test-table jump
  ("a|b\nc\nd" "C-sjC-o" "a|b\nc\nd")
  ("a|b\nc\nd" "ggC-o" "a|b\nc\nd")
  ("a|b\nc\nd\n" "%C-o" "a|b\nc\nd\n")
  ;; `C-o' drops the selection.
  ("a|b\nc\nd\n" "C-s%C-o" "a|b\nc\nd\n")
  ;; An empty mark ring: nothing happens.
  ("a|b" "C-o" "a|b")
  ("a|b" "C-<i>" "a|b")
  ;; Paragraph motions and searches push the position.
  ("|a\n\nb\n\nc\n" "}C-o" "|a\n\nb\n\nc\n")
  ("|a b" "/b RET" "a |b")
  ;; With `v' a jump back extends the selection.
  ("a|b\nc\nd" "C-sjvC-o" "a|b\nc\n^d"))

(ert-deftest hel-behaviour-jump-walk-over-the-ring ()
  "`C-o' goes to older positions and `C-<i>' to newer ones."
  (hel-test-with 'text-mode "|a\nb\nc\nd\ne"
    (hel-test-expect "C-s jj C-s jj C-s" "a\nb\nc\nd\n|e")
    ;; Point is on the newest position, so the first `C-o' goes to the older one.
    (hel-test-expect "C-o" "a\nb\n|c\nd\ne")
    (hel-test-expect "C-o" "|a\nb\nc\nd\ne")
    (hel-test-expect "C-<i>" "a\nb\n|c\nd\ne")
    (hel-test-expect "C-<i>" "a\nb\nc\nd\n|e")))

(ert-deftest hel-behaviour-jump-global-ring ()
  "`C-S-o' and `C-S-i' go to the position saved in another buffer."
  (let ((other (generate-new-buffer "*hel-test-other*")))
    (unwind-protect
        (hel-test-with 'text-mode "a|b\nc"
          (let ((first (current-buffer)))
            (hel-test-press! "G")
            (with-current-buffer other
              (text-mode)
              (insert "other text"))
            (switch-to-buffer other)
            (goto-char 3)
            (hel-test-press! "gg")
            (hel-test-press! "C-S-o")
            (should (equal (list (current-buffer) (point))
                           (list first 2)))
            (hel-test-press! "C-S-i")
            (should (equal (list (current-buffer) (point))
                           (list other 3)))))
      (kill-buffer other))))

(ert-deftest hel-behaviour-jump-global-ring-removes-cursors ()
  "`C-S-o' removes the secondary cursors."
  (let ((other (generate-new-buffer "*hel-test-other*")))
    (unwind-protect
        (hel-test-with 'text-mode "a|b\nc"
          (let ((first (current-buffer)))
            (hel-test-press! "G")
            (with-current-buffer other
              (text-mode)
              (insert "foo\nbar\n"))
            (switch-to-buffer other)
            (hel-test-press! "gg")
            (hel-test-add-secondary-cursor 6 5)
            (hel-test-press! "C-S-o")
            (should (equal (list (current-buffer) (point))
                           (list first 2)))
            (should-not (with-current-buffer other
                          (hel-all-secondary-cursors)))))
      (kill-buffer other))))

;;; Scrolling

(defun hel-test--long-text ()
  "Return a text of 300 numbered lines."
  (mapconcat (lambda (n) (format "line %d\n" n)) (number-sequence 1 300) ""))

(defun hel-test--top-line ()
  "Return the number of the buffer line at the top of the window."
  (line-number-at-pos (window-start)))

(ert-deftest hel-behaviour-scroll-page ()
  "`C-f' and `C-b' scroll by a full window, and the cursor stays on the screen."
  (hel-test-with 'text-mode (concat "|" (hel-test--long-text))
    (let ((height (window-body-height)))
      (hel-test-press! "C-f")
      (should (= (hel-test--top-line) (1+ height)))
      (should (>= (point) (window-start)))
      (hel-test-press! "C-f")
      (should (= (hel-test--top-line) (1+ (* 2 height))))
      (hel-test-press! "C-b")
      (should (= (hel-test--top-line) (1+ height)))
      (hel-test-press! "C-b")
      (should (= (hel-test--top-line) 1)))))

(ert-deftest hel-behaviour-scroll-half-page ()
  "`C-d' and `C-u' scroll by a half of the window."
  (hel-test-with 'text-mode (concat "|" (hel-test--long-text))
    (hel-test-press! "C-d")
    (let ((half (1- (hel-test--top-line))))
      (should (= half (/ (window-body-height) 2)))
      (hel-test-press! "C-d")
      (should (= (hel-test--top-line) (1+ (* 2 half))))
      (hel-test-press! "C-u")
      (should (= (hel-test--top-line) (1+ half))))))

(ert-deftest hel-behaviour-scroll-page-preserves-column-with-line-numbers ()
  "Page scrolling preserves the cursor column beside displayed line numbers."
  (skip-unless (not noninteractive))
  (-each '(0 40)
    (lambda (hscroll)
      (hel-test-with 'text-mode "|"
        (insert (apply #'concat
                       (make-list 300 (concat (make-string 200 ?x) "\n"))))
        (goto-char (point-min))
        (setq-local truncate-lines t
                    display-line-numbers t
                    auto-hscroll-mode nil)
        (move-to-column (+ hscroll 12))
        (set-window-hscroll nil hscroll)
        (hel-test-redisplay)
        (dotimes (_ 4)
          (hel-test-press! "C-f")
          (hel-test-redisplay)
          (should (= (current-column) (+ hscroll 12))))
        (dotimes (_ 4)
          (hel-test-press! "C-b")
          (hel-test-redisplay)
          (should (= (current-column) (+ hscroll 12))))))))

(ert-deftest hel-behaviour-scroll-without-display-coordinates ()
  "Scrolling preserves multiple selections when their screen position is unknown."
  (hel-test-with 'text-mode (concat "|" (hel-test--long-text))
    (hel-test-add-secondary-cursor 9)
    (let ((initial (hel-test-render))
          (start (window-start)))
      (cl-letf (((symbol-function 'pos-visible-in-window-p)
                 (lambda (&rest _) nil)))
        (hel-test-press! "C-f")
        (should (= (window-start) start))
        (should (equal (hel-test-render) initial))
        (hel-test-press! "C-b")
        (should (= (window-start) start))
        (should (equal (hel-test-render) initial))))))

(ert-deftest hel-behaviour-scroll-eye-level-with-horizontal-scroll ()
  "Repositioning a line preserves point and horizontal scrolling."
  (skip-unless (not noninteractive))
  (-each '(0 60)
    (lambda (column)
      (-each '(2 15)
        (lambda (row)
          (hel-test-with 'text-mode "|"
            (insert (apply #'concat
                           (make-list 300 (concat (make-string 200 ?x) "\n"))))
            (goto-char (point-min))
            (setq-local truncate-lines t
                        auto-hscroll-mode nil)
            (forward-line 149)
            (set-window-start nil (point))
            (forward-line row)
            (move-to-column column)
            (set-window-hscroll nil 40)
            (hel-test-redisplay)
            (let ((initial (point)))
              (hel-test-run #'hel-scroll-line-to-eye-level)
              (hel-test-redisplay)
              (should (= (point) initial))
              (should (= (window-hscroll) 40))
              (should (= (cadr (pos-visible-in-window-p (point) nil t))
                         (/ (window-body-height nil t) 5))))))))))

(ert-deftest hel-behaviour-scroll-half-page-count ()
  "A count of `C-d' sets the number of lines for this and later scrolls."
  (hel-test-with 'text-mode (concat "|" (hel-test--long-text))
    (unwind-protect
        (progn
          (hel-test-press! "3 C-d")
          (should (= (hel-test--top-line) 4))
          (hel-test-press! "C-d")
          (should (= (hel-test--top-line) 7))
          (hel-test-press! "C-u")
          (should (= (hel-test--top-line) 4)))
      ;; The count 0 goes back to half a window.
      (hel-test-press! "0 C-d"))
    (should (= (hel-test--top-line) (+ 4 (/ (window-body-height) 2))))))

(ert-deftest hel-behaviour-scroll-line ()
  "`C-e' and `C-y' scroll by one line or by a count of lines."
  (hel-test-with 'text-mode (concat "|" (hel-test--long-text))
    (hel-test-press! "C-e")
    (should (= (hel-test--top-line) 2))
    (hel-test-press! "5 C-e")
    (should (= (hel-test--top-line) 7))
    (hel-test-press! "2 C-y")
    (should (= (hel-test--top-line) 5))))

(ert-deftest hel-behaviour-scroll-cursor-line-to-window-edges ()
  "`zt', `zz' and `zb' put the line of the cursor at a place in the window."
  (hel-test-with 'text-mode (concat (hel-test--long-text) "|")
    (goto-char (point-min))
    (forward-line 149)
    (hel-test-press! "zt")
    (should (= (hel-test--top-line) 150))
    (hel-test-press! "zb")
    (should (< (hel-test--top-line) 150))
    (should (<= 150 (+ (hel-test--top-line) (window-body-height))))))

(ert-deftest hel-behaviour-scroll-keeps-the-buffer ()
  "Scrolling at the ends of the buffer changes nothing and signals nothing."
  (hel-test-with 'text-mode "|a\nb\n"
    (hel-test-press! "C-b")
    (should (= (hel-test--top-line) 1))
    (should (equal (buffer-string) "a\nb\n"))))

;;; Windows and buffers

(ert-deftest hel-behaviour-window-split-and-close ()
  "`C-w s', `C-w v', `C-w c', `C-w o' and `C-w w' manage windows."
  (hel-test-with 'text-mode "fo|o"
    (should (= (count-windows) 1))
    (hel-test-press! "C-w s")
    (should (= (count-windows) 2))
    (hel-test-press! "C-w v")
    (should (= (count-windows) 3))
    (let ((window (selected-window)))
      (hel-test-press! "C-w w")
      (should-not (eq (selected-window) window)))
    (hel-test-press! "C-w c")
    (should (= (count-windows) 2))
    (hel-test-press! "C-w o")
    (should (= (count-windows) 1))
    (should (equal (hel-test-render) "fo|o"))))

(ert-deftest hel-behaviour-window-move-by-direction ()
  "`C-w j', `C-w k', `C-w h' and `C-w l' go to the window in that direction."
  (hel-test-with 'text-mode "fo|o"
    (hel-test-press! "C-w s")
    (let ((bottom (selected-window)))
      (hel-test-press! "C-w k")
      (should-not (eq (selected-window) bottom))
      (hel-test-press! "C-w j")
      (should (eq (selected-window) bottom)))
    (hel-test-press! "C-w o C-w v")
    (let ((right (selected-window)))
      (hel-test-press! "C-w h")
      (should-not (eq (selected-window) right))
      (hel-test-press! "C-w l")
      (should (eq (selected-window) right)))))

(ert-deftest hel-behaviour-window-second-prefix ()
  "`C-c w' is a second prefix for window keys."
  (hel-test-with 'text-mode "fo|o"
    (hel-test-press! "C-c w s")
    (should (= (count-windows) 2))
    (hel-test-press! "C-c w C-o")
    (should (= (count-windows) 1))))

(ert-deftest hel-behaviour-window-move ()
  "`C-w J' moves the window, and the number of windows stays."
  (hel-test-with 'text-mode "fo|o"
    (hel-test-press! "C-w v")
    (let ((window-buffer (window-buffer)))
      (hel-test-press! "C-w J")
      (should (= (count-windows) 2))
      (should (eq (window-buffer) window-buffer)))))

(ert-deftest hel-behaviour-window-kill-buffer ()
  "`C-w d' kills the buffer of the window."
  (let ((other (generate-new-buffer "*hel-test-other*")))
    (hel-test-with 'text-mode "fo|o"
      (with-current-buffer other (text-mode))
      (switch-to-buffer other)
      (hel-test-press! "C-w d")
      (should-not (buffer-live-p other)))))

(ert-deftest hel-behaviour-window-kill-buffer-and-window ()
  "`C-w q' kills the buffer of the window, and closes the window."
  (let ((other (generate-new-buffer "*hel-test-other*")))
    (hel-test-with 'text-mode "fo|o"
      (hel-test-press! "C-w s")
      (with-current-buffer other (text-mode))
      (switch-to-buffer other)
      (hel-test-press! "C-w q")
      (should-not (buffer-live-p other))
      (should (= (count-windows) 1)))))

(ert-deftest hel-behaviour-window-scratch ()
  "`C-w x' shows the scratch buffer."
  (hel-test-with 'text-mode "fo|o"
    (hel-test-press! "C-w x")
    (should (equal (buffer-name) "*scratch*"))))

(ert-deftest hel-behaviour-buffer-switch ()
  "`] b' and `[ b' switch to the next and the previous buffer."
  (let ((other (generate-new-buffer "*hel-test-other*")))
    (unwind-protect
        (hel-test-with 'text-mode "fo|o"
          (let ((first (current-buffer)))
            (with-current-buffer other (text-mode))
            (switch-to-buffer other)
            (hel-test-press! "[b")
            (should-not (eq (current-buffer) other))
            (switch-to-buffer first)))
      (kill-buffer other))))

(ert-deftest hel-behaviour-buffer-save ()
  "`zx' and `ZZ' save the buffer."
  (let ((file (make-temp-file "hel-test-save")))
    (unwind-protect
        (hel-test-with 'text-mode "fo|o"
          (dolist (keys '("zx" "ZZ"))
            (setq buffer-file-name file)
            (set-buffer-modified-p t)
            (hel-test-press! keys)
            (should-not (buffer-modified-p))
            (should (equal (with-temp-buffer
                             (insert-file-contents file)
                             (buffer-string))
                           "foo\n")))
          (setq buffer-file-name nil))
      (delete-file file))))

;;; Narrowing

(ert-deftest hel-behaviour-narrow-and-widen ()
  "`zn' narrows to the selection in a new indirect buffer, and `zw' goes back."
  (hel-test-with 'text-mode "foo ^bar| baz"
    (let ((base (current-buffer)))
      (hel-test-press! "zn")
      (should-not (eq (current-buffer) base))
      (should (eq (buffer-base-buffer) base))
      (should (equal (buffer-substring-no-properties (point-min) (point-max)) "bar"))
      (hel-test-press! "zw")
      (should (eq (current-buffer) base))
      (should (equal (buffer-string) "foo bar baz")))))

(hel-test-table narrow
  ("foo| bar" "zn" "foo| bar")
  ("f^o|o bar" "zn" "f|oo bar")
  ("foo| bar" "zw" "foo| bar" :error "narrowed"))

;;; Emacs state

(define-derived-mode hel-test-special-mode special-mode "Hel-Test"
  "A major mode like the modes of help, list and error buffers.")

(ert-deftest hel-behaviour-emacs-state-in-special-mode ()
  "A mode in which letters do not insert themselves starts in Emacs state."
  (hel-test-with 'hel-test-special-mode "fo|o"
    (should (eq (hel-test-state) 'emacs))))

(ert-deftest hel-behaviour-emacs-state-switch-with-i ()
  "`i' in Emacs state goes to Normal state, and `zx' and `Esc' go back."
  (dolist (keys '("zx" "<escape>"))
    (hel-test-with 'hel-test-special-mode "fo|o"
      (hel-test-press! "i")
      (should (eq (hel-test-state) 'normal))
      (hel-test-press! "w")
      (should (equal (hel-test-render) "fo|o"))
      (hel-test-press! keys)
      (should (eq (hel-test-state) 'emacs))
      (should-not (use-region-p)))))

(ert-deftest hel-behaviour-emacs-state-keys ()
  "Window keys and scrolling also work in Emacs state."
  (hel-test-with 'hel-test-special-mode (concat "|" (hel-test--long-text))
    (hel-test-press! "C-w s")
    (should (= (count-windows) 2))
    (hel-test-press! "C-w o")
    (should (= (count-windows) 1))
    (hel-test-press! "C-f")
    (should (> (hel-test--top-line) 1))))

(ert-deftest hel-behaviour-state-after-major-mode-change ()
  "The state follows the major mode of the buffer."
  (hel-test-with 'text-mode "fo|o"
    (should (eq (hel-test-state) 'normal))
    (hel-test-special-mode)
    (should (eq (hel-test-state) 'emacs))
    (let ((inhibit-read-only t))
      (emacs-lisp-mode))
    (should (eq (hel-test-state) 'normal))))

(ert-deftest hel-behaviour-major-mode-change-reinitializes-local-setup ()
  "Section Mode lifecycle: changing major mode releases and rebuilds setup."
  (-each '(text-mode emacs-lisp-mode)
    (lambda (mode)
      (hel-test-with 'text-mode "|(abc) def"
        (let ((table hel--cursors-table)
              (cursor (hel-test-add-secondary-cursor 7)))
          ;; Initializing an enabled buffer must not replace its resources.
          (hel--initialize)
          (should (eq table hel--cursors-table))
          (let ((point-overlay (overlay-get cursor 'point))
                (mark-overlay (overlay-get cursor 'mark)))
            (funcall mode)
            (should hel-local-mode)
            (should-not (eq table hel--cursors-table))
            (should-not (overlay-buffer cursor))
            (should-not (overlay-buffer point-overlay))
            (should-not (overlay-buffer mark-overlay))
            (should-not (hel-any-secondary-cursors-p))
            (should-not hel-multiple-cursors-mode))
          (should (local-variable-p 'show-paren-data-function))
          (should (eq show-paren-data-function #'hel--show-paren-data))
          (-each '((change-major-mode-hook . hel--disable-before-major-mode-change)
                   (pre-command-hook . hel--pre-command-hook)
                   (post-command-hook . hel--post-command-hook)
                   (prefix-command-preserve-state-hook . hel--preserve-prefix-map)
                   (after-revert-hook . hel-disable-multiple-cursors-mode)
                   (input-method-activate-hook . hel-activate-input-method)
                   (input-method-deactivate-hook . hel-deactivate-input-method))
            (-lambda ((hook . function))
              (should (memq function (symbol-value hook)))))
          (hel-local-mode -1)
          (should-not (memq #'hel--disable-before-major-mode-change
                            change-major-mode-hook)))))))

(ert-deftest hel-behaviour-major-mode-change-preserves-input-method ()
  "Section Mode lifecycle: teardown restores the input method before setup."
  (hel-test-with 'text-mode "|abc"
    (activate-input-method "latin-postfix")
    (should (equal hel-input-method "latin-postfix"))
    (should-not current-input-method)
    (emacs-lisp-mode)
    (should (equal hel-input-method "latin-postfix"))
    (should-not current-input-method)
    (hel-insert-state 1)
    (should (equal current-input-method "latin-postfix"))))

(ert-deftest hel-behaviour-major-mode-change-discards-insert-recording ()
  "Section Mode lifecycle: teardown releases an interrupted Insert recording."
  (hel-test-with 'text-mode "|abc"
    (hel-test-press! "i")
    (let ((begin (hel--repeat-insert-session-begin hel--repeat-insert-session))
          (end (hel--repeat-insert-session-end hel--repeat-insert-session)))
      (emacs-lisp-mode)
      (should (eq (hel-test-state) 'normal))
      (should-not hel--repeat-insert-session)
      (should-not (marker-buffer begin))
      (should-not (marker-buffer end)))))

(ert-deftest hel-behaviour-major-mode-change-disables-local-only-mode ()
  "Section Mode lifecycle: local-only activation ends at a major-mode change."
  (unwind-protect
      (progn
        (hel-mode -1)
        (hel-test-with 'text-mode "|abc def"
          (hel-local-mode 1)
          (let ((cursor (hel-test-add-secondary-cursor 5)))
            (emacs-lisp-mode)
            (should-not hel-local-mode)
            (should-not hel-state)
            (should-not (overlay-buffer cursor))
            (should-not (memq #'hel--pre-command-hook pre-command-hook))
            (should-not (memq #'hel--post-command-hook post-command-hook))
            (should-not (local-variable-p 'show-paren-data-function)))))
    (hel-mode 1)))

;;; Counts and the universal argument

(hel-test-table count
  ("|aa b c d e f" "M-uw" "^aa b c d |e f")
  ("|abcdef" "M-ul" "abcd|ef")
  ("|abcdefghijkl" "12l" "abcdefghijkl|")
  ;; `d' and `D' act on the selection and take no count.
  ("|abc" "2D" "|bc")
  ("ab|c" "2d" "ab|")
  ("|a\nb\nc\nd\n" "2j" "a\nb\n|c\nd\n")
  ("a\nb\nc\n|d\n" "2k" "a\n|b\nc\nd\n")
  ("|a b a b a" "/a RET 2n" "a b a b |a")
  ("|a\nb\nc\nd\n" "2C" "¦a\n¦b\n|c\nd\n")
  ("|aa b" "1w" "^aa |b")
  ;; Brackets take no count.
  ("(a) (b|) (c)" "2mi(" "(a) (|b) (c)")
  ;; A negative count reverses a character or a line motion.
  ("foo |bar" "-l" "foo| bar")
  ("foo |bar" "-h" "foo b|ar")
  ("a\n|b" "-j" "|a\nb")
  ("|a\nb" "-k" "a\n|b"))

;;; An empty buffer

(hel-test-table empty-buffer
  ("|" "w" "|")
  ("|" "b" "|")
  ("|" "e" "|")
  ("|" "x" "|")
  ("|" "%" "|")
  ("|" "miw" "|" :error "No word here")
  ("|" "mip" "|" :error "No paragraph here")
  ("|" "mm" "|")
  ("|" "gg" "|")
  ("|" "G" "|")
  ("|" "d" "|")
  ("|" "D" "|")
  ("|" "p" "|" :error "Kill ring is empty")
  ("|" "i" "|" :state insert)
  ("|" "o" "\n|" :state insert))

;;; The end of the buffer

(hel-test-table buffer-end
  ;; The selection is empty at the end of the buffer, so the case commands
  ;; change nothing there.  After `h' they change the last character.
  ("foo|" "~" "foo|")
  ("foo|" "gU" "foo|")
  ("foo|" "`" "foo|")
  ("foo|" "h~" "fo|O"))

;;; Read-only buffers

(ert-deftest hel-behaviour-read-only-rejects-edits ()
  "An edit key in a read-only buffer fails and changes nothing."
  (dolist (keys '("d" "D" "c" "i" "a" "o" "O" "p" "~" "gU"))
    (hel-test-with 'text-mode "fo|o"
      (setq buffer-read-only t)
      (kill-new "x")
      (should (string-match-p "read-only" (hel-test-press keys)))
      (should (equal (hel-test-render) "fo|o"))
      (should (eq (hel-test-state) 'normal)))))

(ert-deftest hel-behaviour-read-only-allows-motions ()
  "Motions, selections and copy work in a read-only buffer."
  (hel-test-with 'text-mode "|foo bar\nbaz\n"
    (setq buffer-read-only t)
    (hel-test-expect "w" "^foo |bar\nbaz\n")
    (hel-test-expect "y" "^foo |bar\nbaz\n")
    (should (equal (car kill-ring) "foo "))
    (hel-test-expect "x" "|foo bar\n^baz\n")
    (hel-test-expect "%" "|foo bar\nbaz\n^")))

;;; Keys without a binding

(ert-deftest hel-behaviour-unbound-keys-do-not-insert ()
  "Letters without a binding in Normal state do not insert text."
  (dolist (keys '("q" "Q" "H" "L" "M" "V" "Y"))
    (hel-test-with 'text-mode "fo|o"
      (hel-test-press keys)
      (should (equal (hel-test-render) "fo|o"))
      (should (eq (hel-test-state) 'normal)))))

;;; The law of the selection
;;
;; A bare cursor is a selection of one character, and the user cannot tell
;; it from an active region over the same character.  So each key below
;; must give one result on the three stored forms of one character: the
;; same text, selections, state, kill ring and search.  The empty line is
;; the exception: there an active region is the line selection, which the
;; user sees, so its two forms must agree with each other, and not with
;; the bare cursor.

(defun hel-behaviour--forms (template)
  "Return the three stored forms of one character in TEMPLATE.
TEMPLATE marks the cursor character with # before it."
  (let* ((i (string-search "#" template))
         (before (substring template 0 i))
         (char (substring template (1+ i) (+ i 2)))
         (after (substring template (+ i 2))))
    (list (concat before "|" char after)
          (concat before "^" char "|" after)
          (concat before "|" char "^" after))))

(defun hel-behaviour--observe (failure)
  "Return what the user sees after the keys, and their FAILURE."
  (list :text (buffer-string)
        :selections (-map #'cdr (hel-selections))
        :state (hel-test-state)
        :kill (car kill-ring)
        :search (and hel-search--session t)
        :failure (car-safe failure)))

(defun hel-behaviour--search (regexp)
  "Search REGEXP with `/', then give the selection back its stored form."
  (let ((point (point))
        (mark (mark t))
        (active (region-active-p)))
    (hel-test-press! (concat "/" regexp " RET"))
    (goto-char point)
    (if active
        (progn (set-mark mark) (activate-mark))
      (deactivate-mark))))

(defmacro hel-behaviour-law (name template keys &optional before)
  "Define a test that KEYS give one result on the three forms of TEMPLATE.
BEFORE is a function that runs before the keys."
  `(ert-deftest ,(intern (format "hel-behaviour-law-%s" name)) ()
     ,(format "%s on the three forms of one character in %S." keys template)
     (-let [(bare forward backward)
            (-map (lambda (input)
                    (hel-test-with 'text-mode input
                      (setq kill-ring (list "KILL")
                            kill-ring-yank-pointer kill-ring)
                      (when ,before (funcall ,before))
                      (hel-behaviour--observe (hel-test-press ,keys))))
                  (hel-behaviour--forms ,template))]
       (should (equal forward bare))
       (should (equal backward bare)))))

(defun hel-behaviour--search-o ()
  (hel-behaviour--search "o"))

(hel-behaviour-law d "fo#o bar" "d")
(hel-behaviour-law D "fo#o bar" "D")
(hel-behaviour-law d-at-start "#foo" "d")
(hel-behaviour-law c "fo#o bar" "c")
(hel-behaviour-law c-typed "fo#o bar" "cx<escape>")
(hel-behaviour-law i-typed "fo#o bar" "ix<escape>")
(hel-behaviour-law i-nothing-typed "fo#o bar" "i<escape>")
(hel-behaviour-law a-typed "fo#o bar" "ax<escape>")
(hel-behaviour-law a-nothing-typed "fo#o bar" "a<escape>")
(hel-behaviour-law y "fo#o bar" "y")
(hel-behaviour-law star "fo#o bar foo" "*n")
(hel-behaviour-law meta-star "fo#o bar foo" "M-*n")
(hel-behaviour-law f "#foo boo" "f o")
(hel-behaviour-law t "#foo boo" "t o")
(hel-behaviour-law F "foo bo#o" "F f")
(hel-behaviour-law T "foo bo#o" "T f")
(hel-behaviour-law f-head "#aoo bar" "f a")
(hel-behaviour-law semicolon "fo#o boo" ";" #'hel-behaviour--search-o)
(hel-behaviour-law meta-semicolon "fo#o bar" "M-; v l")
(hel-behaviour-law underscore "foo# bar" "_")
(hel-behaviour-law surround "foo# bar" "ms)")
(hel-behaviour-law mark-inner-pair "a #(foo) b" "mi(")
(hel-behaviour-law mark-outer-pair "a #(foo) b" "ma(")
(hel-behaviour-law rotate "f#oo\nbar" "C M-)")
(hel-behaviour-law select-in "f#oo\nbar" "s")
(hel-behaviour-law paste-on-newline "foo#\nbar" "p")
(hel-behaviour-law paste-before "fo#o bar" "P")
(hel-behaviour-law paste-after "fo#o bar" "p")
(hel-behaviour-law replace "fo#o bar" "R")
(hel-behaviour-law merge "f#oo\nbar\nbaz" "C C M--")
(hel-behaviour-law search-next "fo#o oo" "n" #'hel-behaviour--search-o)
(hel-behaviour-law search-previous "foo o#o" "N" #'hel-behaviour--search-o)
(hel-behaviour-law extend "fo#o bar" "v l l")
(hel-behaviour-law extend-back "fo#o bar" "v h h")
(hel-behaviour-law right "fo#o bar" "l")
(hel-behaviour-law left "fo#o bar" "h")
(hel-behaviour-law down "fo#o\nbar" "j")
(hel-behaviour-law word "fo#o bar baz" "w")
(hel-behaviour-law line "fo#o\nbar" "x")
(hel-behaviour-law replace-char "fo#o bar" "r z")
(hel-behaviour-law case "fo#o bar" "~")
(hel-behaviour-law join "fo#o\nbar" "J")
(hel-behaviour-law next-line-extend "a\nb#\nc\nd\n" "v j")
(hel-behaviour-law previous-line-extend "a\nb\nc#\nd\n" "v k")

(ert-deftest hel-behaviour-law-of-the-line-selection ()
  "Each key gives one result on the two forms of a selected empty line.
The forms are the active regions over the newline, with point before it
and after it.  The second buffer has lines on both sides that a count
can reach."
  (dolist (forms '(("a\n|\n^b\n" "a\n^\n|b\n")
                   ("a\nb\n|\n^c\nd\ne\n" "a\nb\n^\n|c\nd\ne\n")))
    (dolist (keys '("p" "P" "R" "x" "X" "ms(" "c<escape>" "o<escape>"
                    "O<escape>" "d" "y" "] SPC" "[ SPC" ">" "<" "J" "v j"
                    "v k" "v w" "v b" "v e" "u" "2x" "2X" "x X"))
      (-let [(backward forward)
             (-map (lambda (input)
                     (hel-test-with 'text-mode input
                       (setq kill-ring (list "KILL")
                             kill-ring-yank-pointer kill-ring)
                       (hel-behaviour--observe (hel-test-press keys))))
                   forms)]
        (should (equal (list forms keys forward)
                       (list forms keys backward)))))))
(hel-behaviour-law join-on-newline "foo#\nbar" "J")
(hel-behaviour-law indent-on-newline "foo#\nbar" ">")
(hel-behaviour-law dedent-on-newline "  foo#\nbar" "<")
(hel-behaviour-law dedent-twice "  f#oo\nbar" "2<")
(hel-behaviour-law open-below "fo#o\nbar" "o<escape>")
(hel-behaviour-law undo "fo#o bar" "d u")
(hel-behaviour-law copy-cursor "f#oo\nbar" "C")

;; The line of a selection ends at the line of its last character, so
;; a newline at the end of a selection does not take the next line in.
(hel-test-table lines-of-selection
  ("f^oo\n|bar" "x" "|foo\n^bar")
  ("  f^oo\n|bar" ">" "   f^oo\n|bar")
  ("  f^oo\n|bar" "J" "  f^oo| bar")
  ("  foo|\nbar" "2<" "foo|\nbar"))

(ert-deftest hel-behaviour-law-semicolon-stops-search ()
  "`;' on one character stops the search; on a longer one it collapses."
  (dolist (input '("fo|o boo" "fo^o| boo" "fo|o^ boo"))
    (hel-test-with 'text-mode input
      (hel-behaviour--search "o")
      (hel-test-press! ";")
      (should-not hel-search--session)))
  (hel-test-with 'text-mode "^foo| boo"
    (hel-behaviour--search "o")
    (hel-test-press! ";")
    (should hel-search--session)
    (should (equal (hel-selection) '((3 . 4) nil)))))

(ert-deftest hel-behaviour-law-default-direction ()
  "One character gives the new selection the default direction: forward."
  (dolist (input '("fo|o oo" "fo^o| oo" "fo|o^ oo"))
    (hel-test-with 'text-mode input
      (hel-behaviour--search "oo")
      (hel-test-press! "n")
      (should (equal (hel-selection) '((5 . 7) 1)))))
  (dolist (input '("fo|o bar" "fo^o| bar" "fo|o^ bar"))
    (hel-test-with 'text-mode input
      (setq kill-ring (list "XY") kill-ring-yank-pointer kill-ring)
      (hel-test-press! "R")
      (should (equal (hel-selection) '((3 . 5) 1))))))

;;; hel-behaviour-tests.el ends here
