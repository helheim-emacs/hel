;;; hel-query-tests.el --- Tests of tree-sitter queries -*- lexical-binding: t -*-
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;;; Commentary:
;;
;; Query loading, captures, shadowing, language patterns, and fallback when
;; a query file is broken.
;;
;;; Code:

(require 'hel-test-helpers
         (expand-file-name "hel-test-helpers"
                           (file-name-directory (or load-file-name buffer-file-name))))

;;; Query files

(ert-deftest hel-treesit-query-patterns ()
  (should (equal (hel-treesit--query-patterns
                  "; comment\n(a) @x\n\n((b)\n (#match? @y \"(\"))\n(c)+\n @z\n")
                 '("(a) @x" "((b)\n (#match? @y \"(\"))" "(c)+\n @z"))))

(defmacro hel-query-tests--with-query-file (text &rest body)
  "Run BODY with a queries directory whose Python file holds TEXT."
  (declare (indent 1))
  `(progn
     (skip-unless (treesit-language-available-p 'python))
     (let* ((dir (make-temp-file "hel-queries" t))
            (hel-test-queries-directory (file-name-as-directory dir))
            (hel-test--query-cache (make-hash-table :test #'eq))
            (inhibit-message t))
       (unwind-protect
           (progn
             (make-directory (expand-file-name "python" dir))
             (with-temp-file (expand-file-name "python/textobjects.scm" dir)
               (insert ,text))
             ,@body)
         (delete-directory dir t)))))

(ert-deftest hel-treesit-broken-pattern ()
  "A query file with a broken pattern keeps its other patterns."
  (hel-query-tests--with-query-file
      "(no_such_node) @function\n(function_definition) @function\n"
    (hel-test-with #'python-ts-mode (hel-test-mark "def f():\n    return 1\n" "return")
      (skip-unless (hel-treesit-text-objects-p (point)))
      (hel-mark-around-function 1)
      (should (equal (string-trim-left
                      (car (split-string (hel-test-selection) "\n")))
                     "def f():")))))

(ert-deftest hel-query-broken-pattern ()
  "A query file with one broken pattern still yields the objects of
its other pattern (section Query files and grammar versions)."
  (hel-test-need-queries 'python)
  (hel-query-tests--with-query-file
      (concat "(no_such_node_type) @argument\n\n"
              "(argument_list\n"
              "  (_) @argument)\n")
    (hel-test-with #'python-ts-mode "f(|a, b)\n"
      (hel-test-run #'hel-mark-argument)
      (should (equal (hel-test-render) "f(|a, b)\n")))))

(ert-deftest hel-query-unbalanced ()
  "A query file with unbalanced brackets gives no query and signals
no error, and mif then selects the function through
`hel-function-motion', and mia selects the argument through the syntax
table."
  (hel-test-need-queries 'python)
  (hel-query-tests--with-query-file "(function_definition\n  body: (block\n"
    (hel-test-with #'python-ts-mode "def f(a, b):\n    return |1\n"
      (hel-test-run #'hel-mark-function)
      (should (equal (hel-test-render) "|def f(a, b):\n    return 1\n^")))
    (hel-test-with #'python-ts-mode "def f(|a, b):\n    return 1\n"
      (hel-test-run #'hel-mark-argument)
      (should (equal (hel-test-selection) "a")))))

;;; The things of a match

(defun hel-query-tests--capture-types (name)
  "Return the node types of each THING in the buffer, one list per thing."
  (->> (hel-treesit--capture-things name (point-min) (point-max))
       (-map (lambda (thing)
               (->> (hel-treesit--thing-nodes thing)
                    (-map #'treesit-node-type))))))

(ert-deftest hel-treesit-node-hash-test ()
  "Two lookups of the same node find the same key of a `hel-treesit-node'
table, and another node does not."
  (hel-test-with #'python-ts-mode "|def f(a, b):\n    return a\n"
    (let ((table (make-hash-table :test 'hel-treesit-node)))
      (puthash (treesit-node-at 7) 'a table)
      (should (eq 'a (gethash (treesit-node-at 7) table)))
      (should (null (gethash (treesit-node-at 10) table))))))

(ert-deftest hel-treesit-common-ancestor-laws ()
  "The common ancestor is idempotent, commutative and associative, and nil
stands above the root."
  (hel-test-with #'python-ts-mode "|def f(a, b):\n    return a\n"
    (let* ((a (treesit-node-at 7))
           (b (treesit-node-at 10))
           (return (treesit-node-parent (treesit-node-at 25)))
           (root (treesit-buffer-root-node)))
      (cl-flet ((ancestor (x y) (hel-treesit--common-ancestor x y)))
        (should (treesit-node-eq (ancestor a a) a))
        (should (treesit-node-eq (ancestor a b) (ancestor b a)))
        (should (equal (treesit-node-type (ancestor a b)) "parameters"))
        (should (treesit-node-eq (ancestor (ancestor a b) return)
                                 (ancestor a (ancestor b return))))
        (should (equal (treesit-node-type (ancestor a return))
                       "function_definition"))
        (should (treesit-node-eq (ancestor a root) root))
        (should (null (ancestor a nil)))
        (should (null (ancestor nil a)))))))

(ert-deftest hel-treesit-shadowed-node-not-largest ()
  "A match is shadowed through any of its nodes, not only its largest one."
  (hel-test-need-queries 'python)
  (hel-query-tests--with-query-file
      (concat "((comment) @function . (function_definition) @function)\n"
              "(module (function_definition) @_shadowed) @function\n")
    (hel-test-with #'python-ts-mode
        "|# A comment that is longer than the function after it.\ndef f(): pass\n"
      (should (equal (hel-query-tests--capture-types 'function) '(("module")))))))

(ert-deftest hel-treesit-shadowed-nodes-all-count ()
  "A pattern that marks two nodes as shadowed drops the matches of both."
  (hel-test-need-queries 'python)
  (hel-query-tests--with-query-file
      (concat "(function_definition) @function\n"
              "(module (function_definition) @_shadowed\n"
              "        .\n"
              "        (function_definition) @_shadowed) @function\n")
    (hel-test-with #'python-ts-mode "|def f(): pass\ndef g(): pass\n"
      (should (equal (hel-query-tests--capture-types 'function) '(("module")))))))

(ert-deftest hel-treesit-parent-of-several-nodes ()
  "The parent of a thing is the nearest node above all of its nodes: the
parent of siblings, and the parent of the outer node when the nodes nest."
  (hel-test-need-queries 'python)
  (hel-query-tests--with-query-file
      (concat "((comment) @function . (function_definition) @function)\n"
              "(class_definition\n"
              "  body: (block (function_definition name: (identifier) @function)\n"
              "               @function))\n")
    (hel-test-with #'python-ts-mode
        "|# f\ndef f(): pass\nclass C:\n    def m(self): pass\n"
      (let ((producer 'hel-treesit-query))
        (should (equal (->> (hel-treesit--capture-things 'function
                                                         (point-min) (point-max))
                            (-map (lambda (thing)
                                    (treesit-node-type
                                     (hel-thing-parent
                                      'function producer thing)))))
                       '("module" "block")))))))

(ert-deftest hel-treesit-unbalanced-query-file ()
  "A query file that cannot be split gives no query and no error, and the
function object comes from `hel-function'."
  (hel-query-tests--with-query-file
      "(function_definition) @function\n(class_definition\n"
    (hel-test-with #'python-ts-mode (hel-test-mark "def f():\n    return 1\n" "return")
      (should-not (hel-treesit-text-objects-p (point)))
      (hel-mark-function 1)
      (should (equal (hel-test-selection)
                     "def f():\n    return 1\n")))))

;;; The patterns of each language

(defun hel-query-tests--object-text (language text needle object)
  "Return the text of the innermost OBJECT at NEEDLE in TEXT, or nil.
TEXT is parsed as LANGUAGE, with the queries of the repository."
  (hel-test-with #'fundamental-mode (hel-test-mark text needle)
    (treesit-parser-create language)
    (let ((pos (point)))
      (-some->> (hel-treesit--capture-things (intern object)
                                             (point-min) (point-max))
        (-filter (lambda (o)
                   (<= (hel-thing-begin o) pos (hel-thing-end o))))
        (-min-by (-on #'> (-compose #'hel-range-length
                                    #'hel-thing-bounds)))
        (funcall (lambda (o)
                   (string-trim
                    (buffer-substring-no-properties (hel-thing-begin o)
                                                    (hel-thing-end o)))))))))

(defmacro hel-query-tests--objects-should (language &rest cases)
  "Check CASES of (TEXT NEEDLE OBJECT EXPECTED) in LANGUAGE.
Skip the test when LANGUAGE has no grammar or Emacs has no GROUPED
captures."
  (declare (indent 1))
  `(progn
     (skip-unless (and (<= 31 emacs-major-version)
                       (treesit-language-available-p ',language)))
     ,@(mapcar (pcase-lambda (`(,text ,needle ,object ,expected))
                 `(should (equal (hel-query-tests--object-text
                                  ',language ,text ,needle ,object)
                                 ,expected)))
               cases)))

(ert-deftest hel-language-patterns-elixir ()
  "The Elixir patterns, whose regexes use alternation, find objects."
  (hel-query-tests--objects-should elixir
    ("defmodule M do\n  def f() do\n    1\n  end\nend\n" "f()" "function"
     "def f() do\n    1\n  end")
    ("defmodule M do\n  def f() do\n    1\n  end\nend\n" "M " "class"
     "defmodule M do\n  def f() do\n    1\n  end\nend")))

(ert-deftest hel-language-patterns-javascript ()
  (hel-query-tests--objects-should javascript
    ("export function f() {}\n" "f(" "function" "export function f() {}")
    ("export default class { m() {} }\n" "m(" "class"
     "export default class { m() {} }")
    ("const h = () => 1;\n" "=>" "function" "const h = () => 1;")
    ("export const e = () => 1;\n" "=>" "function" "export const e = () => 1;")
    ("foo(() => 1);\n" "=>" "function" "() => 1")))

(ert-deftest hel-language-patterns-typescript ()
  (hel-query-tests--objects-should typescript
    ("export abstract class A { }\n" "A " "class" "export abstract class A { }")
    ("export interface I { x: number }\n" "I " "class"
     "export interface I { x: number }")
    ("declare function d(): void;\n" "d(" "function"
     "declare function d(): void;")))

(ert-deftest hel-language-patterns-rust ()
  (hel-query-tests--objects-should rust
    ("#[derive(Debug)]\npub struct S { x: i32 }\n" "S " "class"
     "#[derive(Debug)]\npub struct S { x: i32 }")
    ("struct P { x: i32 }\n" "P " "class" "struct P { x: i32 }")))

(ert-deftest hel-language-patterns-c ()
  (hel-query-tests--objects-should c
    ("struct S { int x; };\n" "S " "class" "struct S { int x; };")
    ("typedef struct S { int x; } S;\n" "S {" "class"
     "typedef struct S { int x; } S;")
    ("struct F;\n" "F;" "class" "struct F;")
    ("void f() { struct stat b; }\n" "stat" "class" nil)))

(ert-deftest hel-language-patterns-cpp ()
  "C++ reads Hel's C patterns through its inheritance, and its own."
  (hel-query-tests--objects-should cpp
    ("struct P { int y; };\n" "P " "class" "struct P { int y; };")
    ("class C { int x; };\n" "C " "class" "class C { int x; };")
    ("template <typename T>\nclass D { T x; };\n" "D " "class"
     "template <typename T>\nclass D { T x; };")
    ("class F;\n" "F;" "class" "class F;")
    ("template <typename T>\nclass G;\n" "G;" "class"
     "template <typename T>\nclass G;")
    ("class H {\n  class I;\n};\n" "I;" "class" "class I;")
    ("void f() { class A *p; }\n" "A " "class" nil)
    ("template <typename T>\nT f(T x) { return x; }\n" "f(" "function"
     "template <typename T>\nT f(T x) { return x; }")))

(ert-deftest hel-language-patterns-ruby ()
  (hel-query-tests--objects-should ruby
    ("class K\n  private def m\n    1\n  end\nend\n" "m\n" "function"
     "private def m\n    1\n  end")))

(ert-deftest hel-language-patterns-entries ()
  "An entry is an element, a key with its value, or a field."
  (hel-query-tests--objects-should json
    ("{\"a\": 1, \"b\": [2, 3]}\n" "\"b\"" "entry" "\"b\": [2, 3]")
    ("{\"a\": 1, \"b\": [2, 3]}\n" "3" "entry" "3"))
  (hel-query-tests--objects-should rust
    ("struct S { x: i32, y: i32 }\n" "y:" "entry" "y: i32")
    ("let v = vec![1, 2];\n" "2]" "entry" "2"))
  (hel-query-tests--objects-should javascript
    ("const o = {a: 1, b: 2};\n" "b:" "entry" "b: 2")))

;;; hel-query-tests.el ends here
