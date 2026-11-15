;;; voxmacs-code-test.el --- Code in the language at point -*- lexical-binding: t -*-

(require 'voxmacs-test-helpers)
(require 'org)

(defun voxmacs-test--code (mode before &rest commands)
  "Buffer text in MODE after saying COMMANDS in BEFORE, with point shown
as | in both, at the end when BEFORE has none."
  (voxmacs-test-with-buffer (string-replace "|" "" before) nil
    (delay-mode-hooks (funcall mode))
    (goto-char (if (string-search "|" before) (1+ (string-search "|" before)) (point-max)))
    (apply #'voxmacs-test-from-timer commands)
    (insert "|")
    (buffer-string)))

(ert-deftest voxmacs-code-python ()
  (should (equal (voxmacs-test--code #'python-mode "x" "math plus") "x + |"))
  (should (equal (voxmacs-test--code #'python-mode "x " "math times equals") "x *= |"))
  (should (equal (voxmacs-test--code #'python-mode "if x" "is not none") "if x is not None|"))
  (should (equal (voxmacs-test--code #'python-mode "f = " "math lambda") "f = lambda |: "))
  (should (equal (voxmacs-test--code #'python-mode "" "put return") "return |"))
  (should (equal (voxmacs-test--code #'python-mode "x = " "put true") "x = True|"))
  (should (equal (voxmacs-test--code #'python-mode "x = |y" "put true") "x = True |y"))
  (should (equal (voxmacs-test--code #'python-mode "x: " "type integer") "x: int|"))
  (should (equal (voxmacs-test--code #'python-mode "def f()" "returns frozen set") "def f() -> frozenset|"))
  (should (equal (voxmacs-test--code #'python-mode "" "funky get user name" "say self")
                 "def get_user_name(self|):")))

(ert-deftest voxmacs-code-emacs-lisp ()
  (should (equal (voxmacs-test--code #'emacs-lisp-mode "" "math plus" "say one") "(+ one|)"))
  (should (equal (voxmacs-test--code #'emacs-lisp-mode "(list" "is equal") "(list (equal |)"))
  (should (equal (voxmacs-test--code #'emacs-lisp-mode "" "put let star") "(let* ((|))"))
  (should (equal (voxmacs-test--code #'emacs-lisp-mode "" "funky get user") "(defun get-user (|))")))

(ert-deftest voxmacs-code-refuses-what-the-language-lacks ()
  (should (equal (voxmacs-test--code #'emacs-lisp-mode "x" "type integer") "x|"))
  (should (equal (voxmacs-test--code #'emacs-lisp-mode "x" "put yield") "x|"))
  (should (equal (voxmacs-test--code #'emacs-lisp-mode "x" "math floor divide") "x|"))
  (should (equal (voxmacs-test--code #'text-mode "x" "math plus") "x|")))

(ert-deftest voxmacs-code-follows-code-blocks-and-forced-languages ()
  (should (equal (voxmacs-test--code #'org-mode "#+begin_src python\nx|\n#+end_src\n" "math minus")
                 "#+begin_src python\nx - |\n#+end_src\n"))
  (should (equal (voxmacs-test--code #'org-mode "#+begin_src emacs-lisp\n|\n#+end_src\n" "math minus")
                 "#+begin_src emacs-lisp\n(- |)\n#+end_src\n"))
  (should (equal (voxmacs-test--code #'text-mode "" "force python" "put import") "import |")))

(ert-deftest voxmacs-code-is-one-voice-command ()
  (voxmacs-test-with-buffer "x" nil
    (python-mode)
    (voxmacs-test-from-timer "math plus" "scratch that")
    (should (equal (buffer-string) "x"))))

(ert-deftest voxmacs-code-snippets ()
  (let ((voxmacs-snippet-functions (list :names #'ignore)))
    (should (equal (voxmacs-test--code #'python-mode "" "snip if" "say ready") "if ready|:\n    "))
    (should (equal (voxmacs-test--code #'python-mode "def f():\n    " "snip while")
                   "def f():\n    while |:\n        "))
    (should (equal (voxmacs-test--code #'emacs-lisp-mode "" "snip when") "(when |\n  )"))
    (should (equal (voxmacs-test--code #'python-mode "print(x)" "for wrap line")
                   "for | in :\n    print(x)"))
    (should (equal (voxmacs-test--code #'python-mode "def f():\n    |a()\n    if b:\n        c()" "while wrap three lines")
                   "def f():\n    while |:\n        a()\n        if b:\n            c()"))
    (should (equal (voxmacs-test--code #'emacs-lisp-mode "x" "snip class") "x|"))))

(ert-deftest voxmacs-code-snippets-of-the-snippet-functions-come-first ()
  (let ((voxmacs-snippet-functions
         (list :names (lambda () '("if")) :insert (lambda (name _) (insert "mine " name)))))
    (should (equal (voxmacs-test--code #'python-mode "" "snip if") "mine if|"))))

(ert-deftest voxmacs-code-languages-and-words-can-be-added ()
  (let ((voxmacs-code-languages nil))
    (voxmacs-define-language "ruby" :operators '(("spaceship" . " <=> ")) :function '("def %s(" . ")")
                             :naming "snake")
    (should (equal (voxmacs-test--code #'ruby-mode "a" "math spaceship") "a <=> |"))
    (should (equal (voxmacs-test--code #'ruby-mode "" "funky to string") "def to_string(|)"))
    (should (equal (voxmacs-test--code #'ruby-mode "a" "math plus") "a|"))))

(ert-deftest voxmacs-code-formatters-and-words-can-be-added ()
  (let ((voxmacs-dictate--formatters voxmacs-dictate--formatters)
        (voxmacs-code-languages (copy-alist voxmacs-code-languages)))
    (voxmacs-define-formatter "shout" (lambda (words) (concat (upcase (string-join words " ")) "!")))
    (should (equal (voxmacs-test--code #'text-mode "" "shout hello there") "HELLO THERE!|"))
    (voxmacs-define-language "python" :naming "shout"
                             :operators '(("spaceship" . " <=> "))
                             :snippets '(("show" . "print(${1:x})")))
    (should (equal (voxmacs-test--code #'python-mode "" "funky go") "def GO!(|):"))
    (should (equal (voxmacs-test--code #'python-mode "a" "math spaceship") "a <=> |"))
    (should (equal (voxmacs-test--code #'python-mode "" "put return") "return |"))
    (let ((voxmacs-snippet-functions (list :names #'ignore)))
      (should (equal (voxmacs-test--code #'python-mode "a" "show wrap line") "print(|)a")))))

(provide 'voxmacs-code-test)
