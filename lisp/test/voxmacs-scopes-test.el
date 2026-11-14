;;; voxmacs-scopes-test.el --- Scope tests -*- lexical-binding: t -*-

(require 'voxmacs-test-helpers)

(defconst voxmacs-test--elisp "(defun one (a)\n  (list a 1))\n\n(defun two (b)\n  (+ b 2))\n")

(defmacro voxmacs-test-with-code (text hats &rest body)
  (declare (indent 2))
  `(voxmacs-test-with-buffer ,text ,hats
     (emacs-lisp-mode)
     (setq-local voxmacs-vocabulary 'code)
     ,@body))

(ert-deftest voxmacs-scope-funk-without-tree-sitter-uses-defun ()
  (voxmacs-test-with-code voxmacs-test--elisp '(("blue" ?l (2 . 3)))
    (voxmacs-test-from-timer "chuck funk blue lamp")
    (should (equal (buffer-string) "(defun two (b)\n  (+ b 2))\n"))))

(ert-deftest voxmacs-scope-arg-without-tree-sitter-uses-sexp ()
  (voxmacs-test-with-code voxmacs-test--elisp '(("default" ?b (4 . 12)))
    (goto-char (point-max))
    (voxmacs-test-from-timer "bring arg bomb")
    (should (string-suffix-p "2))\nb" (buffer-string)))))

(ert-deftest voxmacs-scope-line-selects-the-line ()
  (voxmacs-test-with-code voxmacs-test--elisp '(("pink" ?l (2 . 3)))
    (transient-mark-mode 1)
    (voxmacs-test-from-timer "take line pink lamp")
    (should (equal (buffer-substring (region-beginning) (region-end)) "(list a 1))"))))

(ert-deftest voxmacs-scope-statement-without-tree-sitter-uses-the-line ()
  (voxmacs-test-with-code voxmacs-test--elisp '(("pink" ?l (2 . 3)))
    (transient-mark-mode 1)
    (voxmacs-test-from-timer "take statement pink lamp")
    (should (equal (buffer-substring (region-beginning) (region-end)) "(list a 1))"))))

(ert-deftest voxmacs-scope-is-one-undo-step-for-nope ()
  (voxmacs-test-with-code voxmacs-test--elisp '(("blue" ?l (2 . 3)))
    (voxmacs-test-from-timer "chuck funk blue lamp" "scratch that")
    (should (equal (buffer-string) voxmacs-test--elisp))))

(ert-deftest voxmacs-scopes-work-in-programming-modes-by-default ()
  (voxmacs-test-with-buffer voxmacs-test--elisp '(("blue" ?l (2 . 3)))
    (emacs-lisp-mode)
    (voxmacs-test-from-timer "chuck funk blue lamp")
    (should (equal (buffer-string) "(defun two (b)\n  (+ b 2))\n"))))

(ert-deftest voxmacs-scopes-are-not-in-the-default-vocabulary ()
  (voxmacs-test-with-buffer voxmacs-test--elisp '(("blue" ?l (2 . 3)))
    (voxmacs-test-from-timer "chuck funk blue lamp")
    (should (equal (buffer-string) voxmacs-test--elisp))))

(ert-deftest voxmacs-scope-funk-with-tree-sitter ()
  (skip-unless (and (fboundp 'treesit-language-available-p) (treesit-language-available-p 'python)))
  (voxmacs-test-with-buffer "def one(a, b):\n    return a\n\ndef two():\n    pass\n" '(("blue" ?r (2 . 4)) ("green" ?b (1 . 11)))
    (python-ts-mode)
    (setq-local voxmacs-vocabulary 'code)
    (voxmacs-test-from-timer "chuck arg green bomb")
    (should (string-prefix-p "def one(a):" (buffer-string)))
    (voxmacs-test-from-timer "chuck funk blue ram")
    (should (string-match-p "\\`\n*def two" (buffer-string)))))

(ert-deftest voxmacs-scope-chuck-first-arg-takes-its-comma ()
  (skip-unless (and (fboundp 'treesit-language-available-p) (treesit-language-available-p 'python)))
  (voxmacs-test-with-buffer "f(alpha, beta)\n" '(("blue" ?a (1 . 2)))
    (python-ts-mode)
    (setq-local voxmacs-vocabulary 'code)
    (voxmacs-test-from-timer "take arg blue air")
    (should (equal (buffer-substring (region-beginning) (region-end)) "alpha"))
    (voxmacs-test-from-timer "chuck arg blue air")
    (should (equal (buffer-string) "f(beta)\n"))))

(ert-deftest voxmacs-scope-statement-with-tree-sitter ()
  (skip-unless (and (fboundp 'treesit-language-available-p) (treesit-language-available-p 'python)))
  (voxmacs-test-with-buffer "def one(a):\n    x = a + 1\n    return x\n" '(("blue" ?a (2 . 8)))
    (python-ts-mode)
    (setq-local voxmacs-vocabulary 'code)
    (voxmacs-test-from-timer "chuck statement blue air")
    (should (string-match-p "\\`def one(a):\n *\n? *return x\n\\'" (buffer-string)))))

(ert-deftest voxmacs-clone-line-keeps-indentation ()
  (voxmacs-test-with-code voxmacs-test--elisp '(("pink" ?l (2 . 3)))
    (voxmacs-test-from-timer "clone line pink lamp")
    (should (string-prefix-p "(defun one (a)\n  (list a 1))\n  (list a 1))\n" (buffer-string)))))

(ert-deftest voxmacs-bring-funk-after-funk-leaves-a-blank-line ()
  (voxmacs-test-with-code voxmacs-test--elisp '(("blue" ?l (2 . 3)) ("red" ?p (5 . 3)))
    (voxmacs-test-from-timer "bring funk blue lamp after funk red pit")
    (should (equal (buffer-string)
                   (concat voxmacs-test--elisp "\n(defun one (a)\n  (list a 1))\n")))))

(defmacro voxmacs-test-with-python (text hats &rest body)
  (declare (indent 2))
  `(progn
     (skip-unless (and (fboundp 'treesit-language-available-p) (treesit-language-available-p 'python)))
     (voxmacs-test-with-buffer ,text ,hats
       (python-ts-mode)
       (setq-local voxmacs-vocabulary 'code)
       (transient-mark-mode 1)
       ,@body)))

(ert-deftest voxmacs-every-arg-around-point ()
  (voxmacs-test-with-python "f(alpha, g(beta), gamma)\n" '(("blue" ?b (1 . 11)))
    (goto-char 4)
    (voxmacs-test-from-timer "take every arg")
    (should (equal (voxmacs-test-selections) '("alpha" "g(beta)" "gamma")))
    (voxmacs-test-from-timer "chuck every arg blue bomb")
    (should (equal (buffer-string) "f(alpha, g(), gamma)\n"))
    (voxmacs-test-from-timer "chuck every arg")
    (should (equal (buffer-string) "f()\n"))))

(ert-deftest voxmacs-every-statement-in-a-block ()
  (voxmacs-test-with-python "def one(a):\n    x = a + 1\n    return x\n" '(("blue" ?a (2 . 8)))
    (voxmacs-test-from-timer "take every statement blue air")
    (should (equal (voxmacs-test-selections) '("x = a + 1" "return x")))))

(ert-deftest voxmacs-scope-node-types-per-language ()
  (voxmacs-test-with-python "@cache\ndef one(a):\n    return a\n" '(("blue" ?r (3 . 4)))
    (let ((voxmacs-scopes-node-types '((python ("unit" . "\\`decorator\\'")))))
      (voxmacs-test-from-timer "take every unit")
      (should (equal (voxmacs-test-selections) '("@cache"))))
    (let ((voxmacs-scopes-node-types '((python ("class" . defun)))))
      (voxmacs-test-from-timer "take class blue ram")
      (should (equal (voxmacs-test-selections) '("def one(a):\n    return a")))
      (voxmacs-test-from-timer "take every funk")
      (should (equal (voxmacs-test-selections) '("def one(a):\n    return a"))))))

(ert-deftest voxmacs-scope-node-types-apply-to-take-and-every ()
  (voxmacs-test-with-python "x = f(a, k=1, j=2)\n" '(("blue" ?f (1 . 4)) ("green" ?k (1 . 9)))
    (let ((voxmacs-scopes-node-types '((python ("name" . "\\`call\\'")))))
      (voxmacs-test-from-timer "take name blue fine")
      (should (equal (voxmacs-test-selections) '("f(a, k=1, j=2)"))))
    (let ((voxmacs-scopes-node-types '((python ("arg" . "\\`keyword_argument\\'")))))
      (voxmacs-test-from-timer "take every arg green crunch")
      (should (equal (voxmacs-test-selections) '("k=1" "j=2"))))))

(ert-deftest voxmacs-every-funk-in-the-buffer ()
  (voxmacs-test-with-code voxmacs-test--elisp nil
    (transient-mark-mode 1)
    (voxmacs-test-from-timer "take every funk")
    (should (equal (voxmacs-test-selections)
                   '("(defun one (a)\n  (list a 1))" "(defun two (b)\n  (+ b 2))")))))

(ert-deftest voxmacs-every-line-in-a-paragraph-or-a-scope ()
  (voxmacs-test-with-code voxmacs-test--elisp '(("blue" ?l (2 . 3)))
    (goto-char 1)
    (voxmacs-test-from-timer "front every line")
    (should (equal (voxmacs-test-selections) '(1 18)))
    (voxmacs-test-from-timer "chuck every line funk blue lamp")
    (should (equal (buffer-string) "(defun two (b)\n  (+ b 2))\n"))))

(ert-deftest voxmacs-every-arg-without-tree-sitter-uses-sexps ()
  (voxmacs-test-with-code voxmacs-test--elisp '(("blue" ?l (2 . 3)))
    (transient-mark-mode 1)
    (voxmacs-test-from-timer "take every arg blue lamp")
    (should (equal (voxmacs-test-selections) '("list" "a" "1")))))

(ert-deftest voxmacs-custom-scopes-are-regexp-matches-with-their-own-words ()
  (voxmacs-test-with-buffer "x = foo.bar + a.b\n" '(("blue" ?b 9))
    (transient-mark-mode 1)
    (unwind-protect
        (progn
          (customize-set-variable 'voxmacs-custom-scopes '(("member" "[[:alnum:]]+\\.[[:alnum:].]+" "members")))
          (voxmacs-test-from-timer "take member blue bomb")
          (should (equal (voxmacs-test-selections) '("foo.bar")))
          (voxmacs-test-from-timer "chuck two members")
          (should (equal (buffer-string) "x =\n"))
          (voxmacs-test-from-timer "scratch that" "take every member")
          (should (equal (voxmacs-test-selections) '("foo.bar" "a.b")))
          (save-window-excursion
            (voxmacs-test-from-timer "help scopes")
            (with-current-buffer "*voxmacs help*"
              (should (string-match-p "^  member *$" (buffer-string)))))
          (customize-set-variable 'voxmacs-custom-scopes '(("dot word" "\\.[[:alnum:]]+")))
          (voxmacs--update-slots)
          (should-not (voxmacs-grammar-parse "take member this" 'awake))
          (should (voxmacs-grammar-parse "take dot word this" 'code)))
      (customize-set-variable 'voxmacs-custom-scopes nil))
    (should-not (voxmacs--parse "take dot word this"))))

(ert-deftest voxmacs-custom-scopes-match-within-lines-and-skip-empty-matches ()
  (voxmacs-test-with-buffer "a,b\nc,d\n" nil
    (transient-mark-mode 1)
    (unwind-protect
        (progn
          (customize-set-variable 'voxmacs-custom-scopes '(("field" "[^,]+") ("num" "[0-9]*")))
          (voxmacs-test-from-timer "take every field")
          (should (equal (voxmacs-test-selections) '("a" "b" "c" "d")))
          (should (equal (voxmacs-test--results "take every num") '(failed))))
      (customize-set-variable 'voxmacs-custom-scopes nil))))

(ert-deftest voxmacs-custom-scopes-keep-the-words-that-mean-something ()
  (voxmacs-test-with-buffer "one\n" nil
    (unwind-protect
        (progn
          (should-error (customize-set-variable 'voxmacs-custom-scopes '(("line" "x"))) :type 'user-error)
          (should-error (customize-set-variable 'voxmacs-custom-scopes '(("person" "@\\w+" "names")))
                        :type 'user-error)
          (customize-set-variable 'voxmacs-custom-scopes '(("person" "@\\w+" "people")))
          (customize-set-variable 'voxmacs-custom-scopes '(("person" "@\\w+" "folks")))
          (voxmacs--update-slots)
          (should-not (voxmacs-grammar-parse "take two people" 'awake))
          (should (voxmacs-grammar-parse "take two folks" 'awake)))
      (customize-set-variable 'voxmacs-custom-scopes nil))
    (goto-char 1)
    (voxmacs-test-from-timer "take line")
    (should (equal (voxmacs-test--selection) "one"))))
