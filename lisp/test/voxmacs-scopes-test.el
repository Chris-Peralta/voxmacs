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
    (voxmacs-test-from-timer "chuck funk blue lemon")
    (should (equal (buffer-string) "(defun two (b)\n  (+ b 2))\n"))))

(ert-deftest voxmacs-scope-arg-without-tree-sitter-uses-sexp ()
  (voxmacs-test-with-code voxmacs-test--elisp '(("default" ?b (4 . 12)))
    (goto-char (point-max))
    (voxmacs-test-from-timer "bring arg bravo")
    (should (string-suffix-p "2))\nb" (buffer-string)))))

(ert-deftest voxmacs-scope-line-selects-the-line ()
  (voxmacs-test-with-code voxmacs-test--elisp '(("pink" ?l (2 . 3)))
    (transient-mark-mode 1)
    (voxmacs-test-from-timer "take line pink lemon")
    (should (equal (buffer-substring (region-beginning) (region-end)) "(list a 1))"))))

(ert-deftest voxmacs-scope-statement-without-tree-sitter-uses-the-line ()
  (voxmacs-test-with-code voxmacs-test--elisp '(("pink" ?l (2 . 3)))
    (transient-mark-mode 1)
    (voxmacs-test-from-timer "take statement pink lemon")
    (should (equal (buffer-substring (region-beginning) (region-end)) "(list a 1))"))))

(ert-deftest voxmacs-scope-is-one-undo-step-for-nope ()
  (voxmacs-test-with-code voxmacs-test--elisp '(("blue" ?l (2 . 3)))
    (voxmacs-test-from-timer "chuck funk blue lemon" "scratch that")
    (should (equal (buffer-string) voxmacs-test--elisp))))

(ert-deftest voxmacs-scopes-work-in-programming-modes-by-default ()
  (voxmacs-test-with-buffer voxmacs-test--elisp '(("blue" ?l (2 . 3)))
    (emacs-lisp-mode)
    (voxmacs-test-from-timer "chuck funk blue lemon")
    (should (equal (buffer-string) "(defun two (b)\n  (+ b 2))\n"))))

(ert-deftest voxmacs-scopes-are-not-in-the-default-vocabulary ()
  (voxmacs-test-with-buffer voxmacs-test--elisp '(("blue" ?l (2 . 3)))
    (voxmacs-test-from-timer "chuck funk blue lemon")
    (should (equal (buffer-string) voxmacs-test--elisp))))

(ert-deftest voxmacs-scope-funk-with-tree-sitter ()
  (skip-unless (and (fboundp 'treesit-language-available-p) (treesit-language-available-p 'python)))
  (voxmacs-test-with-buffer "def one(a, b):\n    return a\n\ndef two():\n    pass\n" '(("blue" ?r (2 . 4)) ("green" ?b (1 . 11)))
    (python-ts-mode)
    (setq-local voxmacs-vocabulary 'code)
    (voxmacs-test-from-timer "chuck arg green bravo")
    (should (string-prefix-p "def one(a):" (buffer-string)))
    (voxmacs-test-from-timer "chuck funk blue ram")
    (should (string-match-p "\\`\n*def two" (buffer-string)))))

(ert-deftest voxmacs-scope-chuck-first-arg-takes-its-comma ()
  (skip-unless (and (fboundp 'treesit-language-available-p) (treesit-language-available-p 'python)))
  (voxmacs-test-with-buffer "f(alpha, beta)\n" '(("blue" ?a (1 . 2)))
    (python-ts-mode)
    (setq-local voxmacs-vocabulary 'code)
    (voxmacs-test-from-timer "take arg blue apple")
    (should (equal (buffer-substring (region-beginning) (region-end)) "alpha"))
    (voxmacs-test-from-timer "chuck arg blue apple")
    (should (equal (buffer-string) "f(beta)\n"))))

(ert-deftest voxmacs-scope-statement-with-tree-sitter ()
  (skip-unless (and (fboundp 'treesit-language-available-p) (treesit-language-available-p 'python)))
  (voxmacs-test-with-buffer "def one(a):\n    x = a + 1\n    return x\n" '(("blue" ?a (2 . 8)))
    (python-ts-mode)
    (setq-local voxmacs-vocabulary 'code)
    (voxmacs-test-from-timer "chuck statement blue apple")
    (should (string-match-p "\\`def one(a):\n *\n? *return x\n\\'" (buffer-string)))))
