;;; voxmacs-marks-test.el --- this, that, pre, post and change -*- lexical-binding: t -*-

(require 'voxmacs-test-helpers)

(defconst voxmacs-test--words "alpha beta gamma\n")
(defconst voxmacs-test--word-hats '(("default" ?a 1) ("blue" ?b 7) ("default" ?g 12)))

(defmacro voxmacs-test-with-words (&rest body)
  (declare (indent 0))
  `(voxmacs-test-with-buffer voxmacs-test--words voxmacs-test--word-hats
     (transient-mark-mode 1)
     ,@body))

(defun voxmacs-test--results (&rest commands)
  "Say COMMANDS and return their results, such as `executed' or `failed'."
  (let* ((results nil)
         (record (lambda (_text result) (push result results))))
    (add-hook 'voxmacs-command-functions record)
    (unwind-protect (apply #'voxmacs-test-from-timer commands)
      (remove-hook 'voxmacs-command-functions record))
    (nreverse results)))

(defun voxmacs-test--selection ()
  (and (region-active-p) (buffer-substring (region-beginning) (region-end))))

(ert-deftest voxmacs-pre-and-post-move-point-around-the-target ()
  (voxmacs-test-with-words
    (voxmacs-test-from-timer "pre blue bravo")
    (should (= (point) 7))
    (voxmacs-test-from-timer "post blue bravo")
    (should (= (point) 11))
    (should-not (region-active-p))
    (should (equal (buffer-string) voxmacs-test--words))))

(ert-deftest voxmacs-change-clears-the-target-for-typing ()
  (voxmacs-test-with-words
    (voxmacs-test-from-timer "change blue bravo")
    (insert "delta")
    (should (equal (buffer-string) "alpha delta gamma\n"))))

(ert-deftest voxmacs-this-is-the-word-at-point ()
  (voxmacs-test-with-words
    (goto-char 9)
    (voxmacs-test-from-timer "chuck this")
    (should (equal (buffer-string) "alpha gamma\n")))
  (voxmacs-test-with-words
    (goto-char 6)
    (voxmacs-test-from-timer "take this")
    (should (equal (voxmacs-test--selection) "alpha"))))

(ert-deftest voxmacs-this-is-the-selection ()
  (voxmacs-test-with-words
    (goto-char 1)
    (set-mark 11)
    (activate-mark)
    (voxmacs-test-from-timer "change this")
    (insert "omega")
    (should (equal (buffer-string) "omega gamma\n"))))

(ert-deftest voxmacs-this-between-words-is-only-a-position ()
  (voxmacs-test-with-buffer "alpha   beta\n" nil
    (goto-char 7)
    (should (equal (voxmacs-test--results "take this" "chuck this") '(failed failed)))
    (should (equal (buffer-string) "alpha   beta\n"))
    (voxmacs-test-from-timer "change this")
    (insert "X")
    (should (equal (buffer-string) "alpha X  beta\n"))))

(ert-deftest voxmacs-that-is-the-last-target ()
  (voxmacs-test-with-words
    (voxmacs-test-from-timer "post blue bravo" "chuck that")
    (should (equal (buffer-string) "alpha gamma\n"))))

(ert-deftest voxmacs-that-after-bring-is-the-copy ()
  (voxmacs-test-with-words
    (goto-char (point-max))
    (voxmacs-test-from-timer "bring blue bravo" "take that")
    (should (equal (voxmacs-test--selection) "beta"))
    (should (= (region-beginning) 18))))

(ert-deftest voxmacs-that-before-any-command-fails ()
  (voxmacs-test-with-words
    (should (equal (voxmacs-test--results "chuck that") '(failed)))
    (should (equal (buffer-string) voxmacs-test--words))))

(ert-deftest voxmacs-scratch-that-undoes-change-and-restores-point ()
  (voxmacs-test-with-words
    (goto-char 3)
    (voxmacs-test-from-timer "change gust" "scratch that")
    (should (equal (buffer-string) voxmacs-test--words))
    (should (= (point) 3))))

(ert-deftest voxmacs-scope-alone-means-around-point ()
  (voxmacs-test-with-buffer "(defun one (a)\n  (list a 1))\n\n(defun two (b)\n  (+ b 2))\n" nil
    (emacs-lisp-mode)
    (setq-local voxmacs-vocabulary 'code)
    (goto-char 20)
    (voxmacs-test-from-timer "chuck line")
    (should (equal (buffer-string) "(defun one (a)\n\n(defun two (b)\n  (+ b 2))\n"))
    (search-forward "+ b")
    (voxmacs-test-from-timer "take funk this")
    (should (equal (voxmacs-test--selection) "(defun two (b)\n  (+ b 2))\n"))))

(provide 'voxmacs-marks-test)
