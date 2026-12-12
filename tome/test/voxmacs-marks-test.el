;;; voxmacs-marks-test.el --- this, that, front, post and change -*- lexical-binding: t -*-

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

(ert-deftest voxmacs-front-and-post-move-point-around-the-target ()
  (voxmacs-test-with-words
    (voxmacs-test-from-timer "front blue bomb")
    (should (= (point) 7))
    (voxmacs-test-from-timer "post blue bomb")
    (should (= (point) 11))
    (should-not (region-active-p))
    (should (equal (buffer-string) voxmacs-test--words))))

(ert-deftest voxmacs-change-clears-the-target-for-typing ()
  (voxmacs-test-with-words
    (voxmacs-test-from-timer "change blue bomb")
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
    (voxmacs-test-from-timer "post blue bomb" "chuck that")
    (should (equal (buffer-string) "alpha gamma\n"))))

(ert-deftest voxmacs-that-after-bring-is-the-copy ()
  (voxmacs-test-with-words
    (goto-char (point-max))
    (voxmacs-test-from-timer "bring blue bomb" "take that")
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
    (should (equal (voxmacs-test--selection) "(defun two (b)\n  (+ b 2))"))))

(ert-deftest voxmacs-mark-is-the-emacs-mark ()
  (voxmacs-test-with-words
    (goto-char 1)
    (set-mark 12)
    (deactivate-mark)
    (voxmacs-test-from-timer "take this past mark")
    (should (equal (voxmacs-test--selection) "alpha beta ")))
  (voxmacs-test-with-buffer "alpha" nil
    (should (equal (voxmacs-test--results "take mark") '(failed)))))

(ert-deftest voxmacs-yank-is-the-nearest-yanked-text ()
  (voxmacs-test-with-words
    (let ((kill-ring '("beta")) (kill-ring-yank-pointer nil))
      (setq kill-ring-yank-pointer kill-ring)
      (goto-char 1)
      (voxmacs-test-from-timer "chuck yank")
      (should (equal (buffer-string) "alpha gamma\n")))))

(ert-deftest voxmacs-match-is-the-nearest-match-of-the-last-search ()
  (voxmacs-test-with-words
    (let ((search-ring '("gam")) (isearch-regexp nil))
      (voxmacs-test-from-timer "take match")
      (should (equal (voxmacs-test--selection) "gam")))
    (let ((regexp-search-ring '("b[a-z]+")) (isearch-regexp t))
      (goto-char (point-max))
      (voxmacs-test-from-timer "take match")
      (should (equal (voxmacs-test--selection) "beta")))))

(ert-deftest voxmacs-seek-targets-the-next-match-after-the-cursor ()
  (voxmacs-test-with-buffer "total = getUser(get_user)\nreturn total\n" nil
    (transient-mark-mode 1)
    (goto-char 1)
    (voxmacs-test-from-timer "take seek get user")
    (should (equal (voxmacs-test--selection) "getUser"))
    (voxmacs-test-from-timer "take seek get user")
    (should (equal (voxmacs-test--selection) "get_user"))
    (voxmacs-test-from-timer "take seek get user")
    (should (equal (voxmacs-test--selection) "getUser"))
    (voxmacs-test-from-timer "chuck line seek back total")
    (should (equal (buffer-string) "return total\n"))))

(ert-deftest voxmacs-seek-back-targets-the-match-before-the-cursor ()
  (voxmacs-test-with-words
    (goto-char 13)
    (voxmacs-test-from-timer "chuck seek back alpha")
    (should (equal (buffer-string) "beta gamma\n"))
    (goto-char 1)
    (voxmacs-test-from-timer "bring seek back gamma")
    (should (equal (buffer-string) "gammabeta gamma\n"))))

(ert-deftest voxmacs-seek-finds-the-match-around-the-cursor ()
  (voxmacs-test-with-buffer "alpha total beta" nil
    (goto-char 9)
    (voxmacs-test-from-timer "take seek total")
    (should (equal (voxmacs-test--selection) "total"))
    (goto-char 9)
    (deactivate-mark)
    (voxmacs-test-from-timer "take seek back total")
    (should (equal (voxmacs-test--selection) "total"))))

(ert-deftest voxmacs-seek-matches-whole-words ()
  (voxmacs-test-with-buffer "subtotal = banana
total = a
" nil
    (goto-char 1)
    (voxmacs-test-from-timer "chuck seek total")
    (should (equal (buffer-string) "subtotal = banana
= a
"))
    (voxmacs-test-from-timer "chuck seek a")
    (should (equal (buffer-string) "subtotal = banana
=\n"))))

(ert-deftest voxmacs-saying-seek-again-moves-on ()
  (voxmacs-test-with-buffer "total one total two total" nil
    (transient-mark-mode -1)
    (goto-char 1)
    (voxmacs-test-from-timer "front seek total" "front seek total")
    (should (= (point) 11))
    (goto-char (point-max))
    (voxmacs-test-from-timer "take seek back total" "take seek back total")
    (should (= (point) 16))))

(ert-deftest voxmacs-seek-refuses-text-not-in-the-buffer ()
  (voxmacs-test-with-words
    (should (equal (voxmacs-test--results "chuck seek delta") '(failed)))
    (should (equal (buffer-string) voxmacs-test--words))))

(ert-deftest voxmacs-problem-is-the-diagnostic-on-the-line ()
  (voxmacs-test-with-words
    (setq-local flymake-diagnostic-functions
                (list (lambda (report &rest _)
                        (funcall report (list (flymake-make-diagnostic (current-buffer) 7 11 :error "bad"))))))
    (let ((trusted-content :all))
      (flymake-mode 1)
      (flymake-start nil t))
    (goto-char 1)
    (voxmacs-test-from-timer "chuck problem")
    (should (equal (buffer-string) "alpha gamma\n"))
    (flymake-mode -1)
    (should (equal (voxmacs-test--results "chuck problem") '(failed)))))


(ert-deftest voxmacs-a-defined-mark-is-said-by-its-name ()
  (voxmacs-test-with-words
    (unwind-protect
        (progn
          (voxmacs-define-mark "anchor" :regions (lambda (_) (list (cons (copy-marker 7) (copy-marker 11)))))
          (voxmacs-test-from-timer "chuck anchor")
          (should (equal (buffer-string) "alpha gamma\n"))
          (save-window-excursion
            (voxmacs-help-list "marks")
            (with-current-buffer "*voxmacs help*"
              (should (string-match-p "^  anchor *$" (buffer-string))))))
      (setq voxmacs--marks (assoc-delete-all "anchor" voxmacs--marks)))
    (should-not (voxmacs--parse "chuck anchor"))
    (should-error (voxmacs-define-mark "blue" :regions #'ignore) :type 'user-error)))

(provide 'voxmacs-marks-test)
