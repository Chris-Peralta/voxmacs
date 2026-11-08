;;; voxmacs-actions-test.el --- Executor tests -*- lexical-binding: t -*-

(require 'voxmacs-test-helpers)

(defconst voxmacs-test--text "alpha beta gamma\n")
(defconst voxmacs-test--hats '(("default" ?a 1) ("blue" ?b 7) ("default" ?g 12)))

(ert-deftest voxmacs-chuck-deletes-token-and-one-space ()
  (voxmacs-test-with-buffer voxmacs-test--text voxmacs-test--hats
    (voxmacs-test-from-timer "chuck blue bravo")
    (should (equal (buffer-string) "alpha gamma\n"))))

(ert-deftest voxmacs-chuck-at-line-edges ()
  (voxmacs-test-with-buffer voxmacs-test--text voxmacs-test--hats
    (voxmacs-test-from-timer "chuck apple")
    (should (equal (buffer-string) "beta gamma\n")))
  (voxmacs-test-with-buffer voxmacs-test--text voxmacs-test--hats
    (voxmacs-test-from-timer "chuck gust")
    (should (equal (buffer-string) "alpha beta\n"))))

(ert-deftest voxmacs-bring-copies-target-to-point ()
  (voxmacs-test-with-buffer voxmacs-test--text voxmacs-test--hats
    (goto-char (point-max))
    (voxmacs-test-from-timer "bring blue bravo")
    (should (equal (buffer-string) "alpha beta gamma\nbeta"))
    (should (= (point) (point-max)))))

(ert-deftest voxmacs-take-leaves-active-region ()
  (voxmacs-test-with-buffer voxmacs-test--text voxmacs-test--hats
    (transient-mark-mode 1)
    (voxmacs-test-from-timer "take gust")
    (should (region-active-p))
    (should (equal (buffer-substring (region-beginning) (region-end)) "gamma"))))

(ert-deftest voxmacs-two-commands-are-two-undo-steps ()
  (voxmacs-test-with-buffer voxmacs-test--text voxmacs-test--hats
    (voxmacs-test-from-timer "chuck apple" "chuck gust")
    (should (equal (buffer-string) "beta\n"))
    (let ((last-command nil)) (undo))
    (should (equal (buffer-string) "beta gamma\n"))))

(ert-deftest voxmacs-nope-twice-reverts-two-commands-in-order ()
  (voxmacs-test-with-buffer voxmacs-test--text voxmacs-test--hats
    (goto-char (point-max))
    (voxmacs-test-from-timer "chuck apple" "bring gust")
    (should (equal (buffer-string) "beta gamma\ngamma"))
    (voxmacs-test-from-timer "scratch that")
    (should (equal (buffer-string) "beta gamma\n"))
    (voxmacs-test-from-timer "scratch that")
    (should (equal (buffer-string) voxmacs-test--text))
    (voxmacs-test-from-timer "scratch that")
    (should (equal (buffer-string) voxmacs-test--text))))

(ert-deftest voxmacs-nope-after-keyboard-edit-refuses ()
  (voxmacs-test-with-buffer voxmacs-test--text voxmacs-test--hats
    (voxmacs-test-from-timer "chuck apple")
    (goto-char (point-max))
    (insert "typed")
    (let ((before (buffer-string)))
      (voxmacs-test-from-timer "scratch that")
      (should (equal (buffer-string) before)))))

(ert-deftest voxmacs-nope-restores-point-after-take ()
  (voxmacs-test-with-buffer voxmacs-test--text voxmacs-test--hats
    (goto-char 3)
    (voxmacs-test-from-timer "take gust" "scratch that")
    (should (= (point) 3))
    (should (equal (buffer-string) voxmacs-test--text))))

(ert-deftest voxmacs-acts-in-selected-window-buffer ()
  (voxmacs-test-with-buffer voxmacs-test--text voxmacs-test--hats
    (let ((target (current-buffer)))
      (with-temp-buffer
        (insert "other buffer")
        (voxmacs-execute "chuck apple"))
      (should (equal (with-current-buffer target (buffer-string)) "beta gamma\n")))))

(ert-deftest voxmacs-unknown-command-changes-nothing ()
  (voxmacs-test-with-buffer voxmacs-test--text voxmacs-test--hats
    (voxmacs-test-from-timer "chuck blue" "chuck purple apple" "chuck pink apple")
    (should (equal (buffer-string) voxmacs-test--text))))

(ert-deftest voxmacs-asleep-ignores-commands-until-wake ()
  (voxmacs-test-with-buffer voxmacs-test--text voxmacs-test--hats
    (voxmacs-test-from-timer "sleep now" "chuck apple" "scratch that")
    (should (eq voxmacs-state 'asleep))
    (should (equal (buffer-string) voxmacs-test--text))
    (voxmacs-test-from-timer "voxmacs resume" "chuck apple")
    (should (eq voxmacs-state 'awake))
    (should (equal (buffer-string) "beta gamma\n"))))

(ert-deftest voxmacs-flash-delays-chuck-and-keeps-order ()
  (voxmacs-test-with-buffer voxmacs-test--text voxmacs-test--hats
    (let ((voxmacs-flash-duration 0.05))
      (voxmacs-execute "chuck apple")
      (voxmacs-execute "chuck gust")
      (should (equal (buffer-string) voxmacs-test--text))
      (with-timeout (2 (error "timeout"))
        (while (or voxmacs--busy voxmacs--queue) (accept-process-output nil 0.01)))
      (should (equal (buffer-string) "beta\n"))
      (let ((last-command nil)) (undo))
      (should (equal (buffer-string) "beta gamma\n")))))
