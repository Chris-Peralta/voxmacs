;;; voxmacs-dictate-test.el --- Dictation -*- lexical-binding: t -*-

(require 'voxmacs-test-helpers)

(defun voxmacs-test--dictated (before command)
  "Buffer text after saying COMMAND at the end of BEFORE."
  (voxmacs-test-with-buffer before nil
    (voxmacs-test-from-timer command)
    (buffer-string)))

(ert-deftest voxmacs-dictate-formatters ()
  (should (equal (voxmacs-test--dictated "" "say hello world") "hello world"))
  (should (equal (voxmacs-test--dictated "" "sentence hello world") "Hello world"))
  (should (equal (voxmacs-test--dictated "" "title the old man") "The Old Man"))
  (should (equal (voxmacs-test--dictated "" "snake get user name") "get_user_name"))
  (should (equal (voxmacs-test--dictated "" "dash get user name") "get-user-name"))
  (should (equal (voxmacs-test--dictated "" "camel get user name") "getUserName"))
  (should (equal (voxmacs-test--dictated "" "pascal get user name") "GetUserName"))
  (should (equal (voxmacs-test--dictated "" "constant max size") "MAX_SIZE")))

(ert-deftest voxmacs-dictate-spaces-from-neighboring-words ()
  (should (equal (voxmacs-test--dictated "alpha" "say beta") "alpha beta"))
  (should (equal (voxmacs-test--dictated "alpha " "say beta") "alpha beta"))
  (should (equal (voxmacs-test--dictated "Done." "sentence next one") "Done. Next one"))
  (should (equal (voxmacs-test--dictated "f(" "snake a b") "f(a_b"))
  (should (equal (voxmacs-test--dictated "x." "snake a b") "x.a_b"))
  (voxmacs-test-with-buffer "alpha gamma" nil
    (goto-char 7)
    (voxmacs-test-from-timer "say beta")
    (should (equal (buffer-string) "alpha beta gamma"))))

(ert-deftest voxmacs-dictate-replaces-the-selection ()
  (voxmacs-test-with-buffer "alpha beta gamma" nil
    (transient-mark-mode 1)
    (goto-char 7)
    (set-mark 11)
    (activate-mark)
    (voxmacs-test-from-timer "say delta")
    (should (equal (buffer-string) "alpha delta gamma"))))

(ert-deftest voxmacs-dictate-is-one-voice-undo-step ()
  (voxmacs-test-with-buffer "alpha" nil
    (voxmacs-test-from-timer "say one two three" "scratch that")
    (should (equal (buffer-string) "alpha"))))

(ert-deftest voxmacs-dictate-that-is-the-inserted-text ()
  (voxmacs-test-with-buffer "alpha" nil
    (transient-mark-mode 1)
    (voxmacs-test-from-timer "snake new name" "take that")
    (should (equal (buffer-substring (region-beginning) (region-end)) "new_name"))))

(ert-deftest voxmacs-dictate-fills-as-typing-does ()
  (voxmacs-test-with-buffer "" nil
    (auto-fill-mode 1)
    (setq-local fill-column 20)
    (voxmacs-test-from-timer "say one two three four five six seven eight")
    (should (equal (buffer-string) "one two three four\nfive six seven eight"))
    (voxmacs-test-from-timer "snake nine ten eleven twelve")
    (should (equal (cl-count ?\n (buffer-string)) 1)))
  (voxmacs-test-with-buffer "" nil
    (auto-fill-mode 1)
    (setq-local fill-column 20)
    (voxmacs-test-from-timer "dictation mode" "one two three four five six")
    (should (equal (buffer-string) "One two three four\nfive six"))))

(provide 'voxmacs-dictate-test)
