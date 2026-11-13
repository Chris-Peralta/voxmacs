;;; voxmacs-heard-test.el --- Log tests -*- lexical-binding: t -*-

(require 'voxmacs-test-helpers)

(ert-deftest voxmacs-heard-shows-each-phrase-and-links-commands ()
  (when (get-buffer "*voxmacs heard*") (kill-buffer "*voxmacs heard*"))
  (voxmacs-test-with-buffer "alpha beta" '(("default" ?a 1))
    (voxmacs-test-from-timer "chuck air" "not a command at all"))
  (with-current-buffer "*voxmacs heard*"
    (should (equal (replace-regexp-in-string "^[0-9:]+ " "" (buffer-string))
                   "executed chuck air\nrejected not a command at all\n"))
    (goto-char (point-min))
    (should-not (button-at (search-forward "not a command")))
    (goto-char (point-min))
    (save-window-excursion
      (push-button (search-forward "chuck"))
      (with-current-buffer (help-buffer)
        (should (string-match-p "voxmacs-say-chuck" (buffer-string)))))))
