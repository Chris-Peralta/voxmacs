;;; voxmacs-actions-test.el --- Executor tests -*- lexical-binding: t -*-

(require 'voxmacs-test-helpers)

(defconst voxmacs-test--text "alpha beta gamma\n")
(defconst voxmacs-test--hats '(("default" ?a 1) ("blue" ?b 7) ("default" ?g 12)))

(ert-deftest voxmacs-chuck-deletes-token-and-one-space ()
  (voxmacs-test-with-buffer voxmacs-test--text voxmacs-test--hats
    (voxmacs-test-from-timer "chuck blue bomb")
    (should (equal (buffer-string) "alpha gamma\n"))))

(ert-deftest voxmacs-chuck-at-line-edges ()
  (voxmacs-test-with-buffer voxmacs-test--text voxmacs-test--hats
    (voxmacs-test-from-timer "chuck air")
    (should (equal (buffer-string) "beta gamma\n")))
  (voxmacs-test-with-buffer voxmacs-test--text voxmacs-test--hats
    (voxmacs-test-from-timer "chuck gust")
    (should (equal (buffer-string) "alpha beta\n"))))

(ert-deftest voxmacs-bring-copies-target-to-point ()
  (voxmacs-test-with-buffer voxmacs-test--text voxmacs-test--hats
    (goto-char (point-max))
    (voxmacs-test-from-timer "bring blue bomb")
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
    (voxmacs-test-from-timer "chuck air" "chuck gust")
    (should (equal (buffer-string) "beta\n"))
    (let ((last-command nil)) (undo))
    (should (equal (buffer-string) "beta gamma\n"))))

(ert-deftest voxmacs-nope-twice-reverts-two-commands-in-order ()
  (voxmacs-test-with-buffer voxmacs-test--text voxmacs-test--hats
    (goto-char (point-max))
    (voxmacs-test-from-timer "chuck air" "bring gust")
    (should (equal (buffer-string) "beta gamma\ngamma"))
    (voxmacs-test-from-timer "scratch that")
    (should (equal (buffer-string) "beta gamma\n"))
    (voxmacs-test-from-timer "scratch that")
    (should (equal (buffer-string) voxmacs-test--text))
    (voxmacs-test-from-timer "scratch that")
    (should (equal (buffer-string) voxmacs-test--text))))

(ert-deftest voxmacs-nope-after-keyboard-edit-refuses ()
  (voxmacs-test-with-buffer voxmacs-test--text voxmacs-test--hats
    (voxmacs-test-from-timer "chuck air")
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
        (voxmacs-test-from-timer "chuck air"))
      (should (equal (with-current-buffer target (buffer-string)) "beta gamma\n")))))

(ert-deftest voxmacs-unknown-command-changes-nothing ()
  (voxmacs-test-with-buffer voxmacs-test--text voxmacs-test--hats
    (voxmacs-test-from-timer "chuck blue" "chuck purple air" "chuck pink air")
    (should (equal (buffer-string) voxmacs-test--text))))

(ert-deftest voxmacs-asleep-ignores-commands-until-wake ()
  (voxmacs-test-with-buffer voxmacs-test--text voxmacs-test--hats
    (voxmacs-test-from-timer "sleep now" "chuck air" "scratch that")
    (should (eq voxmacs-state 'asleep))
    (should (equal (buffer-string) voxmacs-test--text))
    (voxmacs-test-from-timer "wake up" "chuck air")
    (should (eq voxmacs-state 'awake))
    (should (equal (buffer-string) "beta gamma\n"))))

(ert-deftest voxmacs-voice-commands-run-command-hooks ()
  (voxmacs-test-with-buffer voxmacs-test--text voxmacs-test--hats
    (let ((seen nil))
      (add-hook 'post-command-hook (lambda () (push (buffer-string) seen)) nil t)
      (voxmacs-test-from-timer "chuck air")
      (should (member "beta gamma\n" seen)))))

(ert-deftest voxmacs-voice-commands-run-once-with-multiple-cursors ()
  (voxmacs-test-with-buffer voxmacs-test--text voxmacs-test--hats
    (transient-mark-mode 1)
    (let ((mc/always-run-for-all t)
          (mc/cmds-to-run-once nil))
      (voxmacs-test-from-timer "take air and gust" "chuck blue bomb"))
    (should (equal (buffer-string) "alpha gamma\n"))
    (multiple-cursors-mode 0)))

(ert-deftest voxmacs-flash-then-chuck-each-as-one-undo-step ()
  (voxmacs-test-with-buffer voxmacs-test--text voxmacs-test--hats
    (let ((voxmacs-flash-duration 0.05))
      (voxmacs-test-from-timer "chuck air" "chuck gust")
      (should (equal (buffer-string) "beta\n"))
      (let ((last-command nil)) (undo))
      (should (equal (buffer-string) "beta gamma\n")))))

(ert-deftest voxmacs-phrases-during-a-command-run-at-once-in-order ()
  (voxmacs-test-with-buffer voxmacs-test--text voxmacs-test--hats
    (let ((voxmacs-flash-duration 0.05)
          (this-command 'query-replace))
      (voxmacs-execute "chuck air")
      (voxmacs-execute "chuck gust")
      (should (equal (buffer-string) "beta\n")))))

(ert-deftest voxmacs-phrases-run-the-commands-the-helper-heard ()
  (voxmacs-test-with-buffer voxmacs-test--text voxmacs-test--hats
    (let ((this-command 'query-replace))
      (voxmacs-execute "chuck air" (voxmacs-parse-said "chuck gust" 'awake))
      (should (equal (buffer-string) "alpha beta\n")))))

(ert-deftest voxmacs-phrases-under-a-transient-map-run-at-once ()
  (voxmacs-test-with-buffer voxmacs-test--text voxmacs-test--hats
    (let ((overriding-terminal-local-map (define-keymap "<t>" #'ignore)))
      (voxmacs-execute "chuck air")
      (should (equal (buffer-string) "beta gamma\n")))))

(ert-deftest voxmacs-phrases-that-are-not-commands-run-no-command ()
  (voxmacs-test-with-buffer voxmacs-test--text voxmacs-test--hats
    (let ((commands 0))
      (add-hook 'pre-command-hook (lambda () (when (eq this-command 'voxmacs-voice-command) (cl-incf commands)))
                nil t)
      (voxmacs-test-from-timer "hello there")
      (should (= commands 0))
      (voxmacs-test-from-timer "chuck air")
      (should (= commands 1)))))

(ert-deftest voxmacs-typed-phrases-run-as-voice-commands ()
  (voxmacs-test-with-buffer voxmacs-test--text voxmacs-test--hats
    (let ((seen nil))
      (add-hook 'post-command-hook (lambda () (push (buffer-string) seen)) nil t)
      (funcall-interactively #'voxmacs-run-command "chuck air")
      (voxmacs-test--command-loop)
      (should (member "beta gamma\n" seen)))))

(ert-deftest voxmacs-bring-to-a-destination ()
  (dolist (c '(("bring air after gust" "alpha beta gamma alpha\n")
               ("bring gust before air" "gamma alpha beta gamma\n")
               ("bring air to blue bomb" "alpha alpha gamma\n")))
    (voxmacs-test-with-buffer voxmacs-test--text voxmacs-test--hats
      (voxmacs-test-from-timer (car c))
      (should (equal (list (car c) (buffer-string)) c))
      (should (= (point) (point-max))))))

(ert-deftest voxmacs-move-removes-the-source ()
  (voxmacs-test-with-buffer voxmacs-test--text voxmacs-test--hats
    (voxmacs-test-from-timer "move air after gust")
    (should (equal (buffer-string) "beta gamma alpha\n"))
    (voxmacs-test-from-timer "scratch that")
    (should (equal (buffer-string) voxmacs-test--text))))

(ert-deftest voxmacs-move-without-destination-goes-to-point ()
  (voxmacs-test-with-buffer voxmacs-test--text voxmacs-test--hats
    (voxmacs-test-from-timer "move air")
    (should (equal (buffer-string) "beta gamma\nalpha"))))

(ert-deftest voxmacs-swap-exchanges-two-targets ()
  (voxmacs-test-with-buffer voxmacs-test--text voxmacs-test--hats
    (voxmacs-test-from-timer "swap air with gust")
    (should (equal (buffer-string) "gamma beta alpha\n"))))

(ert-deftest voxmacs-clone-copies-after-itself ()
  (voxmacs-test-with-buffer voxmacs-test--text voxmacs-test--hats
    (voxmacs-test-from-timer "clone blue bomb")
    (should (equal (buffer-string) "alpha beta beta gamma\n"))))

(ert-deftest voxmacs-that-is-the-copy-a-bring-made ()
  (voxmacs-test-with-buffer voxmacs-test--text voxmacs-test--hats
    (voxmacs-test-from-timer "bring air after gust" "chuck that")
    (should (equal (buffer-string) voxmacs-test--text))))

(ert-deftest voxmacs-drink-and-pour-open-a-line ()
  (voxmacs-test-with-buffer voxmacs-test--text voxmacs-test--hats
    (voxmacs-test-from-timer "drink gust")
    (should (equal (buffer-string) "\nalpha beta gamma\n"))
    (should (= (point) 1)))
  (voxmacs-test-with-buffer voxmacs-test--text voxmacs-test--hats
    (goto-char 1)
    (voxmacs-test-from-timer "pour air")
    (should (equal (buffer-string) "alpha beta gamma\n\n"))
    (should (= (line-number-at-pos) 2))))

(ert-deftest voxmacs-missing-destination-changes-nothing ()
  (voxmacs-test-with-buffer voxmacs-test--text voxmacs-test--hats
    (voxmacs-test-from-timer "bring air after pink gust" "swap air with that")
    (should (equal (buffer-string) voxmacs-test--text))))

(ert-deftest voxmacs-ranges-and-line-ends ()
  (dolist (c '(("chuck air past blue bomb" "gamma\n")
               ("chuck tail blue bomb" "alpha\n")
               ("bring air past blue bomb after gust" "alpha beta gamma alpha beta\n")))
    (voxmacs-test-with-buffer voxmacs-test--text voxmacs-test--hats
      (voxmacs-test-from-timer (car c))
      (should (equal (list (car c) (buffer-string)) c)))))

(ert-deftest voxmacs-head-runs-from-the-line-start ()
  (voxmacs-test-with-buffer "one\n  alpha beta gamma\n" '(("blue" ?b (2 . 8)))
    (voxmacs-test-from-timer "chuck head blue bomb")
    (should (equal (buffer-string) "one\n  gamma\n"))))

(ert-deftest voxmacs-past-alone-starts-at-point ()
  (voxmacs-test-with-buffer voxmacs-test--text voxmacs-test--hats
    (transient-mark-mode 1)
    (goto-char 1)
    (voxmacs-test-from-timer "take past blue bomb")
    (should (equal (buffer-substring (region-beginning) (region-end)) "alpha beta"))))

(ert-deftest voxmacs-actions-on-lists ()
  (dolist (c '(("chuck air and gust" "beta\n")
               ("bring air and gust after blue bomb" "alpha beta alpha gamma gamma\n")
               ("bring air after blue bomb and gust" "alpha beta alpha gamma alpha\n")
               ("clone air and gust" "alpha alpha beta gamma gamma\n")
               ("move air and gust" "beta\nalpha gamma")))
    (voxmacs-test-with-buffer voxmacs-test--text voxmacs-test--hats
      (voxmacs-test-from-timer (car c))
      (should (equal (list (car c) (buffer-string)) c))
      (voxmacs-test-from-timer "scratch that")
      (should (equal (buffer-string) voxmacs-test--text)))))

(ert-deftest voxmacs-that-is-every-copy-of-a-list ()
  (voxmacs-test-with-buffer voxmacs-test--text voxmacs-test--hats
    (voxmacs-test-from-timer "clone air and gust" "chuck that")
    (should (equal (buffer-string) voxmacs-test--text))))

(ert-deftest voxmacs-take-a-list-makes-a-cursor-for-each ()
  (voxmacs-test-with-buffer voxmacs-test--text voxmacs-test--hats
    (transient-mark-mode 1)
    (voxmacs-test-from-timer "take air and gust")
    (should (equal (voxmacs-test-selections) '("alpha" "gamma")))
    (voxmacs-test-from-timer "chuck this")
    (should (equal (buffer-string) "beta\n"))))

(ert-deftest voxmacs-front-and-post-a-list ()
  (voxmacs-test-with-buffer voxmacs-test--text voxmacs-test--hats
    (voxmacs-test-from-timer "front air and gust")
    (should (equal (voxmacs-test-selections) '(1 12)))
    (voxmacs-test-from-timer "post blue bomb")
    (should (equal (voxmacs-test-selections) '(11)))))

(ert-deftest voxmacs-scratch-that-drops-the-cursors-a-list-made ()
  (voxmacs-test-with-buffer voxmacs-test--text voxmacs-test--hats
    (goto-char 7)
    (voxmacs-test-from-timer "post air and gust" "scratch that")
    (should (equal (voxmacs-test-selections) '(7)))))

(ert-deftest voxmacs-every-spoken-command-is-defined-and-documented ()
  (let* ((meanings (voxmacs-grammar--get 'meanings))
         (slots (voxmacs-grammar-slots))
         (actions (mapcan (lambda (s) (copy-sequence (cdr (assoc s slots)))) (alist-get 'actions meanings)))
         (commands (append '("wake" "cancel cancel")
                           (mapcan (lambda (h)
                                     (if (equal (cdr h) "")
                                         (copy-sequence (cdr (assoc (symbol-name (car h)) slots)))
                                       (list (cdr h))))
                                   (alist-get 'commands meanings)))))
    (dolist (a actions)
      (should (documentation (plist-get (voxmacs--action a) :function))))
    (dolist (c commands)
      (should (documentation (plist-get (voxmacs--command c) :function))))))
