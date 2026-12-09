;;; voxmacs-chains-test.el --- Several commands in one utterance -*- lexical-binding: t -*-

(require 'voxmacs-test-helpers)

(defun voxmacs-test--chain-results (&rest said)
  "Say SAID and return each command's (TEXT RESULT), first to last."
  (let* ((results nil)
         (record (lambda (text result) (push (list text result) results))))
    (add-hook 'voxmacs-command-functions record)
    (unwind-protect (apply #'voxmacs-test-from-timer said)
      (remove-hook 'voxmacs-command-functions record))
    (nreverse results)))

(ert-deftest voxmacs-chain-runs-each-command-as-its-own-step ()
  (voxmacs-test-at "alpha bravo charlie\n" "charlie"
    (should (equal (voxmacs-test--chain-results "chuck air then chuck blue bomb")
                   '(("chuck air" executed) ("chuck blue bomb" executed))))
    (should (equal (buffer-string) "charlie\n"))
    (voxmacs-test-from-timer "scratch that")
    (should (equal (buffer-string) "bravo charlie\n"))))

(ert-deftest voxmacs-a-character-said-with-no-character-is-refused ()
  (voxmacs-test-at "alpha bravo charlie\n" "charlie"
    (should (equal (voxmacs-test--chain-results "chuck air then take car special then chuck blue bomb")
                   '(("chuck air" executed) ("take car special" failed))))
    (should (equal (buffer-string) "bravo charlie\n"))))

(ert-deftest voxmacs-chain-joins-longer-commands-without-then ()
  (voxmacs-test-at "alpha bravo charlie\n" "charlie"
    (voxmacs-test-from-timer "chuck air chuck blue bomb")
    (should (equal (buffer-string) "charlie\n"))))

(ert-deftest voxmacs-chain-goes-on-after-dictation-ended-by-over ()
  (voxmacs-test-at "alpha bravo charlie\n" "charlie"
    (should (equal (voxmacs-test--chain-results "snake hello world over chuck air")
                   '(("snake hello world" executed) ("chuck air" executed))))
    (should (equal (buffer-string) "bravo hello_world charlie\n"))))

(ert-deftest voxmacs-chain-names-the-hats-as-they-were-when-heard ()
  (voxmacs-test-at "alpha bravo charlie\n" "charlie"
    (let ((move (lambda (_text _result)
                  ;; As hatty would after the edit: blue bomb is now on charlie.
                  (setq voxmacs-hats-test-map (list (list "blue" ?b (1+ (string-search "charlie" (buffer-string)))))))))
      (add-hook 'voxmacs-command-functions move)
      (unwind-protect (voxmacs-test-from-timer "chuck air then chuck blue bomb")
        (remove-hook 'voxmacs-command-functions move)))
    (should (equal (buffer-string) "charlie\n"))))

(ert-deftest voxmacs-chain-hat-leaves-out-text-inserted-at-it ()
  (voxmacs-test-at "alpha bravo charlie\n" "charlie"
    (voxmacs-test-from-timer "bring blue bomb before air then chuck air")
    (should (equal (buffer-string) "bravo bravo charlie\n"))))

(defmacro voxmacs-test-with-custom-command (command &rest body)
  (declare (indent 1))
  `(unwind-protect
       (progn (customize-set-variable 'voxmacs-custom-commands (list (list "shout here" ,command)))
              ,@body)
     (customize-set-variable 'voxmacs-custom-commands nil)))

(ert-deftest voxmacs-chain-refuses-a-hat-whose-buffer-is-gone ()
  (voxmacs-test-at "alpha bravo charlie\n" "charlie"
    (let ((text (current-buffer))
          (other (get-buffer-create " *voxmacs-test-other*"))
          messages)
      (unwind-protect
          (voxmacs-test-with-custom-command (lambda () (interactive) (switch-to-buffer other))
            (cl-letf (((symbol-function 'message)
                       (lambda (fmt &rest args) (when fmt (push (apply #'format fmt args) messages)))))
              (voxmacs-test-from-timer "shout here then chuck air"))
            (should (member "voxmacs: the default hat on air is gone" messages))
            (should (equal (with-current-buffer text (buffer-string)) "alpha bravo charlie\n")))
        (switch-to-buffer text)
        (kill-buffer other)))))

(ert-deftest voxmacs-chain-stops-when-an-emacs-command-refuses ()
  (voxmacs-test-at "alpha bravo charlie\n" "charlie"
    (let ((unread-command-events nil))
      (voxmacs-test-with-custom-command (lambda () (interactive) (user-error "Too quiet"))
        (should (equal (cadr (should-error (voxmacs-test-from-timer "shout here then chuck air") :type 'user-error))
                       "Too quiet (command 1 of 2; 1 dropped)"))
        (voxmacs-test--command-loop)))
    (should (equal (buffer-string) "alpha bravo charlie\n"))))

(ert-deftest voxmacs-chain-stops-at-a-refusal ()
  (voxmacs-test-at "alpha bravo charlie\n" "charlie"
    (let (messages)
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args) (when fmt (push (apply #'format fmt args) messages)))))
        (should (equal (voxmacs-test--chain-results "chuck air then chuck blue cap then chuck blue bomb")
                       '(("chuck air" executed) ("chuck blue cap" failed)))))
      (should (member "voxmacs: no blue hat on cap (command 2 of 3; 1 dropped)" messages)))
    (should (equal (buffer-string) "bravo charlie\n"))))

(ert-deftest voxmacs-chain-again-repeats-its-last-command ()
  (voxmacs-test-with-buffer "" nil
    (voxmacs-test-from-timer "press air then press bomb" "again")
    (should (equal (buffer-string) "abb"))))

(ert-deftest voxmacs-chain-keeps-its-vocabulary-until-the-last-command ()
  (voxmacs-test-at "alpha bravo\n" "bravo"
    (let* ((events nil)
           (record (lambda (text _result) (push text events)))
           (voxmacs--context 'awake)
           (voxmacs--sent-base (list (voxmacs-grammar-base-change)))
           (voxmacs--sent nil))
      (cl-letf (((symbol-function 'voxmacs-running-p) (lambda () t))
                ((symbol-function 'voxmacs--request)
                 (lambda (method params &optional _then)
                   (when (equal method "setContext")
                     (push (list 'sent (aref (alist-get 'grammars params) 0)) events)))))
        (add-hook 'voxmacs-command-functions record)
        (add-hook 'post-command-hook #'voxmacs--after-command)
        (unwind-protect (voxmacs-test-from-timer "force python then chuck air")
          (remove-hook 'post-command-hook #'voxmacs--after-command)
          (remove-hook 'voxmacs-command-functions record)))
      (should (equal (nreverse events) '("force python" "chuck air" (sent "code"))))
      (should (equal (buffer-string) "bravo\n")))))

(provide 'voxmacs-chains-test)
