;;; voxmacs-extras-test.el --- Formatters, abbreviations, macros, marks, literals -*- lexical-binding: t -*-

(require 'voxmacs-test-helpers)

(ert-deftest voxmacs-talon-formatters ()
  (voxmacs-test-at "x\n" "\n"
    (voxmacs-test-from-timer "all cap hello world")
    (should (equal (buffer-string) "x HELLO WORLD\n"))
    (erase-buffer)
    (voxmacs-test-from-timer "dotted foo bar" "dub string hi there" "dunder a b" "slasher a b" "proud word")
    (should (equal (buffer-string) "foo.bar \"hi there\"a__b /a/b Word"))))

(ert-deftest voxmacs-abbreviations ()
  (voxmacs-test-at "x \n" "\n"
    (voxmacs-test-from-timer "brief argument")
    (should (equal (buffer-string) "x arg\n"))
    (let ((saved voxmacs-abbreviations))
      (unwind-protect
          (progn
            (customize-set-variable 'voxmacs-abbreviations '(("thanks" . "thx") ("argument" . "argv")))
            (voxmacs-test-from-timer "brief thanks" "brief argument")
            (should (equal (buffer-string) "x argthxargv\n")))
        (customize-set-variable 'voxmacs-abbreviations saved)))))

(ert-deftest voxmacs-voice-macros-press-keys-in-order ()
  (voxmacs-test-at "x\n" "\n"
    (let ((voxmacs--macro '("press air" "press bomb")))
      (voxmacs-test-from-timer "macro play")
      (should (equal (buffer-string) "xab\n"))
      (voxmacs-run-command "macro play")
      (voxmacs-test--command-loop)
      (should (equal (buffer-string) "xabab\n")))))

(ert-deftest voxmacs-voice-macros ()
  (voxmacs-test-at "x\n" "\n"
    (let ((voxmacs--macros nil) (voxmacs--macro nil) (voxmacs--macro-recording nil)
          (voxmacs-macros-file (make-temp-file "voxmacs-macros")))
      (unwind-protect
          (progn
            (voxmacs-test-from-timer "macro record" "number five" "spell air" "macro stop")
            (should (equal (buffer-string) "x5a\n"))
            (voxmacs-test-from-timer "macro play")
            (should (equal (buffer-string) "x5a5a\n"))
            (voxmacs-test-from-timer "macro save as twice over" "number one" "macro play twice over")
            (should (equal (buffer-string) "x5a5a15a\n"))
            (should-not (voxmacs-grammar-parse "macro play other" 'awake))
            (setq voxmacs--macros nil)
            (voxmacs-grammar-set-runtime-slot "macro" nil)
            (voxmacs-load-macros)
            (voxmacs-test-from-timer "macro play twice over")
            (should (equal (buffer-string) "x5a5a15a5a\n")))
        (delete-file voxmacs-macros-file)
        (voxmacs-grammar-set-runtime-slot "macro" nil)))))

(ert-deftest voxmacs-source-nothing-and-clip ()
  (voxmacs-test-at "alpha bravo\n" "bravo"
    (voxmacs-test-from-timer "bring air after blue bomb")
    (should (equal (buffer-string) "alpha bravo alpha\n"))
    (should (equal (voxmacs-test-taken "take source") '("alpha")))
    (voxmacs-test-from-timer "take source" "take nothing")
    (should-not (region-active-p))
    (let ((kill-ring nil))
      (voxmacs-test-from-timer "bring blue bomb to clip")
      (should (equal (current-kill 0 t) "bravo"))
      (should (equal (buffer-string) "alpha bravo alpha\n"))
      (voxmacs-test-from-timer "move air to clip")
      (should (equal (current-kill 0 t) "alpha"))
      (should (equal (buffer-string) "bravo alpha\n"))
      (voxmacs-test-from-timer "bring clip after blue bomb")
      (should (equal (buffer-string) "bravo alpha alpha\n")))))

(ert-deftest voxmacs-literal-targets ()
  (voxmacs-test-at "alpha, bravo\n" "bravo"
    (voxmacs-test-from-timer "bring car dot after blue bomb" "bring number forty two before air")
    (should (equal (buffer-string) "42 alpha, bravo .\n"))
    (goto-char (point-max))
    (should (equal (voxmacs-test-taken "take car comma") '(",")))
    (should (equal (voxmacs-test-taken "take token car dot") '(".")))
    (should (equal (voxmacs-test-taken "take car seven") (list (point))))))

;;; voxmacs-extras-test.el ends here
