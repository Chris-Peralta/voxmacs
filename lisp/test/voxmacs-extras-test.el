;;; voxmacs-extras-test.el --- Formatters, abbreviations, macros, marks, literals -*- lexical-binding: t -*-

(require 'kmacro)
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

(defun voxmacs-test-exit ()
  (interactive)
  (exit-recursive-edit))

(define-key global-map [voxmacs-test-exit] #'voxmacs-test-exit)

(defun voxmacs-test--live (&rest events)
  "Read EVENTS in a command loop of its own, which, unlike a keyboard
macro's, can record a keyboard macro.  A string is a phrase."
  (setq unread-command-events
        (append (mapcar (lambda (e) (if (stringp e) (list 'voxmacs-say e) e)) events) '(voxmacs-test-exit)))
  (recursive-edit))

(ert-deftest voxmacs-date-and-timestamp-insert ()
  (voxmacs-test-with-buffer "at " nil
    (goto-char (point-max))
    (voxmacs-test-from-timer "date insert")
    (should (equal (buffer-string) (concat "at " (format-time-string "%F"))))
    (voxmacs-test-from-timer "scratch that" "timestamp insert")
    (should (string-match-p "\\`at [0-9]\\{4\\}-[0-9][0-9]-[0-9][0-9] [0-9][0-9]:[0-9][0-9]:[0-9][0-9]\\'"
                            (buffer-string)))))

(ert-deftest voxmacs-padding-and-pad ()
  (voxmacs-test-with-buffer "x" nil
    (goto-char (point-max))
    (voxmacs-test-from-timer "padding")
    (insert "y")
    (should (equal (buffer-string) "x y "))
    (voxmacs-test-from-timer "pad plus")
    (should (equal (buffer-string) "x y +  "))))

(ert-deftest voxmacs-formatter-paste-types-the-last-kill-formatted ()
  (voxmacs-test-with-buffer "x = " nil
    (goto-char (point-max))
    (let ((kill-ring (list "helloWorld again")))
      (voxmacs-test-from-timer "snake paste")
      (should (equal (buffer-string) "x = hello_world_again"))))
  (voxmacs-test-with-buffer "" nil
    (let ((kill-ring (list "Don't call Bob, call Ann.")))
      (voxmacs-test-from-timer "say paste")
      (should (equal (buffer-string) "Don't call Bob, call Ann.")))))

(ert-deftest voxmacs-phones-swaps-each-homophone ()
  (voxmacs-test-at "Their dog went to the sea\n" "dog"
    (voxmacs-test-from-timer "phones line")
    (should (equal (buffer-string) "There dog went too the see\n"))
    (voxmacs-test-from-timer "phones line")
    (should (equal (buffer-string) "They're dog went two the sea\n")))
  (voxmacs-test-at "dog\n" "dog"
    (let (messages)
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args) (when fmt (push (apply #'format fmt args) messages)))))
        (voxmacs-test-from-timer "phones line"))
      (should (member "voxmacs: No homophone in \"dog\"" messages))
      (should (equal (buffer-string) "dog\n")))))

(ert-deftest voxmacs-macros-record-keys-and-phrases ()
  (voxmacs-test-at "x\n" "\n"
    (let ((last-kbd-macro nil) (kmacro-ring nil))
      (voxmacs-test--live "macro record" "number five" ?y "macro stop")
      (should (equal (buffer-string) "x5y\n"))
      (voxmacs-test--live "macro play")
      (should (equal (buffer-string) "x5y5y\n"))
      (execute-kbd-macro (kbd "C-x e"))
      (should (equal (buffer-string) "x5y5y5y\n")))))

(ert-deftest voxmacs-macros-record-the-words-heard ()
  "A macro holds what was said, not the helper's reading of it, so it
is said again where it is played, and saved as words."
  (voxmacs-test-at "x\n" "\n"
    (let ((last-kbd-macro nil) (kmacro-ring nil))
      (voxmacs-test--live "macro record"
                          (list 'voxmacs-say "number five" (list :said (voxmacs-parse-said "number five" 'awake)))
                          "macro stop")
      (should (equal (buffer-string) "x5\n"))
      (should (equal (seq-filter #'consp last-kbd-macro) '((voxmacs-say "number five")))))))

(ert-deftest voxmacs-macros-save-and-load ()
  (voxmacs-test-at "x\n" "\n"
    (let ((voxmacs--macros nil) (last-kbd-macro nil) (kmacro-ring nil)
          (voxmacs-macros-file (make-temp-file "voxmacs-macros")))
      (unwind-protect
          (progn
            (voxmacs-test--live "macro record" "number five" "macro stop"
                                "macro save as twice over" "number one" "macro play twice over")
            (should (equal (buffer-string) "x515\n"))
            (should-not (voxmacs-parse "macro play other" 'awake))
            (with-temp-file voxmacs-macros-file
              (prin1 (cons '("older" "spell air") voxmacs--macros) (current-buffer)))
            (setq voxmacs--macros nil)
            (voxmacs-grammar-set-runtime-slot "macro" nil)
            (voxmacs-load-macros)
            (voxmacs-test--live "macro play twice over" "macro play older")
            (should (equal (buffer-string) "x5155a\n")))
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

(ert-deftest voxmacs-registers-hold-text-by-letter ()
  (voxmacs-test-at "alpha bravo\n" "bravo"
    (let ((register-alist nil))
      (voxmacs-test-from-timer "bring blue bomb to register cap")
      (should (equal (get-register ?c) "bravo"))
      (voxmacs-test-from-timer "bring register cap after air")
      (should (equal (buffer-string) "alpha bravo bravo\n"))
      (voxmacs-test-from-timer "bring register drum after air")
      (should (equal (buffer-string) "alpha bravo bravo\n")))))

(ert-deftest voxmacs-rectangle-kill-cuts-the-selected-columns ()
  (voxmacs-test-with-buffer "abc\ndef\n" nil
    (transient-mark-mode 1)
    (set-mark 2)
    (goto-char 7)
    (voxmacs-test-from-timer "rectangle kill")
    (should (equal (buffer-string) "ac\ndf\n"))))

(ert-deftest voxmacs-literal-targets ()
  (voxmacs-test-at "alpha, bravo\n" "bravo"
    (voxmacs-test-from-timer "bring car dot after blue bomb" "bring number forty two before air")
    (should (equal (buffer-string) "42 alpha, bravo .\n"))
    (goto-char (point-max))
    (should (equal (voxmacs-test-taken "take car comma") '(",")))
    (should (equal (voxmacs-test-taken "take token car dot") '(".")))
    (should (equal (voxmacs-test-taken "take car seven") (list (point))))))

;;; voxmacs-extras-test.el ends here
