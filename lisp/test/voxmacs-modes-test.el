;;; voxmacs-modes-test.el --- Dictation and mixed modes -*- lexical-binding: t -*-

(require 'voxmacs-test-helpers)

(defun voxmacs-test--dictate (before &rest commands)
  "Buffer text after saying COMMANDS in dictation mode at the end of BEFORE."
  (voxmacs-test-with-buffer before nil
    (apply #'voxmacs-test-from-timer "dictation mode" commands)
    (buffer-string)))

(ert-deftest voxmacs-dictation-types-prose-like-talon ()
  (should (equal (voxmacs-test--dictate "" "the meeting moved comma i think period" "see you then")
                 "The meeting moved, I think. See you then"))
  (should (equal (voxmacs-test--dictate "Done" "and more question mark") "Done and more?"))
  (should (equal (voxmacs-test--dictate "(" "aside") "(aside"))
  (should (equal (voxmacs-test--dictate "one" "new paragraph two") "one\n\nTwo")))

(ert-deftest voxmacs-dictation-takes-commands-only-alone ()
  (should (equal (voxmacs-test--dictate "" "chuck air" "say hello") "Chuck air say hello"))
  (should (equal (voxmacs-test--dictate "" "escape command mode") "Command mode"))
  (voxmacs-test-with-buffer "" nil
    (voxmacs-test-from-timer "dictation mode" "first" "command mode" "second")
    (should (equal (buffer-string) "First"))
    (should (eq voxmacs-speech-mode 'command))))

(ert-deftest voxmacs-dictation-scratch-that-removes-the-last-phrase ()
  (should (equal (voxmacs-test--dictate "" "one two" "three four" "scratch that") "One two")))

(ert-deftest voxmacs-dictation-cap-and-space-for-the-next-word ()
  (should (equal (voxmacs-test--dictate "straw" "no space" "berry") "strawberry"))
  (should (equal (voxmacs-test--dictate "say" "capital" "hello") "say Hello"))
  (should (equal (voxmacs-test--dictate "" "no cap" "hello") "hello"))
  (should (equal (voxmacs-test--dictate "" "hello capital world no space wide") "Hello Worldwide")))

(ert-deftest voxmacs-dictation-reformats-the-last-phrase ()
  (should (equal (voxmacs-test--dictate "say" "hello there" "capital that") "say Hello there"))
  (should (equal (voxmacs-test--dictate "" "hello there" "no cap that") "hello there"))
  (should (equal (voxmacs-test--dictate "straw" "berry" "no space that") "strawberry")))

(ert-deftest voxmacs-dictation-moves-selects-and-clears ()
  (voxmacs-test-with-buffer "one two three\nfour five six" nil
    (transient-mark-mode 1)
    (voxmacs-test-from-timer "dictation mode" "go left two words")
    (should (equal (buffer-substring (point) (point-max)) "five six"))
    (voxmacs-test-from-timer "go up one line")
    (should (equal (buffer-substring (point) (line-end-position)) "wo three"))
    (voxmacs-test-from-timer "go line end" "select left one word")
    (should (equal (buffer-substring (region-beginning) (region-end)) "three"))
    (voxmacs-test-from-timer "clear left four characters")
    (should (equal (buffer-string) "one \nfour five six"))
    (voxmacs-test-from-timer "go line start" "go right two characters")
    (should (= (point) 3))
    (voxmacs-test-from-timer "go down one line" "select right two characters" "scratch selection")
    (should (equal (buffer-string) "one \nfo five six"))))

(ert-deftest voxmacs-dictation-moves-before-the-last-phrase ()
  (voxmacs-test-with-buffer "say " nil
    (goto-char (point-max))
    (voxmacs-test-from-timer "dictation mode" "hello there" "before that")
    (should (equal (buffer-substring (point) (point-max)) "hello there"))))

(ert-deftest voxmacs-dictation-formats-and-spells ()
  (voxmacs-test-with-buffer "x = getUserName" nil
    (transient-mark-mode 1)
    (voxmacs-test-from-timer "dictation mode" "select left one word" "format selection snake")
    (should (equal (buffer-string) "x = get_user_name")))
  (should (equal (voxmacs-test--dictate "call" "spell that air bomb") "call ab"))
  (should (equal (voxmacs-test--dictate "call" "spell that all cap air bomb") "call AB"))
  (should (equal (voxmacs-test--dictate "x =" "formatted snake max size") "x = max_size")))

(ert-deftest voxmacs-dictation-recent-phrases ()
  (voxmacs-test-with-buffer "" nil
    (let ((kill-ring nil))
      (voxmacs-test-from-timer "dictation mode" "first one period" "second one period"
                               "recent repeat two" "recent copy one")
      (should (equal (buffer-string) "First one. Second one. First one."))
      (should (equal (current-kill 0) "First one.")))))

(ert-deftest voxmacs-dictation-learns-replacements ()
  (let* ((voxmacs-replacements-file (make-temp-file "voxmacs-replacements"))
         (voxmacs-dictate--replacements 'unread))
    (unwind-protect
        (voxmacs-test-with-buffer "use Kubernetes and" nil
          (transient-mark-mode 1)
          (voxmacs-test-from-timer "dictation mode" "go left two words" "select right one word"
                                   "copy to vocabulary" "copy to replacements as cooper netties"
                                   "go line end" "kubernetes or cooper netties")
          (should (equal (buffer-string) "use Kubernetes and Kubernetes or Kubernetes"))
          (setq voxmacs-dictate--replacements 'unread)
          (should (equal (voxmacs-dictate-replacements)
                         '(("cooper netties" . "Kubernetes") ("kubernetes" . "Kubernetes")))))
      (delete-file voxmacs-replacements-file))))

(ert-deftest voxmacs-dictation-survives-sleep ()
  (voxmacs-test-with-buffer "" nil
    (voxmacs-test-from-timer "dictation mode" "sleep now" "hello" "wake up" "hello")
    (should (equal (buffer-string) "Hello"))))

(ert-deftest voxmacs-dictation-needs-the-model ()
  (voxmacs-test-with-buffer "" nil
    (setq voxmacs-dictation-available nil)
    (voxmacs-test-from-timer "dictation mode" "hello")
    (should (eq voxmacs-speech-mode 'command))
    (should (equal (buffer-string) ""))))

(ert-deftest voxmacs-mixed-mode-runs-commands-and-types-the-rest ()
  (voxmacs-test-with-buffer "alpha beta" '(("default" ?a 1))
    (transient-mark-mode 1)
    (voxmacs-test-from-timer "mixed mode" "chuck air" "hello there")
    (should (equal (buffer-string) "beta hello there"))
    (voxmacs-test-from-timer "take that")
    (should (equal (buffer-substring (region-beginning) (region-end)) "hello there"))
    (voxmacs-test-from-timer "dictation mode" "chuck air")
    (should (equal (buffer-string) "beta chuck air"))))

(ert-deftest voxmacs-mixed-mode-can-type-names-in-code ()
  (voxmacs-test-with-buffer "" nil
    (python-mode)
    (insert "total = ")
    (voxmacs-test-from-timer "mixed mode" "get user name")
    (should (equal (buffer-string) "total = get user name"))
    (erase-buffer)
    (let ((voxmacs-mixed-code-names t))
      (insert "total = ")
      (voxmacs-test-from-timer "Get user name.")
      (should (equal (buffer-string) "total = get_user_name"))
      (erase-buffer)
      (insert "total = ")
      (voxmacs-test-from-timer "capital" "don't stop")
      (insert "  # ")
      (voxmacs-test-from-timer "add the tax")
      (should (equal (buffer-string) "total = dont_stop  # add the tax"))
      (insert "  # ")
      (voxmacs-test-from-timer "add the tax")
      (should (string-suffix-p "# add the tax" (buffer-string)))
      (erase-buffer)
      (insert "print(\"")
      (voxmacs-test-from-timer "hello there")
      (should (string-suffix-p "hello there" (buffer-string)))
      (erase-buffer)
      (js-mode)
      (insert "let total = ")
      (voxmacs-test-from-timer "get user name")
      (should (equal (buffer-string) "let total = getUserName"))
      (erase-buffer)
      (text-mode)
      (voxmacs-test-from-timer "get user name")
      (should (equal (buffer-string) "Get user name"))
      (erase-buffer)
      (setq voxmacs-language "markdown")
      (voxmacs-test-from-timer "get user name")
      (should (equal (buffer-string) "Get user name")))))

(provide 'voxmacs-modes-test)
