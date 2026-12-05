;;; voxmacs-tutorial-test.el --- The tutorial's exercises work -*- lexical-binding: t -*-

(require 'voxmacs-test-helpers)
(require 'voxmacs-tutorial)

(defun voxmacs-test--spoken (word &optional context)
  "The spoken hat of the token WORD.
With CONTEXT, use the WORD inside the first occurrence of that text."
  (hatty-reallocate)
  (let* ((bounds (save-excursion
                   (goto-char (point-min))
                   (if (search-forward (or context word))
                       (cons (match-beginning 0) (match-end 0)))))
         (hat (seq-find (lambda (h)
                          (let ((r (hatty--hat-token-region h)))
                            (and (equal (buffer-substring-no-properties (car r) (cdr r)) word)
                                 (<= (car bounds) (car r)) (<= (cdr r) (cdr bounds))
                                 (voxmacs-test--letter-word (hatty--hat-character h)))))
                        hatty--hats)))
    (should hat)
    (voxmacs-test--spoken-target hat)))

(defun voxmacs-test--hat-of (word &optional context)
  "The spoken hat of the token WORD, inside the first CONTEXT if given."
  (hatty-reallocate)
  (let* ((bounds (save-excursion
                   (goto-char (point-min))
                   (if (search-forward (or context word))
                       (cons (match-beginning 0) (match-end 0)))))
         (hat (seq-find (lambda (h)
                          (let ((r (hatty--hat-token-region h)))
                            (and (equal (buffer-substring-no-properties (car r) (cdr r)) word)
                                 (<= (car bounds) (car r)) (<= (cdr r) (cdr bounds))
                                 (voxmacs-test--letter-word (hatty--hat-character h)))))
                        hatty--hats)))
    (should hat)
    (voxmacs-test--spoken-target hat)))

(defun voxmacs-test--say-on (word command &optional context)
  "Run COMMAND followed by the spoken hat of the token WORD.
With CONTEXT, use the WORD inside the first occurrence of that text."
  (voxmacs-run-command (concat command " " (voxmacs-test--hat-of word context))))

(defun voxmacs-test--say-between (action word1 position word2)
  "Run ACTION on the hat of WORD1, then POSITION and the hat of WORD2."
  (voxmacs-run-command (format "%s %s %s %s" action (voxmacs-test--hat-of word1)
                               position (voxmacs-test--hat-of word2))))

(defmacro voxmacs-test-tutorial (opener from to &rest body)
  "Run BODY in the buffer OPENER shows, narrowed from line FROM to line TO."
  (declare (indent 3))
  `(save-window-excursion
     (with-current-buffer (window-buffer (progn (,opener) (selected-window)))
       (delete-other-windows)
       (buffer-enable-undo)
       (goto-char (point-min))
       (narrow-to-region (progn (re-search-forward ,from) (goto-char (line-beginning-position)))
                         (progn (re-search-forward ,to) (line-end-position)))
       (goto-char (point-min))
       (hatty-mode 1)
       (let ((voxmacs-flash-duration 0)
             (voxmacs-state 'awake)
             (voxmacs--queue nil))
         (unwind-protect (progn ,@body)
           (cl-letf (((symbol-function 'voxmacs--stop) #'ignore))
             (voxmacs-mode -1))
           (kill-buffer))))))

(ert-deftest voxmacs-tutorial-opens-a-private-copy-with-hats ()
  (cl-letf (((symbol-function 'voxmacs--stop) #'ignore))
    (save-window-excursion
      (unwind-protect
          (progn
            (voxmacs-tutorial)
            (should (equal (buffer-name) "*voxmacs tutorial*"))
            (should-not buffer-file-name)
            (should (search-forward "* READ A HAT" nil t))
            (should voxmacs-mode)
            (should hatty-mode))
        (voxmacs-mode -1)
        (kill-buffer "*voxmacs tutorial*")))))

(ert-deftest voxmacs-tutorial-chuck-exercise ()
  (voxmacs-test-tutorial voxmacs-tutorial "This SURELY" "This SURELY"
    (dolist (w '("SURELY" "EXTRA" "IT"))
      (voxmacs-test--say-on w "chuck"))
    (should (equal (buffer-string) "        This line has words in."))))

(ert-deftest voxmacs-tutorial-bring-exercise ()
  (voxmacs-test-tutorial voxmacs-tutorial "My favorite color:" "red green blue"
    (end-of-line)
    (voxmacs-test--say-on "green" "bring")
    (should (string-prefix-p "        My favorite color:green\n" (buffer-string)))))

(ert-deftest voxmacs-tutorial-two-targets-exercise ()
  (voxmacs-test-tutorial voxmacs-tutorial "one three two" "apple banana"
    (voxmacs-test--say-between "swap" "three" "with" "two")
    (voxmacs-test--say-between "bring" "one" "after" "three")
    (voxmacs-test--say-between "move" "apple" "after" "banana")
    (voxmacs-test--say-on "apple" "clone")
    (should (equal (buffer-string) "        one two three one\n        banana apple apple"))
    (voxmacs-test--say-on "banana" "pour")
    (should (string-prefix-p "        one two three one\n        banana apple apple\n" (buffer-string)))
    (should (= (line-number-at-pos) 3))
    (should (looking-at "[ \t]*\\'"))))

(ert-deftest voxmacs-tutorial-ranges-and-lists-exercise ()
  (voxmacs-test-tutorial voxmacs-tutorial "apples pears" "one two three four"
    (transient-mark-mode 1)
    (voxmacs-test--say-between "take" "pears" "past" "figs")
    (should (equal (voxmacs-test-selections) '("pears plums figs")))
    (voxmacs-test--say-between "chuck" "apples" "and" "dates")
    (voxmacs-test--say-between "take" "one" "and" "three")
    (should (equal (voxmacs-test-selections) '("one" "three")))
    (voxmacs-run-command "chuck this")
    (voxmacs-test--say-on "plums" "chuck head")
    (should (equal (buffer-string) "        figs\n        two four"))))

(ert-deftest voxmacs-tutorial-front-post-change-exercise ()
  (voxmacs-test-tutorial voxmacs-tutorial "The weather" "The weather"
    (voxmacs-test--say-on "cold" "post")
    (should (looking-back "cold" nil))
    (voxmacs-test--say-on "weather" "front")
    (should (looking-at "weather"))
    (voxmacs-test--say-on "cold" "change")
    (insert "warm")
    (should (equal (buffer-string) "        The weather is warm today."))))

(ert-deftest voxmacs-tutorial-this-and-that-exercise ()
  (voxmacs-test-tutorial voxmacs-tutorial "Keep this" "Keep this"
    (transient-mark-mode 1)
    (search-forward "SO")
    (voxmacs-run-command "chuck this")
    (voxmacs-test--say-on "Keep" "take")
    (voxmacs-run-command "post that")
    (should-not (region-active-p))
    (should (looking-back "Keep" nil))
    (voxmacs-run-command "change that")
    (insert "Save")
    (should (equal (buffer-string) "        Save this line but drop words."))))

(ert-deftest voxmacs-tutorial-dictate-exercise ()
  (voxmacs-test-tutorial voxmacs-tutorial "Dear team," "Dear team,"
    (transient-mark-mode 1)
    (end-of-line)
    (voxmacs-run-command "say thanks for the quick reply")
    (should (equal (buffer-string) "        Dear team, thanks for the quick reply"))
    (voxmacs-run-command "take that")
    (voxmacs-run-command "sentence see you soon")
    (should (equal (buffer-string) "        Dear team, See you soon"))
    (voxmacs-run-command "say all done over take that")
    (should (equal (buffer-string) "        Dear team, See you soon all done"))
    (should (equal (buffer-substring (region-beginning) (region-end)) "all done"))))

(ert-deftest voxmacs-tutorial-dictation-mode-exercise ()
  (voxmacs-test-tutorial voxmacs-tutorial "Notes:" "Notes:"
    (let ((voxmacs-speech-mode 'command)
          (voxmacs-dictation-available t))
      (end-of-line)
      (mapc #'voxmacs-run-command '("dictation mode" "the build is green period" "ship it"))
      (should (equal (buffer-string) "        Notes: the build is green. Ship it"))
      (mapc #'voxmacs-run-command '("scratch that" "command mode" "ship it"))
      (should (equal (buffer-string) "        Notes: the build is green."))
      (should (eq voxmacs-speech-mode 'command)))))

(ert-deftest voxmacs-tutorial-numbers-exercise ()
  (voxmacs-test-tutorial voxmacs-tutorial "Order total" "Order total"
    (end-of-line)
    (voxmacs-run-command "number forty two")
    (voxmacs-run-command "twice")
    (should (equal (buffer-string) "        Order total: $4242"))
    (voxmacs-run-command "scratch that")
    (voxmacs-run-command "scratch that")
    (should (equal (buffer-string) "        Order total: $"))))

(ert-deftest voxmacs-tutorial-undo-exercise ()
  (voxmacs-test-tutorial voxmacs-tutorial "Nothing here" "Nothing here"
    (let ((before (buffer-string)))
      (voxmacs-test--say-on "worth" "chuck")
      (should-not (equal (buffer-string) before))
      (voxmacs-run-command "scratch that")
      (should (equal (buffer-string) before))
      (voxmacs-run-command "redo that")
      (should-not (equal (buffer-string) before))
      (voxmacs-run-command "scratch that")
      (should (equal (buffer-string) before))
      (voxmacs-test--say-on "worth" "chuck")
      (goto-char (point-max))
      (insert "x")
      (let ((typed (buffer-string)))
        (voxmacs-run-command "scratch that")
        (should (equal (buffer-string) typed))))))

(ert-deftest voxmacs-tutorial-code-exercises ()
  (skip-unless (and (fboundp 'treesit-language-available-p) (treesit-language-available-p 'python)))
  (voxmacs-test-tutorial voxmacs-tutorial-code "^def unused" "^third"
    (should (derived-mode-p 'prog-mode))
    (voxmacs-test--say-on "debug" "chuck arg" "name, debug,")
    (should (string-search "def greet(name, greeting=\"Hello\"):" (buffer-string)))
    (voxmacs-test--say-on "summary" "chuck funk" "return summary")
    (should-not (string-search "def unused" (buffer-string)))
    (voxmacs-test--say-on "message" "take statement" "message = f")
    (should (equal (buffer-substring (region-beginning) (region-end))
                   "message = f\"{greeting}, {name}!\""))
    (deactivate-mark)
    (voxmacs-test--say-on "second" "chuck block" "second = 2")
    (should-not (string-match-p "^\\(first\\|second\\|third\\) =" (buffer-string)))))

(ert-deftest voxmacs-tutorial-every-exercise ()
  (skip-unless (and (fboundp 'treesit-language-available-p) (treesit-language-available-p 'python)))
  (voxmacs-test-tutorial voxmacs-tutorial-code "^def volume" "return width"
    (transient-mark-mode 1)
    (voxmacs-test--say-on "height" "take every arg")
    (should (equal (voxmacs-test-selections) '("width" "height" "depth")))))

(ert-deftest voxmacs-tutorial-steps-by-voice-and-resumes ()
  (save-window-excursion
    (voxmacs-tutorial)
    (unwind-protect
        (let ((voxmacs-state 'awake) (voxmacs-speech-mode 'command) (this-command nil))
          (voxmacs-test-from-timer "tutorial next")
          (should (looking-at "\\* START LISTENING"))
          (voxmacs-test-from-timer "tutorial next" "tutorial previous")
          (should (looking-at "\\* START LISTENING"))
          (voxmacs-test-from-timer "tutorial next")
          (let ((step (buffer-substring (point) (line-end-position))))
            (kill-buffer "*voxmacs tutorial*")
            (voxmacs-test-from-timer "tutorial resume")
            (should (equal (buffer-name) "*voxmacs tutorial*"))
            (should (equal (buffer-substring (point) (line-end-position)) step))))
      (when (get-buffer "*voxmacs tutorial*") (kill-buffer "*voxmacs tutorial*")))))

(ert-deftest voxmacs-tutorial-lists-its-steps-and-goes-to-one ()
  (save-window-excursion
    (unwind-protect
        (let ((voxmacs-state 'awake) (voxmacs-speech-mode 'command) (this-command nil))
          (voxmacs-test-from-timer "tutorial list")
          (with-current-buffer "*voxmacs tutorial steps*"
            (should (string-match-p "^  3  Take$" (buffer-string))))
          (voxmacs-test-from-timer "tutorial three")
          (should (equal (buffer-name) "*voxmacs tutorial*"))
          (should (looking-at "\\* TAKE$"))
          (voxmacs-test-from-timer "tutorial one")
          (should (looking-at "\\* START LISTENING$")))
      (when (get-buffer "*voxmacs tutorial*") (kill-buffer "*voxmacs tutorial*")))))

(ert-deftest voxmacs-tutorial-needs-hats ()
  (let ((voxmacs-hats nil))
    (should-error (voxmacs-tutorial) :type 'user-error)
    (should-error (voxmacs-tutorial-code) :type 'user-error)))

