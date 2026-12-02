;;; voxmacs-commands-test.el --- Running Emacs commands by voice -*- lexical-binding: t -*-

(require 'voxmacs-test-helpers)

(defvar voxmacs-test--pinged nil)

(defun voxmacs-test-ping ()
  (interactive)
  (setq voxmacs-test--pinged t))

(defun voxmacs-test-ping-v2 () (interactive))
(defun voxmacs-test--internal () (interactive))
(defun Voxmacs-test-shout () (interactive))

(defmacro voxmacs-test-with-commands (&rest body)
  (declare (indent 0))
  `(let ((voxmacs-test--pinged nil)
         (voxmacs-state 'awake)
         (voxmacs--queue nil)
         (unread-command-events nil)
         (messages nil))
     (voxmacs-commands-refresh)
     (cl-letf (((symbol-function 'message)
                (lambda (fmt &rest args) (when fmt (push (apply #'format fmt args) messages)))))
       (with-temp-buffer ,@body))))

(ert-deftest voxmacs-run-fills-m-x-and-go-ahead-runs-it ()
  (voxmacs-test-with-commands
    (voxmacs-run-command "run voxmacs test ping")
    (should-not voxmacs-test--pinged)
    (voxmacs-test--command-loop "go ahead")
    (should voxmacs-test--pinged)))

(ert-deftest voxmacs-run-waits-for-confirmation ()
  (voxmacs-test-with-commands
    (let (seen)
      (cl-letf (((symbol-function 'voxmacs-test-from-timer)
                 (lambda (&rest _) (setq seen (minibuffer-contents)) (voxmacs-commands-press ?\C-g))))
        (voxmacs-run-command "run voxmacs test ping")
        (voxmacs-test--command-loop))
      (should (equal seen "voxmacs-test-ping"))
      (should-not voxmacs-test--pinged))))

(ert-deftest voxmacs-cancel-abandons-the-prompt ()
  (voxmacs-test-with-commands
    (voxmacs-run-command "run voxmacs test ping")
    (voxmacs-test--command-loop "cancel")
    (should-not voxmacs-test--pinged)
    (should-not (active-minibuffer-window))))

(ert-deftest voxmacs-go-and-cancel-need-a-prompt ()
  (voxmacs-test-with-commands
    (insert "text")
    (voxmacs-run-command "go ahead")
    (voxmacs-run-command "cancel")
    (should (equal (buffer-string) "text"))
    (should (member "voxmacs: no prompt to confirm" messages))
    (should (member "voxmacs: no prompt to cancel" messages))))

(ert-deftest voxmacs-run-only-knows-commands-with-plain-word-names ()
  (voxmacs-test-with-commands
    (voxmacs-run-command "run voxmacs test ping v")
    (voxmacs-run-command "run voxmacs test internal")
    (voxmacs-run-command "run voxmacs test ping")
    (should (equal unread-command-events '((voxmacs-run voxmacs-test-ping))))
    (should (seq-filter (lambda (m) (string-prefix-p "voxmacs: not a command" m)) messages))))

(ert-deftest voxmacs-run-says-capitalized-names-in-lower-case ()
  (voxmacs-test-with-commands
    (voxmacs-run-command "run voxmacs test shout")
    (should (equal unread-command-events '((voxmacs-run Voxmacs-test-shout))))))

(ert-deftest voxmacs-run-uses-spellings ()
  (let ((voxmacs-command-spellings '(("ping" . "bell"))))
    (voxmacs-test-with-commands
      (voxmacs-run-command "run voxmacs test bell")
      (should (equal unread-command-events '((voxmacs-run voxmacs-test-ping)))))))

(ert-deftest voxmacs-chain-gives-the-rest-to-a-prompt-it-opens ()
  (voxmacs-test-with-commands
    (voxmacs-test-from-timer "run voxmacs test ping then go ahead")
    (should voxmacs-test--pinged)
    (should-not (active-minibuffer-window))))

(ert-deftest voxmacs-run-refuses-inside-a-prompt ()
  (voxmacs-test-with-commands
    (voxmacs-run-command "run voxmacs test ping")
    (voxmacs-test--command-loop "run voxmacs test ping" "cancel")
    (should (member "voxmacs: finish the current prompt first" messages))
    (should-not voxmacs-test--pinged)))

(provide 'voxmacs-commands-test)

(ert-deftest voxmacs-custom-action-calls-a-command-at-the-target ()
  (voxmacs-test-with-buffer "alpha bravo charlie" '(("blue" ?b 7))
    (unwind-protect
        (progn
          (customize-set-variable 'voxmacs-custom-actions '(("shout" upcase-region)
                                                            ("visit" ignore :stay t)))
          (goto-char 3)
          (voxmacs-test-from-timer "shout blue bomb")
          (should (equal (buffer-string) "alpha BRAVO charlie"))
          (should (= (point) 3))
          (voxmacs-test-from-timer "visit blue bomb")
          (should (= (point) 7)))
      (customize-set-variable 'voxmacs-custom-actions nil))
    (should-not (voxmacs-grammar-parse "shout blue bomb" 'awake))))

(ert-deftest voxmacs-scout-searches-for-the-target-text ()
  (voxmacs-test-with-buffer "alpha beta alpha beta" '(("blue" ?b 7))
    (goto-char 1)
    (voxmacs-test-from-timer "scout blue bomb")
    (should (equal (car search-ring) "beta"))
    (should (= (point) 11))))

(require 'xref)

(cl-defmethod xref-backend-identifier-at-point ((_ (eql voxmacs-test)))
  (thing-at-point 'symbol))

(cl-defmethod xref-backend-definitions ((_ (eql voxmacs-test)) identifier)
  "The first occurrence of IDENTIFIER."
  (save-excursion
    (goto-char (point-min))
    (search-forward identifier)
    (list (xref-make identifier (xref-make-buffer-location (current-buffer) (match-beginning 0))))))

(ert-deftest voxmacs-define-goes-to-the-definition-at-the-target ()
  (voxmacs-test-with-buffer "alpha beta gamma beta" '(("blue" ?b 18))
    (let ((xref-backend-functions (list (lambda () 'voxmacs-test))))
      (goto-char 3)
      (voxmacs-test-from-timer "define blue bomb")
      (should (= (point) 7))
      (pop-to-mark-command)
      (should (= (point) 3)))))

(defun voxmacs-test-shout ()
  (interactive)
  (insert "shout"))

(defun voxmacs-test-whisper ()
  (interactive)
  (insert "whisper"))

(ert-deftest voxmacs-custom-command-calls-a-command-or-its-remapping ()
  (voxmacs-test-with-buffer "" nil
    (unwind-protect
        (progn
          (customize-set-variable 'voxmacs-custom-commands '(("shout here" voxmacs-test-shout)))
          (voxmacs-test-from-timer "shout here")
          (should (equal (buffer-string) "shout"))
          (let ((map (define-keymap "<remap> <voxmacs-test-shout>" #'voxmacs-test-whisper)))
            (use-local-map map)
            (voxmacs-test-from-timer "shout here"))
          (should (equal (buffer-string) "shoutwhisper")))
      (customize-set-variable 'voxmacs-custom-commands nil))
    (should-not (voxmacs-grammar-parse "shout here" 'awake))))

(defun voxmacs-test-prefix (arg)
  (interactive "P")
  (insert (format "%S" arg)))

(ert-deftest voxmacs-typed-prefix-argument-reaches-the-emacs-command ()
  (voxmacs-test-with-buffer "" nil
    (unwind-protect
        (progn
          (customize-set-variable 'voxmacs-custom-commands '(("shout here" voxmacs-test-prefix)))
          (customize-set-variable 'voxmacs-custom-actions '(("push down" voxmacs-test-prefix :stay t)))
          (execute-kbd-macro (vector ?\C-u '(voxmacs-say "shout here") 'voxmacs-test-end))
          (should (equal (buffer-string) "(4)"))
          (execute-kbd-macro (vector '(voxmacs-say "shout here") 'voxmacs-test-end))
          (should (equal (buffer-string) "(4)nil"))
          (execute-kbd-macro (vector ?\C-u ?3 '(voxmacs-say "push down this") 'voxmacs-test-end))
          (should (equal (buffer-string) "(4)3nil")))
      (customize-set-variable 'voxmacs-custom-commands nil)
      (customize-set-variable 'voxmacs-custom-actions nil))))

(ert-deftest voxmacs-prefix-gives-the-next-command-its-argument ()
  (voxmacs-test-with-buffer "" nil
    (define-key global-map [voxmacs-test-prefix] #'voxmacs-test-prefix)
    (execute-kbd-macro (vector '(voxmacs-say "prefix") 'voxmacs-test-prefix '(voxmacs-say "prefix three")
                               'voxmacs-test-prefix 'voxmacs-test-prefix 'voxmacs-test-end))
    (should (equal (buffer-string) "(4)3nil"))))

(ert-deftest voxmacs-again-repeats-a-typed-command ()
  (voxmacs-test-with-buffer "" nil
    (define-key global-map [voxmacs-test-prefix] #'voxmacs-test-prefix)
    (execute-kbd-macro (vector ?\C-u 'voxmacs-test-prefix '(voxmacs-say "again") '(voxmacs-say "twice")
                               'voxmacs-test-end))
    (should (equal (buffer-string) "(4)(4)(4)"))
    (voxmacs-test-from-timer "spell air" "again")
    (should (equal (buffer-string) "(4)(4)(4)aa"))))

(ert-deftest voxmacs-say-commands-run-from-m-x ()
  (voxmacs-test-with-buffer "one two" nil
    (transient-mark-mode 1)
    (set-mark 1)
    (goto-char 4)
    (call-interactively #'voxmacs-say-chuck)
    (should (equal (buffer-string) "two"))
    (voxmacs-test-from-timer "spell air")
    (let ((current-prefix-arg 2))
      (call-interactively #'voxmacs-say-repeat-that))
    (voxmacs-test--command-loop)
    (should (equal (buffer-string) "aaatwo"))
    (should-error (call-interactively #'voxmacs-say-spell) :type 'user-error)))

(defvar voxmacs-test--last nil)

(defun voxmacs-test-note-last ()
  (interactive)
  (setq voxmacs-test--last last-command))

(define-key global-map [voxmacs-test-note-last] #'voxmacs-test-note-last)

(ert-deftest voxmacs-voice-command-counts-as-its-command ()
  (voxmacs-test-with-buffer "" nil
    (execute-kbd-macro (vector '(voxmacs-say "spell air bomb") 'voxmacs-test-note-last))
    (should (eq voxmacs-test--last 'voxmacs-say-spell))
    (execute-kbd-macro (vconcat (vector '(voxmacs-say "spell air bomb")) (kbd "C-x z") (vector 'voxmacs-test-end)))
    (should (equal (buffer-string) "ababab"))))

(ert-deftest voxmacs-term-and-transpose-move-and-swap-balanced-expressions ()
  (voxmacs-test-with-buffer "(a) (b) (c)" nil
    (goto-char (point-min))
    (voxmacs-test-from-timer "term right two")
    (should (= (point) 8))
    (voxmacs-test-from-timer "transpose term")
    (should (equal (buffer-string) "(a) (c) (b)"))))

(ert-deftest voxmacs-go-back-returns-to-the-mark ()
  (voxmacs-test-with-buffer "one two three" nil
    (goto-char 5)
    (voxmacs-test-from-timer "mark")
    (goto-char (point-max))
    (voxmacs-test-from-timer "go back")
    (should (= (point) 5))))

(ert-deftest voxmacs-describe-function-shows-an-exact-name-at-once ()
  (voxmacs-test-with-buffer "" nil
    (voxmacs-test-from-timer "describe function save buffer")
    (should (string-match-p "save-buffer" (with-current-buffer (help-buffer) (buffer-string))))))

(ert-deftest voxmacs-describe-symbol-and-customize-face-take-the-name ()
  (voxmacs-test-with-buffer "" nil
    (voxmacs-test-from-timer "describe symbol fill column")
    (should (string-match-p "fill-column" (with-current-buffer (help-buffer) (buffer-string))))
    (unwind-protect
        (progn
          (voxmacs-test-from-timer "customize face bold")
          (should (get-buffer "*Customize Face: Bold*")))
      (when (get-buffer "*Customize Face: Bold*") (kill-buffer "*Customize Face: Bold*")))))

(ert-deftest voxmacs-search-finds-dictated-text-and-again ()
  (voxmacs-test-with-buffer "one two one two" nil
    (goto-char (point-min))
    (voxmacs-test-from-timer "find two")
    (should (= (point) 8))
    (voxmacs-test-from-timer "find next")
    (should (= (point) 16))
    (voxmacs-test-from-timer "find next")
    (should (= (point) 8))
    (voxmacs-test-from-timer "find back one")
    (should (= (point) 1))
    (voxmacs-test-from-timer "find last")
    (should (= (point) 9))))

(ert-deftest voxmacs-replace-asks-for-what-replaces-the-dictated-text ()
  (voxmacs-test-with-buffer "one two one" nil
    (goto-char (point-min))
    (let* ((prompts 0)
           (answer (lambda () (when (= (cl-incf prompts) 2) (insert "won") (push ?\r unread-command-events)))))
      (add-hook 'minibuffer-setup-hook answer 90)
      (unwind-protect
          (cl-letf (((symbol-function 'perform-replace)
                     (lambda (from to &rest _) (search-forward from) (replace-match to))))
            (voxmacs-test-from-timer "replace one"))
        (remove-hook 'minibuffer-setup-hook answer))
      (should (equal (buffer-string) "won two one")))))

(ert-deftest voxmacs-switch-buffer-goes-to-an-exact-name ()
  (let ((other (get-buffer-create "voxmacs other")))
    (unwind-protect
        (voxmacs-test-with-buffer "" nil
          (voxmacs-test-from-timer "switch buffer voxmacs other")
          (should (eq (window-buffer) other)))
      (kill-buffer other))))

(define-minor-mode voxmacs-test-staging-mode "For tests.")

(ert-deftest voxmacs-commands-for-a-mode-are-heard-only-while-it-is-on ()
  (voxmacs-test-with-buffer "" nil
    (unwind-protect
        (progn
          (voxmacs-define-commands 'voxmacs-test '(("shout here" voxmacs-test-shout)) :when 'voxmacs-test-staging-mode)
          (voxmacs-test-from-timer "shout here")
          (should (equal (buffer-string) ""))
          (voxmacs-test-staging-mode 1)
          (voxmacs-test-from-timer "shout here")
          (should (equal (buffer-string) "shout"))
          (voxmacs-test-staging-mode -1)
          (voxmacs-test-from-timer "shout here")
          (should (equal (buffer-string) "shout")))
      (voxmacs-define-commands 'voxmacs-test nil))))

(defun voxmacs-test-cycle ()
  "Type a, or b when the previous command was this one."
  (interactive)
  (insert (if (eq last-command 'voxmacs-test-cycle) "b" "a")))

(ert-deftest voxmacs-a-called-command-is-the-last-command-next-time ()
  (voxmacs-test-with-buffer "" nil
    (unwind-protect
        (progn
          (voxmacs-define-commands 'voxmacs-test '(("shout here" voxmacs-test-cycle)))
          (voxmacs--say-later "shout here")
          (voxmacs--say-later "shout here")
          (voxmacs-test--command-loop)
          (should (equal (buffer-string) "ab")))
      (voxmacs-define-commands 'voxmacs-test nil))))

(define-minor-mode voxmacs-test-mapless-mode "For tests.")

(defun voxmacs-test-mapless-shout (n)
  "Type shout N times."
  (interactive "p")
  (dotimes (_ n) (insert "shout")))

(ert-deftest voxmacs-family-takes-commands-for-a-mode-without-a-keymap ()
  (voxmacs-test-with-buffer "" nil
    (unwind-protect
        (progn
          (voxmacs-define-family "loud" 'voxmacs-test-mapless-mode "voxmacs-test-mapless-"
                                 :commands '(voxmacs-test-mapless-shout))
          (voxmacs-test-mapless-mode 1)
          (voxmacs-test-from-timer "loud shout")
          (should (equal (buffer-string) "shout")))
      (setq voxmacs--families (assq-delete-all 'voxmacs-test-mapless-mode voxmacs--families))
      (voxmacs-define-commands 'voxmacs-test-mapless-mode nil))))

(ert-deftest voxmacs-a-count-follows-a-command-for-a-mode ()
  (voxmacs-test-with-buffer "" nil
    (unwind-protect
        (progn
          (voxmacs-define-commands 'voxmacs-test '(("shout here" voxmacs-test-mapless-shout :count t))
                                   :when 'voxmacs-test-staging-mode)
          (voxmacs-test-staging-mode 1)
          (voxmacs-test-from-timer "shout here two")
          (should (equal (buffer-string) "shoutshout")))
      (voxmacs-define-commands 'voxmacs-test nil))))

(ert-deftest voxmacs-family-says-the-commands-of-a-modes-keymap ()
  (voxmacs-test-with-buffer "<<<<<<< mine\nours\n=======\ntheirs\n>>>>>>> other\nafter\n" nil
    (should-not (voxmacs-grammar-parse "merge keep lower" 'awake))
    (smerge-mode 1)
    (goto-char (point-min))
    (voxmacs-test-from-timer "merge keep lower")
    (should (equal (buffer-string) "theirs\nafter\n"))))

(ert-deftest voxmacs-custom-command-may-not-take-a-word-in-use ()
  (should-error (customize-set-variable 'voxmacs-custom-commands '(("chuck" ignore))))
  (customize-set-variable 'voxmacs-custom-commands nil))

(ert-deftest voxmacs-follow-opens-the-file-named-at-the-target ()
  (let ((file (make-temp-file "voxmacs-follow" nil ".txt" "inside\n")))
    (unwind-protect
        (voxmacs-test-with-buffer (concat "see " file) '(("default" ?a 5))
          (voxmacs-test-from-timer "follow air")
          (should (equal (buffer-file-name) file))
          (kill-buffer))
      (delete-file file))))

(ert-deftest voxmacs-scroll-moves-the-window-and-refuses-at-the-top ()
  (voxmacs-test-with-buffer "" nil
    (dotimes (i 100) (insert (format "line %d\n" i)))
    (goto-char (point-min))
    (set-window-start nil (point-min))
    (let ((results nil))
      (let ((record (lambda (_text result) (push result results))))
        (add-hook 'voxmacs-command-functions record)
        (unwind-protect (voxmacs-test-from-timer "scroll up" "scroll down three")
          (remove-hook 'voxmacs-command-functions record)))
      (should (equal results '(executed failed)))
      (should (= (line-number-at-pos (window-start)) 4)))))
