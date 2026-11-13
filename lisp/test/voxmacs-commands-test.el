;;; voxmacs-commands-test.el --- Running Emacs commands by voice -*- lexical-binding: t -*-

(require 'voxmacs-test-helpers)

(defvar voxmacs-test--pinged nil)

(defun voxmacs-test-ping ()
  (interactive)
  (setq voxmacs-test--pinged t))

(defun voxmacs-test-ping-v2 () (interactive))
(defun voxmacs-test--internal () (interactive))
(defun Voxmacs-test-shout () (interactive))

(define-key global-map [voxmacs-test-end] #'ignore)

(defun voxmacs-test--command-loop (&rest during-prompt)
  "Let the command loop handle queued events, saying DURING-PROMPT in any prompt."
  (let ((say (lambda () (apply #'voxmacs-test-from-timer during-prompt))))
    (add-hook 'minibuffer-setup-hook say 90)
    (unwind-protect (condition-case nil (execute-kbd-macro [voxmacs-test-end]) (quit nil))
      (remove-hook 'minibuffer-setup-hook say))))

(defmacro voxmacs-test-with-commands (&rest body)
  (declare (indent 0))
  `(let ((voxmacs-test--pinged nil)
         (voxmacs-state 'awake)
         (voxmacs--queue nil)
         (voxmacs--busy nil)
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

(ert-deftest voxmacs-run-refuses-inside-a-prompt ()
  (voxmacs-test-with-commands
    (voxmacs-run-command "run voxmacs test ping")
    (voxmacs-test--command-loop "run voxmacs test ping" "cancel")
    (should (member "voxmacs: finish the current prompt first" messages))
    (should-not voxmacs-test--pinged)))

(provide 'voxmacs-commands-test)

(ert-deftest voxmacs-custom-action-calls-a-command-at-the-target ()
  (voxmacs-test-with-buffer "alpha bravo charlie" '(("blue" ?b 7))
    (let ((unread-command-events nil))
      (unwind-protect
          (progn
            (customize-set-variable 'voxmacs-custom-actions '(("shout" upcase-region)
                                                              ("visit" ignore :stay t)))
            (goto-char 3)
            (voxmacs-test-from-timer "shout blue bomb")
            (should (equal (buffer-string) "alpha bravo charlie"))
            (voxmacs-test--command-loop)
            (should (equal (buffer-string) "alpha BRAVO charlie"))
            (should (= (point) 3))
            (voxmacs-test-from-timer "visit blue bomb")
            (voxmacs-test--command-loop)
            (should (= (point) 7)))
        (customize-set-variable 'voxmacs-custom-actions nil)))
    (should-not (voxmacs-grammar-parse "shout blue bomb" 'awake))))

(ert-deftest voxmacs-scout-searches-for-the-target-text ()
  (voxmacs-test-with-buffer "alpha beta alpha beta" '(("blue" ?b 7))
    (let ((unread-command-events nil))
      (goto-char 1)
      (voxmacs-test-from-timer "scout blue bomb")
      (voxmacs-test--command-loop)
      (should (equal (car search-ring) "beta"))
      (should (= (point) 11)))))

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
    (let ((unread-command-events nil)
          (xref-backend-functions (list (lambda () 'voxmacs-test))))
      (voxmacs-test-from-timer "define blue bomb")
      (voxmacs-test--command-loop)
      (should (= (point) 7)))))

(ert-deftest voxmacs-follow-opens-the-file-named-at-the-target ()
  (let ((file (make-temp-file "voxmacs-follow" nil ".txt" "inside\n")))
    (unwind-protect
        (voxmacs-test-with-buffer (concat "see " file) '(("default" ?a 5))
          (let ((unread-command-events nil))
            (voxmacs-test-from-timer "follow air")
            (voxmacs-test--command-loop)
            (should (equal (buffer-file-name) file))
            (kill-buffer)))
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
