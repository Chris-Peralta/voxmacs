;;; voxmacs-test-helpers.el --- Shared test utilities -*- lexical-binding: t -*-

(require 'ert)
(require 'tome)

(defconst voxmacs-test-tome-dir
  (expand-file-name "../" (file-name-directory (or load-file-name buffer-file-name)))
  "Tome's directory, which holds its words, docs and test data.")

;; Typed words are parsed by the helper tools/ert.sh builds.
(setq voxmacs-parse-program
      (expand-file-name "../../incant/dist/incant" (file-name-directory (or load-file-name buffer-file-name))))

(defmacro voxmacs-test-with-buffer (text hats &rest body)
  "Run BODY in a selected buffer containing TEXT with HATS pinned.
HATS is a list of (COLOR CHAR POS).  Point starts at `point-max'."
  (declare (indent 2))
  `(let ((buf (generate-new-buffer "*voxmacs-test*")))
     (unwind-protect
         (save-window-excursion
           (switch-to-buffer buf)
           (buffer-enable-undo)
           (insert ,text)
           (undo-boundary)
           (let ((voxmacs-hats-test-map ,hats)
                 (voxmacs-flash-duration 0)
                 (voxmacs-state 'awake)
                 (voxmacs-speech-mode 'command)
                 (voxmacs-dictation-available t)
                 (voxmacs-dictate-next nil)
                 (voxmacs--recent nil)
                 (voxmacs--queue nil)
                 (unread-command-events nil)
                 (this-command nil)
                 (voxmacs--history nil)
                 (voxmacs--redo nil)
                 (voxmacs--that nil))
             ,@body))
       (kill-buffer buf))))

(defun voxmacs-test-region (region)
  "REGION, markers, as (BUFFER-NAME BEG . END)."
  (when region
    (cons (buffer-name (marker-buffer (car region)))
          (cons (marker-position (car region)) (marker-position (cdr region))))))

(defun voxmacs-test-end ()
  "End `voxmacs-test--command-loop', leaving what C-x z repeats alone."
  (interactive)
  (setq real-this-command last-repeatable-command))

(defvar voxmacs-test--repeatable nil)

(defun voxmacs-test-restore ()
  "Give a keyboard macro, which starts without it, what C-x z repeats."
  (interactive)
  (setq real-this-command voxmacs-test--repeatable))

(define-key global-map [voxmacs-test-restore] #'voxmacs-test-restore)
(add-to-list 'mc--default-cmds-to-run-once 'voxmacs-test-restore)

(define-key global-map [voxmacs-test-end] #'voxmacs-test-end)
(add-to-list 'mc--default-cmds-to-run-once 'voxmacs-test-end)
(voxmacs-loop--events-mode 1)

(defun voxmacs-test--command-loop (&rest during-prompt)
  "Let the command loop handle queued events, saying DURING-PROMPT in any prompt."
  (let ((say (lambda () (apply #'voxmacs-test-from-timer during-prompt))))
    (add-hook 'minibuffer-setup-hook say 90)
    (setq voxmacs-test--repeatable last-repeatable-command)
    (push 'voxmacs-test-restore unread-command-events)
    (unwind-protect (condition-case nil (execute-kbd-macro [voxmacs-test-end]) (quit nil))
      (remove-hook 'minibuffer-setup-hook say))))

(defun voxmacs-test-from-timer (&rest commands)
  "Run COMMANDS through `voxmacs-execute' from timers, as a process filter
would, each followed by the command loop when Emacs waits for a command."
  (dolist (c commands)
    (let ((done nil))
      (run-at-time 0 nil (lambda () (unwind-protect (voxmacs-execute c) (setq done t))))
      (while (not done) (accept-process-output nil 0.01))
      (unless this-command (voxmacs-test--command-loop)))))

(defun voxmacs-test-buffer-after (command)
  (voxmacs-test-from-timer command)
  (buffer-string))

(defun voxmacs-test-selections ()
  "Text each cursor selects, in buffer order, with point for an empty one."
  (let ((at (lambda (pt mk active)
              (if active (buffer-substring (min pt mk) (max pt mk)) pt))))
    (mapcar #'cdr
            (sort (cons (cons (point) (funcall at (point) (mark t) (region-active-p)))
                        (when (bound-and-true-p multiple-cursors-mode)
                          (mapcar (lambda (c)
                                    (let ((pt (marker-position (overlay-get c 'point))))
                                      (cons pt (funcall at pt (marker-position (overlay-get c 'mark))
                                                        (overlay-get c 'mark-active)))))
                                  (mc/all-fake-cursors))))
                  #'car-less-than-car))))

(defun voxmacs-test-taken (command)
  "Run COMMAND, then return what each cursor selects, and put point and
the region back."
  (transient-mark-mode 1)
  (let ((pt (point)))
    (voxmacs-test-from-timer command)
    (prog1 (voxmacs-test-selections)
      (when (bound-and-true-p multiple-cursors-mode) (multiple-cursors-mode 0))
      (deactivate-mark)
      (goto-char pt))))

(defmacro voxmacs-test-at (text pos &rest body)
  "Run BODY in a text buffer holding TEXT, point at POS (a string to
find, point before it), with a hat on its first character: blue for the
word \"bravo\" and default on \"alpha\"."
  (declare (indent 2))
  `(voxmacs-test-with-buffer ,text
       (delq nil (list (when (string-search "alpha" ,text) (list "default" ?a (1+ (string-search "alpha" ,text))))
                       (when (string-search "bravo" ,text) (list "blue" ?b (1+ (string-search "bravo" ,text))))))
     (goto-char (1+ (string-search ,pos ,text)))
     ,@body))

(defmacro voxmacs-test-python (text pos &rest body)
  (declare (indent 2))
  `(progn
     (skip-unless (and (fboundp 'treesit-language-available-p) (treesit-language-available-p 'python)))
     (voxmacs-test-with-buffer ,text nil
       (python-ts-mode)
       (goto-char (1+ (string-search ,pos ,text)))
       ,@body)))

;; The grammar the helper is sent

(defun voxmacs-test-sent-templates (vocabulary)
  "The text of each template the helper is sent for VOCABULARY."
  (mapcar (lambda (template) (alist-get 'text template))
          (alist-get 'templates (voxmacs-grammar-protocol-vocabulary vocabulary))))

(provide 'voxmacs-test-helpers)
