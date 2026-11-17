;;; voxmacs-commands.el --- Run Emacs commands by voice -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; "run save buffer" opens M-x with `save-buffer' filled in; "go ahead" presses
;; RET in the minibuffer and "cancel" presses C-g.  The spoken names come
;; from every interactive command Emacs knows, so newly loaded packages
;; add theirs.  Nothing runs without confirmation, since a misheard name
;; could be any command.

;;; Code:

(require 'voxmacs-compat)
(require 'voxmacs-grammar)

(defcustom voxmacs-command-spellings '(("goto" . "go to"))
  "Alist of (PART . SPOKEN) for parts of command names said differently.
The default (\"goto\" . \"go to\") makes `goto-line' \"go to line\"."
  :type '(alist :key-type string :value-type string)
  :group 'voxmacs
  :set (lambda (sym val)
         (set-default sym val)
         (when (fboundp 'voxmacs-commands-refresh) (voxmacs-commands-refresh))))

(defvar voxmacs-commands--table nil
  "Hash table from spoken name to command symbol, or nil until built.")

(defun voxmacs-commands--spoken (name)
  "What to say for the command NAME, or nil when it is not plain words.
Names with digits, punctuation or a \"--\" (internal) part are skipped."
  (let ((name (downcase name)))
    (when (string-match-p "\\`[a-z]+\\(-[a-z]+\\)*\\'" name)
      (voxmacs-grammar-normalize
       (mapconcat (lambda (part) (alist-get part voxmacs-command-spellings part nil #'equal))
                  (split-string name "-") " ")))))

(defvar voxmacs-commands--words nil
  "The spoken command names, sorted, for the emacs slot.")

(defun voxmacs-commands-refresh ()
  "Rebuild the spoken command names from the commands Emacs knows now."
  (let ((table (make-hash-table :test #'equal)))
    (mapatoms
     (lambda (sym)
       (when-let* (((commandp sym))
                   ((not (get sym 'byte-obsolete-info)))
                   (spoken (voxmacs-commands--spoken (symbol-name sym))))
         (let ((prev (gethash spoken table)))
           (when (or (not prev) (string< (symbol-name sym) (symbol-name prev)))
             (puthash spoken sym table))))))
    (setq voxmacs-commands--table table
          voxmacs-commands--words (sort (hash-table-keys table) #'string<))
    (run-hooks 'voxmacs-grammar-change-hook)))

(defun voxmacs-commands-ensure ()
  (unless voxmacs-commands--table (voxmacs-commands-refresh)))

(defun voxmacs-commands-lookup (spoken)
  (voxmacs-commands-ensure)
  (gethash spoken voxmacs-commands--table))

(defvar voxmacs-commands--refresh-timer nil)

(defun voxmacs-commands--after-load (_file)
  "Pick up commands from a newly loaded file once Emacs is idle."
  (when voxmacs-commands--table
    (unless (timerp voxmacs-commands--refresh-timer)
      (setq voxmacs-commands--refresh-timer
            (run-with-idle-timer 1 nil (lambda ()
                                         (setq voxmacs-commands--refresh-timer nil)
                                         (voxmacs-commands-refresh)))))))

;;;; Prompting

(defvar voxmacs-commands--queued nil
  "While a voice command runs from the command loop, the number of events
it has queued; nil otherwise.")

(defun voxmacs-commands-next (&rest events)
  "Have the command loop read EVENTS after the ones queued before them.
In a voice command they go ahead of any waiting voice command and stay
out of keyboard macros, which record the voice command itself."
  (voxmacs-commands--events)
  (if voxmacs-commands--queued
      (let ((n voxmacs-commands--queued))
        (setq unread-command-events (append (take n unread-command-events)
                                            (mapcar (lambda (e) (cons 'no-record e)) events)
                                            (nthcdr n unread-command-events))
              voxmacs-commands--queued (+ n (length events))))
    (setq unread-command-events (append unread-command-events events))))

(defun voxmacs-commands-prompt (command)
  "Open M-x with COMMAND filled in, from the command loop.
A minibuffer opened while a command runs would block further input and
C-g would not quit it, so this queues an event."
  (voxmacs-commands-next (list 'voxmacs-run command)))

(defun voxmacs-commands--read (event)
  "Run M-x with the command carried by EVENT filled in."
  (interactive "e")
  (let ((name (symbol-name (cadr event))))
    (minibuffer-with-setup-hook (lambda () (insert name))
      (call-interactively #'execute-extended-command))))

(defun voxmacs-commands-call (fn)
  "Call FN from the command loop, as a command, so that it may prompt
and C-g quits it.  FN sees the command before the voice command as
`last-command'."
  (let ((previous last-command))
    (voxmacs-commands-next (list 'voxmacs-call (lambda () (setq last-command previous) (funcall fn))))))

(defvar voxmacs-commands-refused-function #'ignore
  "Called when a function `voxmacs-commands-call' queued signals.  A
string it returns is added to the message of a `user-error'.")

(defun voxmacs-commands--call (event)
  "Call the function EVENT carries."
  (interactive "e")
  (condition-case err (funcall (cadr event))
    (t (let ((note (funcall voxmacs-commands-refused-function)))
         (if (and note (eq (car err) 'user-error))
             (signal 'user-error (list (concat (error-message-string err) note)))
           (signal (car err) (cdr err)))))))

(declare-function voxmacs-voice-command "voxmacs-actions")

(defvar-keymap voxmacs-commands--events-map
  "<voxmacs-say>" #'voxmacs-voice-command
  "<voxmacs-call>" #'voxmacs-commands--call
  "<voxmacs-run>" #'voxmacs-commands--read)

(define-minor-mode voxmacs-commands--events-mode
  "Run the events voice commands queue for the command loop."
  :global t :group 'voxmacs :keymap voxmacs-commands--events-map
  (let ((commands (list 'voxmacs-voice-command 'voxmacs-commands--call 'voxmacs-commands--read)))
    (mapatoms (lambda (s) (when (get s 'voxmacs-name) (push s commands))))
    (voxmacs-compat-run-once commands voxmacs-commands--events-mode)))

(defun voxmacs-commands--events ()
  (unless voxmacs-commands--events-mode (voxmacs-commands--events-mode 1)))

(defvar voxmacs-commands--called nil
  "The command a voice command called last.")

(defun voxmacs-commands-interactively (command)
  "Call COMMAND interactively, or the command remapped in its place, as
the command the command loop runs, so `last-command' and repeat maps
see it."
  (let ((command (or (command-remapping command) command)))
    (setq this-command command real-this-command command voxmacs-commands--called command)
    (call-interactively command)))

(defun voxmacs-commands-call-command (command &optional count around)
  "Call COMMAND from the command loop, with COUNT as its prefix argument,
or else the one typed before the voice command.  AROUND, when given, is
called with a function that calls COMMAND."
  (let ((arg (or count current-prefix-arg)))
    (voxmacs-commands-call (lambda ()
                             (funcall (or around #'funcall)
                                      (lambda ()
                                        (let ((current-prefix-arg arg))
                                          (voxmacs-commands-interactively command))))))))

(defun voxmacs-commands-call-with-text (command text &optional around)
  "Call COMMAND from the command loop with TEXT typed at its first prompt,
which exits when the prompt takes any text or TEXT completes exactly.
AROUND is as for `voxmacs-commands-call-command'."
  (voxmacs-commands-call
   (lambda ()
     (funcall (or around #'funcall)
              (lambda ()
                (minibuffer-with-setup-hook
                    (lambda ()
                      (delete-minibuffer-contents)
                      (insert text)
                      (when (or (not minibuffer-completion-table)
                                (test-completion text minibuffer-completion-table
                                                 minibuffer-completion-predicate))
                        (push ?\r unread-command-events)))
                  (voxmacs-commands-interactively command)))))))

(defun voxmacs-commands-press (key)
  "Press KEY in the active minibuffer.  Return nil when there is none."
  (when (active-minibuffer-window)
    (voxmacs-commands-next key)
    t))

(defconst voxmacs-commands--keys
  '(("enter" . ?\r) ("escape" . escape) ("tab" . ?\t) ("space" . ?\s) ("wipe" . ?\d) ("delete" . ?\d)
    ("forward delete" . delete) ("home" . home) ("end" . end) ("page up" . prior) ("page down" . next)
    ("insert" . insert) ("up" . up) ("down" . down) ("left" . left) ("right" . right))
  "Events of the key words that are not graphemes.")

(defconst voxmacs-commands--modifiers
  '(("control" . control) ("shift" . shift) ("meta" . meta) ("super" . super)))

(defun voxmacs-commands-key (words)
  "The event for a key press: WORDS are its modifier words, then its key
word.  Shift on a letter types the capital."
  (let* ((key (car (last words)))
         (base (or (voxmacs-grammar-letter-char key)
                   (cdr (assoc key voxmacs-commands--keys))
                   (and (string-prefix-p "f " key)
                        (intern (format "f%d" (alist-get (intern (substring key 2))
                                                         (voxmacs-grammar--get 'numbers)))))))
         (mods (mapcar (lambda (w) (cdr (assoc w voxmacs-commands--modifiers))) (butlast words))))
    (when (and (memq 'shift mods) (characterp base) (/= base (upcase base)))
      (setq base (upcase base) mods (delq 'shift mods)))
    (event-convert-list (append mods (list base)))))

(provide 'voxmacs-commands)
;;; voxmacs-commands.el ends here
