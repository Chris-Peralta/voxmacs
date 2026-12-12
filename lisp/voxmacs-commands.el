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
(require 'voxmacs-words)
(require 'voxmacs-loop)
(require 'voxmacs-actions)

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
  (voxmacs-commands--build)
  (run-hooks 'voxmacs-grammar-change-hook))

(defun voxmacs-commands--build ()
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
          voxmacs-commands--words (sort (hash-table-keys table) #'string<))))

(defun voxmacs-commands-ensure ()
  (unless voxmacs-commands--table (voxmacs-commands--build)))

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

;;;; Keys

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
         (base (or (voxmacs-words-letter-char key)
                   (cdr (assoc key voxmacs-commands--keys))
                   (and (string-prefix-p "f " key)
                        (intern (format "f%d" (alist-get (intern (substring key 2))
                                                         (voxmacs-grammar--get 'numbers)))))))
         (mods (mapcar (lambda (w) (cdr (assoc w voxmacs-commands--modifiers))) (butlast words))))
    (when (and (memq 'shift mods) (characterp base) (/= base (upcase base)))
      (setq base (upcase base) mods (delq 'shift mods)))
    (event-convert-list (append mods (list base)))))

(setq voxmacs-command-spoken-function #'voxmacs-commands--spoken)

(provide 'voxmacs-commands)
;;; voxmacs-commands.el ends here
