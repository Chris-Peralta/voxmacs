;;; voxmacs-tutorial.el --- Interactive voxmacs tutorial -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Code:

(require 'voxmacs-actions)

(defconst voxmacs-tutorial--buffer "*voxmacs tutorial*")

(defconst voxmacs-tutorial--dir
  (file-name-directory (or load-file-name buffer-file-name)))

(defun voxmacs-tutorial--open (file name mode)
  "Show a fresh copy of FILE in buffer NAME with major MODE and return it.
Turns on `voxmacs-mode' so the copy has hats a command can name, and
refuses when `voxmacs-hats' is off."
  (unless voxmacs-hats
    (user-error "The tutorial names hats; turn on `voxmacs-hats' first"))
  (unless (bound-and-true-p voxmacs-mode)
    (voxmacs-mode 1))
  (let ((buffer (get-buffer-create name)))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert-file-contents (expand-file-name file voxmacs-tutorial--dir)))
      (funcall mode)
      (set-buffer-modified-p nil)
      (goto-char (point-min)))
    buffer))

;;;###autoload
(defun voxmacs-tutorial ()
  "Start the voxmacs tutorial in a private buffer, with hats shown."
  (interactive)
  (switch-to-buffer (voxmacs-tutorial--open "voxmacs-tutorial.txt" voxmacs-tutorial--buffer #'text-mode)))

(defvar voxmacs-tutorial--step nil
  "The heading of the tutorial step shown last, for `voxmacs-tutorial-resume'.")

(defun voxmacs-tutorial--show-step ()
  "Show the step at point from its heading, and remember it."
  (beginning-of-line)
  (setq voxmacs-tutorial--step (buffer-substring-no-properties (point) (line-end-position)))
  (when-let* ((window (get-buffer-window)))
    (set-window-start window (point))))

(defun voxmacs-tutorial-next ()
  "Go to the tutorial's next step."
  (interactive)
  (end-of-line)
  (unless (re-search-forward "^\\* " nil t) (user-error "this is the last step"))
  (voxmacs-tutorial--show-step))

(defun voxmacs-tutorial-previous ()
  "Go to the tutorial's previous step."
  (interactive)
  (beginning-of-line)
  (unless (re-search-backward "^\\* " nil t) (user-error "this is the first step"))
  (voxmacs-tutorial--show-step))

(defun voxmacs-tutorial-restart ()
  "Start the tutorial again from a fresh copy."
  (interactive)
  (setq voxmacs-tutorial--step nil)
  (voxmacs-tutorial))

(defun voxmacs-tutorial-resume ()
  "Go back to the tutorial, at the step shown last."
  (interactive)
  (if-let* ((buffer (get-buffer voxmacs-tutorial--buffer)))
      (switch-to-buffer buffer)
    (let ((step voxmacs-tutorial--step))
      (voxmacs-tutorial)
      (when (and step (search-forward (concat "\n" step "\n") nil t))
        (forward-line -1)
        (voxmacs-tutorial--show-step)))))

(defun voxmacs-tutorial--headings ()
  "The tutorial's step headings, from its buffer or its file."
  (with-current-buffer (or (get-buffer voxmacs-tutorial--buffer)
                           (let ((b (generate-new-buffer " *voxmacs tutorial steps*" t)))
                             (with-current-buffer b
                               (insert-file-contents (expand-file-name "voxmacs-tutorial.txt" voxmacs-tutorial--dir)))
                             b))
    (prog1 (save-excursion
             (goto-char (point-min))
             (let (headings)
               (while (re-search-forward "^\\* \\(.*\\)" nil t)
                 (push (match-string-no-properties 1) headings))
               (nreverse headings)))
      (unless (equal (buffer-name) voxmacs-tutorial--buffer) (kill-buffer)))))

(defun voxmacs-tutorial-list ()
  "List the tutorial's steps, each with the number \"tutorial <n>\" takes."
  (interactive)
  (with-help-window "*voxmacs tutorial steps*"
    (seq-do-indexed (lambda (heading i) (princ (format "%3d  %s\n" (1+ i) (capitalize heading))))
                    (voxmacs-tutorial--headings))))

(defun voxmacs-tutorial-step (n)
  "Go to the tutorial's step N, opening the tutorial if it is not open."
  (interactive "p")
  (unless (<= 1 n (length (voxmacs-tutorial--headings)))
    (user-error "The tutorial has no step %d" n))
  (if-let* ((buffer (get-buffer voxmacs-tutorial--buffer)))
      (switch-to-buffer buffer)
    (voxmacs-tutorial))
  (goto-char (point-min))
  (re-search-forward "^\\* " nil t n)
  (voxmacs-tutorial--show-step))

(defun voxmacs-tutorial--shown-p ()
  (equal (buffer-name) voxmacs-tutorial--buffer))

;;;###autoload
(defun voxmacs-tutorial-code ()
  "Open the tutorial's code practice in another window."
  (interactive)
  (pop-to-buffer
   (voxmacs-tutorial--open "voxmacs-tutorial.py" "*voxmacs tutorial code*"
                           (if (and (fboundp 'treesit-language-available-p)
                                    (treesit-language-available-p 'python))
                               #'python-ts-mode
                             #'python-mode))))

(voxmacs-define-commands
 'tutorial '(("tutorial next" voxmacs-tutorial-next)
             ("tutorial previous" voxmacs-tutorial-previous)
             ("tutorial restart" voxmacs-tutorial-restart))
 :when (lambda () (voxmacs-tutorial--shown-p)))

(provide 'voxmacs-tutorial)
;;; voxmacs-tutorial.el ends here
