;;; voxmacs-tutorial.el --- Interactive voxmacs tutorial -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Code:

(defconst voxmacs-tutorial--dir
  (file-name-directory (or load-file-name buffer-file-name)))

(defun voxmacs-tutorial--open (file name mode)
  "Show a fresh copy of FILE in buffer NAME with major MODE and return it.
Turns on `voxmacs-mode' so the copy has hats a command can name."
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
  (switch-to-buffer (voxmacs-tutorial--open "voxmacs-tutorial.txt" "*voxmacs tutorial*" #'text-mode)))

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

(provide 'voxmacs-tutorial)
;;; voxmacs-tutorial.el ends here
