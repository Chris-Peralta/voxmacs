;;; voxmacs-dictate.el --- Dictation formatters -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; "say hello world" inserts "hello world"; "snake get user" inserts
;; "get_user".  The first word names the formatter.

;;; Code:

(require 'subr-x)

(defconst voxmacs-dictate--prose '("say" "sentence" "title" "trot" "proud" "leap")
  "Formatters for prose, which follow punctuation with a space.")

(defun voxmacs-dictate--initial (word)
  (if (string-empty-p word) word (concat (upcase (substring word 0 1)) (substring word 1))))

(defun voxmacs-dictate-format (formatter text)
  "TEXT, words separated by spaces, written the way FORMATTER says."
  (let ((words (split-string text)))
    (pcase formatter
      ("say" (string-join words " "))
      ("sentence" (voxmacs-dictate--initial (string-join words " ")))
      ("title" (mapconcat #'voxmacs-dictate--initial words " "))
      ("snake" (string-join words "_"))
      ("dash" (string-join words "-"))
      ("constant" (upcase (string-join words "_")))
      ("camel" (concat (car words) (mapconcat #'voxmacs-dictate--initial (cdr words) "")))
      ("pascal" (mapconcat #'voxmacs-dictate--initial words ""))
      ("all cap" (upcase (string-join words " ")))
      ("all down" (downcase (string-join words " ")))
      ("dotted" (string-join words "."))
      ("dub string" (format "\"%s\"" (string-join words " ")))
      ("string" (format "'%s'" (string-join words " ")))
      ("dunder" (string-join words "__"))
      ("packed" (string-join words "::"))
      ("padded" (format " %s " (string-join words " ")))
      ("slasher" (concat "/" (string-join words "/")))
      ("conga" (string-join words "/"))
      ("smash" (string-join words ""))
      ("trot" (concat (string-join words " ") " "))
      ("proud" (voxmacs-dictate--initial (string-join words " ")))
      ("leap" (concat (voxmacs-dictate--initial (string-join words " ")) " "))
      (_ (error "Unknown formatter %S" formatter)))))

(defun voxmacs-dictate--joins-p (char prose)
  "Whether CHAR needs a space between it and inserted text."
  (and char
       (or (memq (char-syntax char) '(?w ?_))
           (and prose (memq char '(?. ?, ?\; ?: ?! ??))))))

(defun voxmacs-dictate-insert (formatter text)
  "Insert TEXT formatted by FORMATTER at point, replacing an active region.
Add a space where it would run into a neighboring word.  Return markers
around the inserted text."
  (when (use-region-p)
    (delete-region (region-beginning) (region-end))
    (deactivate-mark))
  (let ((prose (member formatter voxmacs-dictate--prose)))
    (when (voxmacs-dictate--joins-p (char-before) prose) (insert " "))
    (let ((beg (point-marker)))
      (insert (voxmacs-dictate-format formatter text))
      (prog1 (cons beg (point-marker))
        (when (voxmacs-dictate--joins-p (char-after) nil)
          (save-excursion (insert " ")))))))

(provide 'voxmacs-dictate)
;;; voxmacs-dictate.el ends here
