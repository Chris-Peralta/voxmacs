;;; voxmacs-record.el --- Record sessions as reproducible test clips -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; `voxmacs-record-session' restarts the helper so it also writes what it
;; hears to a WAV file, and saves alongside it the helper's events, the
;; buffer before and after, and the hats at the start.  A failure the
;; author reports this way can be replayed with `voiced -input'.

;;; Code:

(require 'voxmacs-compat)
(require 'voxmacs-process)

(defcustom voxmacs-record-directory (locate-user-emacs-file "voxmacs-recordings/")
  "Where `voxmacs-record-session' saves recordings."
  :type 'directory
  :group 'voxmacs)

(defvar voxmacs--recording nil "Plist of the recording in progress.")
(defvar voxmacs-mode)

(defun voxmacs--record-event (msg)
  (when voxmacs--recording
    (with-temp-buffer
      (insert (json-serialize `((t_ms . ,(round (* 1000 (- (float-time) (plist-get voxmacs--recording :start)))))
                                (event . ,msg)))
              "\n")
      (append-to-file (point-min) (point-max) (expand-file-name "events.jsonl" (plist-get voxmacs--recording :dir))))))

(defun voxmacs--hat-map ()
  "Hats in the current buffer as (STYLE CHAR [LINE COLUMN]) lists, STYLE
being the color, then the shape unless plain."
  (mapcar (lambda (hat)
            (let ((pos (marker-position (voxmacs-compat-hat-marker hat))))
              (list (if (eq (voxmacs-compat-hat-shape hat) 'default) (symbol-name (voxmacs-compat-hat-color hat))
                      (format "%s %s" (voxmacs-compat-hat-color hat)
                              (or (car (rassq (voxmacs-compat-hat-shape hat) voxmacs-hats--spoken-shapes))
                                  (voxmacs-compat-hat-shape hat))))
                    (string (voxmacs-compat-hat-character hat))
                    (save-excursion (goto-char pos) (vector (line-number-at-pos) (current-column))))))
          (seq-filter (lambda (h) (eq (marker-buffer (voxmacs-compat-hat-marker h)) (current-buffer)))
                      (voxmacs-compat-hats))))

(defun voxmacs--write (dir name content)
  (with-temp-file (expand-file-name name dir) (insert content)))

;;;###autoload
(defun voxmacs-record-session ()
  "Start recording the voice session in this buffer, or stop the recording."
  (interactive)
  (if voxmacs--recording
      (let ((dir (plist-get voxmacs--recording :dir)))
        (with-current-buffer (plist-get voxmacs--recording :buffer)
          (voxmacs--write dir "after.txt" (buffer-string)))
        (voxmacs--stop)
        (remove-hook 'voxmacs-event-functions #'voxmacs--record-event)
        (setq voxmacs-helper-args (plist-get voxmacs--recording :args)
              voxmacs--recording nil)
        (message "voxmacs: recording saved in %s" dir))
    (let* ((dir (file-name-as-directory
                 (expand-file-name (format-time-string "%Y%m%d-%H%M%S") voxmacs-record-directory)))
           (args voxmacs-helper-args))
      (make-directory dir t)
      (voxmacs--write dir "before.txt" (buffer-string))
      (voxmacs--write dir "hats.json" (json-serialize (vconcat (mapcar #'vconcat (voxmacs--hat-map)))))
      (voxmacs--write dir "point.txt" (number-to-string (point)))
      (voxmacs--stop)
      (setq voxmacs--recording (list :dir dir :buffer (current-buffer) :args args :start (float-time))
            voxmacs-helper-args (append args (list "-record" (expand-file-name "audio.wav" dir))))
      (add-hook 'voxmacs-event-functions #'voxmacs--record-event)
      (unless voxmacs-mode (voxmacs-mode 1))
      (voxmacs--start)
      (message "voxmacs: recording to %s; run this command again to stop" dir))))

(provide 'voxmacs-record)
;;; voxmacs-record.el ends here
