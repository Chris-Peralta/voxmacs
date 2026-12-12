;;; voxmacs-record.el --- Record sessions as reproducible test clips -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; `voxmacs-record-session' has the helper also write what it hears to a
;; WAV file, and saves alongside it the helper's events, the buffer
;; before and after, and what the command set saves of the screen at
;; the start.  A failure the
;; author reports this way can be replayed with `incant stdio -input'.
;; While a password is read, Incant records silence and the events say
;; so, without the words heard.

;;; Code:

(require 'voxmacs-process)

(defcustom voxmacs-record-directory (locate-user-emacs-file "voxmacs-recordings/")
  "Where `voxmacs-record-session' saves recordings."
  :type 'directory
  :group 'voxmacs)

(defvar voxmacs--recording nil "Plist of the recording in progress.")
(defvar voxmacs-mode)

(defvar voxmacs-record-functions nil
  "Functions called with the directory of a recording as it starts, in its
buffer, to save there what they need to replay it.")

(defun voxmacs--record-event (msg)
  (when (and voxmacs--recording
             (not (and voxmacs--sensitive
                       (member (alist-get 'method msg) '("phrase" "partial" "rejected")))))
    (with-temp-buffer
      (insert (json-serialize `((t_ms . ,(round (* 1000 (- (float-time) (plist-get voxmacs--recording :start)))))
                                (event . ,msg)))
              "\n")
      (append-to-file (point-min) (point-max) (expand-file-name "events.jsonl" (plist-get voxmacs--recording :dir))))))

(defun voxmacs-record-write (dir name content)
  "Write CONTENT to the file NAME in DIR."
  (with-temp-file (expand-file-name name dir) (insert content)))

(defun voxmacs-record-session ()
  "Start recording the voice session in this buffer, or stop the recording."
  (interactive)
  (if voxmacs--recording
      (let ((dir (plist-get voxmacs--recording :dir)))
        (with-current-buffer (plist-get voxmacs--recording :buffer)
          (voxmacs-record-write dir "after.txt" (buffer-string)))
        (voxmacs--request "record" '((path . "")))
        (remove-hook 'voxmacs-event-functions #'voxmacs--record-event)
        (setq voxmacs--recording nil)
        (message "voxmacs: recording saved in %s" dir))
    (let ((dir (file-name-as-directory
                (expand-file-name (format-time-string "%Y%m%d-%H%M%S") voxmacs-record-directory))))
      ;; The user's only: a recording may hold anything said.
      (with-file-modes #o700 (make-directory dir t))
      (voxmacs-record-write dir "before.txt" (buffer-string))
      (run-hook-with-args 'voxmacs-record-functions dir)
      (voxmacs-record-write dir "point.txt" (number-to-string (point)))
      (unless voxmacs-mode (voxmacs-mode 1))
      (unless (voxmacs-running-p) (voxmacs--start))
      (setq voxmacs--recording (list :dir dir :buffer (current-buffer) :start (float-time)))
      (voxmacs--request "record" `((path . ,(expand-file-name "audio.wav" dir))))
      (add-hook 'voxmacs-event-functions #'voxmacs--record-event)
      (message "voxmacs: recording to %s; run this command again to stop" dir))))

(provide 'voxmacs-record)
;;; voxmacs-record.el ends here
