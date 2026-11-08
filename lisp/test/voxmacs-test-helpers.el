;;; voxmacs-test-helpers.el --- Shared test utilities -*- lexical-binding: t -*-

(require 'ert)
(require 'voxmacs)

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
                 (voxmacs--queue nil)
                 (voxmacs--busy nil))
             ,@body))
       (kill-buffer buf))))

(defun voxmacs-test-from-timer (&rest commands)
  "Run COMMANDS through `voxmacs-execute' from timers, as a process filter would."
  (dolist (c commands)
    (let ((done nil))
      (run-at-time 0 nil (lambda () (unwind-protect (voxmacs-execute c) (setq done t))))
      (while (not done) (accept-process-output nil 0.01)))))

(provide 'voxmacs-test-helpers)
