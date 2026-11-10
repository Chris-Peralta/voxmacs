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
                 (voxmacs--busy nil)
                 (voxmacs--history nil)
                 (voxmacs--that nil))
             ,@body))
       (kill-buffer buf))))

(defun voxmacs-test-region (region)
  "REGION, markers, as (BUFFER-NAME BEG . END)."
  (when region
    (cons (buffer-name (marker-buffer (car region)))
          (cons (marker-position (car region)) (marker-position (cdr region))))))

(defun voxmacs-test-from-timer (&rest commands)
  "Run COMMANDS through `voxmacs-execute' from timers, as a process filter would."
  (dolist (c commands)
    (let ((done nil))
      (run-at-time 0 nil (lambda () (unwind-protect (voxmacs-execute c) (setq done t))))
      (while (not done) (accept-process-output nil 0.01)))))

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

(provide 'voxmacs-test-helpers)
