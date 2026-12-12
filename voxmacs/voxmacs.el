;;; voxmacs.el --- Hear phony commands through Incant -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Version: 0.0.3
;; Package-Requires: ((emacs "30.1") (phony "4.2.0"))
;; URL: https://github.com/voxmacs/voxmacs

;;; Commentary:

;; `voxmacs-mode' listens through Incant, the speech engine, and runs
;; the phony commands it hears: a user's own `phony-defun' rules and a
;; command set's.  See README.md.

;;; Code:

(require 'voxmacs-mode)

;;;###autoload (autoload 'voxmacs-on "voxmacs" nil t)
;;;###autoload (autoload 'voxmacs-mode "voxmacs" nil t)
;;;###autoload (autoload 'voxmacs-run-command "voxmacs" nil t)
;;;###autoload (autoload 'voxmacs-record-session "voxmacs" nil t)

(provide 'voxmacs)
;;; voxmacs.el ends here
