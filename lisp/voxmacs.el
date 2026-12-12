;;; voxmacs.el --- Voice editing with hats -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Version: 0.0.3
;; Package-Requires: ((emacs "30.1") (hatty "2.2.0") (cursorfree "1.1.0") (multiple-cursors "1.4.0") (phony "4.2.0"))
;; URL: https://github.com/voxmacs/voxmacs

;;; Commentary:

;; Speak commands such as "chuck blue air" to edit tokens marked with
;; hatty hats.  `voxmacs-mode' listens through Incant, and Tome
;; (`tome.el') is the command set it hears.  See README.md.

;;; Code:

(require 'voxmacs-mode)
(require 'tome)

;; Starting voxmacs loads this file, so Tome comes with it.
;;;###autoload (autoload 'voxmacs-on "voxmacs" nil t)
;;;###autoload (autoload 'voxmacs-mode "voxmacs" nil t)
;;;###autoload (autoload 'voxmacs-run-command "voxmacs" nil t)
;;;###autoload (autoload 'voxmacs-record-session "voxmacs" nil t)
;;;###autoload (autoload 'voxmacs-tutorial "voxmacs" nil t)
;;;###autoload (autoload 'voxmacs-tutorial-code "voxmacs" nil t)

(provide 'voxmacs)
;;; voxmacs.el ends here
