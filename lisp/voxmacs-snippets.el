;;; voxmacs-snippets.el --- Snippets by voice -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; The snippets the "snip" actions name: the snippet slot holds the
;; snippets of the buffer, and `voxmacs-snippet-functions' lists, inserts
;; and makes them, with yasnippet by default.

;;; Code:

(require 'voxmacs-actions)

(defvar yas-minor-mode)
(defvar yas-selected-text)
(defvar yas-wrap-around-region)
(defvar yas-key-syntaxes)
(defvar yas-fallback-behavior)
(declare-function yas-active-keys "yasnippet")
(declare-function yas-expand "yasnippet")
(declare-function yas-new-snippet "yasnippet")

(defun voxmacs-snippets--yas-names ()
  "The keys of the yasnippet snippets of this buffer that are words."
  (when (bound-and-true-p yas-minor-mode)
    (seq-filter (lambda (k) (string-match-p "\\`[a-z]+\\'" k)) (yas-active-keys))))

(defun voxmacs-snippets--yas-insert (name text)
  "Expand the yasnippet snippet NAME at point, around TEXT when non-nil,
whatever precedes point."
  (let* ((start (point))
         (yas-key-syntaxes (list (lambda (_) (goto-char start))))
         (yas-fallback-behavior 'return-nil)
         (mark-active nil)
         (yas-selected-text text)
         (yas-wrap-around-region (and text t)))
    (insert name)
    (unless (yas-expand)
      (delete-region start (point))
      (user-error "no snippet %s here" name))))

(defun voxmacs-snippets--yas-make (text)
  "Start a new yasnippet snippet holding TEXT."
  (yas-new-snippet)
  (goto-char (point-max))
  (insert text))

(defcustom voxmacs-snippet-functions
  '(:names voxmacs-snippets--yas-names :insert voxmacs-snippets--yas-insert :make voxmacs-snippets--yas-make)
  "How voxmacs lists, inserts and makes snippets: :names returns the
snippet names of the current buffer, which are its words, :insert takes
a name and the text to wrap (or nil) and inserts the snippet at point,
and :make takes text and starts a new snippet holding it."
  :type '(plist :value-type function)
  :group 'voxmacs)

(defun voxmacs-snippets--call (key &rest args)
  (apply (plist-get voxmacs-snippet-functions key) args))

(voxmacs-define-slot "snippet" :words (lambda () (voxmacs-snippets--call :names)))

(provide 'voxmacs-snippets)
;;; voxmacs-snippets.el ends here
