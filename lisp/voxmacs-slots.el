;;; voxmacs-slots.el --- The words of the slots filled at runtime -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; The vocabulary's slots whose words Emacs gives at runtime, each one
;; `voxmacs-define-slot': Emacs's command names, the words of Lisp
;; tables, custom scopes and marks, and the rows and families heard.

;;; Code:

(require 'voxmacs-grammar)
(require 'voxmacs-actions)
(require 'voxmacs-commands)
(require 'voxmacs-code)
(require 'voxmacs-dictate)
(require 'voxmacs-scopes)
(require 'voxmacs-targets)

(voxmacs-define-slot "emacs" :words (lambda () voxmacs-commands--words))

(defun voxmacs--plurals-of (slot)
  "The plural words of the scopes in the vocabulary's SLOT."
  (let ((scopes (voxmacs-grammar--get 'slots (intern slot))))
    (mapcan (pcase-lambda (`(,plural . ,scope)) (and (member scope scopes) (list plural)))
            voxmacs-grammar-plurals)))

(defun voxmacs--key-words (arrows)
  "The words of the keys that are not graphemes: the ARROWS, or the others."
  (mapcan (pcase-lambda (`(,word . ,key))
            (and (eq arrows (and (memq key '(up down left right)) t)) (list word)))
          voxmacs-commands--keys))

(defconst voxmacs--table-slots
  `(("symbol" . ,(lambda () (mapcar #'car voxmacs-symbols)))
    ("typed" . ,(lambda () (mapcar #'car voxmacs-typed)))
    ("formatter" . voxmacs-dictate-formatters)
    ("operator" . ,(lambda () (voxmacs-code-words :operators)))
    ("comparison" . ,(lambda () (voxmacs-code-words :comparisons)))
    ("keyword" . ,(lambda () (voxmacs-code-words :keywords)))
    ("codetype" . ,(lambda () (voxmacs-code-words :types)))
    ("phrase" . ,(lambda () (voxmacs-code-words :phrases)))
    ("codefunction" . ,(lambda () (voxmacs-code-words :functions)))
    ("codemethod" . ,(lambda () (voxmacs-code-words :methods)))
    ("library" . ,(lambda () (voxmacs-code-words :libraries)))
    ("annotation" . ,(lambda () (voxmacs-code-words :annotations)))
    ("exception" . ,(lambda () (voxmacs-code-words :exceptions)))
    ("language" . ,(lambda () (mapcar #'car voxmacs-language-names)))
    ("plural" . ,(lambda () (voxmacs--plurals-of "scope")))
    ("codeplural" . ,(lambda () (voxmacs--plurals-of "codescope")))
    ("arrow" . ,(lambda () (voxmacs--key-words t)))
    ("specialkey" . ,(lambda () (voxmacs--key-words nil)))
    ("modkey" . ,(lambda () (mapcar #'car voxmacs-commands--modifiers)))
    ("pair" . ,(lambda ()
                 (mapcar #'car (append voxmacs-scopes--delimiters voxmacs-scopes--escaped-delimiters)))))
  "The slots whose words are the keys of a Lisp table, and the function
giving them.")

(pcase-dolist (`(,slot . ,words) voxmacs--table-slots)
  (voxmacs-define-slot slot :words words))

(voxmacs-define-slot "customscope" :words #'voxmacs-scopes-custom-words)
(voxmacs-define-slot "customplural" :words #'voxmacs-scopes-custom-plurals)
(voxmacs-define-slot "custommark" :words #'voxmacs-custom-marks)

(voxmacs-define-slot "customcommand" :rows 'commands)
(voxmacs-define-slot "customcount" :rows 'counts)
(voxmacs-define-slot "customaction" :rows 'actions)

(provide 'voxmacs-slots)
;;; voxmacs-slots.el ends here
