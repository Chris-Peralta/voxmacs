;;; example-config.el --- Example voxmacs settings -*- lexical-binding: t -*-

;; Copy what you want into your init file.  `setopt' (Emacs 29+) and
;; use-package's :custom both apply these at once, even while voxmacs
;; is listening; plain `setq' only works before voxmacs loads.
;;
;; The shipped words were picked by measuring recognition accuracy.
;; A word you choose may be heard less reliably, or mistaken for another
;; command, so prefer words that sound unlike the rest of the vocabulary.

;;; Hats

;; Shapes besides the plain hat.  More shapes put hats on more tokens
;; but make commands longer: "chuck blue fox air".  Say "glim" for eye.
(setopt voxmacs-hat-shapes '(fox wing frame eye))

;; Colors besides blue, green, red, pink and yellow.
(setopt voxmacs-hat-extra-colors '(navy apricot))

;; Change how a color looks.
(with-eval-after-load 'voxmacs-hats
  (set-face-attribute 'voxmacs-hat-navy nil :foreground "#4060d0"))

;;; Words and letters

;; Rename words and phrases from the word lists: letters, actions,
;; scopes, colors, shapes, symbols.  Fixed phrases such as "scratch
;; that" keep their words.  The new words must not already mean
;; something else, unless you rename that too.
(setopt voxmacs-spoken-forms
        '(;; Letters
          ("air" . "alpha")
          ("bomb" . "bravo")
          ("cap" . "charlie")
          ;; Two letters swapped
          ("pit" . "sun")
          ("sun" . "pit")
          ;; An action, a modifier and a color
          ("chuck" . "remove")
          ("start of" . "beginning of")
          ("pink" . "rose")))

;; The phrase that wakes voxmacs after "sleep now".
(setopt voxmacs-wake-phrase "hey voxmacs")

;; "brief <spoken>" types the text.  These add to and override the
;; shipped abbreviations.
(setopt voxmacs-abbreviations '(("okay" . "OK")
                                ("tomorrow" . "tmrw")))

;; Parts of Emacs command names said differently after "run":
;; `goto-line' becomes "run go to line".
(setopt voxmacs-command-spellings '(("goto" . "go to")
                                    ("dired" . "dir ed")))

;;; example-config.el ends here
