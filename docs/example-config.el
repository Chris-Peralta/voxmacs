;;; example-config.el --- Example voxmacs settings -*- lexical-binding: t -*-

;; Copy what you want into your init file.  `setopt' and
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
;; commands, scopes, colors, shapes, symbols.  Joining words such as
;; "at" and "with" keep their words.  The new words must not already mean
;; something else, unless you rename that too.
(setopt voxmacs-spoken-forms
        '(;; Letters
          ("air" . "alpha")
          ("bomb" . "bravo")
          ("cap" . "charlie")
          ;; Two letters swapped
          ("pit" . "sun")
          ("sun" . "pit")
          ;; An action, a modifier, a color and a command
          ("chuck" . "remove")
          ("start of" . "beginning of")
          ("pink" . "rose")
          ("scratch that" . "undo that")))

;; Actions that call an Emacs command at a target: "push down air"
;; selects air, runs `xref-find-references' there and puts the cursor
;; back; :stay t leaves it at the target.
(setopt voxmacs-custom-actions
        '(("push down" xref-find-references)
          ("visit" xref-find-definitions :stay t)))

;; Phrases that call an Emacs command.
(setopt voxmacs-custom-commands
        '(("save all" save-some-buffers)))

;; Code scopes in a language the shipped node types miss: Nix's
;; attribute sets are maps ("take map").
(setopt voxmacs-scopes-node-types
        '((nix ("map" . "\\`attrset_expression\\'"))))

;; The phrase that wakes voxmacs after "sleep now".
(setopt voxmacs-wake-phrase "hey voxmacs")

;; "brief <spoken>" types the text.  These add to and override the
;; shipped abbreviations.
(setopt voxmacs-abbreviations '(("okay" . "OK")
                                ("tomorrow" . "tmrw")))

;; Parts of Emacs command names said differently after "run" and in
;; families: `dired' becomes "run dir ed".  Keep the default "goto".
(setopt voxmacs-command-spellings '(("goto" . "go to")
                                    ("dired" . "dir ed")))

;;; example-config.el ends here
