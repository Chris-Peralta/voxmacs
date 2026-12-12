;;; voxmacs-fixture.el --- A command set for voxmacs's tests -*- lexical-binding: t -*-

;; The smallest command set: two commands, one taking a word, built with
;; the macros a command set uses, beside the base's words.

(require 'voxmacs-phony)
(require 'voxmacs-actions)

(voxmacs-vocabulary-data
 :module voxmacs-fixture
 :prefix "voxmacs-fixture-"
 :version 1
 :parts (awake)
 :text (:command "prose" :field "text")
 :drop "cancel cancel"
 :sleep "sleep now"
 :chain (:separator "then" :ender "over" :vocabularies (awake))
 :wake (:phrase "wake up" :candidates ("wake up")))

(voxmacs-slot fruit :field "fruit"
  "apple" "pear")

(voxmacs-template awake ("say hello"))
(voxmacs-template awake ("plant" fruit))

(voxmacs-define-command "say hello" ()
  "Type hello."
  (insert "hello"))

(voxmacs-define-command "plant" (&key fruit)
  "Type FRUIT."
  (insert fruit))

(provide 'voxmacs-fixture)
;;; voxmacs-fixture.el ends here
