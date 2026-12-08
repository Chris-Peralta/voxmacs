#!/usr/bin/env bash
# Writes to $1 the grammar Emacs sends the helper for each vocabulary,
# without the slots it fills at runtime, as a JSON object by vocabulary
# name, which the Go tests compare with the vocabulary file's.
set -euo pipefail
cd "$(dirname "$0")/.."
tools/deps.sh
out=$(realpath -m "$1")
"${EMACS:-emacs}" -Q -batch -L lisp -L .deps/hatty.el -L .deps/cursorfree.el -L .deps/multiple-cursors.el \
  -L .deps/phony.el -L .deps/simulacrum.el -l voxmacs \
  --eval "(with-temp-file \"$out\"
            (insert (let ((voxmacs-grammar--runtime-slots nil)) (json-serialize
                     (mapcar (lambda (v) (cons v (voxmacs-grammar-protocol-vocabulary v)))
                             '(asleep awake code dictation mixed mixed-code))))))"
