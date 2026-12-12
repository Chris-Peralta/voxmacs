#!/usr/bin/env bash
# Writes to $1 the grammar Emacs sends the helper for each vocabulary,
# without the slots it fills at runtime, as a JSON object by vocabulary
# name, which the Go tests compare with the vocabulary file's.
set -euo pipefail
cd "$(dirname "$0")/.."
tools/deps.sh
out=$(realpath -m "$1")
tools/emacs.sh -l tome \
  --eval "(with-temp-file \"$out\"
            (insert (let ((voxmacs-grammar--runtime-slots nil)) (json-serialize
                     (mapcar (lambda (v) (cons v (voxmacs-grammar-protocol-vocabulary v)))
                             '(awake code dictation mixed mixed-code))))))"
