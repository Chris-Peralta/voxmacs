#!/usr/bin/env bash
# Writes the vocabulary file from the phony definitions in
# voxmacs-vocabulary.el: to grammar/vocabulary.json, or to $1.
set -euo pipefail
cd "$(dirname "$0")/.."
tools/deps.sh
out=$(realpath -m "${1:-grammar/vocabulary.json}")
tools/emacs.sh -l voxmacs-vocabulary --eval "(voxmacs-phony-write \"$out\")"
