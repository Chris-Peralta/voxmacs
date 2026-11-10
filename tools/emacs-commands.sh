#!/usr/bin/env bash
# Snapshot of the spoken command names stock Emacs offers, as voxmacs
# builds them, for measuring "run <command>" (testdata/emacs-commands.txt).
set -euo pipefail
cd "$(dirname "$0")/.."
emacs -Q --batch -L lisp -L .deps/hatty.el -L .deps/cursorfree.el -L .deps/multiple-cursors.el \
  --eval '(progn (require (quote voxmacs-commands)) (voxmacs-commands-refresh)
            (princ (format "# %s\n" emacs-version))
            (dolist (p (sort (hash-table-keys voxmacs-commands--table) (function string<)))
              (princ (concat p "\n"))))' > testdata/emacs-commands.txt
echo "$(grep -vc '^#' testdata/emacs-commands.txt) command names"
