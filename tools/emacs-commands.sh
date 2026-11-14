#!/usr/bin/env bash
# Snapshots of what stock Emacs offers, as voxmacs builds it, for
# measuring "run <command>" (testdata/emacs-commands.txt) and the
# families' commands (testdata/family-commands.txt).
set -euo pipefail
cd "$(dirname "$0")/.."
emacs=(emacs -Q --batch -L lisp -L .deps/hatty.el -L .deps/cursorfree.el -L .deps/multiple-cursors.el)
"${emacs[@]}" \
  --eval '(progn (require (quote voxmacs-commands)) (voxmacs-commands-refresh)
            (princ (format "# %s\n" emacs-version))
            (dolist (p (sort (hash-table-keys voxmacs-commands--table) (function string<)))
              (princ (concat p "\n"))))' > testdata/emacs-commands.txt
echo "$(grep -vc '^#' testdata/emacs-commands.txt) command names"
"${emacs[@]}" \
  --eval '(progn (require (quote voxmacs)) (mapc (quote require) (quote (smerge-mode outline xref)))
            (princ (format "# %s\n" emacs-version))
            (pcase-dolist (`(,_ ,spoken ,prefix ,map) voxmacs--families)
              (dolist (e (voxmacs-family-entries spoken prefix map))
                (princ (concat (car e) "\n")))))' > testdata/family-commands.txt
echo "$(grep -vc '^#' testdata/family-commands.txt) family commands"
