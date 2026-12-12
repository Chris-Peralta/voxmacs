#!/usr/bin/env bash
# Fetches Tome's Elisp dependencies at pinned commits into .deps/ for
# tests, and voxmacs's into its own.
set -euo pipefail
cd "$(dirname "$0")/.."
../voxmacs/tools/deps.sh
pin() {
  local name=$1 url=$2 rev=$3 dir=.deps/$1
  if [ ! -d "$dir/.git" ]; then git clone -q "$url" "$dir"; fi
  git -C "$dir" remote set-url origin "$url"
  if [ "$(git -C "$dir" rev-parse HEAD)" != "$rev" ]; then
    git -C "$dir" checkout -q -- . && git -C "$dir" clean -qfd
    git -C "$dir" fetch -q origin && git -C "$dir" checkout -q "$rev"
  fi
}
pin hatty.el https://github.com/ErikPrantare/hatty.el 65e3548e33e83ed2932733e708ad5f7ae3fe7b8a
pin cursorfree.el https://github.com/ErikPrantare/cursorfree.el 6029fed944fe99d4eec6660f69483d16ac0307c0
pin multiple-cursors.el https://github.com/magnars/multiple-cursors.el 6086e34e86cc9c305c693f440e648588335669c9
