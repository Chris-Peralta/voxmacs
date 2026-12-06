#!/usr/bin/env bash
# Rewrites tools/phony.patch from a phony.el checkout at the pinned
# commit (default ../phony.el), its changes uncommitted.
set -euo pipefail
cd "$(dirname "$0")/.."
dir=${1:-../phony.el}
{
  git -C "$dir" diff
  git -C "$dir" ls-files --others --exclude-standard | while read -r f; do
    git -C "$dir" diff --no-index /dev/null "$f" || true
  done
} > tools/phony.patch
