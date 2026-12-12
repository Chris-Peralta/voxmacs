#!/usr/bin/env bash
# Runs a batch Emacs with Tome, voxmacs and their dependencies on the
# load path.
dir=$(cd "$(dirname "$0")/.." && pwd)
exec "$dir/../voxmacs/tools/emacs.sh" -L "$dir" -L "$dir/test" \
  -L "$dir/.deps/hatty.el" -L "$dir/.deps/cursorfree.el" -L "$dir/.deps/multiple-cursors.el" "$@"
