#!/usr/bin/env bash
# Rewrites the docs generated from the action and command definitions.
set -euo pipefail
cd "$(dirname "$0")/.."
tools/deps.sh
tools/emacs.sh -l test/voxmacs-docs-test.el -f voxmacs-test-docs-write
