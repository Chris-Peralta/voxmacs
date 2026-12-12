#!/usr/bin/env bash
# Tome's own checks: its ERT suite, through voxmacs and Incant.
set -euo pipefail
cd "$(dirname "$0")/.."
tools/ert.sh 2>&1 | grep -Ev '^   passed'
