#!/usr/bin/env bash
# Run the Hel test suite in batch.
#
# The dependencies are found through $HEL_DEPS and the Emacs binary through
# $EMACS: see test/common.sh.  Extra arguments are passed to Emacs, e.g.:
#   test/run.sh --eval '(setq ert-batch-backtrace-right-margin 200)'
set -euo pipefail

. "$(dirname "${BASH_SOURCE[0]}")/common.sh"

cd "$root"
# "-L $root" comes first, so the checkout shadows an installed Hel.
exec "$emacs" -Q --batch -L "$root" "${deps[@]}" \
  -l test/hel-test.el "$@" -f ert-run-tests-batch-and-exit
