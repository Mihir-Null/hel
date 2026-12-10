#!/usr/bin/env bash
# Run the Hel test suite in batch.
#
# Dependencies (dash, pcre2el, avy, ultra-scroll) are taken from an Elpaca
# builds directory given by $HEL_DEPS.  Extra arguments are passed to Emacs,
# e.g.:  test/run.sh --eval '(setq ert-batch-backtrace-right-margin 200)'
set -euo pipefail

root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
deps="${HEL_DEPS:-/home/user/_.emacs.d/var/elpaca/builds}"
emacs="${EMACS:-emacs}"

args=(-L "$root")               # first, so the checkout shadows an installed Hel
for pkg in dash pcre2el avy ultra-scroll; do
  if [ ! -d "$deps/$pkg" ]; then
    echo "test/run.sh: missing dependency: $deps/$pkg (set HEL_DEPS)" >&2
    exit 2
  fi
  args+=(-L "$deps/$pkg")
done

cd "$root"
exec "$emacs" -Q --batch "${args[@]}" \
  -l test/hel-test.el "$@" -f ert-run-tests-batch-and-exit
