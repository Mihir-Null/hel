#!/usr/bin/env bash
# Byte-compile Hel in a temporary copy, so no .elc files land in the checkout.
#
# Prints the compiler warnings and fails on a compilation error.  With
# HEL_COMPILE_STRICT=1 a warning fails the run too.  The dependencies are
# found through $HEL_DEPS and the Emacs binary through $EMACS: see
# test/common.sh.
set -euo pipefail

. "$(dirname "${BASH_SOURCE[0]}")/common.sh"

tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT
cp "$root"/*.el "$tmp"/

strict=nil
if [ "${HEL_COMPILE_STRICT:-0}" = 1 ]; then strict=t; fi

cd "$tmp"
"$emacs" -Q --batch -L "$tmp" "${deps[@]}" \
  --eval "(setq byte-compile-error-on-warn $strict)" \
  -f batch-byte-compile ./*.el
