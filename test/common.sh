# Shared by test/run.sh and test/compile.sh; source it, do not run it.
#
# Sets:
#   root   the Hel checkout
#   emacs  the Emacs binary ($EMACS, default "emacs")
#   deps   array with one "-L DIR" pair per dependency
#
# Dependencies (dash, pcre2el, avy, ultra-scroll) are taken from the
# directory given by $HEL_DEPS, which should have one subdirectory per
# package: an Elpaca builds directory, plain git clones, or a package.el
# directory (subdirectories named PACKAGE-VERSION) all work.  Without
# $HEL_DEPS a few usual Elpaca locations are tried.

root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
emacs="${EMACS:-emacs}"

deps_dir="${HEL_DEPS:-}"
if [ -z "$deps_dir" ]; then
  for dir in "$HOME/.emacs.d/elpaca/builds" \
             "$HOME/.emacs.d/var/elpaca/builds" \
             "${XDG_CONFIG_HOME:-$HOME/.config}/emacs/elpaca/builds"; do
    if [ -d "$dir" ]; then deps_dir="$dir"; break; fi
  done
fi
if [ -z "$deps_dir" ]; then
  echo "hel tests: set HEL_DEPS to the directory with the dependencies" >&2
  exit 2
fi

deps=()
for pkg in dash pcre2el avy ultra-scroll; do
  dir="$deps_dir/$pkg"
  if [ ! -d "$dir" ]; then
    # package.el layout: PACKAGE-VERSION; take the last one.
    dir=""
    for candidate in "$deps_dir/$pkg"-[0-9]*/; do
      if [ -d "$candidate" ]; then dir="${candidate%/}"; fi
    done
  fi
  if [ -z "$dir" ]; then
    echo "hel tests: missing dependency: $deps_dir/$pkg (set HEL_DEPS)" >&2
    exit 2
  fi
  deps+=(-L "$dir")
done
