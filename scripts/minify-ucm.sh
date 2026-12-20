#!/usr/bin/env bash
# Build ucm and minify, then replace the ucm that `stack exec unison` runs
# with a minified one, as the macOS release does
# (.github/workflows/bundle-ucm.yaml). The unminified executable is kept
# next to it as unison-unminified. Run from anywhere in the repository.
#
#   scripts/minify-ucm.sh [OUTPUT]
#
# With OUTPUT, write the minified ucm there instead and leave the installed
# one alone. minify needs ucm's symbol table, so its input is the build
# directory's executable, not the copy Stack installs (which is stripped on
# Linux). The output is stripped, so it cannot be minified again or
# symbolicated.
#
# minify keeps the segments in address order when the input was built with
# SDK 27 or later, as macOS 27's dyld requires; older SDKs get the smaller
# data-first layout. Address order limits the holes to 11, so the output is
# larger there.
#
# This is for macOS. On Linux, minify needs the executable linked with its
# relocations, which only unisonrt is (unison-runtime/package.yaml).
set -euo pipefail

flags=(--strip --verify)

out=${1:-}
if [[ -n $out ]]; then
  case $out in
    /*) ;;
    *) out=$PWD/$out ;;
  esac
fi

cd "$(dirname "$0")/.."

stack build unison-cli-main:exe:unison minify:exe:minify
whole="unison-cli-main/$(cd unison-cli-main && stack path --dist-dir)/build/unison/unison"

if [[ -n $out ]]; then
  stack exec -- minify "$whole" -o "$out" "${flags[@]}"
  echo "wrote $out"
  exit 0
fi

bin=$(stack path --local-install-root)/bin
unison="$bin/unison"
backup="$bin/unison-unminified"

# Keep the unminified executable. The first run renames the one Stack
# installed; later runs refresh it from the build tree, so it is the
# current unminified ucm and never a minified one from a previous run.
if [[ -e $unison && ! -e $backup ]]; then
  mv "$unison" "$backup"
else
  cp "$whole" "$backup"
fi

stack exec -- minify "$whole" -o "$unison" "${flags[@]}"
echo "minified $unison (unminified: $backup)"