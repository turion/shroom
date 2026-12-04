#!/usr/bin/env bash
# Uploads packages and their Haddocks to Hackage, whose own builder cannot build these docs.
# Usage: ./hackage_publish.sh [--publish] [--docs-only] PACKAGE...
#   Each PACKAGE is a directory holding PACKAGE.cabal; list them in dependency order.
#   Without --publish everything goes up as a candidate, to check on Hackage first.
#   --docs-only uploads only the docs, for a version that is already on Hackage.
# cabal asks for the Hackage username and password unless the cabal config sets
# `username:` and `password-command:`.
set -euo pipefail

publish=()
docs_only=false
while [[ $# -gt 0 && $1 == --* ]]; do
  case $1 in
    --publish) publish=(--publish) ;;
    --docs-only) docs_only=true ;;
    *) echo "hackage_publish.sh: unknown option $1" >&2; exit 2 ;;
  esac
  shift
done
if [[ $# -eq 0 ]]; then
  sed -n '3,8p' "$0" >&2
  exit 2
fi

for pkg in "$@"; do
  version=$(sed -n 's/^version:[[:space:]]*//p' "$pkg/$pkg.cabal")
  if ! $docs_only; then
    cabal sdist "$pkg"
    cabal upload "${publish[@]}" "dist-newstyle/sdist/$pkg-$version.tar.gz"
  fi
  # The public library only: an internal library, such as shroom's test-utils, writes its own
  # tarball over the same path, with a file name Hackage rejects.
  cabal haddock --haddock-for-hackage --enable-documentation "$pkg:lib:$pkg"
  cabal upload --documentation "${publish[@]}" "dist-newstyle/$pkg-$version-docs.tar.gz"
done
