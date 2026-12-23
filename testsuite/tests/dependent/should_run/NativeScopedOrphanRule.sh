#!/usr/bin/env bash
set -euo pipefail

src=$(cd "$(dirname "$0")" && pwd)
ghc=$1
libdir=$2
flags=(-B"$libdir" -v0 -fforce-recomp -odir . -hidir . -O0 -package-env -
       -fdiagnostics-color=never -Worphans -dcore-lint -dstg-lint)

"$ghc" "${flags[@]}" -c "$src/NativeScopedOrphanProvider.hs"
if ! "$ghc" "${flags[@]}" -c "$src/NativeScopedOrphanRule.hs" > rule.log 2>&1; then
    cat rule.log >&2
    exit 1
fi
grep -Fq '[-Worphans]' rule.log
