#!/usr/bin/env bash
set -euo pipefail

src=$(cd "$(dirname "$0")" && pwd)
ghc=$1
libdir=$2
flags=(-B"$libdir" -v0 -fforce-recomp -package-env - -no-user-package-db
       -fdiagnostics-color=never -dcore-lint -dstg-lint)

for opt in O0 O2; do
    mkdir "$opt" "$opt-withheld"
    (
        cd "$opt"
        cp "$src/MaybeResultContinuationProvider.hs" .
        "$ghc" "${flags[@]}" -"$opt" -c MaybeResultContinuationProvider.hs
        rm MaybeResultContinuationProvider.hs
        "$ghc" "${flags[@]}" -"$opt" -c "$src/MaybeResultContinuationClient.hs"
    )
    (
        cd "$opt-withheld"
        sed 's/leaf (\.\.)/leaf/' "$src/MaybeResultContinuationProvider.hs" > MaybeResultContinuationProvider.hs
        if ! "$ghc" "${flags[@]}" -"$opt" -c MaybeResultContinuationProvider.hs > provider.log 2>&1; then
            cat provider.log >&2
            exit 1
        fi
        grep -Fq '[GHC-52961]' provider.log
        rm MaybeResultContinuationProvider.hs
        if "$ghc" "${flags[@]}" -"$opt" -c "$src/MaybeResultContinuationWithheld.hs" > client.log 2>&1; then
            exit 1
        fi
        grep -Fq '[GHC-83865]' client.log
        grep -Fq 'zeroLaw _ = Refl' client.log
    )
done
