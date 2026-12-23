#!/usr/bin/env bash
set -euo pipefail

ghc=$1
libdir=$2
scratch=$PWD
flags=(-B"$libdir" -v0 -fforce-recomp -package-env - -no-user-package-db
       -fdiagnostics-color=never -dcore-lint -dstg-lint)
providers=(LogicalBoolObservationTypes LogicalBoolObservationProvider)

for opt in O0 O2; do
    here=$scratch/$opt
    mkdir -p "$here/provider" "$here/client"
    for module in "${providers[@]}"; do
        cp "$module.hs" "$here/provider/"
    done
    cp LogicalBoolObservation.hs "$here/client/"
    (
        cd "$here/provider"
        for module in "${providers[@]}"; do
            "$ghc" "${flags[@]}" -"$opt" -fomit-interface-pragmas -c "$module.hs"
            rm "$module.hs"
        done
    )
    (
        cd "$here/client"
        flags+=(-i../provider)
        "$ghc" "${flags[@]}" -"$opt" -c LogicalBoolObservation.hs
        "$ghc" "${flags[@]}" -rtsopts LogicalBoolObservation.o ../provider/*.o -o control
        timeout 30 ./control +RTS -M1G -RTS

        cat > Reject.hs <<'HASKELL'
{-# LANGUAGE LogicalTypes #-}
module Reject where

import LogicalBoolObservationProvider (Result, report, reportAlias)

partial :: Bool -> Bool -> Bool
partial b = report b

partialAlias :: Bool -> Result
partialAlias b = reportAlias b
HASKELL
        if "$ghc" "${flags[@]}" -"$opt" -c Reject.hs > Reject.stderr 2>&1; then
            echo "Expected a static error for both partial calls"
            exit 1
        fi
        test "$(grep -Fc '[GHC-89317]' Reject.stderr)" -eq 2 || { cat Reject.stderr; exit 1; }
    )
done
