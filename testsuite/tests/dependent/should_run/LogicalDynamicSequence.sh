#!/usr/bin/env bash
set -euo pipefail

ghc=$1
libdir=$2
flags=(-B"$libdir" -v0 -fforce-recomp -package-env - -no-user-package-db
       -fdiagnostics-color=never -dcore-lint -dstg-lint)
providers=(LogicalNewtypeFieldProvider LogicalContainerValidators
           LogicalDynamicSequenceRebuild LogicalDynamicSequenceValidator)
scratch=$PWD
for opt in O0 O2; do
    here=$scratch/$opt
    mkdir -p "$here/provider" "$here/client"
    for module in "${providers[@]}"; do
        cp "$scratch/$module.hs" "$here/provider/"
    done
    cp "$scratch/LogicalDynamicSequence.hs" "$here/client/"
    (
        cd "$here/provider"
        for module in "${providers[@]}"; do
            "$ghc" "${flags[@]}" -"$opt" -fno-write-source-equations -fomit-interface-pragmas -c "$module.hs"
            rm "$module.hs"
        done
        "$ghc" -B"$libdir" --show-iface LogicalDynamicSequenceRebuild.hi > rebuild.iface
        grep -Fxq '  LogicalResult: certified' rebuild.iface || { cat rebuild.iface; exit 1; }
    )
    (
        cd "$here/client"
        flags+=(-i"$here/provider")
        "$ghc" "${flags[@]}" -"$opt" -c LogicalDynamicSequence.hs
        "$ghc" "${flags[@]}" -rtsopts -package containers "$here"/provider/*.o LogicalDynamicSequence.o -o control
        timeout 30 ./control 145 33 +RTS -M1G -RTS

        cat > Reject.hs <<'HASKELL'
{-# LANGUAGE LogicalTypes #-}
module Reject where

import GHC.TerminationMode (L)
import LogicalDynamicSequenceRebuild (rebuildSequence)
import LogicalNewtypeFieldProvider (SequenceBox)

unknown :: [[Bool]] -> (SequenceBox %L -> Bool) -> Bool
unknown rows next = next (rebuildSequence rows)

bottom :: (SequenceBox %L -> Bool) -> Bool
bottom next = next (rebuildSequence (error "unfinished list"))
HASKELL
        if "$ghc" "${flags[@]}" -"$opt" -c Reject.hs > error.txt 2>&1; then
            echo "expected rejection of unchecked list operands"
            exit 1
        fi
        test "$(grep -Fc '[GHC-89317]' error.txt)" -eq 2 || { cat error.txt; exit 1; }
    )
done
