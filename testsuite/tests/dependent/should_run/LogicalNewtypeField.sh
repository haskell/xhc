#!/usr/bin/env bash
set -euo pipefail

ghc=$1
libdir=$2
flags=(-B"$libdir" -v0 -fforce-recomp -package-env - -no-user-package-db
       -fdiagnostics-color=never -dcore-lint -dstg-lint)
scratch=$PWD
for opt in O0 O2; do
    here=$scratch/$opt
    mkdir -p "$here/provider" "$here/client"
    cp "$scratch/LogicalNewtypeFieldProvider.hs" "$scratch/LogicalContainerValidators.hs" "$here/provider/"
    cp "$scratch/LogicalNewtypeField.hs" "$here/client/"
    (
        cd "$here/provider"
        for module in LogicalNewtypeFieldProvider LogicalContainerValidators; do
            "$ghc" "${flags[@]}" -"$opt" -fno-write-source-equations -fomit-interface-pragmas -c "$module.hs"
            rm "$module.hs"
        done
    )
    (
        cd "$here/client"
        flags+=(-i"$here/provider")
        "$ghc" "${flags[@]}" -"$opt" -c LogicalNewtypeField.hs
        "$ghc" "${flags[@]}" -rtsopts -package containers "$here/provider/LogicalNewtypeFieldProvider.o" \
            "$here/provider/LogicalContainerValidators.o" LogicalNewtypeField.o -o control
        timeout 30 ./control +RTS -M1G -RTS

        cat > Reject.hs <<'HASKELL'
{-# LANGUAGE LogicalTypes #-}
module Reject where

import Data.Coerce (coerce)
import Data.Sequence.Internal (Elem(..), Seq)
import GHC.TerminationMode (L)
import LogicalNewtypeFieldProvider

unknown :: [Bool] -> Bool
unknown bits = report (Box (Elem bits))

shallowCast :: [Bool] -> Bool
shallowCast bits = bits `seq` report (Box (coerce bits))

shallowSequence :: Seq [Bool] -> Bool
shallowSequence value = value `seq` reportSequence (SequenceBox value)

HASKELL
        cat > RejectDomain.hs <<'HASKELL'
{-# LANGUAGE LogicalTypes #-}
module RejectDomain where

import Data.Sequence.Internal (Elem, Seq)
import GHC.TerminationMode (L)

newtype Cycle = Cycle Cycle
data CycleField = CycleField Cycle

cycleField :: CycleField %L -> Bool
cycleField value = True

root :: Elem [Bool] %L -> Bool
root value = True

bareSequence :: Seq [Bool] %L -> Bool
bareSequence value = True

data FunctionField a = SafeField a | FunctionField a (a -> Bool)
data UnsafeNested a = Store a | Grow (UnsafeNested (FunctionField a))

unsafeProduct :: UnsafeNested Bool %L -> Bool
unsafeProduct value = True

data Pair a = Pair a a
data NoPayload a = Initial | Next (NoPayload (Pair a))

missingParameter :: NoPayload Bool %L -> Bool
missingParameter value = True
HASKELL
        for reject in Reject RejectDomain; do
            if "$ghc" "${flags[@]}" -"$opt" -c "$reject.hs" > error.txt 2>&1; then
                echo "expected rejection: $reject"
                exit 1
            fi
            case $reject in
                Reject) count=3 ;;
                RejectDomain) count=5 ;;
            esac
            test "$(grep -Fc '[GHC-89317]' error.txt)" -eq "$count" || { cat error.txt; exit 1; }
        done
    )
done
