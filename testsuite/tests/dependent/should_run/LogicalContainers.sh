#!/usr/bin/env bash
set -euo pipefail

ghc=$1
libdir=$2
flags=(-B"$libdir" -v0 -fforce-recomp -package-env - -no-user-package-db
       -fdiagnostics-color=never -dcore-lint -dstg-lint)
scratch=$PWD

reject() {
    local diagnostic=$1
    if "$ghc" "${flags[@]}" -"$opt" -c Reject.hs > error.txt 2>&1; then
        echo "Expected $diagnostic"
        return 1
    fi
    grep -Fq "$diagnostic" error.txt || { cat error.txt; return 1; }
}

for opt in O0 O2; do
    here=$scratch/$opt
    mkdir -p "$here/provider" "$here/client"
    cp "$scratch/LogicalContainerProvider.hs" "$scratch/LogicalContainerValidators.hs" "$here/provider/"
    cp "$scratch/LogicalContainers.hs" "$here/client/"
    (
        cd "$here/provider"
        for module in LogicalContainerProvider LogicalContainerValidators; do
            "$ghc" "${flags[@]}" -"$opt" -fno-write-source-equations -fomit-interface-pragmas -c "$module.hs"
            rm "$module.hs"
        done
    )
    (
        cd "$here/client"
        flags+=(-i"$here/provider")
        "$ghc" "${flags[@]}" -"$opt" -c LogicalContainers.hs
        "$ghc" "${flags[@]}" -rtsopts -package containers "$here/provider/LogicalContainerProvider.o" \
            "$here/provider/LogicalContainerValidators.o" LogicalContainers.o -o control
        timeout 30 ./control +RTS -M1G -RTS

        cat > Reject.hs <<'HASKELL'
{-# LANGUAGE DependentTypes, LogicalTypes #-}
module Reject where

import Control.DeepSeq (NFData(..), deepseq)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import LogicalContainerProvider
import LogicalContainerValidators

newtype Shallow = Shallow (Map.Map Bool [Bool])
instance NFData Shallow where rnf _ = ()

shallow :: Map.Map Bool [Bool] -> Bool
shallow value = deepseq (Shallow value) (reportMap value)

wrongSet :: Set.Set [Bool] -> Set.Set [Bool] -> Bool
wrongSet original other = validateSet other (\checked -> reportSet original)

uncheckedIntMap :: IntMap.IntMap [Bool] -> Bool
uncheckedIntMap value = reportIntMap value

uncheckedIntSet :: IntSet.IntSet -> Bool
uncheckedIntSet value = reportIntSet value

uncheckedField :: Maybe Bool -> Bool
uncheckedField value = case value of
  matched@(Just _) -> reportMaybe matched
  Nothing -> False
HASKELL
        reject '[GHC-89317]'
        test "$(grep -Fc '[GHC-89317]' error.txt)" -eq 5

        cat > Reject.hs <<'HASKELL'
{-# LANGUAGE DataKinds, DependentTypes, GADTs, LogicalTypes, ScopedTypeVariables #-}
module Reject where

import qualified Data.Map.Strict as Map
import Data.Type.Equality ((:~:)(Refl))
import LogicalContainerValidators (validateMap)

same :: foreach (original :: Map.Map Bool [Bool]) -> Bool
same original = validateMap original (\checked ->
  let equality :: original :~: checked
      equality = Refl
  in case equality of Refl -> True)
HASKELL
        reject 'original :~: checked'
        grep -Fq 'Actual:' error.txt

        cat > Reject.hs <<'HASKELL'
{-# LANGUAGE Logical #-}
module Reject where

import GHC.TerminationMode (P)
import LogicalContainerProvider (observe)

bad :: Bool %P -> Maybe Bool
bad value = observe value
HASKELL
        reject '[GHC-89317]'

        cat > Reject.hs <<'HASKELL'
{-# LANGUAGE NoLogicalTypes #-}
module Reject where

import LogicalContainerProvider (observe)

bad :: Bool -> Maybe Bool
bad value = observe value
HASKELL
        reject '[GHC-89317]'
    )
done
