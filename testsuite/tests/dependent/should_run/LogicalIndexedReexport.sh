#!/usr/bin/env bash
# The optimizer can name a proof that a function passes to a logical arrow. Another
# module that reads the unfolding of this function trusts the named proof.
# See Note [Judging logical evidence one time] in GHC.Core.Lint.
set -euo pipefail

ghc=$1
libdir=$2
flags=(-B"$libdir" -v0 -fforce-recomp -Wno-unused-logical-proofs -package-env - -no-user-package-db
       -fdiagnostics-color=never)

fail() {
    printf '%s\n' "$1" >&2
    shift
    cat "$@" >&2
    exit 1
}

cat > Provider.hs <<'HASKELL'
{-# LANGUAGE DependentTypes, LogicalTypes #-}
module Provider (Nat (..), Lt (..), Tag (..), use, next) where

data Nat = Zero | Succ Nat

data Lt (k :: Nat) (n :: Nat) where
  LtZero :: forall (m :: Nat). Lt Zero (Succ m)
  LtSucc :: forall (k :: Nat) (m :: Nat). Lt k m -> Lt (Succ k) (Succ m)

-- This type fixes an index without a proof.
data Tag (n :: Nat) = Tag

use :: forall k n. Lt k n %L -> Tag n -> Bool -> Bool
use _proof Tag b = not b
{-# NOINLINE use #-}

next :: forall n. Tag n -> Tag (Succ n)
next Tag = Tag
{-# NOINLINE next #-}
HASKELL

middle() {
    # An export list without (..) would withhold the unfoldings with DependentTypes.
    printf '%s\n' "$1" 'module Middle where' 'import Provider'
    cat <<'HASKELL'

two :: Tag (Succ (Succ Zero))
two = Tag

-- The call uses z, so only the proof moves. A module that knows y inlines this function.
closed :: Bool -> Bool -> Bool
closed y z = if y then use (LtSucc LtZero) two z else z

-- The index m is a variable, so a floated proof abstracts over it.
open :: Tag m -> Bool -> Bool
open tag y = if y then use (LtSucc LtZero) (next (next tag)) y else not y

-- The proof moves out of a recursive function.
loop :: Tag m -> Int -> Bool
loop tag i = if i > 0 then use (LtSucc (LtSucc LtZero)) (next (next (next tag))) (loop tag (i - 1)) else True
HASKELL
}

# This module reads the unfoldings of Middle and exports new ones.
cat > Outer.hs <<'HASKELL'
module Outer (outer, outerOpen) where
import Middle
import Provider

outer :: Bool -> Bool
outer y = closed True (not y) || closed False y

outerOpen :: Tag m -> Bool -> Bool
outerOpen tag y = open (next tag) (not y)
HASKELL

cat > Main.hs <<'HASKELL'
module Main (main) where
import Middle
import Outer
import Provider

main :: IO ()
main = do
  let tag = Tag :: Tag Zero
  print (outer True, outer False, outerOpen tag True, outerOpen tag False)
  print (closed True True, closed False True, open tag True, open tag False, loop tag 3)
HASKELL

# A partial constant of a proof type, and a proof constant.
cat > Partial.hs <<'HASKELL'
{-# LANGUAGE DependentTypes, LogicalTypes #-}
module Partial where
import Provider

partial, hollow, cyclic, total :: Lt (Succ Zero) (Succ (Succ Zero))
partial = undefined
hollow = LtSucc undefined
cyclic = cyclic
total = LtSucc LtZero
{-# NOINLINE partial #-}
{-# NOINLINE hollow #-}
{-# NOINLINE cyclic #-}
{-# NOINLINE total #-}

call :: Bool -> Bool
call y = use (LtSucc LtZero) (next (Tag :: Tag (Succ Zero))) y
HASKELL

for opt in O0 O1 O2; do
    run=0
    for extension in '{-# LANGUAGE DependentTypes #-}' '{-# LANGUAGE KindSignatures #-}' '{-# LANGUAGE LogicalTypes #-}'; do
        run=$((run + 1))
        mkdir "$opt-$run"
        cp Provider.hs Outer.hs Main.hs "$opt-$run/"
        middle "$extension" > "$opt-$run/Middle.hs"
        (
            cd "$opt-$run"
            "$ghc" "${flags[@]}" -"$opt" -dcore-lint -fomit-interface-pragmas -c Provider.hs
            rm Provider.hs
            for module in Middle Outer Main; do
                "$ghc" "${flags[@]}" -"$opt" -dcore-lint -dstg-lint -ddump-simpl -ddump-to-file \
                    -dsuppress-all -dsuppress-uniques -c "$module.hs" > log 2>&1 ||
                    fail "$module failed at $opt with '$extension'" log
                rm "$module.hs"
            done
            "$ghc" "${flags[@]}" ./*.o -o main
            timeout 30 ./main
            # Outer must really read the unfolding of closed. With
            # DependentTypes, GHC exposes no unfolding of a function with a logical call.
            if [[ $opt != O0 && $extension != *DependentTypes* ]] && ! grep -qw use Outer.dump-simpl; then
                fail "Outer did not inline Middle at $opt" Outer.dump-simpl
            fi
        )
    done

    mkdir "partial-$opt"
    cp Provider.hs Partial.hs "partial-$opt/"
    (
        cd "partial-$opt"
        "$ghc" "${flags[@]}" -"$opt" -c Provider.hs
        "$ghc" "${flags[@]}" -"$opt" -dcore-lint -c Partial.hs
        "$ghc" -B"$libdir" --show-iface Partial.hi > Partial.iface
        # The source language does not change: a name is not a proof.
        for name in partial hollow cyclic total; do
            status=0
            printf '{-# LANGUAGE DependentTypes #-}\nmodule Bad where\nimport Partial\nimport Provider\nbad :: Tag (Succ (Succ Zero)) -> Bool\nbad tag = use %s tag True\n' "$name" > Bad.hs
            "$ghc" "${flags[@]}" -"$opt" -c Bad.hs > Bad.log 2>&1 || status=$?
            if [[ $status != 1 ]] || ! grep -Fq '[GHC-89317]' Bad.log; then
                fail "Expected a source error for $name at $opt, got exit $status" Bad.log
            fi
        done
    )
done | sort | uniq -c | tr -s ' '
