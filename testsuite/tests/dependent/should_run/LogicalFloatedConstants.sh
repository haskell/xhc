#!/usr/bin/env bash
# Full laziness can move a constant logical argument to the top level. The unfolding
# of its function then mentions that constant. A client that reads the unfolding needs
# evidence that the constant is finite, whatever extensions the module enables.
# See Note [Judging logical evidence one time] in GHC.Core.Lint.
set -euo pipefail

ghc=$1
libdir=$2
flags=(-B"$libdir" -v0 -fforce-recomp -package-env - -no-user-package-db
       -fdiagnostics-color=never)

fail() {
    printf '%s\n' "$1" >&2
    shift
    cat "$@" >&2
    exit 1
}

cat > Provider.hs <<'HASKELL'
{-# LANGUAGE LogicalTypes #-}
module Provider (Nat (..), Wide (..), pick, isZero, first) where

data Nat = Zero | Succ Nat
data Wide = Wide Nat Nat Nat Nat Nat Nat Nat Nat

pick :: Bool -> Nat %L -> Bool
pick b n = case n of
  Zero -> b
  Succ _ -> not b
{-# NOINLINE pick #-}

isZero :: Nat %L -> Bool
isZero n = case n of
  Zero -> True
  Succ _ -> False
{-# NOINLINE isZero #-}

first :: Wide %L -> Bool
first w = case w of
  Wide Zero _ _ _ _ _ _ _ -> True
  Wide _ _ _ _ _ _ _ _ -> False
{-# NOINLINE first #-}
HASKELL

# The same module with different extensions.
middle() {
    # An export list without (..) would withhold the unfoldings with DependentTypes.
    printf '%s\n' "$1" 'module Middle where' 'import Provider'
    cat <<'HASKELL'

-- The call uses z, so only its constant argument moves. A client that knows y
-- inlines this function.
middle :: Bool -> Bool -> Bool
middle y z = if y then pick z (Succ (Succ Zero)) else z

-- A constant that is too large for an unfolding.
wide :: Bool -> Bool
wide y = if y then first (Wide (Succ Zero) (Succ Zero) (Succ (Succ Zero)) Zero (Succ Zero) (Succ (Succ Zero)) Zero Zero) else not y

-- The constant moves out of a loop.
loop :: Int -> Bool
loop i = if i > 0 then isZero (Succ Zero) || loop (i - 1) else True
HASKELL
}

cat > Client.hs <<'HASKELL'
module Client (client, clients) where
import Middle

client :: Bool -> Bool
client y = middle True y

clients :: [Bool]
clients = [client True, client False, wide True, wide False, loop 3, loop 0]
HASKELL

cat > Main.hs <<'HASKELL'
module Main (main) where
import Client

main :: IO ()
main = print (client False : clients)
HASKELL

# A partial constant in a module that also has a logical call.
cat > Partial.hs <<'HASKELL'
module Partial (partial, total, call) where
import Provider

partial, total :: Nat
partial = Succ undefined
total = Succ Zero
{-# NOINLINE partial #-}
{-# NOINLINE total #-}

call :: Bool -> Bool
call y = if y then isZero (Succ (Succ Zero)) else y
HASKELL

# This module imports the provider and has no logical call.
cat > Ordinary.hs <<'HASKELL'
module Ordinary (one, size) where
import Provider

one :: Nat
one = Succ Zero

size :: Nat -> Int
size Zero = 0
size (Succ n) = 1 + size n
HASKELL

run=0
for opt in O0 O1 O2; do
    for extension in '' '{-# LANGUAGE LogicalTypes #-}' '{-# LANGUAGE DependentTypes #-}'; do
        run=$((run + 1))
        mkdir "run$run"
        cp Provider.hs Client.hs Main.hs "run$run/"
        middle "$extension" > "run$run/Middle.hs"
        (
            cd "run$run"
            # Hide the source and the unfoldings of the provider.
            "$ghc" "${flags[@]}" -"$opt" -dcore-lint -fomit-interface-pragmas -c Provider.hs
            rm Provider.hs
            # Use only the mandatory Lint here. Lint after each pass finds another bug:
            # float out adds the constant of loop to a recursive group.
            for module in Middle Client Main; do
                "$ghc" "${flags[@]}" -"$opt" -dstg-lint -ddump-simpl -ddump-to-file \
                    -dsuppress-all -dsuppress-uniques -c "$module.hs" > log 2>&1 ||
                    fail "$module failed at $opt with '$extension'" log
            done
            "$ghc" "${flags[@]}" ./*.o -o main
            timeout 30 ./main
            # The client must really read the unfolding of middle. With
            # DependentTypes, GHC exposes no unfolding of a function with a logical call.
            if [[ $opt != O0 && $extension != *DependentTypes* ]] && ! grep -qw pick Client.dump-simpl; then
                fail "The client did not inline middle at $opt" Client.dump-simpl
            fi
        )
    done

    mkdir "reject-$opt"
    cp Provider.hs Partial.hs Ordinary.hs "reject-$opt/"
    (
        cd "reject-$opt"
        "$ghc" "${flags[@]}" -"$opt" -c Provider.hs
        "$ghc" "${flags[@]}" -"$opt" -dcore-lint -c Partial.hs
        "$ghc" "${flags[@]}" -"$opt" -c Ordinary.hs

        # Each of these must be a source error in the module that has the bad argument.
        reject() {
            local name=$1 import=$2 argument=$3 status=0
            printf 'module %s where\nimport Provider\nimport %s\nbad :: Bool -> Bool\nbad y = if y then isZero (%s) else y\n' \
                "$name" "$import" "$argument" > "$name.hs"
            "$ghc" "${flags[@]}" -"$opt" -c "$name.hs" > "$name.log" 2>&1 || status=$?
            if [[ $status != 1 ]] || ! grep -Fq '[GHC-89317]' "$name.log" ||
                ! grep -Fq "$name.hs:" "$name.log" || grep -Fq 'Core Lint errors' "$name.log"; then
                fail "Expected a source error for $name at $opt, got exit $status" "$name.log"
            fi
        }
        reject NestedUndefined Prelude 'Succ undefined'
        reject ImportedPartial Partial partial
        reject NestedPartial Partial 'Succ partial'

        "$ghc" -B"$libdir" --show-iface Partial.hi > Partial.iface
        if awk '$1 == "partial" && $2 == "::" { on = 1; next } /^[[:xdigit:]]+$/ { on = 0 } on' Partial.iface |
            grep -F 'LogicalResult:'; then
            fail "A partial constant has a certificate at $opt" Partial.iface
        fi

        # A module without logical evidence keeps the same interface.
        "$ghc" -B"$libdir" --show-iface Ordinary.hi > Ordinary.iface
        if grep -F 'LogicalResult:' Ordinary.iface; then
            fail "A module without logical evidence has a certificate at $opt" Ordinary.iface
        fi
    )
done | sort | uniq -c | tr -s ' '
