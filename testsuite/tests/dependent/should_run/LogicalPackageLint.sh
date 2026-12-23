#!/usr/bin/env bash
# A client can get a logical call from an unfolding of another package, and never name
# the package that declares the callee. GHC judged the evidence of this call when it compiled the
# package with the unfolding. So the client must compile, also with Core Lint.
# See Note [Judging logical evidence one time] in GHC.Core.Lint.
set -euo pipefail

ghc=$1
libdir=$2
pkg=$(dirname "$ghc")/ghc-pkg
root=$PWD
flags=(-B"$libdir" -v0 -fforce-recomp -package-env - -no-user-package-db -fdiagnostics-color=never)

fail() {
    printf '%s\n' "$1" >&2
    shift
    cat "$@" >&2
    exit 1
}

# The calls below use a variable too, so full laziness cannot replace them by a constant.
cat > Logic.hs <<'HASKELL'
{-# LANGUAGE DependentTypes, LogicalTypes #-}
module Logic (Nat (..), pick, Check (..)) where

data Nat = Zero | Succ Nat

pick :: Bool -> Nat %L -> Bool
pick b n = case n of
  Zero -> b
  Succ _ -> not b
{-# NOINLINE pick #-}

class Check a where
  check :: a -> Nat %L -> Bool
HASKELL
# This synonym hides the logical arrow.
cat > Synonym.hs <<'HASKELL'
{-# LANGUAGE DependentTypes, LogicalTypes #-}
module Synonym (Test) where
import Logic
type Test = Nat %L -> Bool
HASKELL
cat > Hidden.hs <<'HASKELL'
{-# LANGUAGE DependentTypes, LogicalTypes #-}
module Hidden (hidden) where
import Logic
import Synonym
hidden :: Bool -> Test
hidden b n = case n of { Zero -> not b; Succ _ -> b }
{-# NOINLINE hidden #-}
HASKELL
cat > Middle.hs <<'HASKELL'
module Middle (call, method, Default (..), replaced, viaSynonym, constant) where
import Hidden
import Logic

call :: Bool -> Bool
call y = pick y Zero

instance Check Bool where
  check b n = pick b n

method :: Check a => a -> Bool
method x = check x Zero

-- GHC does not support a logical call in a default method or in a rule. So these two
-- name a function that inlines only in the last phase of the client.
late :: Bool -> Bool
late y = pick y Zero
{-# INLINE [0] late #-}

class Default a where
  label :: a -> Bool
  test :: a -> Bool
  test x = late (label x)

replaced :: Bool -> Bool
replaced y = y
{-# NOINLINE replaced #-}
{-# RULES "replaced" forall y. replaced y = late y #-}

viaSynonym :: Bool -> Bool
viaSynonym y = hidden y Zero

-- This module does not float the constant, so each client floats it on its own.
constant :: Bool -> Bool -> Bool
constant y z = if y then pick z (Succ (Succ Zero)) else z
HASKELL
cat > Second.hs <<'HASKELL'
module Second (second, constants) where
import Middle
second :: Bool -> Bool
second y = call (not y)
{-# INLINE second #-}

-- The client of this module needs evidence for a constant of this module.
constants :: Bool -> Bool -> Bool
constants y z = if y then constant True z else z
HASKELL

# package NAME DEPENDS...
package() {
    local name=$1 module depends=
    shift
    module=$(tr '[:lower:]' '[:upper:]' <<< "${name:0:1}")${name:1}
    for depend in "$@"; do depends+=" $depend-0.1"; done
    mkdir "lib/$name"
    "$ghc" "${flags[@]}" -"$opt" "${options[@]}" -package-db db -this-unit-id "$name-0.1" \
        -odir "lib/$name" -hidir "lib/$name" -c "$module.hs"
    printf '%s\n' "name: $name" 'version: 0.1' "id: $name-0.1" "key: $name-0.1" 'exposed: True' \
        "exposed-modules: $module" "import-dirs: \"$PWD/lib/$name\"" "depends:$depends" > "$name.conf"
    "$pkg" --package-db=db register --force "$name.conf" > "$name.register" 2>&1
}

# client NAME CALLEE: compile a client with Core Lint and find the logical call.
client() {
    local name=$1 callee=$2
    cat > "$name.hs"
    "$ghc" "${flags[@]}" -"$opt" -package-db ../db -dcore-lint -ddump-simpl -ddump-to-file -dsuppress-uniques \
        -c "$name.hs" > "$name.log" 2>&1 || fail "$name failed at $opt" "$name.log"
    grep -qw "$callee" "$name.dump-simpl" ||
        fail "$name has no logical call at $opt, so the test shows nothing" "$name.dump-simpl"
}

for opt in O1 O2; do
    mkdir "$opt"
    cp Logic.hs Synonym.hs Hidden.hs Middle.hs Second.hs "$opt/"
    (
        cd "$opt"
        mkdir lib
        options=()
        "$pkg" init db > /dev/null
        package logic
        package synonym logic
        package hidden logic synonym
        options=(-fno-full-laziness)
        package middle logic synonym hidden
        options=()
        package second logic synonym hidden middle

        # A client must not find the sources of the packages.
        mkdir client
        cd client
        client Unfolding pick <<'HASKELL'
module Unfolding where
import Middle
client :: Bool -> Bool
client y = call (not y)
HASKELL
        client Method pick <<'HASKELL'
module Method where
import Middle
client :: Bool -> Bool
client y = method (not y)
HASKELL
        client DefaultMethod pick <<'HASKELL'
module DefaultMethod where
import Middle
data T = T Bool Bool
instance Default T where label (T a b) = if a then b else not b
HASKELL
        client Rule pick <<'HASKELL'
module Rule where
import Middle
client :: Bool -> Bool
client y = replaced (not y)
HASKELL
        client Synonyms hidden <<'HASKELL'
module Synonyms where
import Middle
client :: Bool -> Bool
client y = viaSynonym (not y)
HASKELL
        client TwoPackages pick <<'HASKELL'
module TwoPackages where
import Second
client :: Bool -> Bool
client y = second (not y)
HASKELL

        # The logical argument is a constant of Second that the optimiser made. It has no
        # certificate, and the client needs none.
        client Constants pick <<'HASKELL'
module Constants where
import Second
client :: Bool -> Bool
client y = constants True (not y)
HASKELL
    )
done
