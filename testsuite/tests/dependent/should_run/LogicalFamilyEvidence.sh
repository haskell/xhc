#!/usr/bin/env bash
# A logical proof can use an equation of a type family and a part of an equality. See Note [Family
# steps in logical evidence] in GHC.Tc.Solver.Rewrite and proofCoercion in GHC.Core.Termination.
set -uo pipefail

ghc=$1
libdir=$2
flags=(-B"$libdir" -v0 -fforce-recomp -package-env - -no-user-package-db -fdiagnostics-color=never -dcore-lint)
extensions='{-# LANGUAGE DataKinds, DependentTypes, EmptyCase, GADTs, LogicalTypes, TypeFamilies, TypeOperators #-}
{-# OPTIONS_GHC -fno-worker-wrapper #-}'
failed=0

compile() { # NAME: the module comes from stdin
    local name=$1
    cat > "$name.hs"
    "$ghc" -"$opt" $zap "${flags[@]}" -c "$name.hs" > "$name.log" 2>&1 && return
    echo "$opt $zap, $name: does not compile" >&2
    head -n 25 "$name.log" >&2
    failed=1
}

# client NAME VALUE: run "result" of the module.
client() {
    local name=$1 out
    compile "$name"
    [[ -e $name.o ]] || return
    mkdir "main-$name"
    printf 'module Main (main) where\nimport %s (result)\nmain :: IO ()\nmain = print result\n' "$name" > "main-$name/Main.hs"
    "$ghc" -"$opt" $zap "${flags[@]}" --make "main-$name/Main.hs" -o "run-$name" > "main-$name.log" 2>&1 &&
        out=$(timeout 30 "./run-$name") && [[ $out == "$2" ]] && return
    echo "$opt $zap, $name: prints '${out:-}'" >&2
    head -n 10 "main-$name.log" >&2
    failed=1
}

# The equality premise needs a provider with the Logical extension. Worker/wrapper is off in the
# clients, because it can pass an equality without its constructor, which is another error.
for opt in O0 O1 O2; do for zap in '' -fno-zap-coercions; do
    mkdir "$opt$zap"
    cd "$opt$zap" || exit 1
    compile Base <<'HASKELL'
{-# LANGUAGE DataKinds, DependentTypes, GADTs, TypeFamilies, TypeOperators #-}
module Base where
import Data.Kind (Type)
data Nat = Zero | Succ Nat
isZero :: Nat -> Bool
isZero Zero = True
isZero (Succ _) = False
type family IsInt (a :: Type) :: Bool where { IsInt Int = True; IsInt Bool = False }
data P (b :: Bool) = P
data Q (a :: Type) = Q
HASKELL
    compile Reuse <<'HASKELL'
{-# LANGUAGE DataKinds, DependentTypes, GADTs, Logical, TypeOperators #-}
module Reuse where
import Data.Type.Equality
reuse :: foreach (b %L :: Bool) -> (b :~: True) %L -> b :~: True
reuse _ eq = eq
HASKELL
    imports='import Data.Type.Equality
import Base
import Reuse'
    # b = isZero k = isZero Zero = True
    client Function 6 <<< "$extensions
module Function where
$imports
use :: foreach (b %L :: Bool) (k :: Nat) (p :: isZero k :~: b) (q :: k :~: Zero) -> Int -> Int
use b k p q i = case p of Refl -> case q of Refl -> case reuse b Refl of Refl -> i + 1
{-# NOINLINE use #-}
result :: Int
result = use True Zero Refl Refl 5"
    # b = IsInt a = IsInt Int = True
    client Family 6 <<< "$extensions
module Family where
$imports
use :: forall a. foreach (b %L :: Bool) (p :: IsInt a :~: b) (q :: a :~: Int) -> Int -> Int
use b p q i = case p of Refl -> case q of Refl -> case reuse b Refl of Refl -> i + 1
{-# NOINLINE use #-}
result :: Int
result = use @Int True Refl Refl 5"
    # P b = P True gives b = True.
    client Part 6 <<< "$extensions
module Part where
$imports
use :: foreach (b %L :: Bool) (q :: P b :~: P True) -> Int -> Int
use b q i = case q of Refl -> case reuse b Refl of Refl -> i + 1
{-# NOINLINE use #-}
result :: Int
result = use True Refl 5"
    # Q (P b) = Q (P True) gives P b = P True, an equality of two types, and then b = True.
    client Nested 6 <<< "$extensions
module Nested where
$imports
use :: foreach (b %L :: Bool) (q :: Q (P b) :~: Q (P True)) -> Int -> Int
use b q i = case q of Refl -> case reuse b Refl of Refl -> i + 1
{-# NOINLINE use #-}
result :: Int
result = use True Refl 5"
    # A client without a logical extension gets the logical argument from a synonym.
    compile Types <<< "$extensions
module Types where
$imports
type Use = foreach (b %L :: Bool) (k :: Nat) (p :: isZero k :~: b) (q :: k :~: Zero) -> Int -> Int"
    client Plain 6 <<'HASKELL'
{-# LANGUAGE DataKinds, GADTs #-}
{-# OPTIONS_GHC -fno-worker-wrapper #-}
module Plain where
import Data.Type.Equality
import Base
import Reuse
import Types
use :: Use
use b k p q i = case p of Refl -> case q of Refl -> case reuse b Refl of Refl -> i + 1
{-# NOINLINE use #-}
result :: Int
result = use True Zero Refl Refl 5
HASKELL
    cd ..
done; done
[[ $failed == 0 ]] && echo 'logical evidence from families'
