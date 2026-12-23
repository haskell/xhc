#!/usr/bin/env bash
# The proof of an indexed premise can use an equation that a match gives.
# See Note [Matched equalities in an indexed proof] in GHC.Tc.Gen.App.
# - works: a loop counts down, and each match gives the equation for the next proof.
# - behind: the match fails. Its error must come before the read that needs the proof.
# - refused: an equation from a constraint, a type family and a wrong equation are source errors.
set -uo pipefail

ghc=$1
libdir=$2
flags=(-B"$libdir" -v0 -fforce-recomp -package-env - -no-user-package-db -fdiagnostics-color=never)

fail() {
    echo "$opt, $name: $1" >&2
    [[ $# == 1 ]] || head -n 30 "$2" >&2
    bad=1
}

write_library() {
    cat > Lib.hs <<'HASKELL'
{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes, GADTs, LogicalTypes, MagicHash, TypeFamilies, TypeOperators, UnboxedTuples #-}
module Lib where
import Data.Type.Equality
import GHC.Exts
data Nat = Zero | Succ Nat
data SNat (k :: Nat) where { SZero :: SNat Zero; SSucc :: forall (k :: Nat). SNat k -> SNat (Succ k) }
data Lt (k :: Nat) (n :: Nat) where
  LtZero :: forall (n :: Nat). Lt Zero (Succ n)
  LtSucc :: forall (k :: Nat) (n :: Nat). Lt k n -> Lt (Succ k) (Succ n)
data Under (k :: Nat) (n :: Nat) where
  Top   :: forall (k :: Nat). Under k (Succ k)
  Lower :: forall (k :: Nat) (n :: Nat). Under (Succ k) n -> Under k n
data Arr (n :: Nat) = Arr (Array# Int)
new :: Int -> Arr n
new (I# n) = case runRW# (\s0 -> case newArray# n 7 s0 of (# s1, m #) -> unsafeFreezeArray# m s1) of (# _, a #) -> Arr a
{-# NOINLINE new #-}
readIn, readOut :: forall k n. Lt k n %L -> Int -> Arr n -> Int
readIn p (I# i) (Arr a) = case indexArray# (requires# p a) i of (# x #) -> x
{-# INLINE readIn #-}
readOut p (I# i) (Arr a) = case indexArray# (requires# p a) i of (# x #) -> x
{-# NOINLINE readOut #-}
under :: forall k n. Under k n %L -> Int -> Arr n -> Int
under p (I# i) (Arr a) = case indexArray# (requires# p a) i of (# x #) -> x
{-# INLINE under #-}
combine :: Int -> Int -> Int
combine a b = if a > 100 then b - a else a + b
{-# NOINLINE combine #-}
lemma :: forall (k :: Nat). Maybe (k :~: Zero) -> Int -> k :~: Zero
lemma (Just r) _ = r
lemma Nothing  m = if m > 1000000 then lemma Nothing (m - 1) else error "THE PROOF IS FALSE"
{-# NOINLINE lemma #-}
HASKELL
}

header='{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes, GADTs, LogicalTypes, TypeFamilies, TypeOperators #-}'

program() { # NAME: compile and run the module on standard input. The result is in NAME.txt.
    name=$1
    { echo "$header"; echo "module $name where"; printf '%s\n' 'import Data.Type.Equality' 'import Lib'; cat; } > "$name.hs"
    "$ghc" -"$opt" "${flags[@]}" -dcore-lint --make "$name.hs" -main-is "$name" -outputdir "$name.out" -o "$name.run" > "$name.log" 2>&1 ||
        { fail 'does not compile' "$name.log"; return 1; }
    (ulimit -c 0; timeout 30 "./$name.run") > "$name.txt" 2>&1
    return 0
}

works() {
    program "$1" || return
    [[ $(cat "$name.txt") == "$2" ]] || fail "the result is not $2" "$name.txt"
}

behind() {
    program "$1" || return
    grep -q 'THE PROOF IS FALSE' "$name.txt" || fail 'the read runs before its proof fails' "$name.txt"
}

refused() { # NAME CODE
    name=$1
    { echo "$header"; echo "module $name where"; printf '%s\n' 'import Data.Type.Equality' 'import Lib'; cat; } > "$name.hs"
    if "$ghc" -"$opt" "${flags[@]}" --make "$name.hs" -no-link -outputdir "$name.out" > "$name.log" 2>&1; then
        fail 'GHC accepts this proof'
    elif grep -q 'Core Lint errors\|panic' "$name.log" || ! grep -q "\[$2\]" "$name.log"; then
        fail "GHC does not give the source error $2" "$name.log"
    fi
}

level() {
    opt=$1
    bad=0
    mkdir "$opt" && cd "$opt" || exit 1
    write_library

    works Down 21 <<'HASKELL'
loop :: forall k n. Under k n %L -> SNat k -> Int -> Arr n -> Int
loop p SZero     i a = under p i a
loop p (SSucc j) i a = under p i a + loop (Lower p) j (i - 1) a
{-# NOINLINE loop #-}
main :: IO ()
main = print (loop Top (SSucc (SSucc SZero)) 2 (new 3 :: Arr (Succ (Succ (Succ Zero)))))
HASKELL

    behind Inlined <<'HASKELL'
sumUp :: forall k n. Maybe (k :~: Zero) -> Int -> Arr (Succ n) -> Int -> Int
sumUp p i a n = go n 0 where
  go :: Int -> Int -> Int
  go m acc = case lemma p m of Refl -> if m == 0 then combine acc (readIn @k LtZero i a) else go (m - 1) (combine acc (readIn @k LtZero i a))
{-# NOINLINE sumUp #-}
main :: IO ()
main = print (sumUp (Nothing :: Maybe (Succ Zero :~: Zero)) 100000000 (new 3 :: Arr (Succ Zero)) 3)
HASKELL
    behind Called <<'HASKELL'
sumUp :: forall k n. Maybe (k :~: Zero) -> Int -> Arr (Succ n) -> Int -> Int
sumUp p i a n = go n 0 where
  go :: Int -> Int -> Int
  go m acc = case lemma p m of Refl -> if m == 0 then acc + readOut @k LtZero i a else go (m - 1) (acc + readOut @k LtZero i a)
{-# NOINLINE sumUp #-}
main :: IO ()
main = print (sumUp (Nothing :: Maybe (Succ Zero :~: Zero)) 100000000 (new 3 :: Arr (Succ Zero)) 3)
HASKELL
    # The other inputs of the read come from outside of the function that gets the proof.
    local pragma
    for pragma in NOINLINE OPAQUE; do
        behind "Local$pragma" <<HASKELL
sumUp :: forall k n. Maybe (k :~: Zero) -> Int -> Arr (Succ n) -> Int -> Int
sumUp p i a n = go n 0 where
  one :: Lt k (Succ n) %L -> Int -> Int
  one q acc = if acc > 1000 then one q (acc - 1) else combine acc (readIn q i a)
  {-# $pragma one #-}
  go :: Int -> Int -> Int
  go m acc = case lemma p m of Refl -> if m == 0 then one LtZero acc else go (m - 1) (one LtZero acc)
{-# NOINLINE sumUp #-}
main :: IO ()
main = print (sumUp (Nothing :: Maybe (Succ Zero :~: Zero)) 100000000 (new 3 :: Arr (Succ Zero)) 3)
HASKELL
    done
    # The proof goes through a loop that extends it at each step.
    behind Carried <<'HASKELL'
walk :: forall k n. Lt k n %L -> Int -> Arr n -> Int -> Int -> Int
walk q i a m acc = if m == 0 then acc else walk q i a (m - 1) (combine acc (readIn q i a))
{-# NOINLINE walk #-}
sumUp :: forall k n. Maybe (k :~: Zero) -> Int -> Arr (Succ n) -> Int -> Int
sumUp p i a n = go n 0 where
  go :: Int -> Int -> Int
  go m acc = case lemma p m of Refl -> if m == 0 then acc else go (m - 1) (walk @k LtZero i a 3 acc)
{-# NOINLINE sumUp #-}
main :: IO ()
main = print (sumUp (Nothing :: Maybe (Succ Zero :~: Zero)) 100000000 (new 3 :: Arr (Succ Zero)) 3)
HASKELL

    refused Constraint GHC-89317 <<'HASKELL'
f :: forall k n. (k ~ Zero) => Int -> Arr (Succ n) -> Int
f i a = readIn @k LtZero i a
HASKELL
    refused Superclass GHC-89317 <<'HASKELL'
class (k ~ Zero) => IsZero (k :: Nat) where zero :: SNat k -> Int
f :: forall k n. IsZero k => Int -> Arr (Succ n) -> Int
f i a = readIn @k LtZero i a
HASKELL
    refused Family GHC-89317 <<'HASKELL'
type family Same (k :: Nat) :: Nat where { Same Zero = Zero; Same (Succ k) = Succ (Same k) }
f :: forall k n. (Same k :~: Zero) -> Int -> Arr (Succ n) -> Int
f q i a = case q of Refl -> readIn @(Same k) LtZero i a
HASKELL
    refused Unsafe GHC-89317 <<'HASKELL'
import Unsafe.Coerce
f :: forall k n. SNat k -> Int -> Arr (Succ n) -> Int
f _ i a = case unsafeEqualityProof :: UnsafeEquality k Zero of UnsafeRefl -> readIn @k LtZero i a
HASKELL
    refused Wrong GHC-89317 <<'HASKELL'
f :: forall k n. (k :~: Succ Zero) -> Int -> Arr (Succ n) -> Int
f q i a = case q of Refl -> readIn @k LtZero i a
HASKELL
    exit $bad
}

# The levels do not depend on each other, so run them at the same time.
(level O0) & one=$!
(level O1) & two=$!
(level O2) & three=$!
status=0
wait $one || status=1
wait $two || status=1
wait $three || status=1
exit $status
