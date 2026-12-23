#!/usr/bin/env bash
# A read that is safe only behind a match must not run before this match, also if nothing in the read
# mentions the match. See Note [Moved bindings run in their turn] in GHC.Core.Opt.SetLevels.
# Each module has a loop with a read behind a check. With "true" the check succeeds and the program prints
# 28. With "false" the check fails after a while, and the index is far outside of the array. Then the
# program must report the check. It must not crash.
# In Lifted, Exit and Failing, GHC turns a free variable of a function into a parameter.
set -euo pipefail

ghc=$1
libdir=$2
flags=(-B"$libdir" -v0 -fforce-recomp -package-env - -no-user-package-db -fdiagnostics-color=never -dcore-lint
       -Wno-unused-logical-proofs)
programs=(Inline Inner Far Closed Unknown Ordinary Unfolded Special Lifted Exit Failing Poly PolyUsed)

fail() {
    printf '%s\n' "$1" >&2
    shift
    [[ $# == 0 ]] || head -n 40 "$@" >&2
    exit 1
}

write_modules() { # ARRAY: the array operand of each read
    cat > Lib.hs <<HASKELL
{-# LANGUAGE DependentTypes, GADTs, LogicalTypes, MagicHash, UnboxedTuples #-}
module Lib where
import Data.Type.Equality
import GHC.Exts
data Nat = Zero | Succ Nat | Huge
data Lt (k :: Nat) (n :: Nat) where
  LtZero :: forall (n :: Nat). Lt Zero (Succ n)
data IsZero (k :: Nat) where IsZero :: IsZero Zero
data Idx (k :: Nat) = UnsafeIdx Int#
data Arr (n :: Nat) = UnsafeArr (Array# Int)
type role Idx nominal
type role Arr nominal
readAt, readFar :: forall (k :: Nat) (n :: Nat). Lt k n %L -> Idx k -> Arr n -> Int
readAt p (UnsafeIdx i) (UnsafeArr a) = case indexArray# $1 i of (# x #) -> x
{-# INLINE readAt #-}
readFar p (UnsafeIdx i) (UnsafeArr a) = case indexArray# $1 i of (# x #) -> x
{-# NOINLINE readFar #-}
readFirst :: forall (k :: Nat) (n :: Nat). IsZero k %L -> Idx k -> Arr (Succ n) -> Int
readFirst p (UnsafeIdx i) (UnsafeArr a) = case indexArray# $1 i of (# x #) -> x
{-# INLINE readFirst #-}
index :: Bool -> Idx k
index True  = UnsafeIdx 0#
index False = UnsafeIdx 1000000000#
{-# NOINLINE index #-}
next :: Idx k -> Idx k
next (UnsafeIdx i) = UnsafeIdx i
{-# NOINLINE next #-}
array :: () -> Arr (Succ Zero)
array _ = case runRW# (\\s0 -> case newArray# 1# 7 s0 of (# s1, m #) -> unsafeFreezeArray# m s1) of (# _, a #) -> UnsafeArr a
{-# NOINLINE array #-}
-- The check: an equation, or a failure after a while.
same :: forall (k :: Nat). Maybe (k :~: Zero) -> Int -> k :~: Zero
same (Just r) _ = r
same Nothing  m = if m > 1000000 then same Nothing (m - 1) else errorWithoutStackTrace "THE CHECK FAILS"
{-# NOINLINE same #-}
combine :: Int -> Int -> Int
combine a b = if a > 100 then b - a else a + b
{-# NOINLINE combine #-}
HASKELL
    # loop NAME READ: a module with the read in a loop, behind the check.
    local header='{-# LANGUAGE BangPatterns, DependentTypes, GADTs, LogicalTypes #-}'
    loop() {
        cat <<HASKELL
$header
module $1 (run) where
import Data.Type.Equality
import Lib
body :: forall k. Maybe (k :~: Zero) -> Idx k -> Arr (Succ Zero) -> Int -> Int
body q !i !a n = go n 0 where
  go :: Int -> Int -> Int
  go m acc = case same q m of
    Refl -> if m == 0 then combine acc ($2) else go (m - 1) (combine acc ($2))
{-# NOINLINE body #-}
run :: Bool -> Int
run ok = if ok then body (Just Refl) (index True) (array ()) 3 else body (Nothing :: Maybe (Huge :~: Zero)) (index False) (array ()) 3
HASKELL
    }
    loop Inline 'readAt LtZero i a' > Inline.hs
    loop Far 'readFar LtZero i a' > Far.hs
    loop Closed 'readFirst IsZero i a' > Closed.hs
    # The read leaves the definition of a binding that GHC has moved.
    loop Inner 'let t = (readAt LtZero i a, m) in fst t + 0' > Inner.hs
    # The loop gets the read as an unknown function.
    cat > Unknown.hs <<HASKELL
$header
module Unknown (run) where
import Data.Type.Equality
import Lib
body :: forall k. Maybe (k :~: Zero) -> Idx k -> (Idx Zero -> Int) -> Int -> Int
body q (UnsafeIdx i) f n = go n 0 where
  go :: Int -> Int -> Int
  go m acc = case same q m of Refl -> if m == 0 then combine acc (f (UnsafeIdx i)) else go (m - 1) (combine acc (f (UnsafeIdx i)))
{-# NOINLINE body #-}
run :: Bool -> Int
run ok = if ok then body (Just Refl) (index True) read 3 else body (Nothing :: Maybe (Huge :~: Zero)) (index False) read 3
  where read j = readAt LtZero j (array ())
HASKELL
    # The loop is in a module without an extension for logical code.
    printf '{-# LANGUAGE BangPatterns, DependentTypes, LogicalTypes #-}\nmodule Step (readStep) where\nimport Lib\nreadStep :: Idx Zero -> Arr (Succ Zero) -> Int\nreadStep !i !a = readFar LtZero i a\n{-# NOINLINE readStep #-}\n' > Step.hs
    loop Ordinary 'readStep i a' | sed '1s/.*/{-# LANGUAGE BangPatterns, DataKinds, GADTs, RankNTypes #-}/; s/^import Lib$/import Lib\nimport Step/' > Ordinary.hs
    # GHC analyses the unfolding of the loop again in another module.
    loop UnfoldedBody 'readAt LtZero i a' |
        sed '1s/^/{-# OPTIONS_GHC -fexpose-all-unfoldings -funfolding-creation-threshold=100000 #-}\n/; s/(run)/(body)/; /NOINLINE body/d; /^run/d' > UnfoldedBody.hs
    cat > Unfolded.hs <<HASKELL
{-# OPTIONS_GHC -funfolding-use-threshold=100000 #-}
$header
module Unfolded (run) where
import Data.Type.Equality
import Lib
import UnfoldedBody
run :: Bool -> Int
run ok = if ok then body (Just Refl) (index True) (array ()) 3 else body (Nothing :: Maybe (Huge :~: Zero)) (index False) (array ()) 3
HASKELL
    # GHC moves the overloaded function item out of the loop. The other module specialises it, and the copy is a thunk.
    cat > SpecialBody.hs <<HASKELL
{-# OPTIONS_GHC -fexpose-all-unfoldings #-}
$header
module SpecialBody (body) where
import Data.Type.Equality
import Lib
body :: forall k c d. (Num c, Num d) => Maybe (k :~: Zero) -> Idx k -> Arr (Succ Zero) -> Int -> (c, d)
body q !i !a n = go n 0 0 where
  go :: Int -> c -> d -> (c, d)
  go m !x !y = case same q m of
    Refl -> let item :: forall e. Num e => e
                item = let v = toInteger (readAt LtZero i a) in
                  if v > 1000 then fromInteger v * fromInteger (v + 1) - fromInteger (v * 3) else
                  if v > 900 then negate (fromInteger v) * abs (fromInteger (v + 2)) + signum (fromInteger (v * 5)) else
                  if v > 800 then abs (fromInteger v) * negate (fromInteger (v + 4)) - signum (fromInteger (v * 7)) else fromInteger v
            in if m == 0 then (let { !s = x + item; !t = y + item } in (s, t)) else go (m - 1) (x + item) (y + item)
HASKELL
    cat > Special.hs <<HASKELL
{-# OPTIONS_GHC -fspecialise-aggressively #-}
$header
module Special (run) where
import Data.Type.Equality
import GHC.Exts (inline)
import Lib
import SpecialBody
both :: (Int, Double) -> Int
both (x, y) = if y == 28 then x else 0
run :: Bool -> Int
run ok = both (if ok then inline body (Just Refl) (index True) (array ()) 3 else inline body (Nothing :: Maybe (Huge :~: Zero)) (index False) (array ()) 3)
HASKELL
    # With -ffloat-lam-args, GHC lifts step to the top level.
    cat > Lifted.hs <<HASKELL
$header
module Lifted (run) where
import Data.Type.Equality
import Lib
body :: forall k. Maybe (k :~: Zero) -> Idx k -> Arr (Succ Zero) -> Int -> Int
body q !i !a n =
  let step :: Int -> Int -> Int
      step acc m = case same q m of Refl -> combine acc (readAt LtZero i a)
      {-# NOINLINE step #-}
  in foldl step 0 [n, n + 1] + step 7 n
{-# NOINLINE body #-}
run :: Bool -> Int
run ok = if ok then body (Just Refl) (index True) (array ()) 3 else body (Nothing :: Maybe (Huge :~: Zero)) (index False) (array ()) 3
HASKELL
    # GHC inlines h after the read has moved out of it. Then the two ends of the loop become join points.
    cat > Exit.hs <<HASKELL
$header
module Exit (run) where
import Data.Type.Equality
import Lib
body :: forall k. Maybe (k :~: Zero) -> Idx k -> Arr (Succ Zero) -> Int -> Int
body q !i0 !a n = go i0 n 0 where
  go :: Idx k -> Int -> Int -> Int
  go !i !m acc =
    let h :: Int -> Int -> Int
        h y z = case same q y of
          Refl -> combine z (let v = readAt LtZero i a in
            if v > 1000 then v * v + 3 * v - 7 else if v > 900 then (v + 2) * (v - 5) + v * 9 else
            if v > 800 then v * 11 - (v + 3) * (v - 4) else v)
        {-# NOINLINE [0] h #-}
    in if m == 0 then h m acc else if acc > 1000 then combine (h acc m) 1 else go (next i) (m - 1) (combine acc 7)
{-# NOINLINE body #-}
run :: Bool -> Int
run ok = if ok then body (Just Refl) (index True) (array ()) 3 else body (Nothing :: Maybe (Huge :~: Zero)) (index False) (array ()) 3
HASKELL
    # step always fails. GHC knows this after the demand analysis, and then it lifts step to the top level.
    cat > Failing.hs <<HASKELL
$header
module Failing (run) where
import Data.Type.Equality
import Lib
die :: [Int] -> Int
die xs = case xs of { [] -> combine (errorWithoutStackTrace "END") 1; x : _ -> combine (errorWithoutStackTrace "END") x }
{-# NOINLINE die #-}
wrap :: Int -> Int -> [Int]
wrap !x !y = if x > y then [x] else [y, x]
{-# NOINLINE wrap #-}
use :: (Int -> Int -> Int) -> Int -> Int
use f x = if x > 1000 then f x x else x
{-# NOINLINE use #-}
body :: forall k. Maybe (k :~: Zero) -> Idx k -> Arr (Succ Zero) -> Int -> Int
body q !i !a n =
  let step :: Int -> Int -> Int
      step m acc = die (case same q m of Refl -> wrap acc (readAt LtZero i a))
      {-# NOINLINE step #-}
  in case use step n of y -> step y n
{-# NOINLINE body #-}
run :: Bool -> Int
run ok = if ok then body (Just Refl) (index True) (array ()) 3 else body (Nothing :: Maybe (Huge :~: Zero)) (index False) (array ()) 3
HASKELL
    # The simplifier takes the moved read out of the type lambda of r. In PolyUsed, the read depends on b.
    poly() { # NAME OPERAND
        cat <<HASKELL
$header
module $1 (run) where
import Data.Type.Equality
import Lib
pair :: a -> b -> (a, b)
pair x y = (x, y)
{-# INLINE [1] pair #-}
offset :: Int -> b -> Int
offset x _ = x - 3
{-# NOINLINE offset #-}
none :: Int -> [b]
none _ = []
{-# NOINLINE none #-}
size :: [b] -> Int
size = length
{-# NOINLINE size #-}
body :: forall k. Maybe (k :~: Zero) -> Idx k -> Arr (Succ Zero) -> Int -> Int
body q !i !a n =
  let r :: forall b. ([b], Int)
      r = let y = offset n ($2)
              go :: Int -> Int -> Int
              go m acc = case same q m of
                Refl -> if m == 0 then combine acc (combine y (readAt LtZero i a)) else go (m - 1) (combine acc (combine y (readAt LtZero i a)))
          in pair (none n) (go n 0)
  in case (r :: ([Int], Int)) of (xs, z) -> case (r :: ([Bool], Int)) of (ys, _) -> z + size xs + size ys
{-# NOINLINE body #-}
run :: Bool -> Int
run ok = if ok then body (Just Refl) (index True) (array ()) 3 else body (Nothing :: Maybe (Huge :~: Zero)) (index False) (array ()) 3
HASKELL
    }
    poly Poly n > Poly.hs
    poly PolyUsed 'none n :: [b]' > PolyUsed.hs
    {   echo 'module Main (main) where'
        echo 'import System.Environment'
        printf 'import qualified %s\n' "${programs[@]}"
        echo 'main :: IO ()'
        echo 'main = do'
        echo '  [program, ok] <- getArgs'
        echo '  print (case program of'
        for program in "${programs[@]}"; do echo "    \"$program\" -> $program.run (ok == \"true\")"; done
        echo '    _ -> 0)'
    } > Main.hs
}

level() { # NAME ARRAY FLAG...
    local name=$1 array=$2 out program wrong=0
    shift 2
    mkdir "$name"
    cd "$name"
    write_modules "$array"
    "$ghc" "${flags[@]}" "$@" --make Main.hs -o run > log 2>&1 || fail "$name: the programs do not compile" log
    for program in "${programs[@]}"; do
        out=$( (ulimit -c 0; timeout 60 ./run "$program" true) 2>&1) || true
        [[ $out == 28 || ( $program == Failing && $out == *END* ) ]] || { echo "$name, $program: a true check gives $out" >&2; wrong=1; }
        out=$( (ulimit -c 0; timeout 60 ./run "$program" false) 2>&1) || true
        [[ $out == *'THE CHECK FAILS'* ]] || { echo "$name, $program: the read runs before the check" >&2; wrong=1; }
    done
    return $wrong
}

# The rule holds with and without requires#.
pids=()
(level marked-O1 '(requires# p a)' -O1) & pids+=($!)
(level marked-O2 '(requires# p a)' -O2) & pids+=($!)
(level plain-O1 a -O1) & pids+=($!)
(level plain-O2 a -O2) & pids+=($!)
# With these flags, GHC makes more parameters and analyses them again.
(level marked-late '(requires# p a)' -O2 -ffloat-lam-args=10 -flate-dmd-anal -fno-float-in) & pids+=($!)
bad=0
for pid in "${pids[@]}"; do wait "$pid" || bad=1; done
[[ $bad == 0 ]]

echo 'reads behind their checks'
