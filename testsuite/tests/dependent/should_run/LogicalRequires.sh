#!/usr/bin/env bash
# requires# p x is x, but GHC must not move its use out of the scope of the proof p.
# - behind: the read is behind a proof that fails. The error of the proof must come first.
# - reads: a proof without a condition must not keep the read in a loop.
# - refused: the first argument must be a proof that is in scope.
# - in a type: the proof depends on a match only through a type argument.
# - forgotten: nothing uses the proof, so GHC must warn.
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
{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes, GADTs, MagicHash, TypeOperators, UnboxedTuples #-}
module Lib where
import Data.Type.Equality
import GHC.Exts
import System.IO
import System.IO.Unsafe
data Arr = Arr (Array# Int)
new :: Int -> Arr
new (I# n) = case runRW# (\s0 -> case newArray# n 7 s0 of (# s1, m #) -> unsafeFreezeArray# m s1) of (# _, a #) -> Arr a
{-# NOINLINE new #-}
readIn, readOut :: forall (b :: Bool). (b ~ True) => Int -> Arr -> Int
readIn (I# i) (Arr a) = case indexArray# (requires# (Refl :: b :~: True) a) i of (# x #) -> x
{-# INLINE readIn #-}
readOut (I# i) (Arr a) = case indexArray# (requires# (Refl :: b :~: True) a) i of (# x #) -> x
{-# NOINLINE readOut #-}
-- This read reports when it runs.
raw :: Int# -> Int
raw i = unsafePerformIO (hPutStrLn stderr "READ" >> pure (I# i))
{-# NOINLINE raw #-}
traced :: forall (b :: Bool). (b ~ True) => Int -> Int
traced (I# i) = raw (requires# (Refl :: b :~: True) i)
{-# INLINE traced #-}
combine :: Int -> Int -> Int
combine a b = if a > 100 then b - a else a + b
{-# NOINLINE combine #-}
-- GHC erases calls of this total function. The result still depends on the argument.
{-# TOTAL turn #-}
turn :: forall (a :: Bool) (b :: Bool). (a :~: b) -> b :~: a
turn Refl = Refl
{-# NOINLINE turn #-}
readOut2 :: forall (b :: Bool). (b :~: True) -> Int -> Arr -> Int
readOut2 q i a = case q of Refl -> if i > 1000000000 then 0 else readIn @b i a
{-# NOINLINE readOut2 #-}
readTurned :: forall (b :: Bool). (True :~: b) -> Int -> Arr -> Int
readTurned q i a = case q of Refl -> readIn @b i a
{-# INLINE readTurned #-}
lemma :: forall (b :: Bool). Maybe (b :~: True) -> Int -> b :~: True
lemma (Just r) _ = r
lemma Nothing  m = if m > 1000000 then lemma Nothing (m - 1) else error "THE PROOF IS FALSE"
{-# NOINLINE lemma #-}
HASKELL
}

header='{-# LANGUAGE DataKinds, DependentTypes, GADTs, TypeOperators #-}'

behind() { # NAME, and the definition of sumUp on standard input
    name=$1
    { echo "$header"; printf '%s\n' "module $name where" 'import Data.Type.Equality' 'import Lib' \
        'sumUp :: forall (b :: Bool). Maybe (b :~: True) -> Int -> Arr -> Int -> Int' '{-# NOINLINE sumUp #-}'
      cat
      printf '%s\n' 'main :: IO ()' 'main = print (sumUp (Nothing :: Maybe (False :~: True)) 100000000 (new 3) 3)'; } > "$name.hs"
    "$ghc" -"$opt" "${flags[@]}" -fwrite-totality -dcore-lint --make "$name.hs" -main-is "$name" -outputdir "$name.out" -o "$name.run" > "$name.log" 2>&1 ||
        { fail 'does not compile' "$name.log"; return; }
    (ulimit -c 0; timeout 30 "./$name.run") > "$name.txt" 2>&1
    grep -q 'THE PROOF IS FALSE' "$name.txt" || fail 'the read runs before its proof fails' "$name.txt"
}

reads() { # NAME COUNT PROOF
    name=$1
    { echo "$header"; cat <<HASKELL; } > "$name.hs"
module $name where
import Data.Type.Equality
import Lib
data Nat = Zero | Succ Nat
le :: Nat -> Nat -> Bool
le Zero     _        = True
le (Succ _) Zero     = False
le (Succ a) (Succ b) = le a b
{-# TOTAL checked #-}
checked :: foreach (n :: Nat) -> le n n :~: True
checked Zero     = Refl
checked (Succ n) = checked n
{-# NOINLINE checked #-}
unchecked :: foreach (n :: Nat) -> Int -> le n n :~: True
unchecked n m = if m > 1000000 then unchecked n (m + 1) else checked n
{-# NOINLINE unchecked #-}
sumUp :: foreach (n :: Nat) -> Int -> Int -> Int
sumUp n i k = go k 0 where
  go :: Int -> Int -> Int
  go m acc = case $3 of Refl -> if m == 0 then acc + traced @(le n n) i else go (m - 1) (acc + traced @(le n n) i)
{-# NOINLINE sumUp #-}
main :: IO ()
main = print (sumUp (Succ Zero) 21 9)
HASKELL
    "$ghc" -"$opt" "${flags[@]}" --make "$name.hs" -main-is "$name" -outputdir "$name.out" -o "$name.run" > "$name.log" 2>&1 ||
        { fail 'does not compile' "$name.log"; return; }
    timeout 30 "./$name.run" > "$name.txt" 2> "$name.reads"
    [[ $(cat "$name.txt") == 210 ]] || fail 'the result is not 210' "$name.txt"
    local count
    count=$(grep -c READ "$name.reads")
    [[ $opt == O0 || $count == "$2" ]] || fail "the read runs $count times, and not $2"
}

refused() { # NAME TEXT, and the module on standard input
    name=$1
    { echo '{-# LANGUAGE DataKinds, DependentTypes, GADTs, LogicalTypes, MagicHash, TypeOperators #-}'; cat; } > "$name.hs"
    if "$ghc" -"$opt" "${flags[@]}" -c "$name.hs" > "$name.log" 2>&1; then
        fail 'GHC accepts this argument of requires#'
    elif grep -q 'Core Lint errors\|panic' "$name.log" || ! grep -qF "$2" "$name.log"; then
        fail "GHC does not give the source error $2" "$name.log"
    fi
}

level() {
    opt=$1
    bad=0
    mkdir "$opt" && cd "$opt" || exit 1
    write_library
    behind Inlined <<'HASKELL'
sumUp p i a n = go n 0 where
  go :: Int -> Int -> Int
  go m acc = case lemma p m of Refl -> if m == 0 then combine acc (readIn @b i a) else go (m - 1) (combine acc (readIn @b i a))
HASKELL
    behind Called <<'HASKELL'
sumUp p i a n = go n 0 where
  go :: Int -> Int -> Int
  go m acc = case lemma p m of Refl -> if m == 0 then acc + readOut @b i a else go (m - 1) (acc + readOut @b i a)
HASKELL
    # A local name for the proof. GHC must not lose the equality that its definition uses.
    behind Named <<'HASKELL'
sumUp p i a n = go n 0 where
  go :: Int -> Int -> Int
  go m acc = case lemma p m of
    Refl -> let { q :: b :~: True; q = Refl } in
            if m == 0 then combine acc (readOut2 q i a) else go (m - 1) (combine (readOut2 q i a) acc)
HASKELL
    # GHC erases the call of turn, but not the equality that its argument uses.
    behind Turned <<'HASKELL'
sumUp p i a n = go n 0 where
  go :: Int -> Int -> Int
  go m acc = case lemma p m of Refl -> if m == 0 then combine acc (readTurned (turn (Refl :: b :~: True)) i a) else go (m - 1) (combine acc (readTurned (turn (Refl :: b :~: True)) i a))
HASKELL
    # The other inputs of the read come from outside of the function that gets the evidence.
    local pragma
    for pragma in NOINLINE OPAQUE; do
        behind "Local$pragma" <<HASKELL
sumUp p i a n = go n 0 where
  one :: (b ~ True) => Int -> Int
  one acc = if acc > 1000 then one (acc - 1) else combine acc (readIn @b i a)
  {-# $pragma one #-}
  go :: Int -> Int -> Int
  go m acc = case lemma p m of Refl -> if m == 0 then one acc else go (m - 1) (one acc)
HASKELL
    done
    reads Checked 1 'checked n'
    reads Unchecked 10 'unchecked n m'

    refused Number 'requires#' <<'HASKELL'
module Number where
import GHC.Exts
f :: Int -> Int
f i = requires# (3 :: Int) i
HASKELL
    refused Undefined 'requires#' <<'HASKELL'
module Undefined where
import Data.Type.Equality
import GHC.Exts
f :: Int -> Int
f i = requires# (undefined :: False :~: True) i
HASKELL

    refused Partial 'requires#' <<'HASKELL'
module Partial where
import Data.Type.Equality
import GHC.Exts
f :: [Int] -> [Int]
f = map (requires# (Refl :: True :~: True))
HASKELL
    # A proof in an ordinary variable can fail, and nothing evaluates it here.
    refused Ordinary 'requires#' <<'HASKELL'
module Ordinary where
import Data.Type.Equality
import GHC.Exts
f :: (False :~: True) -> Int -> Int
f p i = requires# p i
HASKELL

    # The equation of the match is only in a type argument of the proof. The worker must keep requires#.
    name=InType
    cat > InType.hs <<'HASKELL'
{-# LANGUAGE DataKinds, DependentTypes, GADTs, LogicalTypes, MagicHash, RankNTypes, TypeFamilies, TypeOperators, UnboxedTuples #-}
module InType (mid) where
import Data.Kind (Type)
import Data.Type.Equality
import GHC.Exts
type family F (x :: Bool) :: Type where { F True = Bool; F False = () }
data Any1 (b :: Bool) where Any1 :: forall (b :: Bool). Any1 b
use :: forall (b :: Bool) a. Any1 b %L -> Proxy# b -> Array# a -> Int# -> a
use p _ a i = case indexArray# (requires# p a) i of (# x #) -> x
{-# INLINE use #-}
mid :: forall (x :: Bool) (b :: F x) a. (x :~: True) -> Proxy# b -> Array# a -> Int# -> a
mid q b a i = case q of Refl -> use Any1 b a i
{-# NOINLINE mid #-}
HASKELL
    if [[ $opt != O0 ]]; then
        "$ghc" -"$opt" "${flags[@]}" -dcore-lint -ddump-simpl -dsuppress-all -ddump-to-file -c InType.hs > InType.log 2>&1 || fail 'does not compile' InType.log
        awk '/^(\$w)?mid$/ { on = 1 } /^$/ { on = 0 } on' InType.dump-simpl > InType.mid
        grep -q 'requires#' InType.mid || fail 'GHC drops requires# although the proof depends on the match' InType.mid
    fi

    # The author of a library forgets requires#. The name _p must not hide that.
    name=Forgotten
    cat > Forgotten.hs <<'HASKELL'
{-# LANGUAGE DataKinds, DependentTypes, GADTs, LogicalTypes, MagicHash #-}
module Forgotten (forgotten, marked) where
import GHC.Exts
data Nat = Zero | Succ Nat
data Lt (k :: Nat) (n :: Nat) where
  LtZero :: forall (n :: Nat). Lt Zero (Succ n)
  LtSucc :: forall (k :: Nat) (n :: Nat). Lt k n -> Lt (Succ k) (Succ n)
forgotten, marked :: forall k n. Lt k n %L -> Int -> Array# Int -> Int
forgotten _p (I# i) a = case indexArray# a i of (# x #) -> x
marked p (I# i) a = case indexArray# (requires# p a) i of (# x #) -> x
HASKELL
    sed -i '1s/MagicHash/MagicHash, UnboxedTuples/' Forgotten.hs
    if "$ghc" -"$opt" "${flags[@]}" -v1 -c Forgotten.hs > Forgotten.log 2>&1; then
        [[ $(grep -c 'it protects nothing' Forgotten.log) == 1 ]] || fail 'GHC must warn one time' Forgotten.log
        grep -q 'forgotten\|_p' Forgotten.log || fail 'the warning does not name the function or the proof' Forgotten.log
    else
        fail 'does not compile' Forgotten.log
    fi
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
