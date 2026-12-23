#!/usr/bin/env bash
# The match on a total lemma gives the equality for a logical proof. GHC erases total proofs,
# but not before the last check of the logical proof.
# See Note [Judging logical evidence one time] in GHC.Core.Lint.
set -euo pipefail

ghc=$1
libdir=$2
flags=(-B"$libdir" -v0 -fforce-recomp -package-env - -no-user-package-db -fdiagnostics-color=never)
extensions='{-# LANGUAGE DataKinds, DependentTypes, GADTs, LogicalTypes, TypeOperators #-}'

fail() {
    echo "$opt ${totality:-plain}, $1: $2" >&2
    [[ $# == 2 ]] || head -n 30 "$3" >&2
    exit 1
}

# program NAME kept|erased: the module NAME has the function client. It must run, and the final
# code of client must not call the lemma if GHC erases total proofs.
program() {
    local name=$1 out
    sed "s/MODULE/$name/" > "$name.hs"
    printf '%s\n' "$extensions" 'module Main (main) where' 'import Data.Type.Equality' 'import One' \
        "import $name (client)" 'main :: IO ()' 'main = print (client It Refl 5)' > "Main$name.hs"
    mkdir -p "dump-$name"
    # This compile has no -dcore-lint, so it shows what a user sees.
    "$ghc" -"$opt" $totality "${flags[@]}" -ddump-stg-final -ddump-to-file -dsuppress-all -dsuppress-uniques \
        -dumpdir "dump-$name/" -c "$name.hs" > "$name.log" 2>&1 || fail "$name" 'does not compile' "$name.log"
    "$ghc" -"$opt" $totality "${flags[@]}" -dcore-lint -c "$name.hs" > "$name.lint" 2>&1 ||
        fail "$name" 'does not pass Core Lint' "$name.lint"
    # This compiles the lemma again. Keep its verdict, because the next program needs it.
    "$ghc" -"$opt" $totality "${flags[@]}" --make "Main$name.hs" -o "run-$name" > "$name.link" 2>&1 ||
        fail "$name" 'does not link' "$name.link"
    out=$(timeout 30 "./run-$name") || fail "$name" 'does not run'
    [[ $out == 6 ]] || fail "$name" "prints $out"
    if [[ $opt != O0 ]]; then
        find "dump-$name" -name '*.dump-stg-final' -exec cat {} + > "$name.stg"
        awk '/^\$?w?client/ { on = 1 } /^$/ { on = 0 } on' "$name.stg" > "$name.client"
        [[ -s $name.client ]] || fail "$name" 'has no code for client' "$name.stg"
        if grep -qw "$2" "$name.client"; then fail "$name" "still calls $2" "$name.client"; fi
    fi
}

for opt in O0 O1 O2; do for totality in '' -fwrite-totality; do
    dir=$opt${totality:+-totality}
    mkdir "$dir"
    cd "$dir"
    cat > One.hs <<'HASKELL'
{-# LANGUAGE DataKinds, DependentTypes, GADTs, Logical, TypeOperators #-}
module One where
import Data.Type.Equality
data One = It
reuse :: foreach (a %L :: One) -> (a :~: It) %L -> a :~: It
reuse _ Refl = Refl
same :: foreach (a %L :: One) (b %L :: One) -> (a :~: b) %L -> a :~: b
same _ _ eq = eq
HASKELL
    { echo "$extensions"; cat <<'HASKELL'; } > Lemma.hs
module Lemma where
import Data.Type.Equality
import One
{-# TOTAL only #-}
only :: foreach (u :: One) -> u :~: It
only It = Refl
{-# NOINLINE only #-}
HASKELL
    # GHC inlines this function after it has erased proofs for the first time.
    { echo "$extensions"; cat <<'HASKELL'; } > Wrap.hs
module Wrap where
import Data.Type.Equality
import One
wrap :: foreach (a %L :: One) (q :: a :~: It) -> Int -> Int
wrap a q i = case q of Refl -> case reuse a Refl of Refl -> i + 1
{-# INLINE [0] wrap #-}
type Client = foreach (a %L :: One) (z :: a :~: a) -> Int -> Int
HASKELL
    for module in One Lemma Wrap; do
        "$ghc" -"$opt" $totality "${flags[@]}" -c "$module.hs"
    done

    lemma='{-# TOTAL only #-}
only :: foreach (u :: One) -> u :~: It
only It = Refl
{-# NOINLINE only #-}'
    head="$extensions
module MODULE where
import Data.Type.Equality
import One
import Wrap"
    type='client :: foreach (a %L :: One) (z :: a :~: a) -> Int -> Int
{-# NOINLINE client #-}'
    program Same only <<< "$head
$lemma
$type
client a _z i = case only a of Refl -> case reuse a Refl of Refl -> i + 1"
    # The interface has the verdict of a function with a TOTAL pragma, also without -fwrite-totality.
    program Imported only <<< "$head
import Lemma
$type
client a _z i = case only a of Refl -> case reuse a Refl of Refl -> i + 1"
    program Match only <<< "$head
$lemma
$type
client a _z i = case only a of Refl -> wrap a Refl i"
    program Argument only <<< "$head
$lemma
$type
client a _z i = wrap a (only a) i"
    program Shared only <<< "$head
$lemma
$type
client a _z i = let { p :: a :~: It; p = only a } in wrap a p i"
    program Branch only <<< "$head
$lemma
$type
client a _z i = case only a of Refl -> if i > 3 then wrap a Refl i else i"
    program OwnType single <<< "$head
data IsIt (u :: One) where IsIt :: IsIt It
{-# TOTAL single #-}
single :: foreach (u :: One) -> IsIt u
single It = IsIt
{-# NOINLINE single #-}
$type
client a _z i = case single a of IsIt -> case reuse a Refl of Refl -> i + 1"
    # The client has no logical extension. Its type comes from a synonym.
    program Synonym only <<HASKELL
{-# LANGUAGE DataKinds, GADTs #-}
module MODULE where
import Data.Type.Equality
import Lemma
import One
import Wrap
client :: Client
{-# NOINLINE client #-}
client a _z i = wrap a (only a) i
HASKELL
    # The equality of the lemma is at W, which is no enumeration. The variable f carries it to One:
    # a = f u = f v = b.
    # Worker/wrapper would pass the equality of p alone, which is another error. So turn it off.
    program Carried onlyW <<< "{-# OPTIONS_GHC -fno-worker-wrapper #-}
$head
data W = MkW One
data Same (f :: W -> One) (u :: W) (b :: One) where Same :: Same f u (f u)
{-# TOTAL onlyW #-}
onlyW :: foreach (u :: W) (v :: W) -> u :~: v
onlyW (MkW It) (MkW It) = Refl
{-# NOINLINE onlyW #-}
clientCarried :: forall (f :: W -> One). foreach (a %L :: One) (b %L :: One) (u :: W) (v :: W) (p :: Same f u a) (q :: Same f v b) -> Int -> Int
{-# NOINLINE clientCarried #-}
clientCarried a b u v p q i = case p of Same -> case q of Same -> case onlyW u v of Refl -> case same a b Refl of Refl -> i + 1
$type
client a _z i = i + 1"
    # Control: no logical proof uses the equality.
    program Unused only <<< "$head
$lemma
$type
client a _z i = case only a of Refl -> i + 1"
    # A cast uses the result of the erased call of turn. The cast is right only behind the match on same.
    # So the coercion of the erased proof must name the equation of this match. No operation here is unsafe.
    # See Note [Conditions of an erased proof] in GHC.Core.Opt.Pipeline.
    cat > CastLib.hs <<'HASKELL'
{-# LANGUAGE EmptyCase, DataKinds, DependentTypes, GADTs, LogicalTypes, MagicHash, TypeFamilies, TypeOperators, UnboxedTuples #-}
module CastLib where
import Data.Kind (Type)
import Data.Type.Equality
import GHC.Exts
-- No operation in this module is unsafe.
data Box = Box (Array# Int)
data Number = Number Int#
type family F (b :: Bool) :: Type where { F True = Box; F False = Number }
box :: () -> F True
box _ = case runRW# (\s0 -> case newArray# 7# 1 s0 of (# s1, m #) -> unsafeFreezeArray# m s1) of (# _, a #) -> Box a
{-# NOINLINE box #-}
number :: () -> F False
number _ = Number 5#
{-# NOINLINE number #-}
-- GHC erases a call of this logical declaration. Its result is true only if its premise is.
turn :: %L foreach (b %L :: Bool) -> (b :~: True) %L -> True :~: b
turn True  _  = Refl
turn False eq = case eq of {}
size :: forall (b :: Bool). (True :~: b) -> F b -> Int
size q x = case q of Refl -> case x of Box a -> I# (sizeofArray# a)
{-# INLINE size #-}
HASKELL
    cat > ErasedCast.hs <<'HASKELL'
{-# LANGUAGE BangPatterns, DataKinds, DependentTypes, GADTs, LogicalTypes, TypeOperators #-}
module Main (main) where
import Data.Type.Equality
import CastLib
import System.Environment
-- The cast of x uses the equation from turn, and that one is true only behind the match on same. If the cast forgets this
-- condition, GHC reads the length of an array from a number.
same :: forall (b :: Bool). Maybe (b :~: True) -> Int -> b :~: True
same (Just r) _ = r
same Nothing  m = if m > 1000000 then same Nothing (m - 1) else errorWithoutStackTrace "THE PROOF IS FALSE"
{-# NOINLINE same #-}
step :: Int -> Int -> Int -> (Bool, Int)
step !m !a !b = (m == 0, if a > 100 then b - a else a + b)
{-# NOINLINE step #-}
sumUp :: foreach (b %L :: Bool) -> Maybe (b :~: True) -> F b -> Int -> Int
sumUp b q !x n = go n 0 where
  go :: Int -> Int -> Int
  go m acc = case same q m of
    Refl -> case step m acc (size (turn b Refl) x) of (stop, next) -> if stop then next else go (m - 1) next
{-# NOINLINE sumUp #-}
main :: IO ()
main = do { as <- getArgs; print (case as of { [] -> sumUp False Nothing (number ()) 3; _ -> sumUp True (Just Refl) (box ()) 3 }) }
HASKELL
    "$ghc" -"$opt" $totality "${flags[@]}" -dcore-lint -ddump-simpl -dsuppress-uniques -ddump-to-file -outputdir cast.out \
        --make ErasedCast.hs -o cast.run > ErasedCast.log 2>&1 || fail ErasedCast 'does not compile' ErasedCast.log
    (ulimit -c 0; timeout 30 ./cast.run) > ErasedCast.txt 2>&1 || true
    grep -q 'THE PROOF IS FALSE' ErasedCast.txt || fail ErasedCast 'the cast runs before its proof fails' ErasedCast.txt
    [[ $(timeout 30 ./cast.run x 2>&1) == 28 ]] || fail ErasedCast 'the true proof gives another number'
    if [[ $opt != O0 ]]; then
        find . -name 'ErasedCast*.dump-simpl' -exec cat {} + > ErasedCast.core
        grep -qF '[erase-total-proof])[co' ErasedCast.core || fail ErasedCast 'the erased proof has lost its condition' ErasedCast.core
    fi
    cd ..
done; done
echo "logical proofs from total lemmas"
