#!/usr/bin/env bash
# A proof must cost nothing at run time. Compile each program with its proof, and compile it again
# without the proof. The final code of the loop must be the same, up to the names of variables and
# up to arguments without a size.
# In a program, {-P-}..{-Q-} marks each part that belongs to the proof.
# Usage: LogicalFinalCode.sh GHC LIBDIR PROGRAM..
set -euo pipefail

ghc=$1
libdir=$2
shift 2
flags=(-B"$libdir" -v0 -fforce-recomp -package-env - -no-user-package-db -fdiagnostics-color=never)

fail() {
    echo "$opt, $name: $1" >&2
    [[ $# == 1 ]] || head -n 60 "$2" >&2
    exit 1
}

# Print the final code of the worker of loop. The wrapper always has a parameter for the proof,
# because the type of loop has one. Number the variables in the order of their first use.
# An argument without a size has no machine code, so leave it out. STG prints the parameter as the
# variable void#, which can have a suffix, and the operand as coercionToken#.
worker_code() {
    awk '/^\$wloop / { on = 1 } /^$/ { on = 0 } on' "$1" | sed -E 's/\bvoid(_[0-9A-Za-z]+)? ?//g; s/ coercionToken#//g' | awk '{
        out = ""
        while (match($0, /[a-z_$][A-Za-z0-9_$\047.]*#*/)) {
            word = substr($0, RSTART, RLENGTH)
            if (word !~ /#$/ && word !~ /^(let|case|of|in|letrec|join|joinrec|__DEFAULT)$/) {
                if (!(word in number)) number[word] = ++count
                word = "v" number[word]
            }
            out = out substr($0, 1, RSTART - 1) word
            $0 = substr($0, RSTART + RLENGTH)
        }
        print out $0
    }' | tr -s ' \n' ' '
}

# Compile one version of a program and run it.
version() {
    local dir=$name-$1 out
    mkdir "$dir"
    cp *.hs "$dir/"
    cd "$dir"
    [[ $1 == proof ]] || sed -i -E 's/\{-P-\}([^{]|\{[^-])*\{-Q-\}//g' ./*.hs
    "$ghc" -"$opt" "${flags[@]}" -dcore-lint -ddump-stg-final -ddump-to-file -dsuppress-all \
        --make "$name.hs" -main-is "$name" -o run > log 2>&1 || fail "the version with $1 does not compile" log
    out=$(timeout 30 ./run 2>&1) || fail "the version with $1 does not run"
    [[ $out == "$expected" ]] || fail "the version with $1 prints $out"
    worker_code "$name.dump-stg-final" > code
    [[ -s code ]] || fail 'loop has no worker' "$name.dump-stg-final"
    cd ..
}

write_programs() {
    cat > Window.hs <<'HASKELL'
{-# LANGUAGE DependentTypes, GADTs, LogicalTypes, MagicHash, UnboxedTuples #-}
module Window where
import GHC.Exts
data Nat = Zero | Succ Nat
data Below (k :: Nat) (n :: Nat) where
  Here :: forall (n :: Nat). Below Zero (Succ n)
  Next :: forall (k :: Nat) (n :: Nat). Below k n -> Below (Succ k) (Succ n)
-- A window on an array, with the index of its first element.
data Window (k :: Nat) (n :: Nat) = UnsafeWindow (Array# Double) Int#
current :: forall k n. {-P-}Below k n %L -> {-Q-}Window k n -> Double
current {-P-}p {-Q-}(UnsafeWindow a i) = case indexArray# {-P-}(requires# p {-Q-}a{-P-}){-Q-} i of (# x #) -> x
{-# INLINE current #-}
stay :: forall k n. {-P-}Below k n %L -> {-Q-}Window k n -> Double
stay {-P-}p {-Q-}(UnsafeWindow a i) = case indexArray# {-P-}(requires# p {-Q-}a{-P-}){-Q-} i of (# x #) -> x
{-# NOINLINE stay #-}
forward :: forall k n. Window k n -> Window (Succ k) (Succ n)
forward (UnsafeWindow a i) = UnsafeWindow a (i +# 1#)
start :: Window Zero (Succ Zero)
start = case runRW# (\s0 -> case newArray# 3# 2 s0 of (# s1, m #) -> unsafeFreezeArray# m s1) of (# _, a #) -> UnsafeWindow a 0#
{-# NOINLINE start #-}
HASKELL
    # The program makes a closed proof at each step.
    cat > Closed.hs <<'HASKELL'
{-# LANGUAGE DependentTypes, GADTs, LogicalTypes #-}
module Closed where
import Window
loop :: Window Zero (Succ Zero) -> Int -> Double -> Double
loop w steps acc = if steps == 0 then acc else loop w (steps - 1) (acc * current {-P-}Here {-Q-}w + stay {-P-}(Next Here) {-Q-}(forward w))
{-# NOINLINE loop #-}
main :: IO ()
main = print (loop start 2 1)
HASKELL
    # The loop gets a proof and gives it to each step.
    cat > Given.hs <<'HASKELL'
{-# LANGUAGE DependentTypes, GADTs, LogicalTypes #-}
module Given where
import Window
loop :: forall k n. {-P-}Below k n %L -> {-Q-}Window k n -> Int -> Double -> Double
loop {-P-}p {-Q-}w steps acc = if steps == 0 then acc else loop {-P-}p {-Q-}w (steps - 1) (acc * current {-P-}p {-Q-}w + 2)
{-# NOINLINE loop #-}
main :: IO ()
main = print (loop {-P-}Here {-Q-}start 2 1)
HASKELL
    # The loop makes the proof of the next step from the proof of this step.
    cat > Carry.hs <<'HASKELL'
{-# LANGUAGE DependentTypes, GADTs, LogicalTypes #-}
module Carry where
import Window
loop :: forall k n. {-P-}Below k n %L -> {-Q-}Window k n -> Int -> Double -> Double
loop {-P-}p {-Q-}w steps acc = if steps == 0 then acc else loop {-P-}(Next p) {-Q-}(forward w) (steps - 1) (acc * current {-P-}p {-Q-}w + 2)
{-# NOINLINE loop #-}
main :: IO ()
main = print (loop {-P-}Here {-Q-}start 2 1)
HASKELL
    # The loop goes down. The match on the number gives the equality that the proof needs.
    # The call of at gets the number k itself. With SSucc j, the proof would fix the index to k, and the
    # new constructor would need a cast. SpecConstr does not specialise a call with such a cast, with or
    # without a proof.
    cat > Down.hs <<'HASKELL'
{-# LANGUAGE DependentTypes, GADTs, LogicalTypes #-}
module Down where
import Window
data SNat (k :: Nat) where { SZero :: SNat Zero; SSucc :: forall (k :: Nat). SNat k -> SNat (Succ k) }
data Under (k :: Nat) (n :: Nat) where
  Top   :: forall (k :: Nat). Under k (Succ k)
  Lower :: forall (k :: Nat) (n :: Nat). Under (Succ k) n -> Under k n
at :: forall k n. {-P-}Under k n %L -> {-Q-}SNat k -> Window Zero n -> Int
at {-P-}_p {-Q-}k _w = size k
size :: SNat k -> Int
size SZero = 0
size (SSucc k) = 1 + size k
loop :: forall k n. {-P-}Under k n %L -> {-Q-}SNat k -> Window Zero n -> Int -> Int
loop {-P-}_p {-Q-}SZero _ acc = acc
loop {-P-}p {-Q-}k@(SSucc j) w acc = loop {-P-}(Lower p) {-Q-}j w (acc + at {-P-}p {-Q-}k w)
{-# NOINLINE loop #-}
main :: IO ()
main = print (loop {-P-}Top {-Q-}SZero start 5)
HASKELL
    cat > Reuse.hs <<'HASKELL'
{-# LANGUAGE DataKinds, DependentTypes, GADTs, Logical, TypeOperators #-}
module Reuse where
import Data.Type.Equality
data One = It
reuse :: foreach (a %L :: One) -> (a :~: It) %L -> a :~: It
reuse _ eq = eq
HASKELL
    # A total lemma goes through a number. Nothing else needs this number.
    cat > Lemma.hs <<'HASKELL'
{-# LANGUAGE DataKinds, DependentTypes, GADTs, LogicalTypes, TypeOperators #-}
module Lemma where
import Data.Type.Equality
import Reuse
data Nat = Zero | Succ Nat
{-# TOTAL walk #-}
walk :: foreach (u :: One) (d :: Nat) -> u :~: It
walk It Zero = Refl
walk It (Succ d) = walk It d
{-# NOINLINE walk #-}
loop :: {-P-}foreach (a %L :: One) (d :: Nat) (z :: a :~: a) -> {-Q-}Int -> Int -> Int
loop {-P-}a d z {-Q-}i acc = if i > 9 then acc else {-P-}case walk a d of Refl -> case reuse a Refl of Refl -> {-Q-}loop {-P-}a (Succ d) z {-Q-}(i + 1) (acc * 2 + i)
{-# NOINLINE loop #-}
main :: IO ()
main = print (loop {-P-}It Zero Refl {-Q-}8 1)
HASKELL
    # GHC compiles a module with a logical arrow in its mode for dependent code. Without this function,
    # the version without the proof would use another mode.
    local program
    for program in Closed Given Carry Down Lemma; do
        printf 'mode :: Bool %%L -> Bool\nmode b = b\n{-# NOINLINE mode #-}\n' >> $program.hs
    done
}

declare -A results=([Closed]=10.0 [Given]=10.0 [Carry]=10.0 [Down]=5 [Lemma]=29)

for opt in O1 O2; do
    mkdir $opt
    cd $opt
    write_programs
    for name in "$@"; do
        expected=${results[$name]}
        version proof
        version 'no-proof'
        cmp -s "$name-proof/code" "$name-no-proof/code" || {
            diff <(fold -w 100 "$name-proof/code") <(fold -w 100 "$name-no-proof/code") > difference || true
            fail 'the proof changes the final code' difference
        }
    done
    cd ..
done
