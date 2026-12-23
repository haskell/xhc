#!/usr/bin/env bash
# The extension Logical changes only the defaults: an unmarked value arrow and an unmarked declaration
# are logical. Each module here has all of its modes written out and uses LogicalTypes. The same module
# with Logical and without the modes %L must give the same errors and the same certificates.
# See Note [The mode of a declaration] in GHC.Tc.Utils.Monad.
set -uo pipefail

ghc=$1
libdir=$2
flags=(-B"$libdir" -v0 -fforce-recomp -package-env - -no-user-package-db -fdiagnostics-color=never -dcore-lint)
failed=0

fail() {
    echo "$opt, $1: $2" >&2
    [[ $# == 2 ]] || head -n 30 "$3" >&2
    failed=1
}

# compile DIRECTORY NAME: print the error codes and the messages, or the certificates of the module.
# A position, a line of the source, a mode and the line breaks differ between the two versions, so leave
# them out.
compile() {
    if "$ghc" -"$opt" "${flags[@]}" -i. -c "$1/$2.hs" > "$1/$2.log" 2>&1; then
        "$ghc" -B"$libdir" --show-iface "$1/$2.hi" |
            awk '/^  [^ ].* ::/ { name = $1 } /LogicalResult/ { sub(/^ */, ""); print name ": " $0 }'
    elif grep -q 'Core Lint errors\|panic' "$1/$2.log"; then
        echo 'INTERNAL ERROR'
    else
        sed -E 's/^[^ ]+\.hs:[0-9:()-]+: //; s/ %(GHC\.[A-Za-z.]*)?Logical//g; s/ %L//g' "$1/$2.log" | grep -vE '^ *[0-9]* *\||^$' | tr -s ' \n' ' '
    fi
}

# same EXPECTED NAME: the module on standard input has its modes written out. EXPECTED is ok or a code.
same() {
    local expected=$1 name=$2
    { printf '{-# LANGUAGE DependentTypes, EmptyCase, GADTs, LogicalData, LogicalTypes, RankNTypes, TypeOperators #-}\nmodule %s where\nimport Basis\nimport Data.Type.Equality\n' "$name"; cat; } > "marked/$name.hs"
    sed -E 's/LogicalData, LogicalTypes/Logical/; s/ %L//g' "marked/$name.hs" > "default/$name.hs"
    compile marked "$name" > "marked/$name.txt"
    compile default "$name" > "default/$name.txt"
    case $expected in
        ok) grep -q 'declared premises' "marked/$name.txt" || fail "$name" 'the marked module has no certificate' "marked/$name.log" ;;
        *)  grep -Fq "[$expected]" "marked/$name.txt" || fail "$name" "the marked module does not give $expected" "marked/$name.log" ;;
    esac
    cmp -s "marked/$name.txt" "default/$name.txt" || {
        diff "marked/$name.txt" "default/$name.txt" > "$name.diff"
        fail "$name" 'the two versions differ (< with modes, > with Logical)' "$name.diff"
    }
}

level() {
    mkdir marked default
    cat > Basis.hs <<'HASKELL'
{-# LANGUAGE DependentTypes, GADTs, LogicalTypes #-}
module Basis where
data Nat = Zero | Succ Nat
data Lt (k :: Nat) (n :: Nat) where
  LtZero :: forall (n :: Nat). Lt Zero (Succ n)
  LtSucc :: forall (k :: Nat) (n :: Nat). Lt k n -> Lt (Succ k) (Succ n)
HASKELL
    "$ghc" -"$opt" "${flags[@]}" -c Basis.hs > Basis.log 2>&1 || { fail Basis 'does not compile' Basis.log; return 1; }

    # Each form of a logical declaration.
    same ok Forms <<'HASKELL'
one :: %L Nat
one = Succ Zero
next :: %L Nat %L -> Nat
next n = Succ n
self :: %L foreach (b %L :: Bool) -> b :~: b
self True = Refl
self False = Refl
reuse :: %L foreach (b %L :: Bool) -> (b :~: True) %L -> b :~: True
reuse _ eq = eq
ltSelf :: %L foreach (k %L :: Nat) -> Lt k (Succ k)
ltSelf Zero = LtZero
ltSelf (Succ j) = LtSucc (ltSelf j)
flip :: %L foreach (b %L :: Bool) -> (b :~: True) %L -> True :~: b
flip True _ = Refl
flip False eq = case eq of {}
HASKELL
    # Other declarations have no mode. An ordinary function has the mode %P.
    same ok Others <<'HASKELL'
type Pair a = (a, a)
class Size a where { size :: a %P -> Int; size _ = 1 }
instance Size Bool where size _ = 2
data Tag = Tag Int
newtype Wrap a = Wrap a
instance Show Tag where show (Tag i) = show i
both :: %P a %P -> Pair a
both x = (x, x)
partial :: %P Bool %P -> Bool
partial True = undefined
partial False = False
next :: %L Nat %L -> Nat
next n = Succ n
HASKELL
    # A programmatic parameter of a logical declaration supplies no evidence.
    same ok Ignored <<'HASKELL'
first :: %L Bool %L -> Bool %P -> Bool
first b _ = b
HASKELL

    same GHC-77138 Undefined <<'HASKELL'
bad :: %L Bool %L -> Bool
bad b = undefined
HASKELL
    same GHC-77138 Incomplete <<'HASKELL'
bad :: %L Bool %L -> Bool
bad b = case b of True -> True
HASKELL
    same GHC-77138 Loops <<'HASKELL'
bad :: %L foreach (k %L :: Nat) -> Lt k (Succ k)
bad k = bad k
HASKELL
    same GHC-77138 Programmatic <<'HASKELL'
bad :: %L Bool %L -> Bool %P -> Bool
bad b c = c
HASKELL
    # A rewrite rule can change the result of the function that the definition calls.
    same GHC-77138 Rule <<'HASKELL'
other :: %P Bool %L -> Bool
other b = b
{-# NOINLINE other #-}
{-# RULES "other" other True = False #-}
bad :: %L Bool %L -> Bool
bad b = other b
HASKELL
    same GHC-87422 Quantified <<'HASKELL'
bad :: %L forall (a :: Nat). Lt a (Succ a) %L -> Bool
bad _ = True
HASKELL
    same GHC-89317 Function <<'HASKELL'
bad :: %L (Bool %L -> Bool) %L -> Bool
bad f = True
HASKELL

    # The message names the mark that a definition needs.
    same GHC-77138 Unmarked <<'HASKELL'
helper :: %P Bool %L -> Bool
helper b = b
good :: %L Bool %L -> Bool
good b = b
bad :: %L Bool %L -> Bool
bad b = helper b
HASKELL
    grep -Fq 'helper :: %L ..' marked/Unmarked.log || fail Unmarked 'the message does not name the mark' marked/Unmarked.log

    # One module can have a lemma, ordinary functions and a loop that uses the lemma.
    cat > Mixed.hs <<'HASKELL'
{-# LANGUAGE DependentTypes, GADTs, LogicalTypes, MagicHash, TypeOperators, UnboxedTuples #-}
module Main (main) where
import Data.Type.Equality
import GHC.Exts
data Mode = Open | Closed
data File (m :: Mode) = File (Array# Int)
keep :: %L foreach (m %L :: Mode) -> (m :~: Open) %L -> m :~: Open
keep _ eq = eq
open :: Int -> File m
open (I# n) = case runRW# (\s0 -> case newArray# n 7 s0 of (# s1, a #) -> unsafeFreezeArray# a s1) of (# _, a #) -> File a
{-# NOINLINE open #-}
total :: foreach (m %L :: Mode) (eq :: m :~: Open) -> File m -> Int -> Int -> Int
total m eq f@(File a) i@(I# at) acc
  | i < 0 = acc
  | otherwise = case eq of
      Refl -> case keep m Refl of
        q@Refl -> case indexArray# (requires# (Refl :: m :~: Open) a) at of (# x #) -> total m q f (i - 1) (acc + x)
main :: IO ()
main = print (total Open Refl (open 3) 2 0)
HASKELL
    if "$ghc" -"$opt" "${flags[@]}" --make Mixed.hs -outputdir mixed -o mixed.run > Mixed.log 2>&1; then
        [[ $(timeout 30 ./mixed.run 2>&1) == 21 ]] || fail Mixed 'the program prints another number'
    else
        fail Mixed 'does not compile' Mixed.log
    fi

    # Where a mode is an error.
    local row text
    while IFS='|' read -r row text; do
        printf '%b' "$text" > "Bad$row.hs"
        "$ghc" -"$opt" "${flags[@]}" -c "Bad$row.hs" > "Bad$row.log" 2>&1 && fail "Bad$row" 'GHC accepts this mode'
        grep -Fq '[GHC-66594]' "Bad$row.log" || fail "Bad$row" 'expected GHC-66594' "Bad$row.log"
    done <<'ROWS'
Extension|{-# LANGUAGE Modifiers #-}\nmodule BadExtension where\nf :: %L Bool\nf = True\n
Local|{-# LANGUAGE LogicalTypes #-}\nmodule BadLocal where\ng :: Bool\ng = let { f :: %L Bool; f = True } in f\n
Twice|{-# LANGUAGE LogicalTypes #-}\nmodule BadTwice where\nf :: %L %L Bool\nf = True\n
Conflict|{-# LANGUAGE LogicalTypes #-}\nmodule BadConflict where\nf :: %L Bool\nf = True\n{-# PROGRAMMATIC f #-}\n
ROWS
    # A module with plugins, deferred errors or staging cannot have a logical declaration.
    printf '{-# LANGUAGE LogicalTypes, TemplateHaskell #-}\nmodule Staged where\nf :: %%L Bool\nf = True\n' > Staged.hs
    "$ghc" -"$opt" "${flags[@]}" -c Staged.hs > Staged.log 2>&1
    grep -Fq '[GHC-87422]' Staged.log || fail Staged 'expected GHC-87422' Staged.log
    return $failed
}

# The levels do not depend on each other, so run them at the same time.
pids=()
for opt in O0 O2; do
    mkdir "$opt"
    (cd "$opt" && level) &
    pids+=($!)
done
for pid in "${pids[@]}"; do wait "$pid" || failed=1; done
[[ $failed == 0 ]] && echo 'the modes of declarations'
