#!/usr/bin/env bash
# GHC judges logical evidence one time, on the Core directly after the desugarer.
# See Note [Judging logical evidence one time] in GHC.Core.Lint.
# - correct: the optimiser moves the match that gave the evidence. The program must still compile.
# - looping: the evidence comes from a proof that never ends. The program must never go on.
# - rule: a rule for an imported function has false evidence. GHC must refuse the module.
set -uo pipefail

ghc=$1
libdir=$2
flags=(-B"$libdir" -v0 -fforce-recomp -package-env - -no-user-package-db -fdiagnostics-color=never)
extensions='{-# LANGUAGE DataKinds, DependentTypes, FlexibleContexts, FlexibleInstances, GADTs, LogicalTypes, MultiParamTypeClasses, TypeOperators, UndecidableInstances, UndecidableSuperClasses #-}'

fail() {
    echo "$opt, $name: $1" >&2
    [[ $# == 1 ]] || head -n 30 "$2" >&2
    bad=1
}

build() { # With Core Lint and without it. The second one is what a user sees.
    "$ghc" -"$opt" "${flags[@]}" -dcore-lint --make "$name.hs" -main-is "$name" -outputdir "$name.lint" -o "$name.run" > "$name.log" 2>&1 &&
        "$ghc" -"$opt" "${flags[@]}" --make "$name.hs" -main-is "$name" -outputdir "$name.out" -o "$name.run" > "$name.log" 2>&1
}

correct() { # NAME RESULT
    name=$1
    local out
    build || { fail 'a correct program does not compile' "$name.log"; return; }
    out=$(timeout 30 "./$name.run" 2>&1)
    [[ $out == "$2" ]] || fail "the program prints $out, and not $2"
}

looping() { # NAME
    name=$1
    local out
    build || { fail 'the program does not compile' "$name.log"; return; }
    out=$(timeout 10 "./$name.run" 2>&1)
    [[ $out != *REACHED* ]] || fail 'the program goes on with a false proof'
}

level() {
    opt=$1
    bad=0
    mkdir "$opt" && cd "$opt" || exit 1
    cat > Reuse.hs <<'HASKELL'
{-# LANGUAGE DataKinds, DependentTypes, GADTs, Logical, TypeOperators #-}
module Reuse where
import Data.Type.Equality
reuse :: foreach (a %L :: Bool) -> (a :~: True) %L -> a :~: True
reuse _ Refl = Refl
HASKELL
    { echo "$extensions"; cat <<'HASKELL'; } > Run.hs
module Run where
import Data.Type.Equality
import Reuse
direct :: foreach (a %L :: Bool) (q :: a :~: True) -> Int -> Int
direct a q i = case q of Refl -> case reuse a Refl of Refl -> i + 1
{-# NOINLINE direct #-}
-- Nothing looks at the result of the proof in the second branch.
quiet :: foreach (a %L :: Bool) (q :: a :~: True) -> Int -> Int
quiet a q i = case q of Refl -> let r = reuse a Refl in if i > 100 then (case r of Refl -> 7) else i + 1
{-# NOINLINE quiet #-}
-- A client can inline this one.
open :: foreach (a %L :: Bool) (q :: a :~: True) -> Int -> Int
open a q i = case q of Refl -> case reuse a Refl of Refl -> i + 1
{-# INLINE open #-}
HASKELL
    { echo "$extensions"; cat <<'HASKELL'; } > Matched.hs
module Matched where
import Data.Type.Equality
import Reuse
import Run
data Box (a :: Bool) = Box !(a :~: True) !Int
nested :: foreach (a %L :: Bool) (b :: Box a) -> Int
nested a b = case b of Box q i -> case q of Refl -> case reuse a Refl of Refl -> i * 10 + i
{-# NOINLINE nested #-}
loop :: foreach (a %L :: Bool) (q :: a :~: True) -> Int -> Int -> Int
loop a q n i = go n i where
  go :: Int -> Int -> Int
  go 0 acc = case q of Refl -> case reuse a Refl of Refl -> acc
  go m acc = if acc > 100 then (case q of Refl -> case reuse a Refl of Refl -> m) else go (m - 1) (acc + m)
{-# NOINLINE loop #-}
list :: foreach (a %L :: Bool) (q :: a :~: True) -> [Int] -> [Int]
list a q xs = case q of
  Refl -> let each :: [Int] -> [Int]
              each [] = []
              each (y : ys) = case reuse a Refl of Refl -> (y * 3) : each ys
          in each xs
{-# NOINLINE list #-}
main :: IO ()
main = print (direct True Refl 5, quiet True Refl 5, nested True (Box Refl 4), loop True Refl 3 2, list True Refl [1, 2])
HASKELL
    # The client has no logical extension. It gets the evidence from an unfolding.
    cat > Client.hs <<'HASKELL'
{-# LANGUAGE DataKinds, GADTs #-}
module Client where
import Data.Type.Equality
import Run
client :: (True :~: True) -> Int -> Int
client q i = open True q i
{-# NOINLINE client #-}
main :: IO ()
main = print (client Refl 5)
HASKELL
    local program
    for program in Direct Quiet; do
        local function=${program,}
        { echo "$extensions"; cat <<HASKELL; } > "Loop$program.hs"
module Loop$program where
import Data.Type.Equality
import Run
class (a ~ True) => T (a :: Bool) where { one, two :: (a :~: a) -> Int }
instance T a => T a where { one _ = 1; two _ = 2 }
use :: foreach (a %L :: Bool) -> T a => Int -> Int
use a i = $function a (proof a) i
{-# NOINLINE use #-}
proof :: foreach (a :: Bool) -> T a => a :~: True
proof _ = Refl
{-# NOINLINE proof #-}
main :: IO ()
main = do { print (use False 5); putStrLn "REACHED" }
HASKELL
    done
    cat > Plain.hs <<'HASKELL'
module Plain where
h :: Bool -> Bool
h b = b
{-# NOINLINE [0] h #-}
HASKELL
    { echo "$extensions"; cat <<'HASKELL'; } > Rule.hs
module Rule where
import Data.Type.Equality
import Plain
import Reuse
import Unsafe.Coerce (UnsafeEquality (..), unsafeEqualityProof)
{-# RULES "false" forall b. h b = case unsafeEqualityProof :: UnsafeEquality 'False 'True of UnsafeRefl -> case reuse False Refl of e -> e `seq` not b #-}
HASKELL

    correct Matched '(6,6,44,8,[3,6])'
    correct Client 6
    looping LoopDirect
    looping LoopQuiet
    name=Rule
    if "$ghc" -"$opt" "${flags[@]}" -w --make Rule.hs -outputdir rule > rule.log 2>&1; then
        fail 'GHC accepts a rule with false evidence'
    elif ! grep -q 'Logical argument requires a finite constructor value' rule.log; then
        fail 'GHC refuses the rule for another reason' rule.log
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
