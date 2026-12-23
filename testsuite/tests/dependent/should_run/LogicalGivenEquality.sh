#!/usr/bin/env bash
# A logical proof can use an equality that a match brings into scope. It cannot use
# an equality from a constraint.
# See Note [Evidence for a logical equality argument] in GHC.Tc.Gen.App.
set -euo pipefail

ghc=$1
libdir=$2
root=$PWD
flags=(-B"$libdir" -v0 -fforce-recomp -package-env - -no-user-package-db
       -fdiagnostics-color=never)

# A rejection must be a source error. A Core Lint failure is a compiler bug.
reject() {
    local name=$1 code=$2 status=0
    {
        printf '{-# LANGUAGE DependentTypes, GADTs, LogicalTypes, FlexibleContexts, UndecidableInstances #-}\n'
        printf 'module Reject where\nimport Data.Type.Equality ((:~:) (Refl))\n'
        printf 'import LogicalGivenEqualityProvider (reuse)\nimport Unsafe.Coerce\n'
        cat
    } > "$name.hs"
    "$ghc" "${flags[@]}" -"$opt" -c "$name.hs" > "$name.log" 2>&1 || status=$?
    if [[ $status != 1 ]] || ! grep -Fq "[$code]" "$name.log" || grep -Fq 'Core Lint errors' "$name.log"; then
        head -n 40 "$name.log" >&2
        printf 'Expected the source error %s for %s at %s, got exit %s\n' "$code" "$name" "$opt" "$status" >&2
        return 1
    fi
}

for opt in O0 O2; do
    mkdir "$opt"
    (
        cd "$opt"
        # The client reads the unfoldings of the matches, then only their types.
        for unfoldings in -fexpose-all-unfoldings -fomit-interface-pragmas; do
            mkdir "client$unfoldings"
            cp "$root"/LogicalGivenEquality{Provider,Matches,}.hs "client$unfoldings/"
            (
                cd "client$unfoldings"
                for module in LogicalGivenEquality{Provider,Matches}; do
                    "$ghc" "${flags[@]}" -dcore-lint -dstg-lint -"$opt" "$unfoldings" -c "$module.hs"
                    rm "$module.hs"
                done
                "$ghc" "${flags[@]}" -dcore-lint -dstg-lint -"$opt" -c LogicalGivenEquality.hs
                "$ghc" "${flags[@]}" LogicalGivenEquality{Provider,Matches,}.o -rtsopts -o main
                timeout 30 ./main +RTS -M1G -RTS
            )
        done
        cp "client-fomit-interface-pragmas"/*.hi .

        reject constraint GHC-89317 <<'HASKELL'
bad :: foreach (a %L :: Bool) -> (a ~ True) => a :~: True
bad a = reuse a Refl
HASKELL
        reject superclass GHC-89317 <<'HASKELL'
class (a ~ True) => IsTrue (a :: Bool)
bad :: foreach (a %L :: Bool) -> IsTrue a => a :~: True
bad a = reuse a Refl
HASKELL
        reject constructor-context GHC-89317 <<'HASKELL'
data IsTrue (a :: Bool) where
  IsTrue :: forall (a :: Bool). (a ~ True) => IsTrue a
bad :: foreach (a %L :: Bool) (q :: IsTrue a) -> a :~: True
bad a q = case q of IsTrue -> reuse a Refl
HASKELL
        # The solver uses the outer equality, which is the constraint.
        reject outer-constraint GHC-89317 <<'HASKELL'
bad :: foreach (a %L :: Bool) -> (a ~ True) => a :~: True -> a :~: True
bad a q = case q of Refl -> reuse a Refl
HASKELL
        # The equality of one alternative is not available in another.
        reject sibling GHC-83865 <<'HASKELL'
data Which (a :: Bool) where
  Yes :: Which True
  No :: forall (a :: Bool). Which a
bad :: foreach (a %L :: Bool) (q :: Which a) -> a :~: True
bad a q = case q of { Yes -> reuse a Refl; No -> reuse a Refl }
HASKELL
        reject after-match GHC-83865 <<'HASKELL'
bad :: foreach (a %L :: Bool) (q :: a :~: True) -> (Bool, a :~: True)
bad a q = (case q of Refl -> True, reuse a Refl)
HASKELL
        # A lazy pattern gives no equality, because nothing evaluates its value.
        reject lazy-pattern GHC-83865 <<'HASKELL'
bad :: foreach (a %L :: Bool) (q :: a :~: True) -> a :~: True
bad a ~Refl = reuse a Refl
HASKELL
        reject let-pattern GHC-83865 <<'HASKELL'
bad :: foreach (a %L :: Bool) (q :: a :~: True) -> a :~: True
bad a q = let Refl = q in reuse a Refl
HASKELL
        reject no-equality GHC-83865 <<'HASKELL'
bad :: foreach (a %L :: Bool) -> (a ~ False) => a :~: True
bad a = reuse a Refl
HASKELL

        # This constructor proves nothing.
        cat > Unsafe.hs <<'HASKELL'
{-# LANGUAGE DependentTypes, GADTs, LogicalTypes #-}
module Unsafe where
import Data.Type.Equality ((:~:) (Refl))
import LogicalGivenEqualityProvider (reuse)
import Unsafe.Coerce (UnsafeEquality (UnsafeRefl), unsafeEqualityProof)
bad :: foreach (a %L :: Bool) -> a :~: True
bad a = case unsafeEqualityProof :: UnsafeEquality a True of UnsafeRefl -> reuse a Refl
HASKELL
        if "$ghc" "${flags[@]}" -"$opt" -c Unsafe.hs > Unsafe.log 2>&1 ||
            ! grep -Fq '[GHC-89317]' Unsafe.log || grep -Fq 'Core Lint errors' Unsafe.log; then
            head -n 40 Unsafe.log >&2
            echo "An unsafe equality is not evidence, at $opt" >&2
            exit 1
        fi
    )
done
