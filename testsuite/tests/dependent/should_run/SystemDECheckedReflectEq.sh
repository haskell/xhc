#!/usr/bin/env bash
set -euo pipefail

ghc=$1
libdir=$2
scratch=$PWD
flags=(-B"$libdir" -v0 -fforce-recomp -package-env - -no-user-package-db
       -fdiagnostics-color=never)
lint_flags=(-dcore-lint -dstg-lint -fno-zap-coercions)
for opt in O0 O2; do
    here=$scratch/$opt
    mkdir -p "$here/provider" "$here/client" "$here/interfaces"
    cp SystemDECheckedReflectProvider.hs "$here/provider"
    cp SystemDECheckedReflectEq.hs "$here/client"
    (
        cd "$here/provider"
        "$ghc" "${flags[@]}" "${lint_flags[@]}" -"$opt" -ddump-stg-final \
            -hidir "$here/interfaces" -odir "$here/interfaces" -c SystemDECheckedReflectProvider.hs
    ) > "$here/provider-stg.log"
    if grep -E 'GHC\.TerminationMode\.reflectEq|GHC\.Internal\.Data\.Type\.Equality\.(sym|trans|apply|inner|outer)\b' "$here/provider-stg.log"; then
        exit 1
    fi
    (
        cd "$here/client"
        "$ghc" "${flags[@]}" "${lint_flags[@]}" -"$opt" -i"$here/interfaces" \
            -c SystemDECheckedReflectEq.hs
        "$ghc" "${flags[@]}" "$here/interfaces/SystemDECheckedReflectProvider.o" SystemDECheckedReflectEq.o -o control
        ./control
    )
done

mkdir diagnostics
cd diagnostics
header() {
    printf '{-# LANGUAGE %s, AllowAmbiguousTypes, DataKinds, GADTs, ScopedTypeVariables, TypeFamilies, TypeOperators #-}\nmodule Check where\n' "$1"
    printf 'import Data.Type.Equality ((:~:)(Refl))\nimport qualified SystemDECheckedReflectProvider as Mode\n'
    cat
}
reject() {
    local name=$1 message=$2 extensions=$3 status=0
    shift 3
    header "$extensions" > Check.hs
    "$ghc" "${flags[@]}" -i"$scratch/O0/interfaces" -fno-code "$@" -c Check.hs > "$name.log" 2>&1 || status=$?
    if [[ $status != 1 ]] || ! grep -Fq '[GHC-93017]' "$name.log" || ! grep -Fq "$message" "$name.log"; then
        cat "$name.log" >&2
        printf 'Unexpected result for %s (exit %s)\n' "$name" "$status" >&2
        return 1
    fi
}

header LogicalTypes > Check.hs <<'HASKELL'
good :: Bool
good = Mode.reflectEq (Refl :: Bool :~: Bool) True
HASKELL
"$ghc" "${flags[@]}" -i"$scratch/O0/interfaces" -fno-code -c Check.hs

reject off 'reflectEq requires LogicalTypes' DependentTypes <<'HASKELL'
bad :: Bool
bad = Mode.reflectEq (Refl :: Bool :~: Bool) True
HASKELL
grep -Fm1 '[GHC-93017]' off.log
reject partial 'Use reflectEq with exactly two arguments' 'DependentTypes, LogicalTypes' <<'HASKELL'
bad = Mode.reflectEq (Refl :: Bool :~: Bool)
HASKELL
reject bare 'Use reflectEq with exactly two arguments' 'DependentTypes, LogicalTypes' <<'HASKELL'
bad = Mode.reflectEq
HASKELL
reject boxed 'The first argument of reflectEq must be Refl' 'DependentTypes, LogicalTypes' <<'HASKELL'
bad :: (Bool :~: Bool) -> Bool
bad proof = Mode.reflectEq proof True
HASKELL
reject unused-partial-let 'The first argument of reflectEq must be Refl' 'DependentTypes, LogicalTypes' <<'HASKELL'
bad :: Bool
bad = Mode.reflectEq (let ignored = error "partial" in (Refl :: Bool :~: Bool)) True
HASKELL
reject recursive-let 'The first argument of reflectEq must be Refl' 'DependentTypes, LogicalTypes' <<'HASKELL'
bad :: Bool
bad = Mode.reflectEq (let self = self in self) True
HASKELL
reject let-captured-box 'The first argument of reflectEq must be Refl' 'DependentTypes, LogicalTypes' <<'HASKELL'
bad :: (Bool :~: Bool) -> Bool
bad external = Mode.reflectEq (let held = external in held) True
HASKELL
reject wrong 'reflectEq requires convertible endpoints' 'DependentTypes, LogicalTypes' <<'HASKELL'
bad :: Bool
bad = Mode.reflectEq (Refl :: Bool :~: Int) True
HASKELL
reject stuck 'reflectEq requires convertible endpoints' 'DependentTypes, LogicalTypes' <<'HASKELL'
bad :: forall n. Bool
bad = Mode.reflectEq (Refl :: Mode.Plus n 'Mode.Z :~: n) True
HASKELL
reject outer-given 'reflectEq requires convertible endpoints' 'DependentTypes, LogicalTypes' <<'HASKELL'
bad :: forall n. (Mode.Plus n 'Mode.Z ~ n) => Bool
bad = Mode.reflectEq (Refl :: Mode.Plus n 'Mode.Z :~: n) True
HASKELL
reject boxed-branch-given 'reflectEq requires convertible endpoints' 'DependentTypes, LogicalTypes' <<'HASKELL'
data Assumption (n :: Mode.Nat) where
  Assume :: (Mode.Plus n 'Mode.Z ~ n) => Assumption n

bad :: forall n. Assumption n -> Bool
bad Assume = Mode.reflectEq (Refl :: Mode.Plus n 'Mode.Z :~: n) True
HASKELL
reject representational-given 'reflectEq requires convertible endpoints' 'DependentTypes, LogicalTypes' <<'HASKELL'
import Data.Type.Coercion (Coercion(..))

newtype Wrapped = Wrapped Bool

bad :: Coercion Bool Wrapped -> Bool
bad Coercion = Mode.reflectEq (Refl :: Bool :~: Wrapped) True
HASKELL
reject typed-quote 'reflectEq requires the ordinary compilation stage' 'LogicalTypes, TemplateHaskellQuotes' <<'HASKELL'
import Language.Haskell.TH.Syntax (Code, Q)

bad :: Code Q Bool
bad = [|| Mode.reflectEq (Refl :: Bool :~: Bool) True ||]
HASKELL
reject deferred 'reflectEq requires immediate type errors' LogicalTypes -fdefer-type-errors <<'HASKELL'
bad :: Bool
bad = Mode.reflectEq (Refl :: Bool :~: Bool) True
HASKELL

reject wrong-middle 'reflectEq requires convertible endpoints' 'DependentTypes, LogicalTypes' <<'HASKELL'
import qualified Data.Type.Equality as E

bad = Mode.reflectEq (E.trans (Refl :: Bool :~: Bool) (Refl :: Int :~: Int)) True
HASKELL
reject boxed-sym 'The first argument of reflectEq must be Refl' 'DependentTypes, LogicalTypes' <<'HASKELL'
import qualified Data.Type.Equality as E

bad :: (Bool :~: Bool) -> Bool
bad p = Mode.reflectEq (E.sym p) True
HASKELL
reject shadowed-trans 'The first argument of reflectEq must be Refl' 'DependentTypes, LogicalTypes' <<'HASKELL'
trans :: x -> y -> Bool :~: Bool
trans _ _ = error "ordinary function"

bad = Mode.reflectEq (trans (Refl :: Bool :~: Bool) (Refl :: Bool :~: Bool)) True
HASKELL
reject apply-kind 'The first argument of reflectEq must be Refl' 'DependentTypes, LogicalTypes' <<'HASKELL'
import qualified Data.Type.Equality as E
bad = Mode.reflectEq (E.apply (Refl :: Maybe :~: Maybe) (Refl :: 'True :~: 'True)) True
HASKELL
reject apply-nonfunction 'The first argument of reflectEq must be Refl' 'DependentTypes, LogicalTypes' <<'HASKELL'
import qualified Data.Type.Equality as E
bad = Mode.reflectEq (E.apply (Refl :: Bool :~: Bool) (Refl :: Int :~: Int)) True
HASKELL
reject apply-unmatchable 'must relate matchable type functions' 'DependentTypes, LogicalTypes' <<'HASKELL'
import Data.Kind (Type)
import qualified Data.Type.Equality as E
import GHC.Matchability (U)
bad :: forall (f :: Type %U -> Type). Bool
bad = Mode.reflectEq (E.apply (Refl :: f :~: f) (Refl :: Int :~: Int)) True
HASKELL
reject inner-unmatchable 'both applications must have matchable heads' 'DependentTypes, LogicalTypes' <<'HASKELL'
import qualified Data.Type.Equality as E
import Data.Kind (Type)
import GHC.Matchability (U)
bad :: forall (f :: Type %U -> Type) (a :: Type). Bool
bad = Mode.reflectEq (E.inner (Refl :: f a :~: f a)) True
HASKELL
reject outer-nonapplication 'both applications must have matchable heads' 'DependentTypes, LogicalTypes' <<'HASKELL'
import qualified Data.Type.Equality as E
bad = Mode.reflectEq (E.outer (Refl :: Bool :~: Bool)) True
HASKELL
reject inner-boxed 'The first argument of reflectEq must be Refl' 'DependentTypes, LogicalTypes' <<'HASKELL'
import qualified Data.Type.Equality as E
bad :: (Maybe Int :~: Maybe Int) -> Bool
bad proof = Mode.reflectEq (E.inner proof) True
HASKELL
reject apply-boxed 'The first argument of reflectEq must be Refl' 'DependentTypes, LogicalTypes' <<'HASKELL'
import qualified Data.Type.Equality as E
bad :: (Int :~: Int) -> Bool
bad p = Mode.reflectEq (E.apply (Refl :: Maybe :~: Maybe) p) True
HASKELL
reject apply-shadow 'The first argument of reflectEq must be Refl' 'DependentTypes, LogicalTypes' <<'HASKELL'
apply :: x -> y -> Int :~: Int
apply _ _ = error "ordinary function"
bad = Mode.reflectEq (apply (Refl :: Maybe :~: Maybe) (Refl :: Int :~: Int)) True
HASKELL
reject retained-wrong-given 'reflectEq requires convertible endpoints' 'DependentTypes, LogicalTypes' <<'HASKELL'
import GHC.TerminationMode (L)
bad :: foreach (n %L :: Mode.Nat) -> (Mode.Plus n 'Mode.Z :~: n) -> Bool
bad n Refl = Mode.reflectEq (Refl :: Mode.Plus n ('Mode.S 'Mode.Z) :~: n) True
HASKELL
reject retained-programmatic 'reflectEq requires convertible endpoints' 'DependentTypes, LogicalTypes' <<'HASKELL'
import GHC.TerminationMode (P)
bad :: foreach (n %P :: Mode.Nat) -> (Mode.Plus n 'Mode.Z :~: n) -> Bool
bad n Refl = Mode.reflectEq (Refl :: Mode.Plus n 'Mode.Z :~: n) True
HASKELL
reject different-programmatic 'reflectEq requires convertible endpoints' 'DependentTypes, LogicalTypes' <<'HASKELL'
import GHC.TerminationMode (P)
bad :: foreach (n %P :: Mode.Nat) -> foreach (m %P :: Mode.Nat) -> Bool
bad n m = Mode.reflectEq (Refl :: n :~: m) True
HASKELL
reject boxed-programmatic 'The first argument of reflectEq must be Refl' 'DependentTypes, LogicalTypes' <<'HASKELL'
import GHC.TerminationMode (P)
bad :: foreach (n %P :: Mode.Nat) -> (n :~: n) -> Bool
bad _ proof = Mode.reflectEq proof True
HASKELL
reject retained-shadowing 'reflectEq requires convertible endpoints' 'DependentTypes, LogicalTypes' <<'HASKELL'
import GHC.TerminationMode (L)
bad :: foreach (n %L :: Mode.Nat) -> (Mode.Plus n 'Mode.Z :~: n) -> Bool
bad n Refl =
  let shadow :: Mode.Nat %L -> Bool
      shadow n = Mode.reflectEq (Refl :: Mode.Plus n 'Mode.Z :~: n) True
  in shadow Mode.Z
HASKELL

reject scoped-ascription-wrong-index 'reflectEq requires convertible endpoints' 'DependentTypes, LogicalTypes' <<'HASKELL'
bad :: forall seen other. Mode.HeaderAt seen -> Mode.HeaderAt other -> Bool
bad (Mode.Frame _) _ = Mode.reflectEq
  (Refl :: ('Mode.Frame True :: Mode.HeaderAt other) :~: ('Mode.Frame True :: Mode.HeaderAt other)) True
HASKELL
reject scoped-ascription-wrong-kind 'reflectEq requires convertible endpoints' 'DependentTypes, LogicalTypes' <<'HASKELL'
data OrderedAt (order :: Ordering) where
  Ordered :: foreach (tag :: Bool) -> (order ~ 'LT) => OrderedAt order

bad :: forall seen order. Mode.HeaderAt seen -> OrderedAt order -> Bool
bad (Mode.Frame _) _ = Mode.reflectEq
  (Refl :: ('Ordered True :: OrderedAt order) :~: ('Ordered True :: OrderedAt order)) True
HASKELL
reject scoped-ascription-boxed 'reflectEq requires convertible endpoints' 'DependentTypes, LogicalTypes' <<'HASKELL'
bad :: forall seen. (seen ~ 'False) => Mode.HeaderAt seen -> Bool
bad _ = Mode.reflectEq
  (Refl :: ('Mode.Frame True :: Mode.HeaderAt seen) :~: ('Mode.Frame True :: Mode.HeaderAt seen)) True
HASKELL
