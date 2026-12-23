#!/usr/bin/env bash
set -euo pipefail

ghc=$1
libdir=$2
root=$PWD
provider=LogicalOpenResultsProvider
client=LogicalOpenResults
flags=(-B"$libdir" -v0 -fforce-recomp -package-env - -no-user-package-db
       -fdiagnostics-color=never)

# A rejection must be a source error. A Core Lint failure is a compiler bug.
reject() {
    local name=$1 code=$2 status=0
    {
        printf '{-# LANGUAGE DependentTypes, LinearTypes, LogicalTypes, RankNTypes, ScopedTypeVariables #-}\n'
        printf 'module Reject where\nimport Data.Coerce (coerce)\nimport Unsafe.Coerce (unsafeCoerce)\n'
        printf 'import LogicalOpenResultsProvider\n'
        cat
    } > "$name.hs"
    "$ghc" "${flags[@]}" -"$opt" -i -i../interfaces -c "$name.hs" > "$name.log" 2>&1 || status=$?
    if [[ $status != 1 ]] || ! grep -Fq "[$code]" "$name.log" || grep -Fq 'Core Lint errors' "$name.log"; then
        head -n 60 "$name.log" >&2
        printf 'Expected the source error %s for %s at %s, got exit %s\n' "$code" "$name" "$opt" "$status" >&2
        return 1
    fi
}

for opt in O0 O2; do
    mkdir -p "$opt"/{provider,client,interfaces}
    (
        cd "$opt/provider"
        cp "$root/$provider.hs" .
        "$ghc" "${flags[@]}" -dcore-lint -dstg-lint -"$opt" -fomit-interface-pragmas -fno-write-source-equations \
            -hidir ../interfaces -odir ../interfaces -c "$provider.hs"
        rm "$provider.hs"
    )
    (
        cd "$opt/client"
        cp "$root/$client.hs" .
        "$ghc" "${flags[@]}" -dcore-lint -dstg-lint -"$opt" -i -i../interfaces -c "$client.hs"
        "$ghc" "${flags[@]}" "$client.o" "../interfaces/$provider.o" -rtsopts -o main
        timeout 30 ./main +RTS -M1G -RTS

        # The direct operands. Each result mentions a type variable or is a function.
        reject undefined-open GHC-89317 <<'HASKELL'
bad :: Maybe a
bad = runReader (Reader (\n -> count n n `seq` Nothing)) undefined
HASKELL
        reject undefined-function GHC-89317 <<'HASKELL'
bad :: Cell a %1 -> ((), Cell a)
bad cell = readCell undefined () cell
HASKELL
        reject looping-operand GHC-89317 <<'HASKELL'
bad :: Cell a %1 -> ((), Cell a)
bad cell = readCell (let n = Succ n in n) () cell
HASKELL
        reject looping-binding GHC-89317 <<'HASKELL'
loop :: Nat
loop = Succ loop

bad :: Cell a %1 -> ((), Cell a)
bad cell = readCell loop () cell
HASKELL
        reject programmatic-variable GHC-89317 <<'HASKELL'
bad :: Nat -> Cell a %1 -> ((), Cell a)
bad n cell = readCell n () cell
HASKELL
        reject bound-undefined GHC-89317 <<'HASKELL'
bad :: Cell a %1 -> ((), Cell a)
bad cell = let n = undefined in readCell n () cell
HASKELL
        reject coerced-operand GHC-89317 <<'HASKELL'
bad :: Cell a %1 -> ((), Cell a)
bad cell = readCell (unsafeCoerce ()) () cell
HASKELL
        reject second-logical-operand GHC-89317 <<'HASKELL'
bad :: Int
bad = count Zero undefined
HASKELL
        reject partial-second-operand GHC-89317 <<'HASKELL'
bad :: Int
bad = let { one :: Nat %L -> Int; one = count (Succ Zero) } in one undefined
HASKELL
        reject instantiated-function GHC-83865 <<'HASKELL'
open :: forall a. Bool %L -> a -> a
open _unused x = x

bad :: Int
bad = (open True (count Zero)) undefined
HASKELL
        reject instantiated-operand GHC-89317 <<'HASKELL'
open :: forall a. Bool %L -> a -> a
open _unused x = x

bad :: Int
bad = (open True (count Zero) :: Nat %L -> Int) undefined
HASKELL
        reject record-operand GHC-89317 <<'HASKELL'
bad :: Int
bad = runReader wrapped undefined
HASKELL
        reject method-operand GHC-89317 <<'HASKELL'
bad :: Bool -> Int
bad b = choose b
HASKELL

        # The indirect calls.
        reject dollar GHC-83865 <<'HASKELL'
f :: forall a. Nat %L -> Maybe a
f _unused = Nothing

bad :: Maybe Int
bad = f $ undefined
HASKELL
        reject local-alias GHC-83605 <<'HASKELL'
f :: Nat %L -> Int -> Int
f _unused x = x

bad :: Int
bad = let g = f in g undefined 1
HASKELL
        reject signed-alias GHC-89317 <<'HASKELL'
f :: Nat %L -> Int -> Int
f _unused x = x

bad :: Int
bad = let { g :: Nat %L -> Int -> Int; g = f } in g undefined 1
HASKELL
        reject lambda GHC-89317 <<'HASKELL'
f :: forall a. Nat %L -> a -> a
f _unused x = x

bad :: Int
bad = (\p -> f p) undefined 1
HASKELL
        reject case-alias GHC-89317 <<'HASKELL'
bad :: Int
bad = case count of g -> g Zero undefined
HASKELL
        reject programmatic-function GHC-83865 <<'HASKELL'
ap :: (a -> b) -> a -> b
ap f x = f x

bad :: Int
bad = ap (count Zero) undefined
HASKELL
        reject changed-mode GHC-18872 <<'HASKELL'
bad :: Int
bad = (coerce wrapped :: Nat -> Int) undefined
HASKELL

        # A call with an open or function result never evaluates a Boolean
        # operand to check it. See Note [Forcing a logical Bool operand].
        reject unforced-open GHC-89317 <<'HASKELL'
bad :: Bool -> Maybe Int
bad b = nothing b
HASKELL
        reject unforced-scoped GHC-89317 <<'HASKELL'
bad :: forall a. a -> Bool -> Maybe a
bad x b = g b
  where
    g :: Bool %L -> Maybe a
    g c = if c then Just x else Nothing
HASKELL
        reject unforced-function GHC-89317 <<'HASKELL'
bad :: Bool -> Bool
bad b = keep b True
HASKELL
        reject unforced-partial GHC-89317 <<'HASKELL'
bad :: Bool -> Bool %1 -> Bool
bad b = keep b
HASKELL
        reject unforced-nonstructural GHC-89317 <<'HASKELL'
f :: Bool %L -> Maybe (Int -> Int)
f _unused = Nothing

bad :: Bool -> Maybe (Int -> Int)
bad b = f b
HASKELL

        # The result rule itself.
        reject quantified-result GHC-89317 <<'HASKELL'
bad :: Nat %L -> (forall a. a -> a)
bad _unused x = x
HASKELL
        reject constrained-result GHC-89317 <<'HASKELL'
bad :: forall a. Nat %L -> (Show a => a -> String)
bad _unused x = show x
HASKELL
        reject nested-quantified-result GHC-89317 <<'HASKELL'
bad :: Nat %L -> Int -> (forall a. a -> a)
bad _unused _ x = x
HASKELL
        reject dependent-result GHC-89317 <<'HASKELL'
import Data.Proxy (Proxy (..))
bad :: Nat %L -> foreach (n :: Nat) -> Proxy n
bad _unused _ = Proxy
HASKELL
        reject open-argument GHC-89317 <<'HASKELL'
bad :: forall a. Maybe a %L -> Int
bad _unused = 0
HASKELL
        reject linear-logical GHC-89317 <<'HASKELL'
bad :: forall a. Nat %1 %L -> Maybe a
bad _unused = Nothing
HASKELL
        {
            printf '{-# LANGUAGE Logical #-}\nmodule Reject where\nimport GHC.TerminationMode (L, P)\n'
            printf 'good :: %%P Bool %%L -> Maybe (Int %%P -> Int)\ngood _unused = Nothing\n'
        } > LogicalModule.hs
        "$ghc" "${flags[@]}" -"$opt" -fno-code -c LogicalModule.hs
        printf 'bad :: Bool -> Maybe (Int %%P -> Int)\nbad _unused = Nothing\n' >> LogicalModule.hs
        if "$ghc" "${flags[@]}" -"$opt" -fno-code -c LogicalModule.hs > LogicalModule.log 2>&1 ||
            ! grep -Fq '[GHC-89317]' LogicalModule.log; then
            cat LogicalModule.log >&2
            echo "Expected a logical declaration to keep its closed result rule at $opt" >&2
            exit 1
        fi
    )
done
