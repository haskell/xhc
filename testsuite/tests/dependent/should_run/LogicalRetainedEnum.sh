#!/usr/bin/env bash
set -euo pipefail

ghc=$1
flags=(-B"$2" -v0 -fforce-recomp -package-env - -no-user-package-db)
for opt in O0 O2; do
    mkdir -p "$opt"/{iface,provider,client}
    cp LogicalRetainedEnumProvider.hs "$opt/provider/"
    cp LogicalRetainedEnum.hs "$opt/client/"
    (
        cd "$opt/provider"
        "$ghc" "${flags[@]}" -"$opt" -dcore-lint -dstg-lint -fno-write-source-equations \
            -odir ../iface -hidir ../iface -c LogicalRetainedEnumProvider.hs
    )
    (
        cd "$opt/client"
        "$ghc" "${flags[@]}" -"$opt" -dcore-lint -dstg-lint -i -i../iface -c LogicalRetainedEnum.hs
        "$ghc" "${flags[@]}" LogicalRetainedEnum.o ../iface/LogicalRetainedEnumProvider.o -o client
        ./client
    )
done

mkdir rejects
cd rejects
reject() {
    local code=$1 status=0
    shift
    {
        printf '{-# LANGUAGE DependentTypes, LogicalTypes, GADTs, TypeOperators #-}\nmodule Reject where\n'
        printf 'import Data.Proxy (Proxy(..))\nimport LogicalRetainedEnumProvider\n'
        cat
    } > Reject.hs
    "$ghc" "${flags[@]}" "$@" -i -i../O0/iface -fno-code -c Reject.hs >diagnostic 2>&1 || status=$?
    if [[ $status != 1 ]] || ! grep -Fq "[GHC-$code]" diagnostic; then
        cat diagnostic >&2
        return 1
    fi
}

reject 89317 <<'HASKELL'
bad :: foreach (c :: Colour) -> Proxy c
bad c = tag c
HASKELL
reject 89317 <<'HASKELL'
bad = tag (id Red)
HASKELL
reject 89317 <<'HASKELL'
bad :: Bool -> ()
bad b = case tagMaybe (Just b) of Proxy -> ()
HASKELL
reject 89317 <<'HASKELL'
bad :: foreach (m :: Maybe Bool) -> Proxy m
bad m = tagMaybe m
HASKELL
reject 83865 <<'HASKELL'
bad :: Proxy ('Just 'False)
bad = tagMaybe (Just True)
HASKELL
reject 83865 <<'HASKELL'
bad :: Proxy Red
bad = tag Green
HASKELL

reject 89317 <<'HASKELL'
bad :: foreach (n :: Nat) -> Proxy ('Succ n)
bad n = tagNat (Succ n)
HASKELL
reject 89317 <<'HASKELL'
bad = tagNat (Succ undefined)
HASKELL
reject 89317 <<'HASKELL'
bad = tagList [[Succ undefined]]
HASKELL
reject 89317 <<'HASKELL'
bad = tagList ([Succ undefined] : [])
HASKELL
reject 89317 <<'HASKELL'
bad = tagList ([] : undefined)
HASKELL
reject 89317 -XOverloadedLists -XRebindableSyntax <<'HASKELL'
import Prelude

fromListN :: Int -> [a] -> [a]
fromListN _ _ = error "rebound list"

bad = tagList [[Zero]]
HASKELL
reject 83865 <<'HASKELL'
bad :: Proxy 'Zero
bad = tagNat (Succ Zero)
HASKELL

reject 89317 <<'HASKELL'
import Data.Type.Equality ((:~:)(Refl))

bad :: foreach (n :: Nat) -> Plus n 'Zero :~: n
bad n = case n of
  Zero -> Refl
  Succ k -> case plusZero k of Refl -> Refl
HASKELL

reject 83605 <<'HASKELL'
import Data.Type.Equality ((:~:)(Refl))

bad :: foreach (n %L :: Nat) -> Proxy n
bad n = case n of
  ~(Succ k) -> case plusZero k of Refl -> Proxy
HASKELL
reject 89317 <<'HASKELL'
import Data.Type.Equality ((:~:)(Refl))

bad :: foreach (n %L :: Nat) -> Proxy n
bad n = case n of
  Zero -> Proxy
  Succ k -> (\k -> case plusZero k of Refl -> Proxy) (error "shadowed")
HASKELL
