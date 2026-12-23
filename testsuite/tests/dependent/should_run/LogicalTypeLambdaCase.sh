#!/usr/bin/env bash
set -euo pipefail

ghc=$1
flags=(-B"$2" -v0 -fforce-recomp -i -package-env - -no-user-package-db
       -fdiagnostics-color=never -dcore-lint -dstg-lint)

for opt in O0 O2; do
    mkdir "$opt"
    (
        cd "$opt"
        cat > Provider.hs <<'HASKELL'
{-# LANGUAGE DependentTypes, LogicalTypes #-}
module Provider where

import GHC.Matchability (U)

data Two = Two Bool

type Project :: Two %L -> Bool
type Project = \p -> case p of
  Two a -> a

type Keep :: Two %L -> Two
type Keep = \p -> p

type Invert :: Bool %L -> Bool
type Invert = \p -> case p of
  False -> 'True
  True  -> 'False

type InvertField :: Two %L -> Bool
type InvertField = \p -> case p of
  Two False -> 'True
  Two True  -> 'False

type ProjectSecond :: Bool %U -> Two %L -> Bool
type ProjectSecond = \b p -> case p of
  Two False -> 'False
  Two True  -> b
HASKELL
        "$ghc" "${flags[@]}" -i. -"$opt" -fno-write-source-equations -c Provider.hs
        rm Provider.hs

        cat > Client.hs <<'HASKELL'
{-# LANGUAGE DependentTypes #-}
module Client where

import Data.Type.Equality ((:~:)(Refl))
import Provider

projectFalse :: Project ('Two 'False) :~: 'False
projectFalse = Refl

projectTrue :: Project ('Two 'True) :~: 'True
projectTrue = Refl

identity :: Keep ('Two 'False) :~: 'Two 'False
identity = Refl

invert :: Invert 'False :~: 'True
invert = Refl

invertField :: InvertField ('Two 'True) :~: 'False
invertField = Refl

projectSecond :: ProjectSecond 'True ('Two 'True) :~: 'True
projectSecond = Refl
HASKELL
        "$ghc" "${flags[@]}" -i. -"$opt" -c Client.hs

        cat > Bad.hs <<'HASKELL'
{-# LANGUAGE DependentTypes #-}
module Bad where

import Data.Proxy (Proxy(..))
import Provider

bad :: forall (b :: Bool). Proxy b -> Proxy (Project ('Two b))
bad _ = Proxy
HASKELL
        status=0
        "$ghc" "${flags[@]}" -i. -"$opt" -c Bad.hs > Bad.stderr 2>&1 || status=$?
        if [[ $status != 1 ]] || ! grep -Fq '[GHC-89317]' Bad.stderr ||
            ! grep -Fq 'the argument must be a finite constructor index' Bad.stderr; then
            cat Bad.stderr >&2
            printf '%s expected a logical arrow argument rejection\n' "$opt" >&2
            exit 1
        fi
    )
done
