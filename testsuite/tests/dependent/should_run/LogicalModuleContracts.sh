#!/usr/bin/env bash
set -euo pipefail

ghc=$1
libdir=$2
flags=(-B"$libdir" -v0 -fforce-recomp -package-env - -no-user-package-db
       -fdiagnostics-color=never -dcore-lint -dstg-lint)
scratch=$PWD

write_provider() {
    cat <<'HASKELL'
{-# LANGUAGE DependentTypes, Logical #-}
module Provider (copy, partial, ignoreP) where

copy :: %L Bool -> Maybe Bool
copy b = Just b

partial :: %P Bool -> Maybe Bool
partial b = Just undefined

ignoreP :: Bool %P -> Bool
ignoreP b = True
HASKELL
}

expect_rejection() {
    local diagnostic=$1
    shift
    if "$ghc" "${flags[@]}" "$@" > error.txt 2>&1; then
        printf 'Expected rejection of %s\n' "$*"
        return 1
    fi
    grep -Fq "$diagnostic" error.txt || { cat error.txt; return 1; }
}

for opt in O0 O2; do
    mkdir -p "$scratch/$opt"
    cd "$scratch/$opt"
    write_provider > Provider.hs
    "$ghc" "${flags[@]}" -"$opt" -c Provider.hs
    rm Provider.hs

    "$ghc" -B"$libdir" --show-iface Provider.hi > Provider.iface
    awk '
        $1 == "copy" && $2 == "::" { in_copy=1; next }
        length($0) == 32 && /^[0-9a-f]+$/ { in_copy=0 }
        in_copy && /LogicalResult: declared premises/ { found=1 }
        END { exit !found }
    ' Provider.iface

    cat > Client.hs <<'HASKELL'
{-# LANGUAGE DependentTypes, Logical #-}
module Client (uses) where

import Provider (copy)

takes :: Maybe Bool -> Bool
takes mb = case mb of
  Nothing -> False
  Just b  -> b

uses :: Bool -> Bool
uses b = takes (copy b)
HASKELL
    "$ghc" "${flags[@]}" -"$opt" -c Client.hs
    cat > Main.hs <<'HASKELL'
module Main where

import Client (uses)
import Provider (ignoreP)

main :: IO ()
main = print (uses True, uses False, ignoreP (error "forced"))
HASKELL
    "$ghc" "${flags[@]}" -"$opt" -c Main.hs
    "$ghc" "${flags[@]}" -rtsopts Provider.o Client.o Main.o -o client
    timeout 30 ./client +RTS -M1G -RTS

    cat > Bad.hs <<'HASKELL'
{-# LANGUAGE Logical #-}
module Bad (safe) where

safe :: Bool
safe = True

partialResult :: Bool -> Maybe Bool
partialResult b = Just undefined

sameSize :: Bool -> Bool
sameSize b = if b then b else sameSize b

programmaticInput :: Bool %P -> Bool
programmaticInput b = b

unusedLocal :: Bool -> Bool
unusedLocal b = let hidden = undefined :: Bool in b
HASKELL
    expect_rejection '[GHC-77138]' -"$opt" -fno-code -c Bad.hs
    grep -Fq 'partialResult' error.txt
    grep -Fq 'sameSize' error.txt
    grep -Fq 'programmaticInput' error.txt
    grep -Fq 'unusedLocal' error.txt

    cat > ImportPartial.hs <<'HASKELL'
{-# LANGUAGE Logical #-}
module ImportPartial where

import Provider (partial)

usesPartial :: Bool -> Maybe Bool
usesPartial b = partial b
HASKELL
    expect_rejection '[GHC-77138]' -"$opt" -fno-code -c ImportPartial.hs

    cat > NoReduction.hs <<'HASKELL'
{-# LANGUAGE DataKinds, DependentTypes, TypeOperators #-}
module NoReduction where

import Data.Type.Equality ((:~:)(Refl))
import Provider (copy)

bad :: copy 'True :~: 'Just 'True
bad = Refl
HASKELL
    expect_rejection '[GHC-83865]' -"$opt" -fno-code -c NoReduction.hs

    cat > Exposed.hs <<'HASKELL'
{-# LANGUAGE DependentTypes, Logical #-}
module Exposed (box (..), boxed (..)) where

box :: Bool -> Maybe Bool
box b = Just b

boxed :: Maybe Bool
boxed = Just True
HASKELL
    "$ghc" "${flags[@]}" -"$opt" -c Exposed.hs
    rm Exposed.hs
    "$ghc" -B"$libdir" --show-iface Exposed.hi > Exposed.iface
    # The source table is public. Its owner carries only a term certificate.
    grep -Fq 'type family T:box' Exposed.iface
    test "$(grep -Fc 'LogicalResult: declared premises' Exposed.iface)" -eq 2
    if grep -Fq 'LogicalResult: certified' Exposed.iface; then
        cat Exposed.iface
        exit 1
    fi

    cat > Erased.hs <<'HASKELL'
{-# LANGUAGE DataKinds, DependentTypes, LogicalTypes, TypeApplications #-}
module Erased where

import Data.Proxy (Proxy(..))
import Exposed (box (..), boxed (..))

checked :: forall (b %L :: Maybe Bool). Proxy b
checked = Proxy

fromFunction :: forall (b %L :: Bool). Proxy (box b)
fromFunction = checked @(box b)

fromCaf :: Proxy boxed
fromCaf = checked @boxed
HASKELL
    expect_rejection '[GHC-43987]' -"$opt" -fno-code -c Erased.hs
    grep -Fq 'checked @(box b)' error.txt
    grep -Fq 'checked @boxed' error.txt

    write_provider > Provider.hs
    "$ghc" "${flags[@]}" -"$opt" -fno-code -fwrite-interface -c Provider.hs
    rm Provider.hs
    "$ghc" "${flags[@]}" -"$opt" -fno-code -c Client.hs
done

cat > QuantifiedProgrammatic.hs <<'HASKELL'
{-# LANGUAGE DataKinds, DependentTypes, Logical #-}
module QuantifiedProgrammatic (poly, pair) where

import Data.Proxy (Proxy(..))

poly :: %P forall a. a %P -> a
poly x = x

pair :: %P foreach (b %P :: Bool) -> (Bool, Proxy b)
pair b = (b, Proxy)
HASKELL
"$ghc" "${flags[@]}" -O0 -c QuantifiedProgrammatic.hs
"$ghc" -B"$libdir" --show-iface QuantifiedProgrammatic.hi > QuantifiedProgrammatic.iface
if grep -Fq 'LogicalResult: declared premises' QuantifiedProgrammatic.iface; then
    cat QuantifiedProgrammatic.iface
    exit 1
fi
sed 's/:: %P /:: %L /' QuantifiedProgrammatic.hs > QuantifiedLogical.hs
expect_rejection '[GHC-87422]' -fno-code -c QuantifiedLogical.hs

cat > DataOnly.hs <<'HASKELL'
{-# LANGUAGE LogicalData #-}
module DataOnly where

data Bad = Bad (Bad -> Bool)
newtype Loop = Loop Loop
HASKELL
expect_rejection '[GHC-89317]' -fno-code -c DataOnly.hs

cat > DataEscape.hs <<'HASKELL'
{-# LANGUAGE LogicalData #-}
module DataEscape where

{-# PROGRAMMATIC Bad #-}
data Bad = Bad (Bad -> Bool)

partial :: Bool
partial = undefined
HASKELL
"$ghc" "${flags[@]}" -fno-code -c DataEscape.hs

# Keep the interface's argument type and turn the unconditional certificate
# into an all-finite certificate.
mkdir -p "$scratch/recomp"
cd "$scratch/recomp"
cat > Contract.hs <<'HASKELL'
{-# LANGUAGE Logical #-}
module Contract (call) where

call :: Bool %P -> Bool
call b = True
HASKELL
cat > Recheck.hs <<'HASKELL'
{-# LANGUAGE Logical #-}
module Recheck where

import Contract (call)

forward :: Bool %P -> Bool
forward b = call b
HASKELL
recomp_flags=(-B"$libdir" -v0 -O0 -fomit-interface-pragmas -package-env -
              -no-user-package-db -fdiagnostics-color=never)
"$ghc" "${recomp_flags[@]}" --make Recheck.hs
"$ghc" -B"$libdir" --show-iface Contract.hi > before.iface
grep -Fq 'LogicalResult: declared premises' before.iface

cat > Contract.hs <<'HASKELL'
{-# LANGUAGE LogicalTypes #-}
module Contract (call) where

call :: Bool %P -> Bool
call b = b
HASKELL
if "$ghc" "${recomp_flags[@]}" --make Recheck.hs > error.txt 2>&1; then
    echo 'Expected certificate change to cause client rechecking'
    exit 1
fi
grep -Fq '[GHC-77138]' error.txt || { cat error.txt; exit 1; }
"$ghc" -B"$libdir" --show-iface Contract.hi > after.iface
grep -Fq 'LogicalResult: certified' after.iface
if cmp -s <(grep -F 'ABI hash:' before.iface) <(grep -F 'ABI hash:' after.iface); then
    echo 'Expected certificate change to change ABI hash'
    exit 1
fi
