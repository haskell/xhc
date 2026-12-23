#!/usr/bin/env bash
set -euo pipefail

ghc=$1
libdir=${2:-$("$ghc" --print-libdir)}
flags=(-B"$libdir" -v0 -fforce-recomp -package-env - -no-user-package-db
       -i -i. -fdiagnostics-color=never -dcore-lint -dstg-lint
       -fwrite-totality -fomit-interface-pragmas -fno-write-source-equations)

mkdir source
cat > source/Provider.hs <<'HASKELL'
{-# LANGUAGE Logical #-}
module Provider (Nat(..), Path, copy) where

data Nat = Zero | Succ Nat

type Path = [Nat]

copy :: Path -> Path
copy path = path
HASKELL

cat > source/Client.hs <<'HASKELL'
{-# LANGUAGE Logical #-}
module Client (forward) where

import Provider (Path, copy)

forward :: Path -> Path
forward path = copy path
HASKELL

for opt in O0 O2; do
    for profile in native no-code; do
        mkdir -p "$opt/$profile"
        (
            cd "$opt/$profile"
            build=("${flags[@]}" -"$opt" -hidir . -odir .)
            if [[ $profile == no-code ]]; then
                build+=(-fno-code -fwrite-interface)
            fi
            "$ghc" "${build[@]}" -c ../../source/Provider.hs
            "$ghc" "${build[@]}" -c ../../source/Client.hs
            for module in Provider Client; do
                "$ghc" -B"$libdir" --show-iface "$module.hi" > "$module.iface"
                grep -Fxq '  LogicalResult: declared premises' "$module.iface"
            done

            if [[ $profile == native ]]; then
                cat > Main.hs <<'HASKELL'
module Main where

import Client (forward)
import Provider (Nat(..))

main :: IO ()
main = print (case forward [Succ Zero] of [Succ Zero] -> True; _ -> False)
HASKELL
                "$ghc" "${build[@]}" -c Main.hs
                "$ghc" -B"$libdir" -v0 Provider.o Client.o Main.o -rtsopts -o client
                timeout 30 ./client +RTS -M1G -RTS > runtime.stdout
                grep -Fxq 'True' runtime.stdout
            else
                test ! -e Provider.o
                test ! -e Client.o
            fi
        )
    done
done

cat > source/Support.hs <<'HASKELL'
{-# LANGUAGE DependentTypes, LogicalData, RankNTypes, TypeFamilies #-}
module Support where

import Data.Kind (Type)
import Data.Type.Equality ((:~:))

type Quantified = forall a. a -> a
type Retained = foreach (b :: Bool) -> b :~: b
type Arrow = Bool -> Bool
type Wrap a = [a]
type family Family a
data Phantom (a :: Type) = Phantom
HASKELL

mkdir negatives
cd negatives
"$ghc" "${flags[@]}" -O0 -hidir . -odir . -c ../source/Support.hs
# A synonym has no mode, so it can name any type. The error comes at its use in a logical declaration.
# A value of type Phantom Arrow has no function, so it is a logical value.
for variant in quantified retained arrow phantom family parameter programmatic; do
    use=Bad code=GHC-89317
    case "$variant" in
        quantified) declaration='type Bad = Quantified' ;;
        retained) declaration='type Bad = Retained' ;;
        arrow) declaration='type Bad = Arrow' ;;
        phantom) declaration='type Bad = Phantom Arrow' code= ;;
        family) declaration='type Bad = Family Bool' ;;
        parameter) declaration='type Bad a = a %P -> a' use='Bad Bool' ;;
        programmatic)
            # The arrow is correct, and GHC refuses the definition.
            code=GHC-77138
            declaration=$'data Ordinary = Ordinary\n{-# PROGRAMMATIC Ordinary #-}\ntype Bad = Wrap Ordinary'
            ;;
    esac
    cat > Bad.hs <<HASKELL
{-# LANGUAGE DependentTypes, Logical, RankNTypes, TypeFamilies #-}
module Bad where

import Support

$declaration
HASKELL
    "$ghc" "${flags[@]}" -O0 -fno-code -c Bad.hs > "$variant.log" 2>&1 || { cat "$variant.log" >&2; exit 1; }
    printf 'bad :: (%s) -> Bool\nbad x = True\n' "$use" >> Bad.hs
    status=0
    "$ghc" "${flags[@]}" -O0 -fno-code -c Bad.hs > "$variant.log" 2>&1 || status=$?
    if [[ -z $code ]]; then
        [[ $status == 0 ]] || { cat "$variant.log" >&2; exit 1; }
    elif [[ $status != 1 ]] || ! grep -Fq "[$code]" "$variant.log" || grep -Fq 'Core Lint errors' "$variant.log"; then
        cat "$variant.log" >&2
        exit 1
    fi
done
