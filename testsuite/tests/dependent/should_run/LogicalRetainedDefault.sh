#!/usr/bin/env bash
set -euo pipefail

ghc=$1
libdir=${2:-$("$ghc" --print-libdir)}
flags=(-B"$libdir" -v0 -package-env - -no-user-package-db
       -fforce-recomp -fdiagnostics-color=never -dcore-lint -dstg-lint
       -Werror=incomplete-patterns)

binding_info() {
    local iface=$1 name=$2
    awk -v signature="  $name ::" '
        index($0, signature) == 1 { found = 1 }
        found && /^[^[:space:]]/ { exit }
        found { print }
    ' "$iface" > "$iface.$name"
    test -s "$iface.$name"
}

reject() {
    local diagnostic=$1 label=$2
    shift 2
    local status=0
    "$@" > "$label.log" 2>&1 || status=$?
    if [[ $status != 1 ]] || ! grep -Fq "[$diagnostic]" "$label.log"; then
        cat "$label.log" >&2
        printf 'Expected %s under %s to report %s\n' "$label" "$opt" "$diagnostic" >&2
        exit 1
    fi
}

mkdir source
cat > source/Provider.hs <<'HASKELL'
{-# LANGUAGE DependentTypes, Logical #-}
module Provider (implicit, explicit, ordinary, ordinaryLogical) where

import Data.Type.Equality ((:~:)(Refl))
import qualified GHC.TerminationMode as Mode

implicit :: foreach (b :: Bool) -> b :~: b
implicit _ = Refl

explicit :: %L foreach (b %L :: Bool) -> b :~: b
explicit b = implicit b

ordinary :: %P foreach (b %Mode.Programmatic :: Bool) -> b :~: b
ordinary _ = Refl

ordinaryLogical :: %P foreach (b :: Bool) -> b :~: b
ordinaryLogical _ = Refl
HASKELL

cat > source/Client.hs <<'HASKELL'
{-# LANGUAGE DependentTypes, Logical #-}
module Client (forward) where

import Data.Type.Equality ((:~:))
import Provider (implicit)

forward :: foreach (b :: Bool) -> b :~: b
forward b = implicit b
HASKELL

for opt in O0 O2; do
    for profile in native no-code; do
        mkdir -p "$opt/$profile"
        (
            cd "$opt/$profile"
            build=("${flags[@]}" -"$opt" -i -i. -fwrite-totality
                   -fomit-interface-pragmas -fno-write-if-simplified-core
                   -fno-write-source-equations)
            if [[ $profile == no-code ]]; then
                build+=(-fno-code -fwrite-interface)
            fi
            "$ghc" "${build[@]}" -odir . -hidir . -c ../../source/Provider.hs
            "$ghc" "${build[@]}" -odir . -hidir . -c ../../source/Client.hs
            for module in Provider Client; do
                "$ghc" -B"$libdir" --show-iface "$module.hi" > "$module.iface"
            done

            for name in implicit explicit ordinary ordinaryLogical; do
                binding_info Provider.iface "$name"
            done
            binding_info Client.iface forward
            for info in Provider.iface.{implicit,explicit} Client.iface.forward; do
                grep -Fq 'foreach (b %L ::' "$info"
                grep -Fxq '  LogicalResult: declared premises' "$info"
            done
            grep -Fq 'foreach (b ::' Provider.iface.ordinary
            grep -Fq 'foreach (b %L ::' Provider.iface.ordinaryLogical
            if grep -Fq 'LogicalResult: declared premises' Provider.iface.ordinary{,Logical}; then
                exit 1
            fi

            if [[ $profile == native ]]; then
                cat > Main.hs <<'HASKELL'
{-# LANGUAGE DependentTypes, LogicalTypes #-}
module Main where

import Client (forward)
import Data.Type.Equality ((:~:)(Refl))
import Provider (ordinary)

observe :: Bool -> Bool
observe b = case ordinary b of Refl -> True

main :: IO ()
main = case forward True of
    Refl -> print (observe (error "programmatic operand demanded"))
HASKELL
                "$ghc" "${build[@]}" -c Main.hs
                "$ghc" "${flags[@]}" Provider.o Client.o Main.o -rtsopts -o client
                timeout 30 ./client +RTS -M1G -RTS > runtime.stdout
                grep -Fxq 'True' runtime.stdout

                for variant in explicit-p no-logical; do
                    case $variant in
                        explicit-p) extension=Logical; binder='b %P' ;;
                        no-logical) extension=LogicalTypes; binder=b ;;
                    esac
                    cat > Bad.hs <<HASKELL
{-# LANGUAGE DependentTypes, $extension #-}
module Bad where

import Data.Type.Equality ((:~:))
import Provider (implicit)

bad :: foreach ($binder :: Bool) -> b :~: b
bad b = implicit b
HASKELL
                    reject GHC-89317 "$variant" "$ghc" "${build[@]}" -c Bad.hs
                done

                cat > Vacuous.hs <<'HASKELL'
{-# LANGUAGE DependentTypes, Logical #-}
module Vacuous where

bad :: %P foreach (b :: Bool) -> Bool
bad _ = True
HASKELL
                reject GHC-43986 vacuous "$ghc" "${build[@]}" -c Vacuous.hs
            fi
        )
    done
done
