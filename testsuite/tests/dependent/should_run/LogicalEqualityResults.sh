#!/usr/bin/env bash
set -euo pipefail

ghc=$1
libdir=$2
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

for opt in O0 O2; do
    mkdir "$opt"
    (
        cd "$opt"
        cat > Provider.hs <<'HASKELL'
{-# LANGUAGE DependentTypes, Logical #-}
module Provider (closed, retained, ordinary, ordinaryClosed, ordinaryBottom) where

import Data.Type.Equality ((:~:)(Refl))

closed :: %L True :~: True
closed = Refl

retained :: %L foreach (b %L :: Bool) -> b :~: b
retained _ = Refl

ordinary :: %P foreach (b %L :: Bool) -> b :~: b
ordinary _ = Refl

ordinaryClosed :: %P True :~: True
ordinaryClosed = Refl

ordinaryBottom :: %P True :~: True
ordinaryBottom = error "ordinary equality CAF demanded"
HASKELL
        "$ghc" "${flags[@]}" -"$opt" -fomit-interface-pragmas -fno-write-if-simplified-core \
            -fwrite-totality -c Provider.hs
        rm Provider.hs
        cat > Client.hs <<'HASKELL'
{-# LANGUAGE DependentTypes, Logical #-}
module Client (closedAlias, retainedAlias) where

import Data.Type.Equality ((:~:)(Refl))
import Provider (closed, retained)

closedAlias :: %L True :~: True
closedAlias = closed

retainedAlias :: %L foreach (b %L :: Bool) -> b :~: b
retainedAlias False = case retained False of Refl -> Refl
retainedAlias True = retained True
HASKELL
        "$ghc" "${flags[@]}" -"$opt" -c Client.hs
        for module in Provider Client; do
            "$ghc" -B"$libdir" --show-iface "$module.hi" > "$module.iface"
        done
        for name in closed retained; do
            binding_info Provider.iface "$name"
            grep -Fxq '  LogicalResult: declared premises' "Provider.iface.$name"
            grep -Fxq '  WithheldBody' "Provider.iface.$name"
        done
        for name in ordinary ordinaryClosed ordinaryBottom; do
            binding_info Provider.iface "$name"
            if grep -Fq 'LogicalResult:' "Provider.iface.$name"; then exit 1; fi
        done
        grep -Fxq '  Totality: total' Provider.iface.ordinaryClosed
        for name in closedAlias retainedAlias; do
            binding_info Client.iface "$name"
            grep -Fxq '  LogicalResult: declared premises' "Client.iface.$name"
        done

        cat > Main.hs <<'HASKELL'
{-# LANGUAGE DependentTypes, LogicalTypes #-}
module Main where

import Client (closedAlias, retainedAlias)
import Control.Exception (ErrorCall, displayException, evaluate, try)
import Data.List (isPrefixOf)
import Data.Type.Equality ((:~:)(Refl))
import Provider (ordinaryClosed, ordinaryBottom)

observe :: True :~: True -> Bool
observe Refl = True

main :: IO ()
main = case closedAlias of
    Refl -> case retainedAlias False of
        Refl -> case retainedAlias True of
            Refl -> case ordinaryClosed of
                Refl -> do
                    result <- try (evaluate (observe ordinaryBottom))
                    case result of
                        Left err | "ordinary equality CAF demanded" `isPrefixOf`
                                   displayException (err :: ErrorCall) -> print True
                        _ -> fail "the ordinary equality proof was not demanded"
HASKELL
        "$ghc" "${flags[@]}" -"$opt" -c Main.hs
        "$ghc" "${flags[@]}" Provider.o Client.o Main.o -rtsopts -o client
        timeout 30 ./client +RTS -M1G -RTS

        for variant in ordinary-retained ordinary-caf bottom recursive unsafe; do
            ty='True :~: True'
            case "$variant" in
                ordinary-retained) rhs='ordinary True' ;;
                ordinary-caf) rhs='ordinaryClosed' ;;
                bottom) rhs='error "bottom proof"' ;;
                recursive) rhs='bad' ;;
                unsafe) ty='False :~: True'; rhs='unsafeCoerce (Refl :: False :~: False)' ;;
            esac
            cat > Bad.hs <<HASKELL
{-# LANGUAGE DependentTypes, Logical #-}
module Bad where

import Data.Type.Equality ((:~:)(Refl))
import Provider (ordinary, ordinaryClosed)
import Unsafe.Coerce (unsafeCoerce)

bad :: %L $ty
bad = $rhs
HASKELL
            reject GHC-77138 "$variant" "$ghc" "${flags[@]}" -"$opt" -c Bad.hs
        done

        cat > DirectOperand.hs <<'HASKELL'
{-# LANGUAGE DependentTypes, Logical #-}
module DirectOperand where

import Data.Type.Equality ((:~:)(Refl))
import Provider (closed)

use :: %L foreach (b %L :: Bool) -> (b :~: b) %L -> b :~: b
use b witness = witness

good :: %P True :~: True
good = use True Refl

bad :: %P True :~: True
bad = use True closed
HASKELL
        sed '/^bad ::/,$d' DirectOperand.hs > ValidOperand.hs
        "$ghc" "${flags[@]}" -"$opt" -c ValidOperand.hs
        reject GHC-89317 direct-proof-operand "$ghc" "${flags[@]}" -"$opt" -c DirectOperand.hs
        grep -Fq 'A logical equality argument must be Refl or a variable bound by a logical arrow.' direct-proof-operand.log
    )
done
