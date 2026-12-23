#!/usr/bin/env bash
set -euo pipefail

ghc=$1
libdir=$2
root=$(pwd)
stable_flags=(-B"$libdir" -v0 -package-env - -no-user-package-db
              -fdiagnostics-color=never -dcore-lint -dstg-lint)
flags=("${stable_flags[@]}" -fforce-recomp)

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
        cp "$root"/LogicalEqualityPremises{Basis,Provider,Client}.hs .
        "$ghc" "${flags[@]}" -"$opt" -c LogicalEqualityPremisesBasis.hs
        "$ghc" "${flags[@]}" -"$opt" -fomit-interface-pragmas -fno-write-if-simplified-core \
            -c LogicalEqualityPremisesProvider.hs
        rm LogicalEqualityPremisesProvider.hs LogicalEqualityPremisesBasis.hs
        "$ghc" "${flags[@]}" -"$opt" -c LogicalEqualityPremisesClient.hs
        for binding in Provider Client; do
            "$ghc" -B"$libdir" --show-iface "LogicalEqualityPremises$binding.hi" > "$binding.iface"
            [[ $(grep -Fc 'LogicalResult: declared premises' "$binding.iface") == 3 ]]
        done

        cat > Main.hs <<'HASKELL'
{-# LANGUAGE DependentTypes, LogicalTypes #-}
module Main where

import Data.Type.Equality ((:~:)(Refl))
import LogicalEqualityPremisesBasis (Lamp(On))
import LogicalEqualityPremisesClient (compose, composeLamp, matched)

main :: IO ()
main = case compose True True Refl of
    (Refl, Refl) -> case composeLamp On On Refl of
        (Refl, Refl) -> case matched True Refl of
            Refl -> print (True, True)
HASKELL
        "$ghc" "${flags[@]}" -"$opt" -c Main.hs
        "$ghc" "${flags[@]}" LogicalEqualityPremises{Basis,Provider,Client}.o Main.o -rtsopts -o client
        timeout 30 ./client +RTS -M1G -RTS

        # The checked companion leaves the ordinary provider's demand intact.
        mkdir ordinary
        (
            cd ordinary
            cp "$root/LogicalEqualityPremisesBasis.hs" .
            sed -e 's/, Logical,/,/' -e 's/:: %L foreach/:: foreach/' -e 's/ %L//g' \
                "$root/LogicalEqualityPremisesProvider.hs" > LogicalEqualityPremisesProvider.hs
            "$ghc" "${flags[@]}" -"$opt" -c LogicalEqualityPremisesBasis.hs
            "$ghc" "${flags[@]}" -"$opt" -c LogicalEqualityPremisesProvider.hs
            rm LogicalEqualityPremises{Basis,Provider}.hs
            cat > Ordinary.hs <<'HASKELL'
{-# LANGUAGE DependentTypes, LogicalTypes #-}
module Main where

import Control.Exception (ErrorCall, displayException, evaluate, try)
import Control.Monad (unless)
import Data.List (isPrefixOf)
import GHC.Tuple (Tuple2)
import LogicalEqualityPremisesProvider (andBoolSound)

pairHead :: Tuple2 a b -> Bool
pairHead (_, _) = True

observe :: Bool -> Bool -> String -> Bool
observe a b label = pairHead (andBoolSound a b (error label))

expect :: String -> Bool -> IO ()
expect label value = do
    result <- try (evaluate value)
    case result of
        Left err | label `isPrefixOf` displayException (err :: ErrorCall) -> pure ()
        _ -> fail ("expected " ++ label)

main :: IO ()
main = do
    unless (observe True True "witness ignored") (fail "expected a pair")
    expect "left branch witness" (observe False (error "forced right input") "left branch witness")
    expect "right branch witness" (observe True False "right branch witness")
HASKELL
            "$ghc" "${flags[@]}" -"$opt" -c Ordinary.hs
            "$ghc" "${flags[@]}" LogicalEqualityPremises{Basis,Provider}.o Ordinary.o -rtsopts -o ordinary
            timeout 30 ./ordinary +RTS -M1G -RTS
        )

        for variant in first-index second-index witness; do
            case "$variant" in
                first-index) call='compose (error "first index") True Refl' ;;
                second-index) call='compose True (error "second index") Refl' ;;
                witness) call='compose True True (error "witness")' ;;
            esac
            sed "s/case compose True True Refl/case $call/" Main.hs > BadCall.hs
            reject GHC-89317 "$variant" "$ghc" "${flags[@]}" -"$opt" -fno-code -c BadCall.hs
        done
        sed 's/case compose True True Refl/case compose False True Refl/' Main.hs > WrongWitness.hs
        reject GHC-83865 wrong-witness "$ghc" "${flags[@]}" -"$opt" -fno-code -c WrongWitness.hs

        for variant in strict-empty inhabited-empty first-field second-field witness-mode first-index-mode; do
            case "$variant" in
                strict-empty)
                    change='s/case eq of {}/case (error "proof bottom" :: False :~: True) of {}/'
                    ;;
                inhabited-empty)
                    change='s/case eq of {}/case (Refl :: True :~: True) of {}/'
                    ;;
                first-field)
                    change='s/(Refl, Refl)/(error "first field bottom", Refl)/'
                    ;;
                second-field)
                    change='s/(Refl, Refl)/(Refl, error "second field bottom")/'
                    ;;
                witness-mode) change='/andBool a b/s/) %L -> Tuple2/) %P -> Tuple2/' ;;
                first-index-mode) change='s/(a %L :: Bool)/(a %P :: Bool)/' ;;
            esac
            sed "$change" "$root/LogicalEqualityPremisesProvider.hs" > BadProvider.hs
            if [[ $variant == *-mode ]]; then
                # Use explicit cases so the original logical matrix grammar
                # cannot be the reason this mixed-mode definition fails.
                awk '!/^andBoolSound (True|False)/' BadProvider.hs > ModeProvider.hs
                cat >> ModeProvider.hs <<'HASKELL'

andBoolSound a b eq = case a of
    False -> case eq of {}
    True -> case b of
        False -> case eq of {}
        True -> (Refl, Refl)
HASKELL
                mv ModeProvider.hs BadProvider.hs
            fi
            reject GHC-77138 "$variant" "$ghc" "${flags[@]}" -"$opt" -fno-code -c BadProvider.hs
        done

        sed '/^andBoolSound False _ eq = /d' "$root/LogicalEqualityPremisesProvider.hs" > PartialEnum.hs
        reject GHC-83605 partial-enum "$ghc" "${flags[@]}" -"$opt" -fno-code -c PartialEnum.hs

        cp "$root/LogicalEqualityPremisesProvider.hs" PartialProofCase.hs
        cat >> PartialProofCase.hs <<'HASKELL'

partialProof :: %L foreach (b %L :: Bool) -> (b :~: b) %L -> b :~: b
partialProof b eq = let local = b in case local of
    True -> Refl
HASKELL
        reject GHC-77138 partial-proof-case "$ghc" "${flags[@]}" -"$opt" -fno-code -c PartialProofCase.hs

        sed 's/case reuse a eq of/case (error "proof scrutinee" :: a :~: True) of/' \
            LogicalEqualityPremisesClient.hs > BottomScrutinee.hs
        reject GHC-77138 bottom-scrutinee "$ghc" "${flags[@]}" -"$opt" -fno-code -c BottomScrutinee.hs

        sed 's/case reuse a eq of/case (Refl :: True :~: True) of/' \
            LogicalEqualityPremisesClient.hs > UnrelatedGiven.hs
        reject GHC-83865 unrelated-given "$ghc" "${flags[@]}" -"$opt" -fno-code -c UnrelatedGiven.hs

        cp LogicalEqualityPremisesClient.hs NestedProof.hs
        cat >> NestedProof.hs <<'HASKELL'

nested :: %L foreach (a %L :: Bool) -> (a :~: True) %L -> a :~: True
nested a eq = reuse a (reuse a eq)
HASKELL
        reject GHC-89317 nested-proof "$ghc" "${flags[@]}" -"$opt" -fno-code -c NestedProof.hs
        grep -Fq 'A logical equality argument must be Refl or a variable bound by a logical arrow.' nested-proof.log

        # The module, binding, argument modes and type stay the same here.
        # The programmatic declaration publishes only advisory totality.
        cp LogicalEqualityPremisesProvider.hi Checked.hi
        sed 's/:: %L foreach/:: %P foreach/' "$root/LogicalEqualityPremisesProvider.hs" \
            > LogicalEqualityPremisesProvider.hs
        "$ghc" "${flags[@]}" -"$opt" -fomit-interface-pragmas -fwrite-totality \
            -c LogicalEqualityPremisesProvider.hs
        rm LogicalEqualityPremisesProvider.hs
        "$ghc" -B"$libdir" --show-iface LogicalEqualityPremisesProvider.hi > Advisory.iface
        grep -Fq 'Totality: total' Advisory.iface
        if grep -Fq 'LogicalResult:' Advisory.iface; then
            cat Advisory.iface >&2
            exit 1
        fi
        if cmp -s Checked.hi LogicalEqualityPremisesProvider.hi; then
            printf '%s advisory interface unexpectedly matches the checked provider\n' "$opt" >&2
            exit 1
        fi

        # Keep the previously built checked client and enable recompilation.
        # A stale provider must invalidate that client's usage fingerprint.
        reject GHC-77138 stale-provider "$ghc" "${stable_flags[@]}" -"$opt" -c LogicalEqualityPremisesClient.hs

        sed -e 's/:: %L foreach/:: %P foreach/' \
            -e 's/(Refl, Refl)/(Refl, error "forged proof pair")/' \
            "$root/LogicalEqualityPremisesProvider.hs" > LogicalEqualityPremisesProvider.hs
        "$ghc" "${flags[@]}" -"$opt" -fomit-interface-pragmas -c LogicalEqualityPremisesProvider.hs
        rm LogicalEqualityPremisesProvider.hs
        reject GHC-77138 forged-result "$ghc" "${flags[@]}" -"$opt" -c LogicalEqualityPremisesClient.hs
    )
done
