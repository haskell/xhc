#!/usr/bin/env bash
set -euo pipefail

ghc=$1
libdir=$2
root=$PWD
flags=(-B"$libdir" -v0 -fforce-recomp -package-env - -no-user-package-db
       -fdiagnostics-color=never -fdiagnostics-show-caret -dcore-lint -dstg-lint)

reject() {
    local diagnostic=$1 status=0
    shift
    "$ghc" "${flags[@]}" -fno-code -c "$@" >reject.log 2>&1 || status=$?
    if [[ $status != 1 ]] || ! grep -Fq "[$diagnostic]" reject.log; then
        cat reject.log >&2
        printf 'Expected %s with exit 1, got exit %s\n' "$diagnostic" "$status" >&2
        return 1
    fi
}

expect_text() {
    if ! grep -Fq "$1" reject.log; then
        cat reject.log >&2
        printf 'Expected diagnostic excerpt: %s\n' "$1" >&2
        return 1
    fi
}

expect_source() {
    local file=$1 excerpt=$2 row
    row=$(grep -nFx "$excerpt" "$file" | cut -d: -f1)
    expect_text "$file:$row:"
    expect_text "$excerpt"
}

operand_message='A logical type argument must be a finite tree of promoted constructors and variables bound by a logical forall.'
implicit_message='A logical forall argument must be supplied with explicit type application (@).'

for opt in O0 O2; do
    mkdir "$opt"
    (
        cd "$opt"
        flags+=(-"$opt")
        cp "$root/SystemDEErasedLogical.hs" .
        "$ghc" "${flags[@]}" SystemDEErasedLogical.hs -o logical
        ./logical

        for variant in PROGRAMMATIC WILDCARD; do
            reject GHC-43987 -D"$variant" SystemDEErasedLogical.hs
            expect_text "$operand_message"
        done
        reject GHC-43987 -DNO_ARGUMENT SystemDEErasedLogical.hs
        expect_text "$implicit_message"
        reject GHC-43987 -DBAD_DOMAIN SystemDEErasedLogical.hs
        expect_text 'An erased logical binder requires a closed lifted structural kind.'
        expect_source SystemDEErasedLogical.hs 'wrong :: forall (c %L :: Bool -> Bool). Proxy c'
        if [[ $opt == O0 ]]; then
            grep -Fm1 '[GHC-43987]' reject.log
        fi
        reject GHC-43987 -DOPEN_DOMAIN SystemDEErasedLogical.hs
        expect_text 'An erased logical binder requires a closed lifted structural kind.'
        reject GHC-43987 -DBAD_FORMATION -XRankNTypes SystemDEErasedLogical.hs
        expect_text 'Write it in the outer forall or after plain arrows with monomorphic arguments.'
        expect_source SystemDEErasedLogical.hs 'wrong :: (forall a. a -> a) -> (forall (c %L :: Colour). Proxy c)'
        reject GHC-83865 -DWRONG_KIND SystemDEErasedLogical.hs
        reject GHC-39999 -DAMBIGUOUS SystemDEErasedLogical.hs
        grep -Eiq 'ambiguous|ambiguity' reject.log

        # Give the consumer only the interface and object, with no provider source.
        mkdir provider interfaces client
        cp "$root/SystemDEErasedLogicalProvider.hs" provider/
        (
            cd provider
            "$ghc" "${flags[@]}" -fomit-interface-pragmas -fno-write-source-equations \
                -hidir ../interfaces -odir ../interfaces -c SystemDEErasedLogicalProvider.hs
        )
        "$ghc" -B"$libdir" --show-iface interfaces/SystemDEErasedLogicalProvider.hi > provider.iface
        grep -Fq 'forall (c %L :: Colour).' provider.iface
        grep -Fq 'forall (n %L :: Nat).' provider.iface
        grep -FA4 '  checkedAfter ::' provider.iface | grep -Fq 'forall (n %L :: Nat).'
        grep -FA5 '  checkedAfterTwo ::' provider.iface | grep -Fq 'forall (index %L :: Nat).'
        (
            cd client
            cp "$root/SystemDEErasedLogicalClient.hs" .
            "$ghc" "${flags[@]}" -i../interfaces -c SystemDEErasedLogicalClient.hs
            "$ghc" "${flags[@]}" SystemDEErasedLogicalClient.o \
                ../interfaces/SystemDEErasedLogicalProvider.o -o logical
            ./logical

            for variant in PROGRAMMATIC WILDCARD WILDCARD_TAIL FAMILY_TAIL PROGRAMMATIC_PARAMETER FAMILY_PARAMETER; do
                reject GHC-43987 -i../interfaces -D"$variant" SystemDEErasedLogicalClient.hs
                expect_text "$operand_message"
            done
            reject GHC-43987 -i../interfaces -DPROGRAMMATIC_TAIL SystemDEErasedLogicalClient.hs
            expect_text "$operand_message"
            expect_source SystemDEErasedLogicalClient.hs "wrongNat = Paint.checkedNat @('Paint.Succ n)"
            for variant in NO_ARGUMENT NO_NAT_ARGUMENT; do
                reject GHC-43987 -i../interfaces -D"$variant" SystemDEErasedLogicalClient.hs
                expect_text "$implicit_message"
            done
            expect_source SystemDEErasedLogicalClient.hs 'wrongNat = Paint.checkedNat'
            reject GHC-83865 -i../interfaces -DWRONG_TAIL_KIND SystemDEErasedLogicalClient.hs
            for variant in PROGRAMMATIC_AFTER WILDCARD_AFTER PROGRAMMATIC_AFTER_TWO WILDCARD_AFTER_TWO; do
                reject GHC-43987 -i../interfaces -D"$variant" SystemDEErasedLogicalClient.hs
                expect_text "$operand_message"
            done
            for variant in OMITTED_AFTER PARTIAL_AFTER OMITTED_AFTER_TWO PARTIAL_AFTER_TWO; do
                reject GHC-43987 -i../interfaces -D"$variant" SystemDEErasedLogicalClient.hs
                expect_text "$implicit_message"
            done
            reject GHC-83865 -i../interfaces -DWRONG_AFTER_KIND SystemDEErasedLogicalClient.hs

            cat > Deferred.hs <<'HASKELL'
{-# LANGUAGE DataKinds, TypeApplications #-}
module Deferred (result) where
import Data.Proxy (Proxy)
import qualified SystemDEErasedLogicalProvider as Nat
result :: Proxy ('Nat.Succ 'Nat.Zero)
result = Nat.checkedNat @('Nat.Succ 'Nat.Zero)
HASKELL
            reject GHC-43987 -i../interfaces -fdefer-type-errors Deferred.hs
            expect_text 'Erased logical binders require immediate type errors, unbound variable errors, and typed hole errors.'
            expect_source Deferred.hs "result = Nat.checkedNat @('Nat.Succ 'Nat.Zero)"

            cat > Quoted.hs <<'HASKELL'
{-# LANGUAGE DataKinds, TemplateHaskellQuotes, TypeApplications #-}
module Quoted (result) where
import Data.Proxy (Proxy)
import Language.Haskell.TH.Syntax (Code, Q)
import qualified SystemDEErasedLogicalProvider as Nat
result :: Code Q (Proxy ('Nat.Succ 'Nat.Zero))
result = [|| Nat.checkedNat @('Nat.Succ 'Nat.Zero) ||]
HASKELL
            reject GHC-43987 -i../interfaces Quoted.hs
            expect_text 'An explicit logical type argument cannot be checked in a typed quotation.'
            expect_source Quoted.hs "result = [|| Nat.checkedNat @('Nat.Succ 'Nat.Zero) ||]"
        )
    )
done
