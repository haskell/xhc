#!/usr/bin/env bash
set -euo pipefail

src=$(cd "$(dirname "$0")/fixtures" && pwd)
ghc=$1
libdir=$2
work=$PWD
variant=$3
provider=LocalProviderDirect
if [[ $variant == alias ]]; then provider=LocalProvider; fi
if [[ $variant == inline ]]; then provider=LocalProviderInline; fi
context_diagnostic='funext requires a signed logical declaration.'
flags=(-B"$libdir" -v0 -fforce-recomp -package-env - -no-user-package-db
       -fdiagnostics-color=never -dcore-lint -dstg-lint)
scope=(-ftotality-scope=logical)

binding_report() {
    awk -v name="$1" '
        $1 == name && $2 == "::" { active=1; next }
        /^[[:xdigit:]]+$/ && length($0) == 32 { active=0 }
        active && /Totality:|LogicalResult:|WithheldBody/ { print }
    ' "$2"
}

expect_rejection() {
    local mod=$1 code=$2 reason=$3
    local status=0
    "$ghc" "${flags[@]}" "${scope[@]}" -"$opt" -c "$mod.hs" > "$mod.stderr" 2>&1 || status=$?
    if [[ $status != 1 ]] || ! grep -Fq "$code" "$mod.stderr" || ! grep -Fq "$reason" "$mod.stderr"; then
        cat "$mod.stderr" >&2
        printf 'Expected %s under %s to report %s and %s\n' "$mod" "$opt" "$code" "$reason" >&2
        return 1
    fi
    printf '%s rejects %s for the expected reason\n' "$opt" "$mod"
}

for opt in O0 O1 O2; do
    mkdir -p "$work/$opt"
    (
        cd "$work/$opt"
        cp "$src"/{Indexed,DynamicProvider,ProgrammaticClient,Consumer}.hs .
        sed "s/^module $provider /module Provider /" "$src/$provider.hs" > Provider.hs
        "$ghc" "${flags[@]}" -ftotality-scope=all -fwrite-totality -"$opt" -c Indexed.hs
        rm Indexed.hs
        "$ghc" -B"$libdir" --show-iface Indexed.hi > Indexed.iface
        binding_report plus Indexed.iface | grep -Fx '  LogicalResult: certified' >/dev/null
        binding_report plusZero Indexed.iface | grep -Fx '  Totality: total' >/dev/null
        "$ghc" "${flags[@]}" "${scope[@]}" -"$opt" -c Provider.hs
        rm Provider.hs
        "$ghc" -B"$libdir" --show-iface Provider.hi > Provider.iface
        binding_report project Provider.iface | grep -Fx '  WithheldBody' >/dev/null
        if binding_report project Provider.iface | grep -Fq 'LogicalResult:'; then
            printf 'The dependent projection unexpectedly carries a logical result certificate\n' >&2
            exit 1
        fi
        "$ghc" "${flags[@]}" -"$opt" -c DynamicProvider.hs
        rm DynamicProvider.hs
        "$ghc" "${flags[@]}" "${scope[@]}" -"$opt" -c ProgrammaticClient.hs
        rm ProgrammaticClient.hs
        "$ghc" "${flags[@]}" -"$opt" -c Consumer.hs
        "$ghc" "${flags[@]}" {Indexed,Provider,DynamicProvider,ProgrammaticClient,Consumer}.o -rtsopts -o release-consumer
        timeout 30 ./release-consumer +RTS -M1G -RTS | tee Consumer.stdout
        printf '(1,2)\n(1,2)\nTrue\n' | diff -u - Consumer.stdout
        if [[ $variant == alias ]]; then exit 0; fi
        if [[ $variant == inline ]]; then
            cp "$src/ProgrammaticEndpointKind.hs" .
            expect_rejection ProgrammaticEndpointKind '[GHC-83865]' '%L ->'
            exit 0
        fi

        cp "$src"/{EndpointControls,DefinedEndpoint,PartialEndpoint}.hs .
        "$ghc" "${flags[@]}" -ftotality-scope=all -fwrite-totality -"$opt" -c EndpointControls.hs
        rm EndpointControls.hs
        "$ghc" -B"$libdir" --show-iface EndpointControls.hi > EndpointControls.iface
        binding_report defined EndpointControls.iface | grep -Fx '  LogicalResult: certified' >/dev/null
        binding_report partial EndpointControls.iface | grep -Fx '  Totality: unknown (no-decrease partial)' >/dev/null
        if binding_report partial EndpointControls.iface | grep -Fq 'LogicalResult:'; then
            printf 'The partial endpoint unexpectedly carries a logical result certificate\n' >&2
            exit 1
        fi
        for proof in definedAt partialAt; do
            binding_report "$proof" EndpointControls.iface | grep -Fx '  Totality: total' >/dev/null
        done
        "$ghc" "${flags[@]}" "${scope[@]}" -"$opt" -c DefinedEndpoint.hs

        cp "$src"/{PartialClient,RawEstablish,GenericContext,GenericArrowEscape,GenericEscape,PartialWitness}.hs .
        "$ghc" "${flags[@]}" -"$opt" -c GenericContext.hs
        rm GenericContext.hs
        sed 's/^module Provider /module ImportedProof /' "$src/Provider.hs" > ImportedProof.hs
        sed -e 's/^module [^(]*/module ProgrammaticIntroduction /' -e 's/:: %L foreach/:: %P foreach/' \
            "$src/$provider.hs" > ProgrammaticIntroduction.hs
        sed -e 's/DependentTypes, Logical/DependentTypes, LogicalTypes/' \
            -e 's/^module [^(]*/module LogicalTypesIntroduction /' -e 's/:: %L foreach/:: foreach/' \
            "$src/$provider.hs" > LogicalTypesIntroduction.hs
        sed -e 's/^module [^(]*/module ReturnHandle /' -e 's/funextAt w n/w/' \
            "$src/$provider.hs" > ReturnHandle.hs
        sed -e 's/^module [^(]*/module PartialBody /' -e 's/funextAt w n/(undefined :: Bool) `seq` funextAt w n/' \
            "$src/$provider.hs" > PartialBody.hs
        sed -e 's/^module [^(]*/module AliasHandle /' \
            -e 's/funextAt w n/let alias = w in funextAt alias n/' \
            "$src/$provider.hs" > AliasHandle.hs
        sed -e 's/^module [^(]*/module BoxHandle /' \
            -e 's/funextAt w n/case Just w of { Just _ -> funextAt w n; Nothing -> funextAt w n }/' \
            "$src/$provider.hs" > BoxHandle.hs
        sed -e 's/^module [^(]*/module InventHandle /' \
            -e 's/funextAt w n/funextAt undefined n/' \
            "$src/$provider.hs" > InventHandle.hs
        expect_rejection PartialClient '[GHC-89317]' 'A logical argument'
        expect_rejection ProgrammaticIntroduction '[GHC-93018]' "$context_diagnostic"
        expect_rejection LogicalTypesIntroduction '[GHC-93018]' "$context_diagnostic"
        expect_rejection RawEstablish '[GHC-93018]' 'Use funext @f @g proof'
        expect_rejection ImportedProof '[GHC-41850]' 'without a checked logical proof'
        expect_rejection ReturnHandle '[GHC-93018]' 'Use a scoped funext witness only as the first argument of funextAt.'
        expect_rejection AliasHandle '[GHC-93018]' 'Use a scoped funext witness only as the first argument of funextAt.'
        expect_rejection BoxHandle '[GHC-93018]' 'Use a scoped funext witness only as the first argument of funextAt.'
        expect_rejection InventHandle '[GHC-93018]' 'Use funextAt with an in-scope funext witness and one logical index.'
        expect_rejection GenericArrowEscape '[GHC-89317]' 'Logical type violates predicative universe stratification:'
        expect_rejection GenericEscape '[GHC-93018]' 'Use a scoped funext witness only as the first argument of funextAt.'
        expect_rejection PartialWitness '[GHC-41850]' 'The proof argument of funext could not be verified:'
        expect_rejection PartialBody '[GHC-77138]' 'Cannot check the logical definition'
        expect_rejection PartialEndpoint '[GHC-93018]' 'GHC could not verify a logical result for this funext endpoint:'
    )
done
