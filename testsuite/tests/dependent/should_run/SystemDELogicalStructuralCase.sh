#!/usr/bin/env bash
set -euo pipefail

ghc=$1
libdir=$2
root=$PWD
flags=(-B"$libdir" -v0 -fforce-recomp -package-env - -no-user-package-db
       -fdiagnostics-color=never -dcore-lint -dstg-lint)

for opt in O0 O2; do
    mkdir "$opt"
    (
        cd "$opt"
        cp "$root/"{SystemDELogicalStructuralCase,SystemDELogicalLetClient}.hs .
        flags+=(-"$opt")
        "$ghc" "${flags[@]}" -main-is SystemDELogicalStructuralCase SystemDELogicalStructuralCase.hs -o logical
        ./logical

        for variant in MISSING PROGRAMMATIC_SCRUTINEE PROGRAMMATIC_FIELD BOTTOM_FIELD LAZY_PATTERN NESTED_PATTERN; do
            status=0
            "$ghc" "${flags[@]}" -fno-code -D"$variant" SystemDELogicalStructuralCase.hs \
                >"$variant.log" 2>&1 || status=$?
            if [[ $status != 1 ]] || ! grep -Fq '[GHC-89317]' "$variant.log"; then
                cat "$variant.log" >&2
                printf 'Expected GHC-89317 for %s with exit 1, got exit %s\n' "$variant" "$status" >&2
                exit 1
            fi
        done
        for strict in -XStrict -XNoStrict; do
            "$ghc" "${flags[@]}" "$strict" -i. -c -fno-code SystemDELogicalLetClient.hs
            for variant in UNUSED_PROGRAMMATIC SHADOWED_LET RECURSIVE_LET PARTIAL_FIELD_LET LAMBDA_ARGUMENT LAMBDA_BODY UNKNOWN_FUNCTION; do
                status=0
                "$ghc" "${flags[@]}" "$strict" -i. -c -fno-code -D"$variant" SystemDELogicalLetClient.hs \
                    >"$variant.log" 2>&1 || status=$?
                if [[ $status != 1 ]] || ! grep -Fq '[GHC-89317]' "$variant.log"; then
                    cat "$variant.log" >&2
                    exit 1
                fi
            done
        done

        mkdir provider-internal client
        "$ghc" "${flags[@]}" -c SystemDELogicalStructuralCase.hs -outputdir provider-internal
        cp "$root/SystemDELogicalComputedCase.hs" client/Main.hs
        (
            cd client
            # The known constructor makes one alternative redundant at runtime.
            "$ghc" "${flags[@]}" -Wno-overlapping-patterns -i -i../provider-internal -c Main.hs
            "$ghc" "${flags[@]}" Main.o ../provider-internal/SystemDELogicalStructuralCase.o -o computed
            ./computed
            for variant in CASE_{PROGRAMMATIC,BOTTOM,MISSING,DUPLICATE,EARLY_DEFAULT,FALLBACK,GUARD} \
                           ABSTRACTION_{ARGUMENT,BODY,NAMED}; do
                static=()
                if [[ $variant == CASE_* ]]; then
                    # The direct call permits a programmatic Boolean. Keep the
                    # same operand in a longer spine to check the static rule.
                    "$ghc" "${flags[@]}" -i -i../provider-internal -c -fno-code -D"$variant" Main.hs \
                        >"$variant.direct.log" 2>&1 || { cat "$variant.direct.log"; exit 1; }
                    static+=(-DSTATIC_BOOL_ARGUMENT)
                fi
                status=0
                "$ghc" "${flags[@]}" -i -i../provider-internal -c -fno-code -D"$variant" "${static[@]}" Main.hs \
                    >"$variant.log" 2>&1 || status=$?
                if [[ $status != 1 ]] || ! grep -Fq '[GHC-89317]' "$variant.log"; then
                    cat "$variant.log" >&2
                    printf 'Expected GHC-89317 for %s with exit 1, got exit %s\n' "$variant" "$status" >&2
                    exit 1
                fi
            done
        )
        if [[ $opt == O2 ]]; then
            grep -Fm1 '[GHC-89317]' MISSING.log
        fi
    )
done
