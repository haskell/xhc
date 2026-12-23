#!/usr/bin/env bash
set -euo pipefail

compiler=$1
libdir=$2
scratch=$PWD
for opt in O0 O2; do
    here=$scratch/$opt
    mkdir -p "$here/provider" "$here/client"
    cp NativeInlinedResultCaseProv.hs "$here/provider/"
    cp NativeInlinedResultCase.hs NativeInlinedResultCaseReject.hs "$here/client/"
    flags=(-B"$libdir" -"$opt" -v0 -fforce-recomp -i"$here/provider" -package-env -
           -no-user-package-db -fdiagnostics-color=never -dcore-lint -dstg-lint)
    (
        cd "$here/provider"
        "$compiler" "${flags[@]}" -c NativeInlinedResultCaseProv.hs
        mv NativeInlinedResultCaseProv.hs "$here/"
    )
    (
        cd "$here/client"
        "$compiler" "${flags[@]}" -c NativeInlinedResultCase.hs
        "$compiler" "${flags[@]}" -rtsopts "$here/provider/NativeInlinedResultCaseProv.o" \
            NativeInlinedResultCase.o -o control
        timeout 30 ./control +RTS -M1G -RTS
        for variant in WILDCARD NESTED_FIELD CHANGED_BODY; do
            if "$compiler" "${flags[@]}" -D"$variant" -c NativeInlinedResultCaseReject.hs >"$variant.log" 2>&1; then
                echo "expected rejection: $variant"
                exit 1
            fi
            case "$variant:$opt" in
                NESTED_FIELD:O2)
                    grep -Fq '[GHC-70566]' "$variant.log" &&
                    grep -Fq 'case on the rigid argument payload' "$variant.log" ||
                        { cat "$variant.log"; exit 1; }
                    ;;
                *)
                    grep -Fq '[GHC-83865]' "$variant.log" &&
                    grep -Fq 'In the expression: Refl' "$variant.log" ||
                        { cat "$variant.log"; exit 1; }
                    ;;
            esac
        done
    )
done
