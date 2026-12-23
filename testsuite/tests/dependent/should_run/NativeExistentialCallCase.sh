#!/usr/bin/env bash
set -euo pipefail

compiler=$1
libdir=$2
scratch=$PWD
for opt in O0 O2; do
    here=$scratch/$opt
    mkdir -p "$here/provider" "$here/client"
    cp "$scratch/NativeExistentialCallCaseProv.hs" "$here/provider/"
    cp "$scratch/NativeExistentialCallCase.hs" "$scratch/NativeExistentialCallCaseReject.hs" "$here/client/"
    flags=(-B"$libdir" -"$opt" -v0 -fforce-recomp -i"$here/provider" -package-env - -no-user-package-db
           -fdiagnostics-color=never -dcore-lint -dstg-lint)
    (
        cd "$here/provider"
        "$compiler" "${flags[@]}" -c NativeExistentialCallCaseProv.hs
        mv NativeExistentialCallCaseProv.hs "$here/"
    )
    (
        cd "$here/client"
        "$compiler" "${flags[@]}" -c NativeExistentialCallCase.hs
        "$compiler" "${flags[@]}" -rtsopts "$here/provider/NativeExistentialCallCaseProv.o" \
            NativeExistentialCallCase.o -o control
        timeout 30 ./control +RTS -M1G -RTS
        if "$compiler" "${flags[@]}" -c NativeExistentialCallCaseReject.hs > reject.log 2>&1; then
            echo "expected rejection: NativeExistentialCallCaseReject"
            exit 1
        fi
        if ! grep -Fq '[GHC-83605]' reject.log; then
            cat reject.log
            exit 1
        fi
    )
done
