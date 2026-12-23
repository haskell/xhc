#!/usr/bin/env bash
set -euo pipefail

ghc=$1
libdir=$2
root=$PWD
flags=(-B"$libdir" -v0 -fforce-recomp -package-env - -no-user-package-db
       -fdiagnostics-color=never -dcore-lint -dstg-lint)

for opt in O0 O2; do
    for mode in strict bang; do
        out=$root/$opt/$mode
        mkdir -p "$out"/{provider,iface,caller}
        cp SystemDEStrictLogicalProvider.hs "$out/provider/"
        cp SystemDEStrictLogical.hs "$out/caller/"
        mode_flags=(-XStrict)
        if [[ $mode == bang ]]; then mode_flags=(-XNoStrict -DEXPLICIT_BANG); fi
        (
            cd "$out/provider"
            "$ghc" "${flags[@]}" -"$opt" "${mode_flags[@]}" -fomit-interface-pragmas \
                -fno-write-source-equations -hidir ../iface -odir ../iface -c SystemDEStrictLogicalProvider.hs
        )
        (
            cd "$out/caller"
            "$ghc" "${flags[@]}" -"$opt" -i../iface -c SystemDEStrictLogical.hs
            "$ghc" "${flags[@]}" ../iface/SystemDEStrictLogicalProvider.o SystemDEStrictLogical.o -o control
            ./control
        )
    done
done

for mode in lazy deferred retained-strict retained-bang; do
    case $mode in
        lazy) options=(-XStrict -DLAZY_LOGICAL) ;;
        deferred) options=(-XStrict -fdefer-type-errors) ;;
        retained-strict) options=(-XStrict -DSTRICT_RETAINED) ;;
        retained-bang) options=(-XNoStrict -DBANG_RETAINED) ;;
    esac
    status=0
    "$ghc" "${flags[@]}" "${options[@]}" -fno-code -c SystemDEStrictLogicalProvider.hs \
        > "$mode.log" 2>&1 || status=$?
    if [[ $status != 1 ]] || ! grep -Fq '[GHC-89317]' "$mode.log"; then
        cat "$mode.log"
        exit 1
    fi
done
grep -Fq 'A logical arrow requires a variable parameter.' lazy.log
grep -Fq 'Logical arrows require immediate type errors' deferred.log
grep -Fq 'This use of a logical arrow requires an unsupported function wrapper.' retained-strict.log
grep -Fq 'A logical arrow requires a variable parameter.' retained-bang.log
