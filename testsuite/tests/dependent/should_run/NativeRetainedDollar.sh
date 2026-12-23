#!/usr/bin/env bash
set -euo pipefail

ghc=$1
flags=(-B"$2" -v0 -fforce-recomp -package-env - -no-user-package-db
       -fdiagnostics-color=never -dcore-lint -dstg-lint)

reject() {
    local module=$1 code=$2 message=$3 status=0
    "$ghc" "${flags[@]}" -"$opt" -i -i../iface -fno-code -c "$module.hs" >diagnostic 2>&1 || status=$?
    if [[ $status != 1 ]] || ! grep -Fq "[GHC-$code]" diagnostic ||
       ! grep -Fq "$message" diagnostic; then
        cat diagnostic >&2
        return 1
    fi
}

for opt in O0 O2; do
    mkdir -p "$opt"/{iface,provider,client}
    cp NativeRetainedDollarLib.hs "$opt/provider/"
    cp NativeRetainedDollar{,Wrong,Raw,RawWrong,RawLinear}.hs "$opt/client/"
    (
        cd "$opt/provider"
        "$ghc" "${flags[@]}" -"$opt" -odir ../iface -hidir ../iface -c NativeRetainedDollarLib.hs
    )
    (
        cd "$opt/client"
        "$ghc" "${flags[@]}" -"$opt" -i -i../iface -c NativeRetainedDollar.hs
        "$ghc" "${flags[@]}" NativeRetainedDollar.o ../iface/NativeRetainedDollarLib.o -o client
        ./client
        reject NativeRetainedDollarWrong 83865 'Actual: Proxy (P False)'
        reject NativeRetainedDollarRawWrong 83865 'Actual: Proxy (P False)'
        reject NativeRetainedDollarRawLinear 18872 'arising from multiplicity of'
        reject NativeRetainedDollarRaw 83605 'Quick Look inference does not support this retained type yet'
    )
done
