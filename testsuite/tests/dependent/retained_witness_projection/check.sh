#!/usr/bin/env bash
set -euo pipefail

src=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)
ghc=("$(realpath "$1")")
if [[ $# -ge 2 ]]; then ghc+=("-B$2"); fi
flags=(-XGHC2024 -no-user-package-db -package-env - -package ghc-experimental
       -v0 -fforce-recomp -fdiagnostics-color=never -i -dcore-lint -dstg-lint)
run=$(mktemp -d "$src/run.XXXXXXXX")

compile() {
    "${ghc[@]}" "${flags[@]}" -O"$opt" -c "$@"
}

reject() {
    local file=$1 code=$2
    shift 2
    if compile -i../providers "$file" "$@" >"$file.log" 2>&1; then
        echo "Unexpected acceptance at -O$opt: $file" >&2
        return 1
    fi
    if ! grep -Eq "\[GHC-($code)\]" "$file.log"; then
        cat "$file.log" >&2
        return 1
    fi
}

for opt in 0 2; do
    root="$run/O$opt"
    mkdir -p "$root"/{providers,client}
    (
        cd "$root"
        compile "$src/SigmaBasis.hs" -outputdir providers
        compile "$src/PacketWitness.hs" -iproviders -outputdir providers
        compile "$src/PacketControls.hs" -iproviders -outputdir providers
        compile "$src/PacketRuled.hs" -iproviders -outputdir providers
        compile "$src/ParcelLocal.hs" -outputdir providers

        "${ghc[@]}" --show-iface providers/PacketWitness.hi >witness.iface
        "${ghc[@]}" --show-iface providers/PacketControls.hi >controls.iface
        "${ghc[@]}" --show-iface providers/PacketRuled.hi >ruled.iface
        grep -Fq 'axiom D:T:packetWitness ::' witness.iface
        grep -Fq 'axiom D:T:#witness:packetWitness ::' witness.iface
        grep -Fq 'type family T:plainWitness arg where' controls.iface
        grep -Fq 'type family T:#witness:plainWitness arg where' controls.iface
        # The interface retains standalone axioms for Core casts. A withheld
        # family must have no equation or axiom in its own declaration.
        if grep -Eq '^[[:space:]]+axiom D:T:(#witness:)?plainWitness$|axiom D:T:(#witness:)?(strictWitness|ruledWitness) ::' \
            controls.iface ruled.iface; then
            cat controls.iface ruled.iface >&2
            exit 1
        fi

        cd client
        cp "$src/"{PacketNamed,PacketWired,PacketWrong,PacketOther,Main}.hs .
        compile -i../providers PacketNamed.hs
        compile -i../providers PacketWired.hs
        compile -i. -i../providers Main.hs
        "${ghc[@]}" -v0 -no-user-package-db -package-env - -rtsopts -package ghc-experimental \
            Main.o PacketNamed.o PacketWired.o ../providers/{SigmaBasis,PacketWitness}.o -o probe
        result=$(timeout 30 ./probe +RTS -M1G -RTS)
        if [[ $result != '(False,False,True,False,True)' ]]; then
            echo "Unexpected runtime result at -O$opt: $result" >&2
            exit 1
        fi

        reject PacketWrong.hs '05617|83865'
        reject PacketOther.hs '18872|25897|83865'
        grep -Eq 'OtherPayload|OtherPacket' PacketOther.hs.log
        for selector in plainWitness strictWitness ruledWitness; do
            imported="$selector (..)"
            provider=PacketControls
            if [[ $selector == plainWitness ]]; then imported=$selector; fi
            if [[ $selector == ruledWitness ]]; then provider=PacketRuled; fi
            sed -e 's/PacketNamed/Rejected/g' \
                -e "s/import PacketWitness (packetWitness (\.\.))/import $provider ($imported)/" \
                -e "s/packetWitness /$selector /g" PacketNamed.hs >Rejected.hs
            reject Rejected.hs '05617|83865' -fenable-rewrite-rules -Wno-missing-body-imports
        done
        echo "PASS specialized retained witness at -O$opt"
    )
done
