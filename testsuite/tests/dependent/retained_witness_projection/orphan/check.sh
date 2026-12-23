#!/usr/bin/env bash
set -euo pipefail

src=$(cd -- "$(dirname -- "$0")" && pwd)
ghc=("$(realpath "$1")")
if [[ $# -ge 2 ]]; then ghc+=("-B$2"); fi
flags=(-XGHC2024 -no-user-package-db -package-env - -package ghc-experimental
       -v0 -fforce-recomp -fdiagnostics-color=never -i)
run=$(mktemp -d "$src/run.XXXXXXXX")

compile() {
    "${ghc[@]}" "${flags[@]}" -O"$opt" -fenable-rewrite-rules -fno-omit-interface-pragmas -fno-ignore-interface-pragmas -dcore-lint -dstg-lint -c "$@"
}

status=0
for opt in 0 2; do
    root="$run/O$opt"
    providers="$root/providers"
    mkdir -p "$providers"
    compile "$src/SigmaBasis.hs" -outputdir "$providers" >"$root/basis.log" 2>&1
    compile "$src/PacketWitness.hs" -i"$providers" -outputdir "$providers" >"$root/provider.log" 2>&1
    "${ghc[@]}" --show-iface "$providers/PacketWitness.hi" >"$root/provider.iface"
    grep -Fq 'axiom D:T:packetWitness ::' "$root/provider.iface"
    grep -Fq 'axiom D:T:#witness:packetWitness ::' "$root/provider.iface"

    for arm in no-rule orphan-rule; do
        variant="$root/$arm"
        rules="$variant/rules"
        client="$variant/client"
        mkdir -p "$rules" "$client"
        compile "$src/$arm/PacketRules.hs" -i"$providers" -ohi "$rules/PacketRules.hi" -o "$rules/PacketRules.o" >"$variant/rules.log" 2>&1
        "${ghc[@]}" --show-iface "$rules/PacketRules.hi" >"$variant/rules.iface"
        if [[ $arm == orphan-rule ]]; then
            grep -Fq 'orphan-packetWitness' "$variant/rules.iface"
        fi
        (
            cd "$client"
            cp "$src/"{PacketNamed,PacketWired,Main}.hs .
            compile -i"$providers" -i"$rules" PacketWired.hs >wired.log 2>&1
            if compile -i"$providers" -i"$rules" PacketNamed.hs >named.log 2>&1; then
                if [[ $arm == orphan-rule ]]; then
                    printf 'FAIL -O%s: dependent use accepted with orphan rule\n' "$opt"
                    touch "$variant/unexpected"
                else
                    printf 'PASS -O%s: dependent use accepts without orphan rule\n' "$opt"
                fi
            else
                if [[ $arm == no-rule ]]; then
                    cat named.log >&2
                    exit 1
                fi
                if grep -Fq 'A rewrite rule can change the result of' named.log &&
                   grep -Fq 'packetWitness' named.log; then
                    printf 'PASS -O%s: dependent use rejects the conflicting orphan rule\n' "$opt"
                else
                    cat named.log >&2
                    printf 'FAIL -O%s: dependent use failed without naming the conflicting rule target\n' "$opt"
                    touch "$variant/unexpected"
                fi
            fi
            compile -ddump-rule-firings -i"$providers" -i"$rules" Main.hs >runtime.core 2>&1
            "${ghc[@]}" -v0 -no-user-package-db -package-env - -rtsopts -package ghc-experimental \
                Main.o "$rules/PacketRules.o" "$providers/SigmaBasis.o" "$providers/PacketWitness.o" -o probe
            timeout 30 ./probe +RTS -M1G -RTS >runtime.stdout
            if [[ $arm == no-rule ]]; then
                grep -Fxq True runtime.stdout
            elif [[ $opt == 2 ]]; then
                grep -Fq 'Rule fired: orphan-packetWitness' runtime.core
                grep -Fxq False runtime.stdout
            fi
        )
        if [[ -e "$variant/unexpected" ]]; then status=1; fi
    done
done
exit "$status"
