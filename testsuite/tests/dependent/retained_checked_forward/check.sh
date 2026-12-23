#!/usr/bin/env bash
set -euo pipefail

src=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)
ghc=("$(realpath "${1:?expected compiler}")")
if [[ $# -ge 2 ]]; then ghc+=("-B$2"); fi
run=$(mktemp -d "$src/forward.XXXXXXXX")
flags=(-XGHC2024 -no-user-package-db -package-env - -v0 -fforce-recomp -i
       -fdiagnostics-color=never -Wno-missing-body-imports -dcore-lint -dstg-lint)

for opt in 0 2; do
    for exposure in checked opaque; do
        variant="$run/O$opt/$exposure"
        mkdir -p "$variant"/{provider,consumer}
        (
            cd "$variant"
            if [[ $exposure == opaque ]]; then
                sed 's/produce (\.\.)/produce/' "$src/Callee.hs" >Callee.hs
                sed -e 's/produceAll (\.\.)/produceAll/' -e 's/tag (\.\.)/tag/' "$src/AllCallee.hs" >AllCallee.hs
                sed -e 's/invert (\.\.)/invert/' -e 's/flipBit (\.\.)/flipBit/' \
                    "$src/NestedProvider.hs" >NestedProvider.hs
            else
                cp "$src/"{Callee,AllCallee,NestedProvider}.hs .
            fi
            compile() {
                "${ghc[@]}" "${flags[@]}" -O"$opt" -fenable-rewrite-rules \
                    -fno-omit-interface-pragmas -fno-ignore-interface-pragmas -c "$@"
            }
            compile Callee.hs -outputdir provider
            compile "$src/Caller.hs" -iprovider -outputdir provider
            compile AllCallee.hs -outputdir provider
            compile "$src/AllCaller.hs" -iprovider -outputdir provider
            compile NestedProvider.hs -outputdir provider
            compile "$src/NestedCaller.hs" -iprovider -outputdir provider
            "${ghc[@]}" --show-iface provider/NestedProvider.hi >NestedProvider.iface
            "${ghc[@]}" --show-iface provider/NestedCaller.hi >NestedCaller.iface
            "${ghc[@]}" --show-iface provider/AllCaller.hi >AllCaller.iface
            "${ghc[@]}" --show-iface provider/Callee.hi >Callee.iface
            "${ghc[@]}" --show-iface provider/Caller.hi >Caller.iface
            if [[ $exposure == checked ]]; then
                grep -Eq '^[[:space:]]+axiom D:(early:)?T:produce$' Callee.iface || {
                    cat Callee.iface >&2
                    exit 1
                }
            elif grep -Eq '^[[:space:]]+axiom D:(early:)?T:produce$' Callee.iface; then
                cat Callee.iface >&2
                exit 1
            fi
            cd consumer
            cp "$src/"{Proof,WrongDomain,WrongResult,WrongOrder,OrderRun,AllProof,DropProof,AllWrongDomain,AllWrongResult}.hs .
            cp "$src/"{NestedProof,NestedWrong,NestedWrongKind,NestedRuleProof,NestedRun}.hs .
            reject() {
                local file=$1 codes=$2
                shift 2
                if compile -i../provider "$file" "$@" >"$file.log" 2>&1 ||
                   ! grep -Eq "\\[GHC-($codes)\\]" "$file.log" ||
                   grep -Eqi 'panic!|internal error' "$file.log"; then
                    cat "$file.log" >&2
                    return 1
                fi
            }
            if [[ $exposure == checked ]]; then
                compile -i../provider Proof.hs >Proof.log 2>&1 || { cat Proof.log >&2; exit 1; }
                grep -Eq '^[[:space:]]+axiom D:(early:)?T:forward$' ../Caller.iface
                reject WrongResult.hs '05617|83865'

                grep -Eq '^[[:space:]]+axiom D:(early:)?T:forwardSwap$' ../Caller.iface
                reject WrongOrder.hs '05617|83865'
                grep -Fq 'wrongOrder _ _ _ = Refl' WrongOrder.hs.log

                compile -i../provider OrderRun.hs
                "${ghc[@]}" -v0 -no-user-package-db -package-env - -rtsopts \
                    OrderRun.o ../provider/{Callee,Caller}.o -o order-probe
                timeout 30 ./order-probe +RTS -M1G -RTS >order.stdout
                grep -Fxq '((False,True),(True,False))' order.stdout

                mkdir ../rules
                compile -i../provider "$src/Rules.hs" -ohi ../rules/Rules.hi -o ../rules/Rules.o
                "${ghc[@]}" --show-iface ../rules/Rules.hi >rules.iface
                grep -Fq 'change-produce' rules.iface
                sed -e 's/module Proof/module RuledProof/' \
                    -e '/^import Callee/i import Rules ()' Proof.hs >RuledProof.hs
                reject RuledProof.hs 83605 -i../rules
                grep -Fq 'A rewrite rule can change the result of' RuledProof.hs.log
                grep -Fq 'produce' RuledProof.hs.log
            else
                reject Proof.hs '05617|83865'
                if grep -Eq '^[[:space:]]+axiom D:(early:)?T:forward$' ../Caller.iface; then
                    cat ../Caller.iface >&2
                    exit 1
                fi
            fi
            reject WrongDomain.hs '18872|25897|83865'
            if [[ $exposure == checked ]]; then
                for fixture in AllProof DropProof; do
                    compile -i../provider "$fixture.hs" >"$fixture.log" 2>&1 || { cat "$fixture.log" >&2; exit 1; }
                done
                reject AllWrongDomain.hs 83865
                reject AllWrongResult.hs 83865
                grep -Fq 'wrongResult _ _ = Refl' AllWrongResult.hs.log
            else
                reject AllProof.hs '05617|83605|83865'
                reject DropProof.hs '05617|83605|83865'
            fi
            grep -Fq 'type role Indexed nominal' ../NestedProvider.iface
            grep -Fq 'type role Out phantom' ../NestedProvider.iface
            for owner in seed produce producePair pickIndexed pickPhantom; do
                grep -Eq "^[[:space:]]+axiom D:(early:)?T:$owner$" ../NestedProvider.iface
            done
            for owner in known ordered soleDirect soleGhostDirect; do
                grep -Eq "^[[:space:]]+axiom D:(early:)?T:$owner$" ../NestedCaller.iface
            done
            if [[ $exposure == checked ]]; then
                grep -Eq '^[[:space:]]+axiom D:(early:)?T:invert$' ../NestedProvider.iface
                grep -Eq '^[[:space:]]+axiom D:(early:)?T:flipBit$' ../NestedProvider.iface
                for owner in computed soleComputed soleGhostComputed; do
                    grep -Eq "^[[:space:]]+axiom D:(early:)?T:$owner$" ../NestedCaller.iface
                done
                for fixture in NestedProof NestedRuleProof; do
                    compile -i../provider "$fixture.hs" >"$fixture.log" 2>&1 || { cat "$fixture.log" >&2; exit 1; }
                done
                reject NestedWrong.hs 83865
                grep -Fq 'wrongPayload _ _ = Refl' NestedWrong.hs.log
                grep -Fq 'wrongOrder _ _ _ = Refl' NestedWrong.hs.log
                grep -Fq 'wrongSolePayload _ = Refl' NestedWrong.hs.log
                grep -Fq 'wrongSoleGhostPayload _ = Refl' NestedWrong.hs.log
                reject NestedWrongKind.hs '18872|25897|83865'
                wrong_kind=$(tr '\n' ' ' <NestedWrongKind.hs.log | tr -s ' ')
                grep -Fq 'Expected kind ‘NestedProvider.Out b’, but ‘pickPhantom True (flipBit b)’ has kind ‘NestedProvider.Out True’' <<<"$wrong_kind"
                compile -i../provider "$src/NestedRules.hs" -ohi ../rules/NestedRules.hi -o ../rules/NestedRules.o
                "${ghc[@]}" --show-iface ../rules/NestedRules.hi >nested-rules.iface
                grep -Fq 'change-invert' nested-rules.iface
                sed -e 's/module NestedRuleProof/module RuledNestedProof/' \
                    -e '/^import NestedCaller/i import NestedRules ()' NestedRuleProof.hs >RuledNestedProof.hs
                reject RuledNestedProof.hs 83605 -i../rules
                grep -Fq 'A rewrite rule can change the result of' RuledNestedProof.hs.log
                grep -Fq 'NestedProvider.invert' RuledNestedProof.hs.log
            else
                reject NestedProof.hs '05617|83605|83865'
                if grep -Eq '^[[:space:]]+axiom D:(early:)?T:(invert|flipBit)$' ../NestedProvider.iface ||
                   grep -Eq '^[[:space:]]+axiom D:(early:)?T:(computed|soleComputed|soleGhostComputed)$' ../NestedCaller.iface; then
                    cat ../NestedProvider.iface ../NestedCaller.iface >&2
                    exit 1
                fi
            fi
            compile -i../provider NestedRun.hs
            "${ghc[@]}" -v0 -no-user-package-db -package-env - -rtsopts \
                NestedRun.o ../provider/{NestedProvider,NestedCaller}.o -o nested-probe
            timeout 30 ./nested-probe +RTS -M1G -RTS >nested.stdout
            grep -Fxq '(True,(False,False),(True,True),(True,True),(False,False),(True,False),(False,True))' nested.stdout
            grep -Fxq '(False,True,(True,True),(False,True))' nested.stdout
            for owner in allForward dropFromResult; do
                if grep -Eq "^[[:space:]]+axiom D:(early:)?T:$owner$" ../AllCaller.iface; then
                    [[ $exposure == checked ]] || { cat ../AllCaller.iface >&2; exit 1; }
                elif [[ $exposure == checked ]]; then
                    cat ../AllCaller.iface >&2
                    exit 1
                fi
            done
        )
    done
    printf 'PASS checked retained forwarding at -O%s\n' "$opt"
done
