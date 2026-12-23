#!/usr/bin/env bash
set -euo pipefail

src=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)
ghc=("$(realpath "${1:?expected compiler}")" "-B${2:?expected library directory}")
run=$(mktemp -d "$src/open-callback.XXXXXXXX")
flags=(-XGHC2024 -no-user-package-db -package-env - -v0 -fforce-recomp -i
       -fdiagnostics-color=never -dcore-lint -dstg-lint)

for opt in 0 2; do
    for exposure in exported withheld app_withheld; do
        variant="$run/O$opt/$exposure"
        mkdir -p "$variant"/{provider,client}
        (
            cd "$variant/provider"
            if [[ $exposure == withheld ]]; then
                sed 's/kon (\.\.)/kon/; s/konPair (\.\.)/konPair/; s/konStrict (\.\.)/konStrict/' "$src/Provider.hs" > Provider.hs
            elif [[ $exposure == app_withheld ]]; then
                sed 's/app (\.\.)/app/' "$src/Provider.hs" > Provider.hs
            else
                cp "$src/Provider.hs" .
            fi
            "${ghc[@]}" "${flags[@]}" -O"$opt" -fwrite-source-equations -fwrite-if-simplified-core -c Provider.hs
            mv Provider.hs Provider.source
        )
        (
            cd "$variant/client"
            cp "$src/Main.hs" .
            compile() {
                "${ghc[@]}" "${flags[@]}" -O"$opt" -i../provider -c "$@" Main.hs
            }
            reject() {
                local name=$1 codes=$2 rc=0
                shift 2
                compile "$@" > "$name.log" 2>&1 || rc=$?
                if [[ $rc != 1 ]] || ! grep -Eq "\[GHC-($codes)\]" "$name.log" ||
                   grep -Eqi 'panic!|internal error|Core Lint errors|STG Lint errors' "$name.log"; then
                    cat "$name.log" >&2
                    return 1
                fi
            }
            if [[ $exposure == exported ]]; then
                compile
                "${ghc[@]}" -package-env - -no-user-package-db -v0 -rtsopts Main.o ../provider/Provider.o -o probe
                timeout 30 ./probe +RTS -M1G -RTS > runtime.log
                diff -u <(printf 'S Z\nZ\ncallback demanded\nstrict arg demanded\n') runtime.log
                reject wrong 25897 -DWRONG
                reject wrong-closed 83865 -DWRONG_CLOSED
                reject wrong-closed-pair 83865 -DWRONG_CLOSED_PAIR
                reject demand 83865 -DDEMAND
                reject demand-closed 83865 -DDEMAND_CLOSED
                reject demand-closed-strict 83865 -DDEMAND_CLOSED_STRICT
                reject strict-callback 83865 -DSTRICT_CALLBACK
                reject scope 25897 -DSCOPE
                reject given 25897 -DGIVEN
                reject lexical '68947|70565|83865' -DLEXICAL
            elif [[ $exposure == withheld ]]; then
                reject withheld-one '68947|25897|83865' -DWITHHELD_ONE
                reject withheld-two '68947|25897|83865' -DWITHHELD_TWO
                reject withheld-closed-one '68947|25897|83865' -DWITHHELD_CLOSED_ONE
                reject withheld-closed-two '68947|25897|83865' -DWITHHELD_CLOSED_TWO
                reject withheld-closed-strict '68947|25897|83865' -DWITHHELD_CLOSED_STRICT
            else
                reject app-withheld-closed-one '68947|25897|83865' -DWITHHELD_CLOSED_ONE
                reject app-withheld-closed-two '68947|25897|83865' -DWITHHELD_CLOSED_TWO
            fi
        )
    done
done
