#!/usr/bin/env bash
set -euo pipefail

src=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)
ghc=("$(realpath "${1:?expected compiler}")" "-B${2:?expected libdir}")
run=$(mktemp -d "$src/eta.XXXXXXXX")
flags=(-XGHC2024 -no-user-package-db -package-env - -v0 -fforce-recomp -i
       -fwrite-totality -ftotality-scope=all -fdiagnostics-color=never
       -fno-zap-coercions -dcore-lint -dstg-lint -freduction-depth=50)

for opt in 0 2; do
    (
        mkdir -p "$run/O$opt/"{producer,iface,consumer}
        cd "$run/O$opt"
        cp "$src/"{Provider,Other}.hs producer/
        cp "$src/Client.hs" consumer/
        compile() {
            timeout 30 "${ghc[@]}" "-O$opt" "${flags[@]}" -c "$@"
        }
        cd producer
        compile Provider.hs -ohi ../iface/Provider.hi -o ../iface/Provider.o
        compile -i../iface Other.hs -ohi ../iface/Other.hi -o ../iface/Other.o
        cd ../consumer
        for arm in repeated direct eliminate shared; do
            compile -i../iface "-D${arm^^}" Client.hs
        done

        reject() {
            local arm=$1 code=$2 detail=$3 status=0
            compile -i../iface "-D$arm" Client.hs >"$arm.log" 2>&1 || status=$?
            if [[ $status != 1 ]] || ! grep -Fq "[GHC-$code]" "$arm.log" ||
               ! grep -Fq "$detail" "$arm.log" || grep -Eqi 'panic!|internal error' "$arm.log"; then
                cat "$arm.log" >&2
                return 1
            fi
        }
        reject WRONG 05617 'Client.$eta$Marker'
        reject WRONG_INDEX 05617 ' y ~ x'
        reject OPAQUE 05617 'sub Unchecked x ~ x'
        reject OUTSIDE 83865 'outside _ = Refl'
        # Neither Given rewrites the other by exact arguments. Their
        # alpha-equivalent heads can revisit each other in a Wanted.
        reject CYCLE 05617 'unit = Refl'
    )
done
