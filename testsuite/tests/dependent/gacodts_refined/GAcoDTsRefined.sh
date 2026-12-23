#!/usr/bin/env bash
set -euo pipefail

here=$(cd "$(dirname "$0")" && pwd)
compiler=$1
ghc=("$compiler")
if [[ $# -ge 2 ]]; then ghc+=("-B$2"); fi
out=$(mktemp -d "$here/run.XXXXXXXX")

compile() {
  "${ghc[@]}" -v0 -fforce-recomp -dcore-lint -dstg-lint "$@"
}

reject() {
  local module=$1 phrase=$2
  if compile -c "$module.hs" -O"$opt" -i -i. -i"$provider" >"$module.log" 2>&1; then
    echo "unexpected success: $module" >&2
    return 1
  fi
  if ! grep -Fq -- "$phrase" "$module.log"; then
    cat "$module.log" >&2
    return 1
  fi
}

for opt in 0 2; do
  provider="$out/provider-$opt"
  client="$out/client-$opt"
  mkdir "$provider" "$client"
  compile -c -O"$opt" -i "$here/RefinedSurfaceProvider.hs" -outputdir "$provider"
  compile -c -O"$opt" -i "$here/RefinedSurfaceNoRankN.hs" -outputdir "$provider" -Werror=name-shadowing
  "${ghc[@]}" --show-iface "$provider/RefinedSurfaceProvider.hi" >"$provider/RefinedSurfaceProvider.iface"
  sed -n '/^exports:/,/^[^ ]/p' "$provider/RefinedSurfaceProvider.iface" >"$provider/RefinedSurfaceProvider.exports"
  if grep -Fq -- '$GAcoDT:' "$provider/RefinedSurfaceProvider.exports"; then
    echo "private storage exported" >&2
    exit 1
  fi
  cp "$here"/{RefinedSurfaceClient,RefinedSurfaceWrongIndex,RefinedSurfaceCoerce,OrdinaryRankNReject}.hs "$client"
  cp "$here/RefinedMain.hs" "$client/Main.hs"
  (
    cd "$client"
    compile -c -O"$opt" -i -i"$provider" RefinedSurfaceClient.hs -Werror=name-shadowing
    compile -c -O"$opt" -i -i. -i"$provider" Main.hs
    "${ghc[@]}" -v0 -rtsopts Main.o RefinedSurfaceClient.o "$provider/RefinedSurfaceProvider.o" -o check
    result=$(timeout 30 ./check +RTS -M1G -RTS)
    if [[ $result != '(True,(Proxy,Proxy),Proxy)' ]]; then
      echo "unexpected result at -O$opt: $result" >&2
      exit 1
    fi
    reject RefinedSurfaceWrongIndex "Couldn't match"
    reject RefinedSurfaceCoerce "Couldn't match"
    reject OrdinaryRankNReject "RankNTypes"
    echo "PASS refined observations and wrong-index, role and RankNTypes controls at -O$opt"
  )
done
