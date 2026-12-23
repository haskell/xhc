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
  shift 2
  if compile -c -O"$opt" -i -i"$provider" "$module" "$@" >"$(basename "$module" .hs).log" 2>&1; then
    echo "unexpected success: $module" >&2
    return 1
  fi
  local log=$(basename "$module" .hs).log
  if ! grep -Fq -- "$phrase" "$log"; then
    cat "$log" >&2
    return 1
  fi
}

for opt in 0 2; do
  provider="$out/provider-$opt"
  client="$out/client-$opt"
  mkdir "$provider" "$client"
  compile -c -i -O"$opt" "$here/NamedObserverEquations.hs" -outputdir "$provider"
  compile -c -i -O"$opt" -fwrite-totality -Wno-non-total -ddump-totality \
    "$here/NamedProvider.hs" -outputdir "$provider" >"$provider/compile.log" 2>&1
  grep -Fq -- 'repeatS: unknown (recursion does not decrease' "$provider/compile.log"
  grep -Fq -- 'walkOrdinary: total' "$provider/compile.log"
  "${ghc[@]}" --show-iface "$provider/NamedProvider.hi" >"$provider/NamedProvider.iface"
  sed -n '/^exports:/,/^[^ ]/p' "$provider/NamedProvider.iface" >"$provider/NamedProvider.exports"
  grep -Fq -- 'Stream{Cons}' "$provider/NamedProvider.exports"
  grep -Fq -- 'COINDUCTIVE' "$provider/NamedProvider.iface"
  cp "$here/NamedClient.hs" "$client/Main.hs"
  (
    cd "$client"
    compile -c -i -i"$provider" -O"$opt" Main.hs
    "${ghc[@]}" -v0 -rtsopts Main.o "$provider/NamedProvider.o" -o check
    result=$(timeout 30 ./check +RTS -M1G -RTS)
    if [[ $result != '((False,False),True,True,True)' ]]; then
      echo "unexpected result at -O$opt: $result" >&2
      exit 1
    fi
    reject "$here/NamedWalk.hs" 'recursion does not decrease' -fwrite-totality -Werror=non-total
    reject "$here/NamedWrongOrder.hs" 'matching types in observation order'
    reject "$here/NamedWrongType.hs" 'matching types in observation order'
    reject "$here/NamedExtra.hs" 'only one explicitly named constructor'
    reject "$here/NamedAmbiguous.hs" 'Multiple declarations of'
    echo "PASS named introduction, matching, laziness, totality and errors at -O$opt"
  )
done
