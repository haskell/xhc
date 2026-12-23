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
  if compile -c -O"$opt" -i "$here/$module.hs" >"$module.log" 2>&1; then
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
  compile -c -i -O"$opt" "$here/NullaryProvider.hs" -outputdir "$provider"
  compile -c -i -O"$opt" "$here/NullaryOrdinary.hs" -outputdir "$provider"
  cp "$here/NullaryClient.hs" "$client/Main.hs"
  (
    cd "$client"
    compile -c -i -i"$provider" -O"$opt" Main.hs
    "${ghc[@]}" -v0 -rtsopts Main.o "$provider/NullaryProvider.o" -o check
    result=$(timeout 30 ./check +RTS -M1G -RTS)
    if [[ $result != '(1,2,1,3,True)' ]]; then
      echo "unexpected result at -O$opt: $result" >&2
      exit 1
    fi
    reject NullaryMixed 'cannot mix nullary copatterns with another definition'
    reject NullaryMissing 'Missing copattern for observation'
    reject NullaryDuplicate 'cannot define an observation twice'
    reject NullaryParenthesized 'Multiple declarations of'
    reject NullaryWrongType 'Multiple declarations of'
    reject NullaryUnsigned 'Multiple declarations of'
    echo "PASS nullary producers, ordinary patterns and ambiguity controls at -O$opt"
  )
done
