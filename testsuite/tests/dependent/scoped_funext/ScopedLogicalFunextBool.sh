#!/usr/bin/env bash
set -euo pipefail

src=$(cd "$(dirname "$0")/fixtures" && pwd)
ghc=$1
libdir=$2
work=$PWD
flags=(-B"$libdir" -v0 -fforce-recomp -package-env - -no-user-package-db
       -fdiagnostics-color=never -dcore-lint -dstg-lint)

for opt in O0 O1 O2; do
    mkdir -p "$work/$opt"
    (
        cd "$work/$opt"
        cp "$src"/Bool{Indexed,Transport,Consumer}.hs .
        sed 's/^module LocalBoolProvider /module BoolProvider /' "$src/LocalBoolProvider.hs" > BoolProvider.hs
        "$ghc" "${flags[@]}" -fwrite-totality -"$opt" -c BoolIndexed.hs
        rm BoolIndexed.hs
        "$ghc" "${flags[@]}" -ftotality-scope=logical -"$opt" -c BoolProvider.hs
        rm BoolProvider.hs
        "$ghc" "${flags[@]}" -"$opt" -c BoolTransport.hs
        rm BoolTransport.hs
        "$ghc" "${flags[@]}" -"$opt" -c BoolConsumer.hs
        "$ghc" "${flags[@]}" Bool{Indexed,Provider,Transport,Consumer}.o -rtsopts -o bool-consumer
        timeout 30 ./bool-consumer +RTS -M1G -RTS | tee BoolConsumer.stdout
        printf '(True,False)\n' | diff -u - BoolConsumer.stdout
    )
done
