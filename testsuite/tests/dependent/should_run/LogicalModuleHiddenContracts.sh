#!/usr/bin/env bash
set -euo pipefail

ghc=$1
libdir=$2
flags=(-B"$libdir" -v0 -fforce-recomp -package-env - -no-user-package-db
       -fdiagnostics-color=never -dcore-lint -dstg-lint)

expect_metadata() {
    local iface=$1 name=$2 field=$3
    if ! awk -v name="$name" -v field="$field" '
        $1 == name && $2 == "::" { in_decl=1; next }
        in_decl && /^[[:xdigit:]]+$/ && length($0) == 32 { in_decl=0 }
        in_decl && $0 ~ field { found=1 }
        END { exit !found }
    ' "$iface"; then
        printf 'Missing %s for %s in %s\n' "$field" "$name" "$iface" >&2
        cat "$iface" >&2
        exit 1
    fi
}

for opt in O0 O2; do
    mkdir "$opt"
    (
        cd "$opt"
        cat > Checked.hs <<'HASKELL'
{-# LANGUAGE Logical #-}
module Checked (ignoreP) where

ignoreP :: %L Bool %P -> Bool
ignoreP _ = True
HASKELL
        cat > Legacy.hs <<'HASKELL'
{-# LANGUAGE DependentTypes, LogicalTypes #-}
module Legacy (idP (..)) where

{-# NOINLINE idP #-}
idP :: Bool %P -> Bool
idP x = x
HASKELL

        "$ghc" "${flags[@]}" -"$opt" -fomit-interface-pragmas -fno-write-if-simplified-core -c Checked.hs
        "$ghc" "${flags[@]}" -"$opt" -c Legacy.hs
        rm Checked.hs Legacy.hs
        "$ghc" -B"$libdir" --show-iface Checked.hi > Checked.iface
        "$ghc" -B"$libdir" --show-iface Legacy.hi > Legacy.iface
        expect_metadata Checked.iface ignoreP 'LogicalResult: declared premises$'
        if grep -Eq 'Unfolding:|SourceTable T:ignoreP' Checked.iface; then
            printf 'Unexpected body in Checked.iface\n' >&2
            cat Checked.iface >&2
            exit 1
        fi
        expect_metadata Legacy.iface idP 'LogicalResult: certified$'

        cat > Client.hs <<'HASKELL'
{-# LANGUAGE Logical #-}
module Client (pass, finite) where

import Checked (ignoreP)
import Legacy (idP)

pass :: %L Bool %P -> Bool
pass b = ignoreP b

finite :: Bool
finite = idP True
HASKELL
        "$ghc" "${flags[@]}" -"$opt" -c Client.hs
        rm Client.hs
        "$ghc" -B"$libdir" --show-iface Client.hi > Client.iface
        expect_metadata Client.iface pass 'LogicalResult: declared premises$'

        cat > Bad.hs <<'HASKELL'
{-# LANGUAGE Logical #-}
module Bad where

import Legacy (idP)

bad :: Bool
bad = idP (error "legacy bottom")
HASKELL
        status=0
        "$ghc" "${flags[@]}" -"$opt" -fno-code -c Bad.hs > Bad.stderr 2>&1 || status=$?
        if [[ $status != 1 ]] || ! grep -Fq '[GHC-77138]' Bad.stderr ||
            ! grep -Fq 'Cannot check the logical definition of' Bad.stderr ||
            ! grep -Fq 'bad' Bad.stderr; then
            cat Bad.stderr >&2
            printf '%s expected a logical-definition rejection for bad\n' "$opt" >&2
            exit 1
        fi

        cat > Main.hs <<'HASKELL'
module Main where

import Client (pass, finite)

main :: IO ()
main = print (pass (error "forced a programmatic argument"), finite)
HASKELL
        "$ghc" "${flags[@]}" -"$opt" -c Main.hs
        "$ghc" "${flags[@]}" Checked.o Legacy.o Client.o Main.o -rtsopts -o client
        timeout 30 ./client +RTS -M1G -RTS
    )
done
