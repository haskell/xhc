#!/usr/bin/env bash
set -euo pipefail

ghc=$1
libdir=$2

reject() {
    local signature=$1 code=$2 modifier=$3 column
    cat > ModeDiagnostic.hs <<EOF
{-# LANGUAGE DependentTypes, LogicalTypes, LinearTypes #-}
module ModeDiagnostic where
import qualified GHC.TerminationMode as Mode
import qualified GHC.Types as Mult

bad :: $signature
bad x = x
EOF
    local before="bad :: ${signature%%"${modifier}"*}"
    column=$((${#before} + 1))
    if "$ghc" -B"$libdir" -v0 -fforce-recomp -fno-code -fdiagnostics-color=never \
            ModeDiagnostic.hs > compiler.log 2>&1; then
        cat compiler.log
        printf 'Accepted %s\n' "$signature" >&2
        exit 1
    fi
    if ! grep -Em1 "ModeDiagnostic.hs:6:$column(:|-[0-9]+:).*\[GHC-$code\]" compiler.log; then
        cat compiler.log
        exit 1
    fi
}

reject 'Int %P %Mode.P -> Int' 94386 '%Mode.P'
reject 'foreach (b %P %Mode.P :: Bool) -> Bool' 94386 '%Mode.P' >/dev/null
reject 'foreach (b %Mode.L :: Bool) -> Bool' 43986 '%Mode.L'
reject 'forall (m :: Mode.TerminationMode). Int %m -> Int' 76832 '%m'
reject 'forall (b %Mult.One :: Bool). Bool -> Bool' 43988 '%Mult.One'
