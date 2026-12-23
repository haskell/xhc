#!/usr/bin/env bash
# A boot file can declare a function with a logical parameter. A value from a boot file has no
# certificate yet, so it is not a logical argument.
set -euo pipefail

ghc=$1
libdir=$2
flags=(-B"$libdir" -v0 -fforce-recomp -package-env - -no-user-package-db -fdiagnostics-color=never -dcore-lint)

fail() {
    printf '%s\n' "$1" >&2
    shift
    [[ $# == 0 ]] || head -n 40 "$@" >&2
    exit 1
}

# program DIRECTORY BOOT-PARAMETER ARGUMENT: the module Use imports the boot file of Provider.
program() {
    mkdir "$1"
    printf 'module Nat where\ndata Nat = Zero | Succ Nat\n' > "$1/Nat.hs"
    cat > "$1/Provider.hs" <<'HASKELL'
{-# LANGUAGE LogicalTypes #-}
module Provider where
import Nat
import Use
depth :: Nat %L -> Int
depth n = case n of { Zero -> 0; Succ _ -> 1 }
one :: Nat
one = Succ Zero
both :: Int
both = used + depth (Succ Zero)
HASKELL
    printf '{-# LANGUAGE LogicalTypes #-}\nmodule Provider where\nimport Nat\ndepth :: Nat %s Int\none :: Nat\n' "$2" > "$1/Provider.hs-boot"
    printf '{-# LANGUAGE LogicalTypes #-}\nmodule Use where\nimport Nat\nimport {-# SOURCE #-} Provider\nused :: Int\nused = depth %s\n' "$3" > "$1/Use.hs"
    printf 'module Main where\nimport Provider\nmain :: IO ()\nmain = print both\n' > "$1/Main.hs"
}

for opt in O0 O1; do
    program "call-$opt" '%L ->' '(Succ Zero)'
    (cd "call-$opt" && "$ghc" -"$opt" "${flags[@]}" --make Main.hs -o run) > "call-$opt.log" 2>&1 ||
        fail "A call through a boot file does not compile at $opt" "call-$opt.log"
    [[ $("call-$opt/run") == 2 ]] || fail "A call through a boot file gives a wrong result at $opt"

    program "argument-$opt" '%L ->' one
    program "mode-$opt" '->' '(Succ Zero)'
    for row in argument:GHC-89317 mode:GHC-11890; do
        name=${row%:*}-$opt
        if (cd "$name" && "$ghc" -"$opt" "${flags[@]}" --make Main.hs -o run) > "$name.log" 2>&1; then
            fail "GHC accepts $name"
        fi
        grep -Fq "[${row#*:}]" "$name.log" || fail "Expected ${row#*:} for $name" "$name.log"
    done
done

echo 'logical functions in boot files'
