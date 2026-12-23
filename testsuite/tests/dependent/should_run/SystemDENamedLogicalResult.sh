#!/usr/bin/env bash
set -euo pipefail

ghc=$1
libdir=$2
root=$PWD
base_flags=(-B"$libdir" -v0 -package-env - -no-user-package-db
            -fdiagnostics-color=never -dcore-lint -dstg-lint)

check_fail() {
    local code=$1
    local label=$2
    shift 2
    local status=0
    "$@" >"$label.log" 2>&1 || status=$?
    if [[ $status != 1 ]] || ! grep -Fq "[$code]" "$label.log"; then
        cat "$label.log" >&2
        printf 'Expected %s for %s with exit 1, got exit %s\n' "$code" "$label" "$status" >&2
        exit 1
    fi
}

# Build the provider at -O0 and -O2, then test clients at -O0 and -O2 with the
# provider source hidden.
for prov_opt in O0 O2; do
    for cli_opt in O0 O2; do
        dir="p${prov_opt}_c${cli_opt}"
        mkdir -p "$dir/prov" "$dir/client"
        cp "$root/SystemDENamedLogicalResultProvider.hs" "$dir/prov/"
        cp "$root/SystemDENamedLogicalResultRule.hs" "$dir/prov/"
        (
            cd "$dir/prov"
            "$ghc" "${base_flags[@]}" -fforce-recomp -"$prov_opt" -c SystemDENamedLogicalResultProvider.hs
            "$ghc" "${base_flags[@]}" -fforce-recomp -O2 -c SystemDENamedLogicalResultRule.hs
            rm -f SystemDENamedLogicalResultProvider.hs SystemDENamedLogicalResultRule.hs
        )
        cp "$root/SystemDENamedLogicalResultClient.hs" "$dir/client/Main.hs"
        (
            cd "$dir/client"
            "$ghc" "${base_flags[@]}" -fforce-recomp -"$cli_opt" -i -i../prov -c Main.hs
            "$ghc" "${base_flags[@]}" -"$cli_opt" Main.o ../prov/SystemDENamedLogicalResultProvider.o -o client
            ./client

            for variant in WITHHELD OPAQUE RECURSIVE PARTIAL_BODY INCOMPLETE_BODY INDIRECT_CALL PROGRAMMATIC_ARG LOCAL_FN; do
                check_fail GHC-89317 "$variant" \
                    "$ghc" "${base_flags[@]}" -fforce-recomp -"$cli_opt" -i -i../prov -c -fno-code -D"$variant" Main.hs
            done

            if [[ $cli_opt == O2 ]]; then
                for variant in IMPORTED_RULE LOCAL_RULE LOCAL_LOOP_RULE LOCAL_PLAIN_RULE; do
                    check_fail GHC-83605 "$variant" \
                        "$ghc" "${base_flags[@]}" -fforce-recomp -"$cli_opt" -i -i../prov -c -fno-code -D"$variant" Main.hs
                done
            else
                check_fail GHC-83605 LOCAL_RULE_ENABLED \
                    "$ghc" "${base_flags[@]}" -fforce-recomp -O0 -fenable-rewrite-rules -i -i../prov -c -fno-code -DLOCAL_RULE Main.hs
            fi
        )
    done
done

# Recompilation check at -O0 and -O2 without -fforce-recomp: editing only the
# published provider body must recompile the client.
for opt in O0 O2; do
    dir="recomp_${opt}"
    mkdir -p "$dir"
    (
        cd "$dir"
        recomp_flags=(-B"$libdir" -package-env - -no-user-package-db
                      -fdiagnostics-color=never -dcore-lint -dstg-lint)
        cat > RecompProvider.hs <<'EOF'
{-# LANGUAGE DependentTypes, LogicalTypes #-}
module RecompProvider (Nat(..), isZero, copy(..)) where

import GHC.TerminationMode (L)

data Nat = Zero | Succ Nat

{-# NOINLINE isZero #-}
isZero :: Nat %L -> Bool
isZero n = case n of
  Zero -> True
  Succ _ -> False

{-# NOINLINE copy #-}
copy :: Nat %L -> Nat
copy n = Succ n
EOF
        cat > RecompClient.hs <<'EOF'
module Main (main) where

import RecompProvider (Nat(..), isZero, copy)

main :: IO ()
main = print (isZero (copy Zero))
EOF
        "$ghc" "${recomp_flags[@]}" -"$opt" --make -main-is Main RecompClient.hs -o recomp > build1.log 2>&1
        ./recomp

        sleep 2
        cat > RecompProvider.hs <<'EOF'
{-# LANGUAGE DependentTypes, LogicalTypes #-}
module RecompProvider (Nat(..), isZero, copy(..)) where

import GHC.TerminationMode (L)

data Nat = Zero | Succ Nat

{-# NOINLINE isZero #-}
isZero :: Nat %L -> Bool
isZero n = case n of
  Zero -> True
  Succ _ -> False

{-# NOINLINE copy #-}
copy :: Nat %L -> Nat
copy n = Zero
EOF
        "$ghc" "${recomp_flags[@]}" -"$opt" --make -main-is Main RecompClient.hs -o recomp > build2.log 2>&1
        if ! grep -Fq 'Compiling Main' build2.log; then
            cat build2.log >&2
            printf 'Expected RecompClient recompilation after body edit at -%s\n' "$opt" >&2
            exit 1
        fi
        ./recomp

        sleep 2
        cat > RecompProvider.hs <<'EOF'
{-# LANGUAGE DependentTypes, LogicalTypes #-}
module RecompProvider (Nat(..), isZero, copy(..)) where

import GHC.TerminationMode (L)

data Nat = Zero | Succ Nat

{-# NOINLINE isZero #-}
isZero :: Nat %L -> Bool
isZero n = case n of
  Zero -> True
  Succ _ -> False

{-# NOINLINE copy #-}
copy :: Nat %L -> Nat
copy n = Succ (error "broken")
EOF
        check_fail GHC-89317 "recomp_broken_${opt}" \
            "$ghc" "${recomp_flags[@]}" -"$opt" --make -main-is Main RecompClient.hs -o recomp
    )
done
