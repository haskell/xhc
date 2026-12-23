#!/usr/bin/env bash
set -euo pipefail

ghc=$1
libdir=$2
flags=(-B"$libdir" -v0 -package-env - -no-user-package-db -fdiagnostics-color=never)
report=(-fwrite-totality -ddump-totality -Werror=non-total-bindings)
scoped=(-ftotality-scope=logical)
skipped='Ordinary advisory binding scan: skipped'
fallback='Ordinary advisory binding scan: whole module (TOTAL or transitive assumption audit)'

compile() {
    "$ghc" "${flags[@]}" -fforce-recomp -c "$@" > build.log 2>&1 || { cat build.log; exit 1; }
}

reject() {
    local code=$1 status=0
    shift
    "$ghc" "${flags[@]}" -fforce-recomp -c "$@" > build.log 2>&1 || status=$?
    if [[ $status != 1 ]] || ! grep -Fq "[$code]" build.log; then
        cat build.log >&2
        exit 1
    fi
}

absent() {
    local pattern=$1 file=$2
    if grep -Fq "$pattern" "$file"; then
        printf 'Unexpected %s in %s\n' "$pattern" "$file" >&2
        cat "$file" >&2
        exit 1
    fi
}

show_iface() {
    "$ghc" -B"$libdir" --show-iface "$1.hi" > "$1.iface"
}

cat > Ordinary.hs <<'HASKELL'
module Ordinary (spin, good) where
spin :: Bool
spin = spin

good :: Bool -> Bool
good x = x
HASKELL
compile Ordinary.hs "${report[@]}" -ftotality-scope=all "${scoped[@]}" -fwrite-ide-info
grep -Fq "$skipped" build.log
absent 'spin:' build.log
show_iface Ordinary
absent 'Totality:' Ordinary.iface
test -s Ordinary.hie

reject GHC-92842 Ordinary.hs "${report[@]}"
reject GHC-92842 Ordinary.hs "${report[@]}" "${scoped[@]}" -ftotality-scope=all
{
    printf '%s\n' '{-# OPTIONS_GHC -ftotality-scope=logical #-}'
    cat Ordinary.hs
} > Override.hs
compile Override.hs "${report[@]}" -ftotality-scope=all
grep -Fq "$skipped" build.log
{
    printf '%s\n' '{-# OPTIONS_GHC -ftotality-scope=all #-}'
    cat Ordinary.hs
} > Override.hs
reject GHC-92842 Override.hs "${report[@]}" "${scoped[@]}"

cat > Mixed.hs <<'HASKELL'
{-# LANGUAGE Logical #-}
module Mixed (checked, spin) where

checked :: Bool
checked = True

spin :: %P Bool
spin = spin
HASKELL
compile Mixed.hs "${report[@]}" "${scoped[@]}"
grep -Fq "$skipped" build.log
grep -Fq 'checked: checked under declared premises' build.log
absent 'spin:' build.log
show_iface Mixed
grep -Fq 'LogicalResult: declared premises' Mixed.iface
absent 'Totality:' Mixed.iface

cat > Required.hs <<'HASKELL'
{-# LANGUAGE DependentTypes #-}
module Required (wanted, spin, assumed) where

{-# TOTAL wanted #-}
wanted :: Bool -> Bool
wanted x = helper x

helper :: Bool -> Bool
helper x = x

spin :: Bool
spin = spin

{-# TERMINATING assumed #-}
assumed :: Bool -> Bool
assumed x = assumed x
HASKELL
compile Required.hs "${report[@]}" "${scoped[@]}"
grep -Fq "$fallback" build.log
show_iface Required
awk '
    $1 == "wanted" && $2 == "::" { name="wanted"; next }
    $1 == "spin" && $2 == "::" { name="spin"; next }
    $1 == "assumed" && $2 == "::" { name="assumed"; next }
    /^[[:xdigit:]]+$/ && length($0) == 32 { name="" }
    name == "wanted" && /Totality: total$/ { wanted=1 }
    name == "assumed" && /Totality: total assuming/ { assumed=1 }
    name == "spin" && /Totality:/ { spin=1 }
    END { exit !(wanted && assumed && !spin) }
' Required.iface || { cat Required.iface; exit 1; }
reject GHC-92842 Required.hs "${report[@]}" -ftotality-scope=all
sed 's/{-# TOTAL wanted #-}/{-# TOTAL spin #-}/' Required.hs > Rejected.hs
reject GHC-92844 Rejected.hs "${report[@]}" "${scoped[@]}"
grep -Fq "$fallback" build.log
sed '/{-# TOTAL wanted #-}/d' Required.hs > Audit.hs
compile Audit.hs "${report[@]}" "${scoped[@]}" -Wterminating-pragmas
grep -Fq "$fallback" build.log
grep -Fq '[GHC-92843]' build.log

cat > NegativeData.hs <<'HASKELL'
module NegativeData where
data Bad = Bad (Bad -> Bool)
HASKELL
reject GHC-92841 NegativeData.hs "${scoped[@]}" -ddump-totality -Werror=non-total
grep -Fq "$skipped" build.log
reject GHC-89317 NegativeData.hs "${scoped[@]}" -XLogicalData

cat > Recompile.hs <<'HASKELL'
module Recompile (good) where
good :: Bool -> Bool
good x = x
HASKELL
"$ghc" "${flags[@]}" --make -no-link -fwrite-totality Recompile.hs
show_iface Recompile
grep -Fq 'Totality: total' Recompile.iface
"$ghc" "${flags[@]}" --make -no-link -fwrite-totality "${scoped[@]}" Recompile.hs
show_iface Recompile
absent 'Totality:' Recompile.iface
