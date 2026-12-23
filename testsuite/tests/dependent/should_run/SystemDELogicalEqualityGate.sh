#!/usr/bin/env bash
set -euo pipefail

ghc=$1
libdir=$2
provider=SystemDELogicalEqualityGateProvider
client=SystemDELogicalEqualityGate
flags=(-B"$libdir" -v0 -fforce-recomp -package-env - -no-user-package-db
       -XGHC2024 -fdiagnostics-color=never -O2 -dcore-lint -dstg-lint)
ordinary=(-XNoDependentTypes -XNoLogicalTypes)
dependent_only=(-XDependentTypes -XNoLogicalTypes)
logical_only=(-XNoDependentTypes -XLogicalTypes)

mkdir -p provider interfaces client
cp "$provider.hs" provider/
cp "$client.hs" client/
(
    cd provider
    "$ghc" "${flags[@]}" -XNoDependentTypes -fomit-interface-pragmas -fno-write-source-equations \
        -hidir ../interfaces -odir ../interfaces -c "$provider.hs"
)

cd client
flags+=(-i -i../interfaces)
"$ghc" "${flags[@]}" "${ordinary[@]}" -c "$client.hs"
"$ghc" "${flags[@]}" "$client.o" "../interfaces/$provider.o" -o main
./main

reject() {
    local name=$1 code=$2 status=0
    shift 2
    { printf 'module Reject where\n'; cat; } > Reject.hs
    "$ghc" "${flags[@]}" "$@" -fno-code -c Reject.hs >"$name.log" 2>&1 || status=$?
    if [[ $status != 1 ]] || ! grep -Fq "[$code]" "$name.log"; then
        cat "$name.log" >&2
        printf 'Expected %s for %s with exit 1, got %s\n' "$code" "$name" "$status" >&2
        return 1
    fi
}

reject programmatic-argument GHC-89317 "${ordinary[@]}" <<'HASKELL'
import SystemDELogicalEqualityGateProvider
bad :: Bool -> Bool
bad value = acceptsLogical value
HASKELL
reject bottom-argument GHC-89317 "${ordinary[@]}" <<'HASKELL'
import SystemDELogicalEqualityGateProvider
bad :: Bool
bad = acceptsLogical undefined
HASKELL
reject implicit-type-argument GHC-43987 "${ordinary[@]}" <<'HASKELL'
import Data.Proxy (Proxy)
import SystemDELogicalEqualityGateProvider
bad :: Proxy 'True
bad = checkedCallback
HASKELL

for mode in L P; do
    reject "dependent-only-$mode" GHC-57429 "${dependent_only[@]}" -Wno-unrecognised-modifiers <<HASKELL
bad :: Bool %$mode -> Bool
bad value = value
HASKELL
done
reject dependent-only-reflection GHC-93017 "${dependent_only[@]}" <<'HASKELL'
import Data.Type.Equality ((:~:)(Refl))
import GHC.TerminationMode (reflectEq)
bad :: Bool
bad = reflectEq (Refl :: Bool :~: Bool) True
HASKELL
reject dependent-only-inline-callback GHC-43987 "${dependent_only[@]}" -XTypeAbstractions <<'HASKELL'
import Data.Proxy (Proxy(..))
import SystemDELogicalEqualityGateProvider
result :: Bool
result = applyCallback (\ @b -> Proxy @b)
HASKELL
"$ghc" "${flags[@]}" "${logical_only[@]}" -XTypeAbstractions -fno-code -c Reject.hs

reject logical-only-foreach GHC-58481 "${logical_only[@]}" <<'HASKELL'
import Data.Proxy (Proxy(..))
result :: foreach (b %L :: Bool) -> Proxy b
result _ = Proxy
HASKELL
"$ghc" "${flags[@]}" -XDependentTypes -XLogicalTypes -fno-code -c Reject.hs
