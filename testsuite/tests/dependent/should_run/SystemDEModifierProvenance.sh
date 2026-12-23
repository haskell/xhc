#!/usr/bin/env bash
set -euo pipefail

compiler=$1
shift
flags=(-v0 -fforce-recomp -package-env - -fdiagnostics-color=never "$@")

"$compiler" "${flags[@]}" -c SystemDEProgrammaticOff.hs
# Explicit programmatic mode needs the extension even if warnings are disabled.
sed '/^import GHC.Matchability/a import qualified GHC.TerminationMode as Mode' \
    SystemDEProgrammaticOff.hs | sed 's/Int %U ->/Int %Mode.P %U ->/' > ModeOff.hs
if "$compiler" "${flags[@]}" -fno-code ModeOff.hs > direct.log 2>&1; then
  echo 'Accepted an explicit programmatic mode with LogicalTypes disabled' >&2
  exit 1
fi
grep -Fq '[GHC-57429]' direct.log

"$compiler" "${flags[@]}" --make -no-link -DLINEAR SystemDEModifierSpliceOff.hs
for mode in LOGICAL PROGRAMMATIC; do
  if "$compiler" "${flags[@]}" --make -no-link "-D$mode" SystemDEModifierSpliceOff.hs > "$mode.log" 2>&1; then
    echo "Expected rejection of the generated $mode modifier" >&2
    exit 1
  fi
  grep -Fq '[GHC-57429]' "$mode.log"
done
grep -Fm1 '[GHC-57429]' LOGICAL.log
