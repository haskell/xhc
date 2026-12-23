#!/usr/bin/env bash
# Which rules count for the equations of a module must not depend on the
# interfaces that GHC loaded, by chance or for another module.
# See Note [Rules that count for a module] in GHC.Iface.RuleScope.
set -euo pipefail
ghc=$1
hc() { "$ghc" -package-env - -v0 -O0 -fenable-rewrite-rules -Wunused-do-bind -Wwarn "$@"; }
verdict() { if "$@" > log 2>&1; then echo accepted; else echo "refused, $(grep -oE 'GHC-[0-9]+' log | head -1)"; fi; }

# check NAME MODULE-BEFORE-TABLE FLAG...: print the verdict on the proof.
# With -c, all source files of one command share the loaded interfaces.
check() {
  name=$1; before=$2; shift 2
  rm -f ./*.hi ./*.o
  hc "$@" -c Function.hs Rule.hs Action.hs
  # shellcheck disable=SC2086
  hc "$@" -c $before Table.hs
  echo "$name: proof $(verdict hc "$@" -c Proof.hs)"
  rm -f ./*.hi ./*.o
  echo "$name, --make: proof $(verdict hc "$@" --make -no-link ${before%.hs} Proof)"
}
check "no rule" ""
check "rule below, loaded by an unrelated binding" "" -DRULE -DRUN
check "rule below, not loaded" "" -DRULE
check "rule not below" "" -DRULE -DUNRELATED
check "rule not below, loaded for another module" Earlier.hs -DRULE -DUNRELATED
