#!/usr/bin/env bash
# Run from the repository root after building stage1:exe:ghc-bin and stage1:lib:base.
set -euo pipefail
compiler=_build/stage0/bin/ghc
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

# Compare both optimization levels with the upstream expected output. A compiler
# that computes the same wrong answer twice must still fail this check.
for test in testsuite/tests/{codeGen/should_run/cgrun001,numeric/should_run/arith001}; do
  for opt in -O0 -O2; do
    out="$work/${test##*/}$opt"
    mkdir "$out"
    "$compiler" "$opt" -dcore-lint -fforce-recomp -outputdir "$out" "$test.hs" -o "$out/run"
    "$out/run" > "$out/actual"
    diff -u "$test.stdout" "$out/actual"
  done
done

# An unrelated error or compiler crash must not count as a correct rejection.
bad=testsuite/tests/typecheck/should_fail/tcfail001.hs
status=0
"$compiler" -fno-code -fforce-recomp -fdiagnostics-color=never "$bad" 2>"$work/diagnostic" || status=$?
cat "$work/diagnostic"
[[ $status == 1 ]]
grep -Fq '[GHC-83865]' "$work/diagnostic"
