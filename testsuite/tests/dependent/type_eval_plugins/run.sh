#!/usr/bin/env bash
set -euo pipefail

# Work in the test's scratch directory. Keep inputs named after their modules
# so --make can load the same home plugin with different module options.
mkdir work
cp EvalPlugin*.hs work/
cd work
insert_plugin() {
  local option=
  if [[ $# == 2 ]]; then
    option=" -fplugin-opt=EvalPlugin:$2"
  fi
  printf '{-# OPTIONS_GHC -fplugin=EvalPlugin%s #-}\n' "$option" > "$1.tmp"
  cat "$1" >> "$1.tmp"
  mv "$1.tmp" "$1"
}

compiler=("$@" -v0 -package-env - -package ghc --make -dcore-lint -dstg-lint)
identity=(-fplugin-opt=EvalPlugin:decline -fplugin-opt=EvalPlugin:identity)
# The identical case must stay stuck before any plugin is installed.
expect_failure() {
  local logfile=$1
  shift
  if "${compiler[@]}" "$@" > "$logfile" 2>&1; then
    echo "Expected compilation to fail; see $logfile" >&2
    exit 1
  fi
}

expect_failure inactive.log -fno-code EvalPluginCase.hs
grep -Fq '[GHC-83865]' inactive.log
insert_plugin EvalPluginCase.hs
insert_plugin EvalPluginNative.hs native
insert_plugin EvalPluginZappedInput.hs dependent-identity
"${compiler[@]}" -fno-code -fzap-coercions EvalPluginZappedInput.hs
"${compiler[@]}" -O0 "${identity[@]}" EvalPluginMain.hs -o check
./check
printf 'start\nstop\n' > lifecycle.expected
cmp lifecycle.expected lifecycle-identity.log
# The ordinary module starts its hook. The solver must leave the hook idle.
cmp lifecycle.expected lifecycle-ordinary.log

# Check that the normal recompilation path reuses the successful interface
# at the same options. The next tests change the command line only.
"${compiler[@]}" -v1 -O0 "${identity[@]}" EvalPluginMain.hs -o check > unchanged.log 2>&1
if grep -Eq 'Compiling +EvalPluginCase ' unchanged.log; then
  cat unchanged.log >&2
  exit 1
fi
cmp lifecycle.expected lifecycle-identity.log

expect_case_failure() {
  local logfile=$1
  shift
  "${compiler[@]}" -O0 "${identity[@]}" EvalPluginMain.hs -o check
  expect_failure "$logfile" -O0 "$@" EvalPluginMain.hs -o check
  grep -Eq 'EvalPluginCase.hs:.*\[GHC-83865\]' "$logfile"
}
expect_case_failure changed-option.log -fplugin-opt=EvalPlugin:decline -fplugin-opt=EvalPlugin:decline
cmp lifecycle.expected lifecycle-decline.log
expect_case_failure swapped-options.log -fplugin-opt=EvalPlugin:identity -fplugin-opt=EvalPlugin:decline
expect_case_failure removed-hook.log -fplugin-opt=EvalPlugin:decline -fplugin-opt=EvalPlugin:empty

# A compiler session has two dependent modules with different plugin options.
# EvalPluginIsolated imports the first module, so its successful reduction
# must occur before checking the second module's decline.
expect_failure isolated.log -fforce-recomp -fno-code "${identity[@]}" EvalPluginIsolated.hs
grep -Eq 'EvalPluginIsolated.hs:.*\[GHC-83865\]' isolated.log

for mode in empty same kind zapped role endpoint scope axiom; do
  expect_failure "$mode.log" -fforce-recomp -fno-code -ddump-tc-trace "-fplugin-opt=EvalPlugin:$mode" EvalPluginCase.hs
  grep -Fq '[GHC-83865]' "$mode.log"
done

grep -Fq 'Type-evaluation plugin rewrite changes kind' kind.log
grep -Fq 'Compiler-only provenance in type-evaluation plugin evidence: (zapped)' zapped.log
grep -Fq 'Type-evaluation plugin evidence must have nominal role' role.log
grep -Fq 'Type-evaluation plugin evidence has incorrect endpoints' endpoint.log
grep -Fq 'is out of scope' scope.log
if grep -Fq 'Type-evaluation plugin accepted a rewrite' same.log; then
  echo 'A reflexive step made progress' >&2
  exit 1
fi
grep -Fq 'Type-evaluation plugin accepted a rewrite' axiom.log

# A genuine axiom permits a reverse step, and native reduction returns to
# the original expression. The plugin also limits its own outstanding work.
expect_failure cycle.log -fforce-recomp -fno-code -ddump-tc-trace -freduction-depth=6 -fplugin-opt=EvalPlugin:cycle EvalPluginCase.hs
test "$(grep -Fc 'Type-evaluation plugin accepted a rewrite' cycle.log)" -ge 2
grep -Eq 'The type-evaluation plugin reduction budget is exhausted|Reduction stack overflow' cycle.log

# The plugin still has a finite budget when the ordinary depth cap is off.
expect_failure unlimited.log -fforce-recomp -fno-code -freduction-depth=0 -fplugin-opt=EvalPlugin:ordinary-depth-disabled EvalPluginCase.hs
grep -Fq 'The type-evaluation plugin reduction budget is exhausted' unlimited.log
