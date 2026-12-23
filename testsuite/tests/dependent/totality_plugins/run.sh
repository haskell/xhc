#!/usr/bin/env bash
set -euo pipefail

mkdir work
cp TotalityPlugin*.hs work/
cd work

ghc_cmd=("$@")
base_flags=(-v0 -package-env - -package ghc -dcore-lint -dstg-lint)

# Build the two test plugins first.
"${ghc_cmd[@]}" "${base_flags[@]}" -c TotalityPlugin.hs TotalityPluginSecond.hs

# 1. Without the plugin, TotalityPluginProv must fail TOTAL checks.
if "${ghc_cmd[@]}" "${base_flags[@]}" -fno-code TotalityPluginProv.hs > no-plugin.log 2>&1; then
  echo "Expected TotalityPluginProv to fail without plugin" >&2
  exit 1
fi
grep -Fq '[GHC-92844]' no-plugin.log

# 2. With both plugins active, compile TotalityPluginProv with -fwrite-totality -ddump-totality -Werror=non-total.
"${ghc_cmd[@]}" "${base_flags[@]}" -O1 -fwrite-totality -ddump-totality -dsuppress-timestamps -Werror=non-total \
  -fplugin=TotalityPlugin -fplugin-opt=TotalityPlugin:certify \
  -fplugin=TotalityPluginSecond \
  -c TotalityPluginProv.hs > prov.dump 2>&1

# Check lifecycle init/stop ran cleanly.
printf 'start\nstop\n' > lifecycle.expected
cmp lifecycle.expected lifecycle-certify.log

# Check fallback-only CoreTotalityProv, definite NotTotal, plugin Total, transitive propagation, and plugin chaining.
grep -Eq '^coreTotal: total$' prov.dump
grep -Eq '^uncondBottom: not total ' prov.dump
grep -Eq '^explicitPartial: not total ' prov.dump
grep -Eq '^nonSctGcd: total \(plugin \[test-totality\]\)$' prov.dump
grep -Eq '^branchSafeHead: total \(plugin \[test-totality\]\)$' prov.dump
grep -Eq '^localCaller: total \(plugin \[test-totality\]\)$' prov.dump
grep -Eq '^fallbackToSecond: total \(plugin \[second-plugin\]\)$' prov.dump
grep -Eq '^pluginProof: total \(plugin \[test-totality\]\)$' prov.dump

# Check interface serialization of PluginTotalityProv and that plugin-certified
# bindings never publish internal SizeSummary records.
"${ghc_cmd[@]}" --show-iface TotalityPluginProv.hi > prov.iface
grep -Fq 'Totality: total (plugin [test-totality])' prov.iface
grep -Fq 'Totality: total (plugin [second-plugin])' prov.iface
if awk '
  /^  (branchSafeHead|nonSctGcd|fallbackToSecond)[[:space:]]*(::|$)/ { in_decl = 1; next }
  in_decl && !/^  / { in_decl = 0 }
  in_decl && /^  SizeSummary:/ { exit 1 }
' prov.iface; then
  :
else
  echo "Unexpected SizeSummary on plugin-certified binding in prov.iface" >&2
  exit 1
fi

# 3. Cross-module client compiled WITHOUT plugins: transitive provenance + proof erasure.
"${ghc_cmd[@]}" "${base_flags[@]}" -O1 -ferase-total-proofs -ddump-totality -ddump-stg-final -dsuppress-timestamps -Werror=non-total \
  -c TotalityPluginClient.hs > client-erased.dump 2>&1
grep -Eq '^crossModCaller: total \(plugin \[test-totality\]\)$' client-erased.dump
if grep -Fq 'pluginProof ' client-erased.dump; then
  echo "Expected pluginProof call to be erased from STG under -ferase-total-proofs" >&2
  cat client-erased.dump >&2
  exit 1
fi

"${ghc_cmd[@]}" "${base_flags[@]}" -O1 -fno-erase-total-proofs -ddump-stg-final -dsuppress-timestamps -fforce-recomp \
  -c TotalityPluginClient.hs > client-kept.dump 2>&1
grep -Fq 'pluginProof' client-kept.dump

# 4a. Recompiling with identical plugin options reuses the cached interface.
"${ghc_cmd[@]}" "${base_flags[@]}" -v2 -O1 -fwrite-totality -Werror=non-total \
  -fplugin=TotalityPlugin -fplugin-opt=TotalityPlugin:certify \
  -fplugin=TotalityPluginSecond \
  -c TotalityPluginProv.hs > recomp-same.log 2>&1
if ! grep -Fq 'compilation IS NOT required' recomp-same.log; then
  echo "Expected unchanged plugin options to reuse cached TotalityPluginProv.hi" >&2
  cat recomp-same.log >&2
  exit 1
fi

# 4b. Recompilation invalidates cached .hi when toggling totalityCheckPlugin off.
if "${ghc_cmd[@]}" "${base_flags[@]}" -O1 -fwrite-totality -Werror=non-total \
     -c TotalityPluginProv.hs > recomp-off.log 2>&1; then
  echo "Expected recompilation without plugin to invalidate .hi and fail TOTAL" >&2
  exit 1
fi
grep -Fq '[GHC-92844]' recomp-off.log

# 5. TotalityPluginNotTotal refutes the SCC, stops the second plugin, and fails TOTAL.
if "${ghc_cmd[@]}" "${base_flags[@]}" -ddump-totality -dsuppress-timestamps \
     -fplugin=TotalityPlugin -fplugin-opt=TotalityPlugin:certify \
     -fplugin=TotalityPluginSecond \
     -c TotalityPluginRefute.hs > refute.log 2>&1; then
  echo "Expected TotalityPluginRefute to fail" >&2
  exit 1
fi
grep -Fq 'refuted by plugin' refute.log
grep -Fq 'counterexample found' refute.log

# 6. Empty/whitespace provenance string is ignored safely and fails TOTAL.
if "${ghc_cmd[@]}" "${base_flags[@]}" \
     -fplugin=TotalityPlugin -fplugin-opt=TotalityPlugin:empty-prov \
     -c TotalityPluginEmptyProv.hs > empty-prov.log 2>&1; then
  echo "Expected TotalityPluginEmptyProv to fail" >&2
  exit 1
fi
grep -Fq '[GHC-92844]' empty-prov.log

# 7. Unconditional bottom without PARTIAL pragma is NotTotal and never invokes plugin.
"${ghc_cmd[@]}" "${base_flags[@]}" -ddump-totality -dsuppress-timestamps \
  -fplugin=TotalityPlugin -fplugin-opt=TotalityPlugin:certify \
  -c TotalityPluginBottom.hs > bottom.dump 2>&1
grep -Eq '^uncondBottom: not total ' bottom.dump
