#!/usr/bin/env bash
# Compile the same modules two times, the second time with other uniques. The
# interfaces must be equal: each hash, each name and the order. A name or an order
# that depends on a unique changes the hash, and then GHC compiles the importers
# again. HC is the compiler, HC_OPTS are its options.
set -euo pipefail
hc() { "$HC" $HC_OPTS "$@"; }
modules="Names Client"
mkdir plain other
for opt in -O0 -O1; do
  for m in $modules; do
    hc $opt -outputdir plain -c $m.hs
    hc $opt -outputdir other -dinitial-unique=16777000 -dunique-increment=-1 -c $m.hs
    for d in plain other; do
      # The hash of the flags covers the two flags. The interface hash covers it.
      # The optional local reuse cache is not part of the interface ABI.
      hc --show-iface $d/$m.hi | sed -E \
        -e '/^  flags:/,/^  opt hash/d; /^  interface hash/d' \
        -e 's/^(  ghc\.reusable-definitions\.v1 - )[0-9]+( bytes)$/\1<size>\2/' > $d/$m.iface
    done
    if diff plain/$m.iface other/$m.iface > $m.diff; then echo "$m $opt: equal"
    else echo "$m $opt: different"; head -20 $m.diff; fi
  done
done
