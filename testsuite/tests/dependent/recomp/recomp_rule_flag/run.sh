#!/usr/bin/env bash
# -fignore-optim-changes must not keep a proof that depends on a rewrite rule.
# R has a rule that changes a function that the type of P evaluates.
# HC is the compiler, HC_OPTS are its options.
set -euo pipefail
hc() { "$HC" $HC_OPTS -v1 -w --make -no-link "$@"; }
# The clock of a virtual machine can step back between two writes. Give the
# files of each module the same time.
same_time() { local o; for o in *.o; do touch -r "${o%.o}.hi" "$o"; done; }
# Print the modules that GHC compiles.
compiled() { grep -oE '^\[[^]]*\] Compiling [A-Za-z]+' "$1" | sed 's/.*Compiling //' | tr '\n' ' '; }

mkdir dep plain
cat > dep/R.hs <<'S'
{-# LANGUAGE DependentTypes #-}
module R where
import Numeric.Natural
step :: Natural -> Natural
step n = n + 1
{-# NOINLINE step #-}
{-# RULES "step" step 3 = 5 #-}
S
cat > dep/P.hs <<'S'
{-# LANGUAGE DependentTypes #-}
module P where
import Data.Type.Equality
import R
claim :: step 3 :~: 4
claim = Refl
S
cat > plain/Q.hs <<'S'
module Q where
q :: Int
q = 1
{-# RULES "q" forall x. id (id x) = x #-}
S

cd dep
hc -O0 P.hs > /dev/null; same_time
if hc -O1 -fignore-optim-changes P.hs > o1.log 2>&1; then echo "dep -O0 then -O1 -fignore-optim-changes: accepted"; else echo "dep -O0 then -O1 -fignore-optim-changes: rejected, $(grep -o 'GHC-83605' o1.log | head -1)"; fi
cd ..

mkdir dep2; cp dep/R.hs dep/P.hs dep2/; cd dep2
hc -O0 -fignore-optim-changes P.hs > /dev/null; same_time
hc -O0 -fignore-optim-changes P.hs > again.log
echo "dep -O0 twice compiled: $(compiled again.log)"
cd ..

mkdir dep3; cp dep/R.hs dep/P.hs dep3/; cd dep3
hc -O0 P.hs > /dev/null; same_time
hc -O1 P.hs > o1.log 2>&1 || true
echo "dep -O0 then -O1 compiled: $(compiled o1.log)"
cd ..

cd plain
hc -O0 Q.hs > /dev/null; same_time
hc -O1 -fignore-optim-changes Q.hs > o1.log
echo "plain -O0 then -O1 -fignore-optim-changes compiled: $(compiled o1.log)"
