#!/usr/bin/env bash
# Stamp definitions, change them and check the stamps. See Stamps.hs.
# HC is the compiler, HC_OPTS are its options.
set -euo pipefail
hc() { "$HC" $HC_OPTS "$@"; }
libdir=$("$HC" --print-libdir)
hc -v0 -package ghc -XLambdaCase -XTupleSections Stamps.hs -o stamps
# The session needs the options too: the way decides which interfaces it accepts.
stamps() { ./stamps "$libdir" $HC_OPTS -- "$@"; }
build() { local m; for m in "$@"; do hc -v0 -c "$m.hs"; touch -r "$m.hi" "$m.o"; done; }
# The interpreter loads the modules from their source and writes no interfaces.
interpreted() { stamps interpreted "$@"; }
# again M: did GHC compile M again?
again() {
  if hc -v1 -c "$1.hs" | grep -q 'compilation IS NOT required'; then echo "$1: not compiled"; else echo "$1: compiled again"; fi
}
# edit SED FILE...
edit() { local e=$1; shift; sed -i -E "$e" "$@"; }

cat > A.hs <<'EOF'
{-# LANGUAGE DependentTypes #-}
module A where
big :: [Bool] -> Bool
big [] = True
big (True : _) = False
big (False : xs) = big xs
type Want = True
gone :: Bool
gone = True
data N = Z | S N
-- No check shows that this function ends, so it has no table.
loop :: [Bool] -> Bool
loop xs = if null xs then True else loop (xs ++ xs)
EOF
cat > B.hs <<'EOF'
{-# LANGUAGE DependentTypes #-}
module B where
import A
viaBig :: [Bool] -> Bool
viaBig ys = big ys
viaLoop :: [Bool] -> Bool
viaLoop [] = True
viaLoop (_ : xs) = loop xs
EOF
# F does not mention anything of A or B.
echo 'module F where' > F.hs
build A B F

echo "--- which names get a stamp"
stamps stamp all.stamps b:B.viaBig d:A.Want "d:A.'S" d:A.N d:A.gone d:A.T:big d:Own.mine
stamps stamp bad.stamps d:A.Want d:A.absent
stamps stamp bad.stamps b:A.N
stamps stamp bad.stamps d:Missing.x
stamps stamp bad.stamps b:A.loop
echo "--- no change"
stamps check all.stamps
stamps check all.stamps b:B.viaBig d:A.Want
echo "--- a use without a stamp, and an own name"
stamps check all.stamps d:A.Want b:A.big
stamps check all.stamps d:Own.mine
echo "--- F stores the stamps, and its import graph does not contain A or B"
stamps store all.stamps F
touch -r F.hi F.o
stamps stored F
stamps stored Missing
again F

echo "--- the body behind another module"
stamps stamp declaration.stamps d:B.viaBig
edit 's/^big \(True : _\) = False/big (True : xs) = big xs/' A.hs
hc -v0 -c A.hs    # B is not compiled again
stamps check all.stamps
stamps check all.stamps d:A.Want d:A.N
stamps check all.stamps b:B.viaBig
stamps check declaration.stamps
again F
build A B
echo "--- a function that calls a function without a table"
stamps stamp loop.stamps b:B.viaLoop
stamps check loop.stamps
edit 's/^viaLoop \[\] = True/viaLoop [] = False/' B.hs
build B
stamps check loop.stamps b:B.viaLoop
echo "--- the interpreter, and an old interface next to a newer module"
stamps stamp all.stamps b:B.viaBig d:A.Want
interpreted B all.stamps b:B.viaBig d:A.Want
edit 's/^type Want = True/type Want = False/' A.hs
interpreted B all.stamps b:B.viaBig d:A.Want
stamps check all.stamps b:B.viaBig d:A.Want
edit 's/^type Want = False/type Want = True/' A.hs
echo "--- a synonym"
stamps stamp all.stamps b:B.viaBig d:A.Want
edit 's/^type Want = True/type Want = False/' A.hs
build A
stamps check all.stamps
echo "--- a definition is gone"
stamps stamp all.stamps d:A.gone
edit '/^gone/d' A.hs
build A
stamps check all.stamps
echo "--- a module is gone"
rm A.hi
stamps check all.stamps

# GHC inlines wrap of G, so the final code of f calls h of H. F does not import H
# and its source does not name h.
cat > H.hs <<'EOF'
module H where
h :: Int -> Int
h n = if n > 3 then h (n - 1) else n
{-# NOINLINE h #-}
EOF
cat > G.hs <<'EOF'
module G where
import H
wrap :: a -> Int -> (a, Int)
wrap x n = (x, h n)
{-# INLINE wrap #-}
EOF
printf 'module I where\nimport G\nf :: Int -> (Bool, Int)\nf n = wrap True n\n' > I.hs
chain() { local m; for m in H G I; do hc -O1 -v0 -c $m.hs; touch -r $m.hi $m.o; done; }
# one M: -c; make M: --make. Did GHC compile I again?
one() { if hc -O1 -v1 -c I.hs | grep -q 'IS NOT required'; then echo "-c: not compiled"; else echo "-c: compiled again"; fi; touch -r I.hi I.o; }
make() { if hc -O1 -v1 --make -no-link I.hs | grep 'Compiling I '; then :; else echo "--make: not compiled"; fi; for m in H G I; do touch -r $m.hi $m.o; done; }
echo "--- a name that only optimised code mentions"
chain
hc --show-iface I.hi | grep -qE '\bH\.h\b' && echo "the code of f calls H.h"
stamps stamp h.stamps d:H.h
stamps store h.stamps I; touch -r I.hi I.o
one; make
echo "--- the declaration of h changes, and nobody compiles G again"
edit 's/^h n = .*/h _ = 0/' H.hs
hc -O1 -v0 -c H.hs; touch -r H.hi H.o
one
echo "--- the same change, and GHC compiles G again"
edit 's/^h _ = 0/h n = if n > 3 then h (n - 1) else n/' H.hs
chain
g_before=$(hc --show-iface G.hi | grep 'ABI hash')
edit 's/^h n = .*/h _ = 0/' H.hs
hc -O1 -v0 -c H.hs G.hs
[ "$g_before" != "$(hc --show-iface G.hi | grep 'ABI hash')" ] && echo "the ABI of G changes too"
echo "--- only the stamp differs"
chain; stamps store h.stamps I; touch -r I.hi I.o
one; stamps store h.stamps I; touch -r I.hi I.o
make
