#!/usr/bin/env bash
# A type uses a function of a boot file. Change the body of the function in the
# real module, and compare the result with a clean build.
# HC is the compiler, HC_OPTS are its options.
set -euo pipefail
hc() { "$HC" $HC_OPTS "$@"; }
pragmas='{-# LANGUAGE DependentTypes, TypeFamilies #-}'

# sources ARGUMENT CALLED: the type of Box calls CALLED with ARGUMENT.
sources() {
  cat > B.hs-boot <<E
$pragmas
module B where
f :: [Bool] -> Bool
E
  cat > A.hs <<E
$pragmas
module A where
import {-# SOURCE #-} B
type family Pick (b :: Bool) where
  Pick True = Int
  Pick False = (Bool, Bool)
data Box (xs :: [Bool]) = Box (Pick ($2 ($1)))
viaF :: [Bool] -> Bool
viaF xs = f xs
-- No check shows that this function ends, so it has no table.
g :: [Bool] -> Bool
g xs = if null xs then True else g (xs ++ xs)
E
  cat > B.hs <<E
$pragmas
module B where
import A
f :: [Bool] -> Bool
f [] = False
f (False : xs) = False
f (True : xs) = g xs
E
  # GHC can evaluate a closed call with the compiled code of f, so Closed compiles.
  # It must not compile after the edit.
  cat > Closed.hs <<E
$pragmas
module Closed where
import A
import B ()
use :: Box '[] -> (Bool, Bool)
use (Box x) = x
E
  cat > Stuck.hs <<E
$pragmas
module Stuck where
import A
import B ()
use :: Box xs -> (Bool, Bool)
use (Box x) = x
E
  cat > Match.hs <<E
$pragmas
module Match where
import A
use :: Box xs -> ()
use (Box x) = x \`seq\` ()
E
}
# Compile a module with --make. Print if GHC accepts it.
result() { if hc -v0 --make -no-link "$1.hs" > "$1.log" 2>&1; then echo accepts; else echo rejects; fi; }
edit() { sed -i -E 's/^f (.*) = False/f \1 = True/' B.hs; }
same_times() { local x; for x in *.hi *.hi-boot; do touch -r "$x" "${x/.hi/.o}"; done; }
abi() { hc --show-iface "$1" | grep 'ABI hash'; }

for opt in -O0 -O1; do
  HC_OPTS="$HC_OPTS $opt"
  for client in "Closed [] f" "Closed [] viaF" "Stuck False:xs f" "Stuck False:xs viaF"; do
    read -r module argument called <<< "$client"
    argument=${argument/\[\]/"'[]"}
    rm -rf old new; mkdir old new
    (cd old; sources "$argument" "$called"; result $module > ../before; same_times; edit; result $module > ../after)
    (cd new; sources "$argument" "$called"; edit; result $module > ../clean)
    echo "$module $called $opt: $(cat before), after the edit $(cat after), in a clean build $(cat clean)"
  done
  for called in f viaF; do
    rm -rf old new; mkdir old new
    (cd old; sources "'[]" $called; result Match > /dev/null; same_times; edit; result Match > /dev/null)
    (cd new; sources "'[]" $called; edit; result Match > /dev/null)
    if [ "$(abi old/Match.hi)" = "$(abi new/Match.hi)" ]; then r="the same interface"; else r="another interface"; fi
    echo "Match $called $opt: $r as in a clean build"
  done
done
