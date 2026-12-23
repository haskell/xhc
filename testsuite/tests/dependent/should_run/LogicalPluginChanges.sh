#!/usr/bin/env bash
# A Core plugin runs after GHC has certified the results of a module. GHC withdraws the certificate of
# each binding that the plugin changes, and of each binding that uses one.
set -euo pipefail

ghc=$1
libdir=$2
flags=(-B"$libdir" -v0 -fforce-recomp -package-env - -no-user-package-db -fdiagnostics-color=never -dcore-lint)

fail() {
    printf '%s\n' "$1" >&2
    shift
    [[ $# == 0 ]] || head -n 40 "$@" >&2
    exit 1
}

cat > ChangeTwo.hs <<'HASKELL'
module ChangeTwo (plugin) where
import GHC.Plugins
-- Give the binding two the body of the binding other.
plugin :: Plugin
plugin = defaultPlugin
  { installCoreToDos = \_ todos -> pure (CoreDoPluginPass "ChangeTwo" change : todos)
  , pluginRecompile  = purePlugin }
  where
    change guts = pure (guts { mg_binds = map bind (mg_binds guts) })
      where
        others = [ b | (b, _) <- flattenBinds (mg_binds guts), name b == "other" ]
        bind (NonRec b e) = NonRec b (body b e)
        bind (Rec bs)     = Rec [ (b, body b e) | (b, e) <- bs ]
        body b _ | name b == "two", o : _ <- others = Var o
        body _ e                                    = e
    name b = occNameString (getOccName b)
HASKELL
cat > Provider.hs <<'HASKELL'
{-# LANGUAGE LogicalTypes #-}
module Provider where
data Nat = Zero | Succ Nat
two, uses, alone, other :: Nat
two = Succ (Succ Zero)
{-# NOINLINE two #-}
uses = Succ two
{-# NOINLINE uses #-}
alone = Succ Zero
{-# NOINLINE alone #-}
other = case alone of { Zero -> Zero }
{-# NOINLINE other #-}
depth :: Nat %L -> Int
depth n = case n of { Zero -> 0; Succ _ -> 1 }
HASKELL
for value in two uses alone; do
    printf '{-# LANGUAGE LogicalTypes #-}\nmodule Use_%s where\nimport Provider\nused :: Int\nused = depth %s\n' "$value" "$value" > "Use_$value.hs"
done

certified() {
    "$ghc" -B"$libdir" --show-iface Provider.hi |
        awk '/^  [a-z][A-Za-z0-9_]* ::/ { name = $1 } /^  LogicalResult: certified/ { print name }' | sort | tr '\n' ' '
}

"$ghc" "${flags[@]}" -dynamic-too -package ghc -c ChangeTwo.hs > plugin.log 2>&1 || fail 'The plugin does not compile' plugin.log
for opt in O0 O1; do
    "$ghc" -"$opt" "${flags[@]}" -c Provider.hs > plain.log 2>&1 || fail "The provider does not compile at $opt" plain.log
    [[ $(certified) == 'alone two uses ' ]] || fail "Wrong certificates without the plugin at $opt: $(certified)"
    "$ghc" -"$opt" "${flags[@]}" -package ghc -fplugin=ChangeTwo -c Provider.hs > changed.log 2>&1 ||
        fail "The provider with the plugin does not compile at $opt" changed.log
    [[ $(certified) == 'alone ' ]] || fail "Wrong certificates with the plugin at $opt: $(certified)"
    "$ghc" -"$opt" "${flags[@]}" -c Use_alone.hs > alone.log 2>&1 || fail "GHC refuses an unchanged value at $opt" alone.log
    for value in two uses; do
        if "$ghc" -"$opt" "${flags[@]}" -c "Use_$value.hs" > "$value.log" 2>&1; then fail "GHC accepts the changed value $value at $opt"; fi
        grep -Fq '[GHC-89317]' "$value.log" || fail "Expected GHC-89317 for $value at $opt" "$value.log"
    done
done

echo 'certificates after a Core plugin'
