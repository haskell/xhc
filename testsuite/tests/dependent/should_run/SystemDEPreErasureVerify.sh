#!/usr/bin/env bash
set -euo pipefail

ghc=$1
libdir=$2
scratch=$PWD

# Omit -dcore-lint, -dstg-lint, and -dcmm-lint across every compilation in this
# test so all logical, reflectEq, and structural-induction rejections prove
# always-on pre-erasure verification works with default flags (Core Lint off).
no_lint_flags=(-B"$libdir" -v0 -fforce-recomp -package-env - -no-user-package-db
               -fdiagnostics-color=never)

mkdir -p "$scratch/plug" "$scratch/mod" "$scratch/native"

# Build two plugins that corrupt a cleanly typechecked %L call:
# 1. CorruptCorePlugin: mutates Core in Core2Core (CoreDoPluginPass).
# 2. CorruptLatePlugin: mutates Core after CoreTidy (latePlugin), right before
#    CorePrep and CoreToStg erasure.
cat > "$scratch/plug/CorruptCorePlugin.hs" <<'HASKELL'
{-# LANGUAGE Haskell2010 #-}
module CorruptCorePlugin (plugin) where

import GHC.Plugins

plugin :: Plugin
plugin = defaultPlugin
  { installCoreToDos = \_ todos -> pure (todos ++ [CoreDoPluginPass "CorruptLogicalCore" corrupt])
  , pluginRecompile  = purePlugin
  }
  where
    corrupt guts =
      case [ b | (b, _) <- flattenBinds (mg_binds guts)
               , occNameString (getOccName b) == "badBool" ] of
        bad_id : _ -> pure (guts { mg_binds = map (mutBind bad_id) (mg_binds guts) })
        []         -> pure guts

    mutBind bad_id (NonRec b rhs) = NonRec b (mutRhs bad_id b rhs)
    mutBind bad_id (Rec prs)      = Rec [(b, mutRhs bad_id b rhs) | (b, rhs) <- prs]

    mutRhs bad_id b rhs
      | occNameString (getOccName b) `elem` ["goodVal", "flagVal"] = swapTrue bad_id rhs
      | otherwise                                                  = rhs

    swapTrue bad_id (Var v) | v == trueDataConId = Var bad_id
    swapTrue bad_id (App f a)                    = App (swapTrue bad_id f) (swapTrue bad_id a)
    swapTrue bad_id (Lam x e)                    = Lam x (swapTrue bad_id e)
    swapTrue bad_id (Let (NonRec x r) e)         = Let (NonRec x (swapTrue bad_id r)) (swapTrue bad_id e)
    swapTrue bad_id (Cast e co)                  = Cast (swapTrue bad_id e) co
    swapTrue bad_id (Tick t e)                   = Tick t (swapTrue bad_id e)
    swapTrue _      e                            = e
HASKELL

cat > "$scratch/plug/CorruptLatePlugin.hs" <<'HASKELL'
{-# LANGUAGE Haskell2010 #-}
module CorruptLatePlugin (plugin) where

import GHC.Plugins

plugin :: Plugin
plugin = defaultPlugin
  { latePlugin      = \_ _ (cgguts, ccst) ->
      case [ b | (b, _) <- flattenBinds (cg_binds cgguts)
               , occNameString (getOccName b) == "badBool" ] of
        bad_id : _ -> pure (cgguts { cg_binds = map (mutBind bad_id) (cg_binds cgguts) }, ccst)
        []         -> pure (cgguts, ccst)
  , pluginRecompile = purePlugin
  }
  where
    mutBind bad_id (NonRec b rhs) = NonRec b (mutRhs bad_id b rhs)
    mutBind bad_id (Rec prs)      = Rec [(b, mutRhs bad_id b rhs) | (b, rhs) <- prs]

    mutRhs bad_id b rhs
      | occNameString (getOccName b) == "goodVal" = swapTrue bad_id rhs
      | otherwise                                 = rhs

    swapTrue bad_id (Var v) | v == trueDataConId = Var bad_id
    swapTrue bad_id (App f a)                    = App (swapTrue bad_id f) (swapTrue bad_id a)
    swapTrue bad_id (Lam x e)                    = Lam x (swapTrue bad_id e)
    swapTrue bad_id (Let (NonRec x r) e)         = Let (NonRec x (swapTrue bad_id r)) (swapTrue bad_id e)
    swapTrue bad_id (Cast e co)                  = Cast (swapTrue bad_id e) co
    swapTrue bad_id (Tick t e)                   = Tick t (swapTrue bad_id e)
    swapTrue _      e                            = e
HASKELL

"$ghc" "${no_lint_flags[@]}" -O0 -dynamic-too -package ghc \
    -i"$scratch/plug" -odir "$scratch/plug" -hidir "$scratch/plug" \
    -c "$scratch/plug/CorruptCorePlugin.hs" "$scratch/plug/CorruptLatePlugin.hs"

# 3. CorruptReflectLatePlugin: replaces a reflectEq-elaborated Bool binding with
#    an Int Id after CoreTidy (testing -XLogicalTypes pre-erasure lint even when
#    no %L binder remains in Core).
cat > "$scratch/plug/CorruptReflectLatePlugin.hs" <<'HASKELL'
{-# LANGUAGE Haskell2010 #-}
module CorruptReflectLatePlugin (plugin) where

import GHC.Plugins

plugin :: Plugin
plugin = defaultPlugin
  { latePlugin      = \_ _ (cgguts, ccst) ->
      case [ b | (b, _) <- flattenBinds (cg_binds cgguts)
               , occNameString (getOccName b) == "badInt" ] of
        bad_id : _ -> pure (cgguts { cg_binds = map (mutBind bad_id) (cg_binds cgguts) }, ccst)
        []         -> pure (cgguts, ccst)
  , pluginRecompile = purePlugin
  }
  where
    mutBind bad_id (NonRec b rhs)
      | occNameString (getOccName b) == "goodVal" = NonRec b (Var bad_id)
      | otherwise                                 = NonRec b rhs
    mutBind bad_id (Rec prs) =
      Rec [ (b, if occNameString (getOccName b) == "goodVal" then Var bad_id else rhs)
          | (b, rhs) <- prs ]
HASKELL

"$ghc" "${no_lint_flags[@]}" -O0 -dynamic-too -package ghc \
    -i"$scratch/plug" -odir "$scratch/plug" -hidir "$scratch/plug" \
    -c "$scratch/plug/CorruptReflectLatePlugin.hs"

cat > "$scratch/mod/LogicalProv.hs" <<'HASKELL'
{-# LANGUAGE DependentTypes, LogicalTypes #-}
module LogicalProv (takes) where

import GHC.TerminationMode (L)

{-# NOINLINE takes #-}
takes :: Bool %L -> Bool
takes b = case b of
  True  -> True
  False -> False
HASKELL

cat > "$scratch/mod/LogicalTarget.hs" <<'HASKELL'
{-# LANGUAGE DependentTypes, LogicalTypes #-}
-- Without (..) after flagVal the interface has no body of it, and no certificate.
module LogicalTarget (Flag (..), flagVal (..), goodVal, badBool) where

import LogicalProv (takes)

data Flag = Flag Bool

-- A certified value.
{-# NOINLINE flagVal #-}
flagVal :: Flag
flagVal = Flag True

{-# NOINLINE badBool #-}
badBool :: Bool
badBool = error "corrupted"

{-# NOINLINE goodVal #-}
goodVal :: Bool
goodVal = takes True
HASKELL

# Client WITHOUT -XLogicalTypes calling an imported %L function.
cat > "$scratch/mod/NoExtClient.hs" <<'HASKELL'
module NoExtClient (goodVal, badBool) where

import LogicalProv (takes)

{-# NOINLINE badBool #-}
badBool :: Bool
badBool = error "corrupted"

{-# NOINLINE goodVal #-}
goodVal :: Bool
goodVal = takes True
HASKELL

for opt in O0 O2; do
    here="$scratch/run-$opt"
    mkdir -p "$here" "$here/core" "$here/late" "$here/noext"
    for d in "$here/core" "$here/late" "$here/noext"; do
        ln -sf "$scratch"/plug/Corrupt* "$d/"
    done
    "$ghc" "${no_lint_flags[@]}" -"$opt" -hidir "$here" -odir "$here" \
        -c "$scratch/mod/LogicalProv.hs"
    for d in "$here/core" "$here/late" "$here/noext"; do
        ln -sf "$here"/LogicalProv* "$d/"
    done

    # Clean compilation under -fno-core-lint succeeds.
    "$ghc" "${no_lint_flags[@]}" -"$opt" -i"$here" -hidir "$here" -odir "$here" \
        -c "$scratch/mod/LogicalTarget.hs"
    "$ghc" "${no_lint_flags[@]}" -"$opt" -i"$here" -hidir "$here" -odir "$here" \
        -c "$scratch/mod/NoExtClient.hs"

    # GHC judges logical evidence before any plugin runs, and it trusts a plugin.
    # See Note [Judging logical evidence one time] in GHC.Core.Lint.
    # 1. A Core plugin can change a certified value. Then the value loses its certificate.
    certificates() { "$ghc" -B"$libdir" --show-iface "$1/LogicalTarget.hi" | grep -c 'LogicalResult: certified' || true; }
    if [[ $(certificates "$here") != 1 ]]; then
        echo "FAIL flagVal has no certificate without the plugin ($opt), so the test shows nothing" >&2
        exit 1
    fi
    st=0
    "$ghc" "${no_lint_flags[@]}" -"$opt" -package ghc -fplugin=CorruptCorePlugin \
        -i"$scratch/plug:$here" -hidir "$here/core" -odir "$here/core" \
        -c "$scratch/mod/LogicalTarget.hs" > "$here/core-plug.log" 2>&1 || st=$?
    if [[ $st != 0 || $(certificates "$here/core") != 0 ]]; then
        cat "$here/core-plug.log" >&2
        echo "FAIL flagVal keeps its certificate after a Core plugin changed it ($opt), exit $st" >&2
        exit 1
    fi

    # 2. A late plugin runs after GHC made the interface. Its author is responsible for the result.
    # See Note [Plugin hooks and Dependent Haskell pipelines] in GHC.Driver.Plugins.
    st=0
    "$ghc" "${no_lint_flags[@]}" -"$opt" -package ghc -fplugin=CorruptLatePlugin \
        -i"$scratch/plug:$here" -hidir "$here/late" -odir "$here/late" \
        -c "$scratch/mod/LogicalTarget.hs" > "$here/late-plug.log" 2>&1 || st=$?
    if [[ $st != 0 ]]; then
        cat "$here/late-plug.log" >&2
        echo "FAIL the module with a late plugin does not compile ($opt), exit $st" >&2
        exit 1
    fi

    # 3. The same for a client WITHOUT -XLogicalTypes importing a %L function.
    st=0
    "$ghc" "${no_lint_flags[@]}" -"$opt" -package ghc -fplugin=CorruptLatePlugin \
        -i"$scratch/plug:$here" -hidir "$here/noext" -odir "$here/noext" \
        -c "$scratch/mod/NoExtClient.hs" > "$here/noext-plug.log" 2>&1 || st=$?
    if [[ $st != 0 ]]; then
        cat "$here/noext-plug.log" >&2
        echo "FAIL the client with a late plugin does not compile ($opt), exit $st" >&2
        exit 1
    fi

    echo "PASS a Core plugin withdraws a certificate ($opt)"
done

# Control: ordinary non-logical module does not run Core Lint when -dcore-lint is omitted.
cat > "$scratch/mod/PlainControl.hs" <<'HASKELL'
module PlainControl (goodVal, badInt) where

{-# NOINLINE badInt #-}
badInt :: Int
badInt = 42

{-# NOINLINE goodVal #-}
goodVal :: Bool
goodVal = True
HASKELL

mkdir -p "$scratch/plain-late"
ln -sf "$scratch"/plug/Corrupt* "$scratch/plain-late/"
"$ghc" "${no_lint_flags[@]}" -O0 -package ghc -fplugin=CorruptReflectLatePlugin \
    -i"$scratch/plug" -hidir "$scratch/plain-late" -odir "$scratch/plain-late" \
    -c "$scratch/mod/PlainControl.hs"
echo "PASS ordinary non-logical control keeps Core Lint opt-in"

# 4. reflectEq positive and negative checks explicitly under -fno-core-lint.
cat > "$scratch/mod/ReflectGood.hs" <<'HASKELL'
{-# LANGUAGE DataKinds, DependentTypes, LogicalTypes, TypeOperators #-}
module Main (main) where

import Data.Type.Equality ((:~:)(Refl))
import GHC.TerminationMode (reflectEq)

main :: IO ()
main = print (reflectEq (Refl :: Bool :~: Bool) True)
HASKELL

mkdir -p "$scratch/reflect-ok"
"$ghc" "${no_lint_flags[@]}" -O2 -outputdir "$scratch/reflect-ok" \
    "$scratch/mod/ReflectGood.hs" -o "$scratch/reflect-ok/main"
"$scratch/reflect-ok/main"

cat > "$scratch/mod/ReflectBad.hs" <<'HASKELL'
{-# LANGUAGE DataKinds, DependentTypes, LogicalTypes, TypeOperators #-}
module ReflectBad where

import Data.Type.Equality ((:~:)(Refl))
import GHC.TerminationMode (reflectEq)

bad :: (Bool :~: Bool) -> Bool
bad p = reflectEq p True
HASKELL

st=0
"$ghc" "${no_lint_flags[@]}" -O2 -fno-code -c "$scratch/mod/ReflectBad.hs" \
    > "$scratch/reflect-bad.log" 2>&1 || st=$?
if [[ $st != 1 ]] || ! grep -Fq '[GHC-93017]' "$scratch/reflect-bad.log"; then
    cat "$scratch/reflect-bad.log" >&2
    echo "FAIL reflectEq negative check under -fno-core-lint, exit $st" >&2
    exit 1
fi

# A late plugin that breaks the types of a -XLogicalTypes reflectEq module. Core Lint after
# the plugin still checks types, if -dcore-lint asks for it.
cat > "$scratch/mod/ReflectTarget.hs" <<'HASKELL'
{-# LANGUAGE DataKinds, DependentTypes, LogicalTypes, TypeOperators #-}
module ReflectTarget (goodVal, badInt) where

import Data.Type.Equality ((:~:)(Refl))
import GHC.TerminationMode (reflectEq)

{-# NOINLINE badInt #-}
badInt :: Int
badInt = 42

{-# NOINLINE goodVal #-}
goodVal :: Bool
goodVal = reflectEq (Refl :: Bool :~: Bool) True
HASKELL

mkdir -p "$scratch/reflect-late"
ln -sf "$scratch"/plug/Corrupt* "$scratch/reflect-late/"
st=0
"$ghc" "${no_lint_flags[@]}" -dcore-lint -O0 -package ghc -fplugin=CorruptReflectLatePlugin \
    -i"$scratch/plug" -hidir "$scratch/reflect-late" -odir "$scratch/reflect-late" \
    -c "$scratch/mod/ReflectTarget.hs" > "$scratch/reflect-late.log" 2>&1 || st=$?
if [[ $st == 0 ]] || ! grep -Fq "Core Lint" "$scratch/reflect-late.log"; then
    cat "$scratch/reflect-late.log" >&2
    echo "FAIL Core Lint does not refuse the late plugin that breaks the types, exit $st" >&2
    exit 1
fi
echo "PASS reflectEq verification without -dcore-lint"

# 5. Checked structural induction positive and negative checks explicitly under -fno-core-lint.
cat > "$scratch/native/Rows.hs" <<'HASKELL'
{-# LANGUAGE DataKinds, GADTs, TypeFamilies #-}
module Rows (Length(..), Row(..), Join) where

data Length = Start | Next Length

data Row (n :: Length) a where
  End  :: Row 'Start a
  Cell :: a -> Row n a -> Row ('Next n) a

type family Join (n :: Length) (m :: Length) :: Length where
  Join 'Start    m = m
  Join ('Next n) m = 'Next (Join n m)
HASKELL

"$ghc" "${no_lint_flags[@]}" -hidir "$scratch/native" -odir "$scratch/native" \
    -c "$scratch/native/Rows.hs"

cat > "$scratch/native/GoodTransport.hs" <<'HASKELL'
{-# LANGUAGE DataKinds, DependentTypes, LogicalTypes, ScopedTypeVariables #-}
module GoodTransport (transport) where

import Data.Type.Equality ((:~:)(Refl))
import GHC.TerminationMode (L, reflectEq)
import Rows (Join, Length(..), Row)

rightIdentity :: foreach (n %L :: Length) -> Join n 'Start :~: n
rightIdentity Start    = Refl
rightIdentity (Next k) = case rightIdentity k of Refl -> Refl

transport :: forall (n %L :: Length) a. Row (Join n 'Start) a -> Row n a
transport xs = reflectEq (rightIdentity n) xs
HASKELL

"$ghc" "${no_lint_flags[@]}" -fchecked-native-nat-transport \
    -i"$scratch/native" -hidir "$scratch/native" -odir "$scratch/native" \
    -c "$scratch/native/GoodTransport.hs"

cat > "$scratch/native/BadTransport.hs" <<'HASKELL'
{-# LANGUAGE DataKinds, DependentTypes, LogicalTypes, ScopedTypeVariables #-}
module BadTransport (transport) where

import Data.Type.Equality ((:~:)(Refl))
import GHC.TerminationMode (L, reflectEq)
import Rows (Join, Length(..), Row)

rightIdentity :: foreach (n %L :: Length) -> Join n ('Next 'Start) :~: n
rightIdentity Start    = error "bad base case"
rightIdentity (Next k) = case rightIdentity k of Refl -> Refl

transport :: forall (n %L :: Length) a. Row (Join n ('Next 'Start)) a -> Row n a
transport xs = reflectEq (rightIdentity n) xs
HASKELL

st=0
"$ghc" "${no_lint_flags[@]}" -fchecked-native-nat-transport \
    -i"$scratch/native" -hidir "$scratch/native" -odir "$scratch/native" \
    -c "$scratch/native/BadTransport.hs" > "$scratch/native/bad-transport.log" 2>&1 || st=$?
if [[ $st == 0 ]]; then
    cat "$scratch/native/bad-transport.log" >&2
    echo "FAIL structural induction negative check under -fno-core-lint unexpectedly succeeded" >&2
    exit 1
fi
echo "PASS structural induction verification without -dcore-lint"
