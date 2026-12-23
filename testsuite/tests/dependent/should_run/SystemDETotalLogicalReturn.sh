#!/usr/bin/env bash
set -euo pipefail

ghc=$1
libdir=$2
scratch=$PWD
base_flags=(-B"$libdir" -v0 -package-env - -no-user-package-db
            -fdiagnostics-color=never -dcore-lint -dstg-lint)

write_provider() {
    local dst=$1
    cat > "$dst" <<'HASKELL'
{-# LANGUAGE DataKinds, DependentTypes, LogicalTypes #-}
module Prov
  ( Nat (..)
  , add (..), isEven (..), isOdd (..), addAcc (..), two (..)
  , unmarkedRec (..), partialRec (..)
  , termRec (..), trustedRec (..), opaqueRec (..)
  ) where

data Nat = Zero | Succ Nat

{-# TOTAL add #-}
add :: Nat -> Nat -> Nat
add Zero     y = y
add (Succ x) y = Succ (add x y)

{-# TOTAL isEven #-}
isEven :: Nat -> Bool
isEven Zero     = True
isEven (Succ n) = isOdd n

{-# TOTAL isOdd #-}
isOdd :: Nat -> Bool
isOdd Zero     = False
isOdd (Succ n) = isEven n

{-# TOTAL addAcc #-}
addAcc :: Nat -> Nat -> Nat
addAcc x y = go x y
  where
    go Zero     acc = acc
    go (Succ n) acc = go n (Succ acc)

{-# TOTAL two #-}
two :: Nat
two = add (Succ Zero) (Succ Zero)

unmarkedRec :: Nat -> Nat
unmarkedRec Zero     = Zero
unmarkedRec (Succ n) = Succ (unmarkedRec n)

partialRec :: Nat -> Nat
partialRec Zero     = error "partial"
partialRec (Succ n) = Succ (partialRec n)

{-# TERMINATING termRec #-}
termRec :: Nat -> Nat
termRec Zero     = Zero
termRec (Succ n) = Succ (termRec n)

{-# TRUSTED trustedRec #-}
trustedRec :: Nat -> Nat
trustedRec Zero     = Zero
trustedRec (Succ n) = Succ (trustedRec n)

{-# OPAQUE opaqueRec #-}
{-# TOTAL opaqueRec #-}
opaqueRec :: Nat -> Nat
opaqueRec Zero     = Zero
opaqueRec (Succ n) = Succ (opaqueRec n)
HASKELL
}

write_ruled_provider() {
    local dst=$1
    cat > "$dst" <<'HASKELL'
{-# LANGUAGE DataKinds, DependentTypes, LogicalTypes #-}
{-# OPTIONS_GHC -fwrite-totality #-}
module RuledProv (Nat (..), ruledRec (..)) where

data Nat = Zero | Succ Nat

{-# NOINLINE ruledRec #-}
ruledRec :: Nat -> Nat
ruledRec Zero     = Zero
ruledRec (Succ n) = Succ (ruledRec n)

{-# RULES "ruledRec/bad" ruledRec Zero = error "rewritten" #-}
HASKELL
}

write_trusted_provider() {
    local dst=$1
    cat > "$dst" <<'HASKELL'
{-# LANGUAGE DataKinds, DependentTypes, LogicalTypes #-}
{-# OPTIONS_GHC -fwrite-totality #-}
module TrustedProv (Bad (..), Wrap (..), wrapRec (..), wrapId (..), usesBad (..)) where

{-# TRUSTED Bad #-}
data Bad = MkBad (Bad -> Bool)

data Wrap = WrapNil | WrapCons Bad Wrap

wrapRec :: Wrap -> Wrap
wrapRec WrapNil        = WrapNil
wrapRec (WrapCons b w) = WrapCons b (wrapRec w)

wrapId :: Wrap -> Wrap
wrapId w = w

{-# NOINLINE runBad #-}
runBad :: Bad -> Bool
runBad (MkBad f) = f (MkBad f)

usesBad :: Bool -> Bool
usesBad _ = runBad (MkBad runBad)
HASKELL
}

write_hurkens_provider() {
    local dst=$1
    cat > "$dst" <<'HASKELL'
{-# LANGUAGE DataKinds, DependentTypes, ImpredicativeTypes, PolyKinds, RankNTypes, ScopedTypeVariables, TypeApplications #-}
module HurkensProv (hurkImpredApp (..), hurkImpredData (..), hurkTypeInType (..)) where

import Data.Kind (Type)

{-# NOINLINE polyId #-}
polyId :: forall (a :: Type). a -> a
polyId x = x

{-# TOTAL hurkImpredApp #-}
hurkImpredApp :: Bool -> Bool
hurkImpredApp b =
  let f :: forall (x :: Type). x -> x
      f = polyId @(forall (x :: Type). x -> x) (\x -> x)
  in f b

data Imp = ImpNone | MkImp (forall (a :: Type). a -> a)

{-# NOINLINE runImp #-}
runImp :: Imp -> Bool -> Bool
runImp ImpNone   b = b
runImp (MkImp f) b = f b

{-# TOTAL hurkImpredData #-}
hurkImpredData :: Bool -> Bool
hurkImpredData b = runImp (MkImp (\x -> x)) b

data Box (a :: k) = BoxNone | MkBox

{-# NOINLINE useTypeBox #-}
useTypeBox :: Box Type -> Bool -> Bool
useTypeBox BoxNone b = not b
useTypeBox MkBox   b = b

{-# TOTAL hurkTypeInType #-}
hurkTypeInType :: Bool -> Bool
hurkTypeInType b = useTypeBox (MkBox @Type @Type) b
HASKELL
}

write_client() {
    local dst=$1
    cat > "$dst" <<'HASKELL'
{-# LANGUAGE DataKinds, DependentTypes, LogicalTypes, ScopedTypeVariables, TypeApplications #-}
module Main (main) where

import Data.Proxy (Proxy (..))
import GHC.TerminationMode (L)
import Prov (Nat (..), add (..), isEven (..), isOdd (..), addAcc (..), two (..))

{-# NOINLINE isZeroL #-}
isZeroL :: Nat %L -> Bool
isZeroL n = case n of
  Zero   -> True
  Succ _ -> False

{-# NOINLINE boolL #-}
boolL :: Bool %L -> Bool
boolL b = case b of
  True  -> True
  False -> False

checkedNat :: forall (n %L :: Nat). Proxy n
checkedNat = Proxy

checkedBool :: forall (b %L :: Bool). Proxy b
checkedBool = Proxy

erasedAdd :: forall (n %L :: Nat) (m %L :: Nat). Proxy (add n m)
erasedAdd = checkedNat @(add n m)

erasedEven :: forall (n %L :: Nat). Proxy (isEven n)
erasedEven = checkedBool @(isEven n)

erasedOdd :: forall (n %L :: Nat). Proxy (isOdd n)
erasedOdd = checkedBool @(isOdd n)

erasedAddAcc :: forall (n %L :: Nat) (m %L :: Nat). Proxy (addAcc n m)
erasedAddAcc = checkedNat @(addAcc n m)

erasedTwo :: Proxy two
erasedTwo = checkedNat @two

useValues :: Nat %L -> (Bool, Bool, Bool, Bool, Bool, Bool, Bool, Bool)
useValues n =
  ( isZeroL (add n n)
  , boolL (isEven n)
  , boolL (isOdd n)
  , isZeroL (addAcc n (Succ Zero))
  , isZeroL (let accRes = addAcc n (Succ n) in accRes)
  , isZeroL two
  , isZeroL (let cafRes = two in cafRes)
  , boolL (isEven (add two (addAcc n (Succ Zero))))
  )

main :: IO ()
main = print
  ( useValues Zero
  , useValues (Succ Zero)
  , erasedAdd @'Zero @('Succ 'Zero)
  , erasedEven @('Succ ('Succ 'Zero))
  , erasedOdd @('Succ 'Zero)
  , erasedAddAcc @('Succ 'Zero) @('Succ 'Zero)
  , erasedTwo
  , checkedNat @(add two ('Succ 'Zero))
  )
HASKELL
}

assert_certified() {
    local iface=$1 fn=$2 opt=$3
    awk -v fn="$fn" '
      $1 == fn && $2 == "::" { in_decl=1; next }
      in_decl && /^[0-9a-f]{32}$/ { in_decl=0 }
      in_decl && /LogicalResult: certified/ { found=1 }
      END { exit (found ? 0 : 1) }
    ' "$iface" || { echo "Expected LogicalResult: certified for $fn ($opt)" >&2; exit 1; }
}

assert_not_certified() {
    local iface=$1 fn=$2 opt=$3
    awk -v fn="$fn" '
      $1 == fn && $2 == "::" { in_decl=1; next }
      in_decl && /^[0-9a-f]{32}$/ { in_decl=0 }
      in_decl && /LogicalResult: certified/ { bad=1 }
      END { exit (bad ? 1 : 0) }
    ' "$iface" || { echo "Unexpected LogicalResult: certified for $fn ($opt)" >&2; exit 1; }
}

for opt in O0 O2; do
    here="$scratch/$opt"
    mkdir -p "$here/prov" "$here/ifaces" "$here/client" "$here/neg"
    write_provider "$here/prov/Prov.hs"
    write_trusted_provider "$here/prov/TrustedProv.hs"
    write_hurkens_provider "$here/prov/HurkensProv.hs"
    extra=()
    if [[ $opt == O0 ]]; then
        extra+=(-fomit-interface-pragmas)
    fi

    "$ghc" "${base_flags[@]}" -fforce-recomp -"$opt" "${extra[@]}" \
        -hidir "$here/ifaces" -odir "$here/ifaces" -c "$here/prov/Prov.hs"
    "$ghc" "${base_flags[@]}" -fforce-recomp -"$opt" "${extra[@]}" \
        -hidir "$here/ifaces" -odir "$here/ifaces" -c "$here/prov/TrustedProv.hs"
    "$ghc" "${base_flags[@]}" -fforce-recomp -"$opt" "${extra[@]}" \
        -hidir "$here/ifaces" -odir "$here/ifaces" -c "$here/prov/HurkensProv.hs"

    # Hide all provider sources completely before inspecting interfaces and building clients.
    rm -f "$here/prov/Prov.hs" "$here/prov/TrustedProv.hs" "$here/prov/HurkensProv.hs"

    "$ghc" -B"$libdir" --show-iface "$here/ifaces/Prov.hi" > "$here/prov.iface"
    "$ghc" -B"$libdir" --show-iface "$here/ifaces/TrustedProv.hi" > "$here/trusted.iface"
    "$ghc" -B"$libdir" --show-iface "$here/ifaces/HurkensProv.hi" > "$here/hurkens.iface"

    for ok_fn in add isEven isOdd addAcc two; do
        assert_certified "$here/prov.iface" "$ok_fn" "$opt"
    done
    for bad_fn in unmarkedRec partialRec termRec trustedRec opaqueRec; do
        assert_not_certified "$here/prov.iface" "$bad_fn" "$opt"
    done
    for bad_fn in wrapRec wrapId usesBad; do
        assert_not_certified "$here/trusted.iface" "$bad_fn" "$opt"
    done
    for bad_fn in hurkImpredApp hurkImpredData hurkTypeInType; do
        assert_not_certified "$here/hurkens.iface" "$bad_fn" "$opt"
    done

    write_client "$here/client/Client.hs"
    (
        cd "$here/client"
        "$ghc" "${base_flags[@]}" -fforce-recomp -"$opt" -i"$here/ifaces" -c Client.hs
        "$ghc" "${base_flags[@]}" Client.o "$here/ifaces/Prov.o" -o client
        ./client
    )

    reject() {
        local name=$1 code=$2 status=0
        shift 2
        cat > "$here/neg/$name.hs"
        "$ghc" "${base_flags[@]}" -fforce-recomp -"$opt" -i"$here/ifaces" -fno-code "$@" \
            -c "$here/neg/$name.hs" > "$here/neg/$name.log" 2>&1 || status=$?
        if [[ $status != 1 ]] || ! grep -Fq "[$code]" "$here/neg/$name.log"; then
            cat "$here/neg/$name.log" >&2
            printf 'FAIL %s (%s): expected [%s], got exit %s\n' "$name" "$opt" "$code" "$status" >&2
            return 1
        fi
    }

    reject_static_bool() {
        local name=$1 source="$here/neg/direct-$1.hs"
        cat > "$source"
        # The direct call evaluates the programmatic Bool. A longer call spine
        # still needs a checked certificate for that same source expression.
        "$ghc" "${base_flags[@]}" -fforce-recomp -"$opt" -i"$here/ifaces" -fno-code -c "$source"
        sed 's/^bad b = boolL (/bad b = (id boolL) (/' "$source" | reject "$name" GHC-89317
    }

    for bad_fn in unmarkedRec partialRec termRec trustedRec opaqueRec; do
        reject "val-$bad_fn" GHC-89317 <<HASKELL
{-# LANGUAGE DependentTypes, LogicalTypes #-}
module Reject where
import GHC.TerminationMode (L)
import Prov (Nat (..), $bad_fn)
isZeroL :: Nat %L -> Bool
isZeroL n = case n of { Zero -> True; Succ _ -> False }
bad :: Nat %L -> Bool
bad n = isZeroL ($bad_fn n)
HASKELL
    done

    for bad_fn in hurkImpredApp hurkImpredData hurkTypeInType; do
        reject_static_bool "val-$bad_fn" <<HASKELL
{-# LANGUAGE DependentTypes, LogicalTypes #-}
module Reject where
import GHC.TerminationMode (L)
import HurkensProv ($bad_fn)
boolL :: Bool %L -> Bool
boolL b = b
bad :: Bool %L -> Bool
bad b = boolL ($bad_fn b)
HASKELL
    done

    reject "val-usesBad" GHC-89317 <<'HASKELL'
{-# LANGUAGE DependentTypes, LogicalTypes #-}
module Reject where
import GHC.TerminationMode (L)
import TrustedProv (usesBad)
boolL :: Bool %L -> Bool
boolL b = case b of { True -> True; False -> False }
bad :: Bool %L -> Bool
bad b = boolL (usesBad b)
HASKELL

    if [[ $opt == O0 ]]; then
        write_ruled_provider "$here/prov/RuledProv.hs"
        "$ghc" "${base_flags[@]}" -fforce-recomp -O0 -fomit-interface-pragmas \
            -hidir "$here/ifaces" -odir "$here/ifaces" -c "$here/prov/RuledProv.hs"
        rm -f "$here/prov/RuledProv.hs"
        "$ghc" -B"$libdir" --show-iface "$here/ifaces/RuledProv.hi" > "$here/ruled.iface"
        assert_not_certified "$here/ruled.iface" ruledRec O0
        reject "val-ruledRec-O0" GHC-89317 <<'HASKELL'
{-# LANGUAGE DependentTypes, LogicalTypes #-}
module Reject where
import GHC.TerminationMode (L)
import RuledProv (Nat (..), ruledRec)
isZeroL :: Nat %L -> Bool
isZeroL n = case n of { Zero -> True; Succ _ -> False }
bad :: Nat %L -> Bool
bad n = isZeroL (ruledRec n)
HASKELL
    fi

    if [[ $opt == O2 ]]; then
        write_ruled_provider "$here/prov/RuledProv.hs"
        "$ghc" "${base_flags[@]}" -fforce-recomp -O2 \
            -hidir "$here/ifaces" -odir "$here/ifaces" -c "$here/prov/RuledProv.hs"
        rm -f "$here/prov/RuledProv.hs"
        "$ghc" -B"$libdir" --show-iface "$here/ifaces/RuledProv.hi" > "$here/ruled.iface"
        assert_not_certified "$here/ruled.iface" ruledRec O2
        reject "val-ruledRec-O2" GHC-89317 <<'HASKELL'
{-# LANGUAGE DependentTypes, LogicalTypes #-}
module Reject where
import GHC.TerminationMode (L)
import RuledProv (Nat (..), ruledRec)
isZeroL :: Nat %L -> Bool
isZeroL n = case n of { Zero -> True; Succ _ -> False }
bad :: Nat %L -> Bool
bad n = isZeroL (ruledRec n)
HASKELL
        reject "orphan-rule-val" GHC-83605 <<'HASKELL'
{-# LANGUAGE DependentTypes, LogicalTypes #-}
{-# OPTIONS_GHC -Wno-orphans -Wno-inline-rule-shadowing #-}
module Reject where
import GHC.TerminationMode (L)
import Prov (Nat (..), add)
{-# RULES "orphan/add" forall y. add Zero y = error "rewritten" #-}
isZeroL :: Nat %L -> Bool
isZeroL n = case n of { Zero -> True; Succ _ -> False }
bad :: Nat %L -> Bool
bad n = isZeroL (add n n)
HASKELL
        reject "orphan-rule-erased" GHC-83605 <<'HASKELL'
{-# LANGUAGE DataKinds, DependentTypes, LogicalTypes, ScopedTypeVariables, TypeApplications #-}
{-# OPTIONS_GHC -Wno-orphans -Wno-inline-rule-shadowing #-}
module Reject where
import Data.Proxy (Proxy (..))
import GHC.TerminationMode (L)
import Prov (Nat (..), add (..))
{-# RULES "orphan/add" forall y. add Zero y = error "rewritten" #-}
checkedNat :: forall (n %L :: Nat). Proxy n
checkedNat = Proxy
bad :: forall (n %L :: Nat). Proxy (add n n)
bad = checkedNat @(add n n)
HASKELL
    fi
    echo "PASS totality-certified logical return values ($opt)"
done

# Body-only recompilation invalidation (WITHOUT -fforce-recomp) at -O0 and -O2.
for opt in O0 O2; do
    recomp="$scratch/recomp-$opt"
    mkdir -p "$recomp"
    cat > "$recomp/RecompProv.hs" <<'HASKELL'
{-# LANGUAGE DataKinds, DependentTypes, LogicalTypes #-}
module RecompProv (Nat (..), add (..)) where

data Nat = Zero | Succ Nat

{-# TOTAL add #-}
add :: Nat -> Nat -> Nat
add Zero     y = y
add (Succ x) y = Succ (add x y)
HASKELL
    cat > "$recomp/RecompValClient.hs" <<'HASKELL'
{-# LANGUAGE DependentTypes, LogicalTypes #-}
module RecompValClient (useAdd) where
import GHC.TerminationMode (L)
import RecompProv (Nat (..), add)

isZeroL :: Nat %L -> Bool
isZeroL n = case n of
  Zero   -> True
  Succ _ -> False

useAdd :: Nat %L -> Bool
useAdd x = isZeroL (add x (Succ Zero))
HASKELL
    cat > "$recomp/RecompErasedClient.hs" <<'HASKELL'
{-# LANGUAGE DataKinds, DependentTypes, LogicalTypes, ScopedTypeVariables, TypeApplications #-}
module RecompErasedClient (useErased) where
import Data.Proxy (Proxy (..))
import GHC.TerminationMode (L)
import RecompProv (Nat (..), add (..))

checkedNat :: forall (n %L :: Nat). Proxy n
checkedNat = Proxy

useErased :: forall (n %L :: Nat) (m %L :: Nat). Proxy (add n m)
useErased = checkedNat @(add n m)
HASKELL

    (
        cd "$recomp"
        extra=()
        if [[ $opt == O0 ]]; then
            extra+=(-fomit-interface-pragmas)
        fi
        "$ghc" "${base_flags[@]}" --make -"$opt" "${extra[@]}" RecompValClient.hs RecompErasedClient.hs
        "$ghc" -B"$libdir" --show-iface RecompProv.hi | grep -B1 -E '^  (add|T:add) ::' > abi-before.txt

        # Body-only edit keeping the exact same type signature, making add diverge.
        cat > RecompProv.hs <<'HASKELL'
{-# LANGUAGE DataKinds, DependentTypes, LogicalTypes #-}
module RecompProv (Nat (..), add (..)) where

data Nat = Zero | Succ Nat

add :: Nat -> Nat -> Nat
add x y = add x y
HASKELL
        touch -d '+5 seconds' RecompProv.hs

        status_val=0
        "$ghc" "${base_flags[@]}" --make -"$opt" "${extra[@]}" RecompValClient.hs > val-recomp.log 2>&1 || status_val=$?
        if [[ $status_val != 1 ]] || ! grep -Fq '[GHC-89317]' val-recomp.log; then
            cat val-recomp.log >&2
            echo "FAIL body-only invalidation for value client ($opt), exit $status_val" >&2
            exit 1
        fi

        "$ghc" -B"$libdir" --show-iface RecompProv.hi | grep -B1 -E '^  (add|T:add) ::' > abi-after.txt
        if cmp -s abi-before.txt abi-after.txt; then
            echo "FAIL expected RecompProv.hi ABI hash change after body-only edit ($opt)" >&2
            exit 1
        fi

        status_erased=0
        "$ghc" "${base_flags[@]}" --make -"$opt" "${extra[@]}" RecompErasedClient.hs > erased-recomp.log 2>&1 || status_erased=$?
        if [[ $status_erased != 1 ]]; then
            cat erased-recomp.log >&2
            echo "FAIL body-only invalidation for erased client ($opt), exit $status_erased" >&2
            exit 1
        fi
    )
    echo "PASS totality body-only recompilation invalidation ($opt)"
done
