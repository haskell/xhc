#!/usr/bin/env bash
set -euo pipefail

ghc=$1
libdir=$2
scratch=$PWD
flags=(-B"$libdir" -v0 -fforce-recomp -package-env - -no-user-package-db
       -fdiagnostics-color=never -dcore-lint -dstg-lint)

mkdir -p "$scratch/ord" "$scratch/trustedmod" "$scratch/ifaces" "$scratch/pos" "$scratch/neg" "$scratch/native"

# 1. Ordinary (non-LogicalTypes) provider compiled WITHOUT -fwrite-totality.
cat > "$scratch/ord/OrdinaryProv.hs" <<'HASKELL'
{-# LANGUAGE DataKinds, DependentTypes, ExistentialQuantification, GADTs,
             KindSignatures, RankNTypes, NoLogicalTypes #-}
module OrdinaryProv
  ( Nat(..), Tree(..), Vec(..)
  , Bad(..), MutA(..), MutB(..), Contra(..), BadViaContra(..), Loop(..), NonPosHO(..)
  , HurkensU(..), Dyn(..), Imp(..)
  , TrustedNat(..)
  , termNot (..), trustedNot (..)
  ) where

import Data.Kind (Type)

data Nat = Z | S Nat
  deriving (Eq, Show)

data Tree a = Leaf a | Branch (Tree a) (Tree a)
  deriving (Eq, Show)

data Vec (n :: Nat) a where
  VNil :: Vec 'Z a
  VCons :: a -> Vec n a -> Vec ('S n) a

data Bad = MkBad (Bad -> Bool)

data MutA = MkMutA MutB
data MutB = MkMutB (MutA -> Bool)

newtype Contra a = Contra (a -> Bool)
data BadViaContra = MkBadViaContra (Contra BadViaContra)

newtype Loop = Loop Loop

data NonPosHO (f :: Type -> Type) = MkNonPosHO (f (NonPosHO f))

data HurkensU = MkU (forall (a :: Type). ((a -> Type) -> a) -> a)
data Dyn = forall (a :: Type). MkDyn a
data Imp = MkImp (forall (a :: Type). a -> a)

{-# TRUSTED TrustedNat #-}
data TrustedNat = TZ | TS TrustedNat

{-# TERMINATING termNot #-}
termNot :: Bool -> Bool
termNot True = False
termNot False = True

{-# TRUSTED trustedNot #-}
trustedNot :: Bool -> Bool
trustedNot True = False
trustedNot False = True
HASKELL

# 2. TRUSTED module provider compiled WITHOUT -fwrite-totality.
cat > "$scratch/trustedmod/TrustedModProv.hs" <<'HASKELL'
{-# LANGUAGE DependentTypes, NoLogicalTypes #-}
module TrustedModProv {-# TRUSTED #-}
  ( ModTrustedBad(..), modTrustedNot (..)
  ) where

data ModTrustedBad = MkMTB (ModTrustedBad -> Bool)

modTrustedNot :: Bool -> Bool
modTrustedNot True = False
modTrustedNot False = True
HASKELL

"$ghc" "${flags[@]}" -O2 -hidir "$scratch/ifaces" -odir "$scratch/ifaces" \
    -c "$scratch/ord/OrdinaryProv.hs"
"$ghc" "${flags[@]}" -O2 -hidir "$scratch/ifaces" -odir "$scratch/ifaces" \
    -c "$scratch/trustedmod/TrustedModProv.hs"

# 3. Outside -XLogicalTypes: Type :: Type, HurkensU, Dyn, Bad, TRUSTED, TERMINATING unchanged.
cat > "$scratch/pos/OrdinaryClient.hs" <<'HASKELL'
{-# LANGUAGE DataKinds, DependentTypes, NoLogicalTypes, RankNTypes, TypeApplications #-}
module Main (main) where

import Data.Kind (Type)
import Data.Proxy (Proxy(..))
import OrdinaryProv

typeOfType :: Proxy (Type :: Type)
typeOfType = Proxy

useImp :: Imp -> Bool
useImp (MkImp f) = f True

useDyn :: Dyn -> Bool
useDyn (MkDyn _) = True

useBad :: Bad -> Bool
useBad b@(MkBad f) = f b

main :: IO ()
main = print (typeOfType, useImp (MkImp id), useDyn (MkDyn True), termNot True, trustedNot False)
HASKELL

(
    cd "$scratch/pos"
    "$ghc" "${flags[@]}" -O2 -i"$scratch/ifaces" -c OrdinaryClient.hs
    "$ghc" "${flags[@]}" OrdinaryClient.o "$scratch/ifaces/OrdinaryProv.o" -o ordinary_client
    ./ordinary_client
)
echo "PASS ordinary code outside LogicalTypes unchanged"

# 4. Positive under -XLogicalTypes: on-demand admission of ordinary strictly positive
#    predicative imports into %L, while ordinary %P definitions remain unrestricted.
cat > "$scratch/pos/LogicalClient.hs" <<'HASKELL'
{-# LANGUAGE DataKinds, DependentTypes, LogicalTypes, RankNTypes,
             ScopedTypeVariables, TypeApplications, TypeOperators #-}
module Main (main) where

import Data.Kind (Type)
import Data.Proxy (Proxy(..))
import Data.Type.Equality ((:~:)(Refl))
import GHC.TerminationMode (L, reflectEq)
import OrdinaryProv

isZero :: Nat %L -> Bool
isZero n = case n of
  Z -> True
  S _ -> False

hasVal :: Maybe Bool %L -> Bool
hasVal mb = case mb of
  Nothing -> False
  Just b -> b

treeTag :: Tree Bool %L -> Bool
treeTag t = case t of
  Leaf b -> b
  Branch _ _ -> False

erasedNat :: forall (n %L :: Nat). Proxy n
erasedNat = Proxy

retainedBool :: foreach (b %L :: Bool) -> Proxy b
retainedBool _ = Proxy

reflectImported :: Bool
reflectImported =
  reflectEq (Refl :: Maybe Bool :~: Maybe Bool)
    (reflectEq (Refl :: Tree Bool :~: Tree Bool) True)

-- Ordinary %P code in the same module is unaffected by %L stratification.
progType :: Proxy (Type :: Type)
progType = Proxy

progImp :: Imp -> Bool
progImp (MkImp f) = f True

main :: IO ()
main = print
  ( isZero Z
  , isZero (S Z)
  , hasVal (Just True)
  , treeTag (Branch (Leaf False) (Leaf True))
  , erasedNat @'Z
  , retainedBool True
  , reflectImported
  , progType
  , progImp (MkImp id)
  )
HASKELL

(
    cd "$scratch/pos"
    "$ghc" "${flags[@]}" -O2 -i"$scratch/ifaces" -c LogicalClient.hs
    "$ghc" "${flags[@]}" LogicalClient.o "$scratch/ifaces/OrdinaryProv.o" -o logical_client
    ./logical_client
)
echo "PASS on-demand positive imports and %P coexistence"

# Helper to verify exact diagnostic code and message substring.
reject() {
    local name=$1 code=$2 substr=$3 status=0
    shift 3
    cat > "$scratch/neg/$name.hs"
    "$ghc" "${flags[@]}" -i"$scratch/ifaces" -fno-code "$@" \
        -c "$scratch/neg/$name.hs" > "$scratch/neg/$name.log" 2>&1 || status=$?
    if [[ $status != 1 ]] || ! grep -Fq "[$code]" "$scratch/neg/$name.log" \
       || ! grep -Fq "$substr" "$scratch/neg/$name.log"; then
        cat "$scratch/neg/$name.log" >&2
        printf 'FAIL %s: expected [%s] containing "%s", got exit %s\n' \
            "$name" "$code" "$substr" "$status" >&2
        return 1
    fi
}

# 5. Strict positivity and unguarded newtype gates (local and imported).
reject local-nonpos-arrow GHC-89317 'non-strictly-positive datatype' <<'HASKELL'
{-# LANGUAGE DependentTypes, LogicalTypes #-}
module Reject where
import GHC.TerminationMode (L)
data LocalBad = MkLocalBad (LocalBad -> Bool)
bad :: LocalBad %L -> Bool
bad _ = True
HASKELL

reject local-nonpos-forall GHC-43987 'non-strictly-positive datatype' <<'HASKELL'
{-# LANGUAGE DataKinds, DependentTypes, LogicalTypes #-}
module Reject where
import Data.Proxy (Proxy(..))
import GHC.TerminationMode (L)
data LocalBad = MkLocalBad (LocalBad -> Bool)
bad :: forall (x %L :: LocalBad). Proxy x
bad = Proxy
HASKELL

reject local-nonpos-foreach GHC-89317 'non-strictly-positive datatype' <<'HASKELL'
{-# LANGUAGE DataKinds, DependentTypes, LogicalTypes #-}
module Reject where
import GHC.TerminationMode (L)
data LocalBad = MkLocalBad (LocalBad -> Bool)
bad :: foreach (x %L :: LocalBad) -> Bool
bad _ = True
HASKELL

reject local-nonpos-reflect GHC-93017 'non-strictly-positive datatype' <<'HASKELL'
{-# LANGUAGE DependentTypes, LogicalTypes, TypeOperators #-}
module Reject where
import Data.Type.Equality ((:~:)(Refl))
import GHC.TerminationMode (reflectEq)
data LocalBad = MkLocalBad (LocalBad -> Bool)
bad :: Bool
bad = reflectEq (Refl :: LocalBad :~: LocalBad) True
HASKELL

reject local-mutual-nonpos GHC-89317 'non-strictly-positive datatype' <<'HASKELL'
{-# LANGUAGE DependentTypes, LogicalTypes #-}
module Reject where
import GHC.TerminationMode (L)
data MA = MkMA MB
data MB = MkMB (MA -> Bool)
bad :: MA %L -> Bool
bad _ = True
HASKELL

reject local-loop-newtype GHC-89317 'non-strictly-positive datatype' <<'HASKELL'
{-# LANGUAGE DependentTypes, LogicalTypes #-}
module Reject where
import GHC.TerminationMode (L)
newtype LocalLoop = LocalLoop LocalLoop
bad :: LocalLoop %L -> Bool
bad _ = True
HASKELL

reject imported-nonpos-bad GHC-89317 'non-strictly-positive datatype' <<'HASKELL'
{-# LANGUAGE DependentTypes, LogicalTypes #-}
module Reject where
import GHC.TerminationMode (L)
import OrdinaryProv (Bad)
bad :: Bad %L -> Bool
bad _ = True
HASKELL

reject imported-nonpos-mut GHC-89317 'non-strictly-positive datatype' <<'HASKELL'
{-# LANGUAGE DependentTypes, LogicalTypes #-}
module Reject where
import GHC.TerminationMode (L)
import OrdinaryProv (MutA)
bad :: MutA %L -> Bool
bad _ = True
HASKELL

reject imported-nonpos-contra GHC-89317 'non-strictly-positive datatype' <<'HASKELL'
{-# LANGUAGE DependentTypes, LogicalTypes #-}
module Reject where
import GHC.TerminationMode (L)
import OrdinaryProv (BadViaContra)
bad :: BadViaContra %L -> Bool
bad _ = True
HASKELL

reject imported-nonpos-loop GHC-89317 'non-strictly-positive datatype' <<'HASKELL'
{-# LANGUAGE DependentTypes, LogicalTypes #-}
module Reject where
import GHC.TerminationMode (L)
import OrdinaryProv (Loop)
bad :: Loop %L -> Bool
bad _ = True
HASKELL

reject imported-nonpos-ho GHC-93017 'non-strictly-positive datatype' <<'HASKELL'
{-# LANGUAGE DependentTypes, LogicalTypes, TypeOperators #-}
module Reject where
import Data.Type.Equality ((:~:)(Refl))
import GHC.TerminationMode (reflectEq)
import OrdinaryProv (NonPosHO)
bad :: Bool
bad = reflectEq (Refl :: NonPosHO Maybe :~: NonPosHO Maybe) True
HASKELL
echo "PASS strict positivity and unguarded newtype gates"

# 6. TRUSTED datatype gates (local, imported, TRUSTED module).
reject local-trusted-tc-arrow GHC-89317 'TRUSTED datatype' <<'HASKELL'
{-# LANGUAGE DependentTypes, LogicalTypes #-}
module Reject where
import GHC.TerminationMode (L)
{-# TRUSTED LocalTrusted #-}
data LocalTrusted = LT0 | LT1 LocalTrusted
bad :: LocalTrusted %L -> Bool
bad _ = True
HASKELL

reject local-trusted-tc-forall GHC-43987 'TRUSTED datatype' <<'HASKELL'
{-# LANGUAGE DataKinds, DependentTypes, LogicalTypes #-}
module Reject where
import Data.Proxy (Proxy(..))
import GHC.TerminationMode (L)
{-# TRUSTED LocalTrusted #-}
data LocalTrusted = LT0 | LT1 LocalTrusted
bad :: forall (x %L :: LocalTrusted). Proxy x
bad = Proxy
HASKELL

reject local-trusted-tc-reflect GHC-93017 'TRUSTED datatype' <<'HASKELL'
{-# LANGUAGE DependentTypes, LogicalTypes, TypeOperators #-}
module Reject where
import Data.Type.Equality ((:~:)(Refl))
import GHC.TerminationMode (reflectEq)
{-# TRUSTED LocalTrusted #-}
data LocalTrusted = LT0 | LT1 LocalTrusted
bad :: Bool
bad = reflectEq (Refl :: LocalTrusted :~: LocalTrusted) True
HASKELL

reject imported-trusted-tc GHC-89317 'TRUSTED datatype' <<'HASKELL'
{-# LANGUAGE DependentTypes, LogicalTypes #-}
module Reject where
import GHC.TerminationMode (L)
import OrdinaryProv (TrustedNat)
bad :: TrustedNat %L -> Bool
bad _ = True
HASKELL

reject imported-trusted-mod-tc GHC-89317 'TRUSTED datatype' <<'HASKELL'
{-# LANGUAGE DependentTypes, LogicalTypes #-}
module Reject where
import GHC.TerminationMode (L)
import TrustedModProv (ModTrustedBad)
bad :: ModTrustedBad %L -> Bool
bad _ = True
HASKELL
echo "PASS TRUSTED datatype gates"

# 7. TERMINATING and TRUSTED binding gates (published %L calls and reflectEq).
reject imported-term-call GHC-89317 'TERMINATING or TRUSTED binding' <<'HASKELL'
{-# LANGUAGE DependentTypes, LogicalTypes #-}
module Reject where
import GHC.TerminationMode (L)
import OrdinaryProv (termNot)
takes :: Bool %L -> Bool
takes b = b
bad :: Bool
bad = takes (termNot True)
HASKELL

reject imported-trusted-call GHC-89317 'TERMINATING or TRUSTED binding' <<'HASKELL'
{-# LANGUAGE DependentTypes, LogicalTypes #-}
module Reject where
import GHC.TerminationMode (L)
import OrdinaryProv (trustedNot)
takes :: Bool %L -> Bool
takes b = b
bad :: Bool
bad = takes (trustedNot True)
HASKELL

reject imported-mod-trusted-call GHC-89317 'TERMINATING or TRUSTED binding' <<'HASKELL'
{-# LANGUAGE DependentTypes, LogicalTypes #-}
module Reject where
import GHC.TerminationMode (L)
import TrustedModProv (modTrustedNot)
takes :: Bool %L -> Bool
takes b = b
bad :: Bool
bad = takes (modTrustedNot True)
HASKELL

reject imported-term-reflect GHC-93017 'TERMINATING or TRUSTED binding' <<'HASKELL'
{-# LANGUAGE DataKinds, DependentTypes, LogicalTypes, TypeOperators #-}
module Reject where
import Data.Type.Equality ((:~:)(Refl))
import GHC.TerminationMode (reflectEq)
import OrdinaryProv (termNot)
bad :: Bool
bad = reflectEq (Refl :: termNot True :~: False) True
HASKELL

reject imported-trusted-reflect GHC-93017 'TERMINATING or TRUSTED binding' <<'HASKELL'
{-# LANGUAGE DataKinds, DependentTypes, LogicalTypes, TypeOperators #-}
module Reject where
import Data.Type.Equality ((:~:)(Refl))
import GHC.TerminationMode (reflectEq)
import OrdinaryProv (trustedNot)
bad :: Bool
bad = reflectEq (Refl :: trustedNot True :~: False) True
HASKELL

reject imported-mod-trusted-reflect GHC-93017 'TERMINATING or TRUSTED binding' <<'HASKELL'
{-# LANGUAGE DataKinds, DependentTypes, LogicalTypes, TypeOperators #-}
module Reject where
import Data.Type.Equality ((:~:)(Refl))
import GHC.TerminationMode (reflectEq)
import TrustedModProv (modTrustedNot)
bad :: Bool
bad = reflectEq (Refl :: modTrustedNot True :~: False) True
HASKELL

reject local-term-reflect GHC-93017 'TERMINATING or TRUSTED binding' <<'HASKELL'
{-# LANGUAGE DataKinds, DependentTypes, LogicalTypes, TypeOperators #-}
module Reject where
import Data.Type.Equality ((:~:)(Refl))
import GHC.TerminationMode (reflectEq)
{-# TERMINATING localNot #-}
localNot :: Bool -> Bool
localNot True = False
localNot False = True
bad :: Bool
bad = reflectEq (Refl :: localNot True :~: False) True
HASKELL

reject local-trusted-reflect GHC-93017 'TERMINATING or TRUSTED binding' <<'HASKELL'
{-# LANGUAGE DataKinds, DependentTypes, LogicalTypes, TypeOperators #-}
module Reject where
import Data.Type.Equality ((:~:)(Refl))
import GHC.TerminationMode (reflectEq)
{-# TRUSTED localTrustedNot #-}
localTrustedNot :: Bool -> Bool
localTrustedNot True = False
localTrustedNot False = True
bad :: Bool
bad = reflectEq (Refl :: localTrustedNot True :~: False) True
HASKELL

# Checked native transport rejects TRUSTED module and TERMINATING/TRUSTED proof.
cat > "$scratch/native/Rows.hs" <<'HASKELL'
{-# LANGUAGE DataKinds, GADTs, TypeFamilies #-}
module Rows (Length(..), Row(..), Join) where
data Length = Start | Next Length
data Row (n :: Length) a where
  End :: Row 'Start a
  Cell :: a -> Row n a -> Row ('Next n) a
type family Join (n :: Length) (m :: Length) :: Length where
  Join 'Start m = m
  Join ('Next n) m = 'Next (Join n m)
HASKELL

"$ghc" "${flags[@]}" -hidir "$scratch/native" -odir "$scratch/native" \
    -c "$scratch/native/Rows.hs"

refuse_native() {
    local name=$1 substr=$2 status=0
    cat > "$scratch/native/$name.hs"
    "$ghc" "${flags[@]}" -fchecked-native-nat-transport -i"$scratch/native" \
        -hidir "$scratch/native" -odir "$scratch/native" -fno-code \
        -c "$scratch/native/$name.hs" > "$scratch/native/$name.log" 2>&1 || status=$?
    if [[ $status != 1 ]] || ! grep -Fq "$substr" "$scratch/native/$name.log"; then
        cat "$scratch/native/$name.log" >&2
        printf 'FAIL native %s: expected "%s", got exit %s\n' "$name" "$substr" "$status" >&2
        return 1
    fi
}

refuse_native TrustedModTransport 'cannot be declared in a TRUSTED module' <<'HASKELL'
{-# LANGUAGE DataKinds, DependentTypes, LogicalTypes, ScopedTypeVariables #-}
module TrustedModTransport {-# TRUSTED #-} (transport) where
import Data.Type.Equality ((:~:)(Refl))
import GHC.TerminationMode (L, reflectEq)
import Rows (Join, Length(..), Row)
rightIdentity :: foreach (n %L :: Length) -> Join n 'Start :~: n
rightIdentity Start = Refl
rightIdentity (Next k) = case rightIdentity k of Refl -> Refl
transport :: forall (n %L :: Length) a. Row (Join n 'Start) a -> Row n a
transport xs = reflectEq (rightIdentity n) xs
HASKELL

refuse_native TermProofTransport 'cannot rely on TERMINATING or TRUSTED pragmas' <<'HASKELL'
{-# LANGUAGE DataKinds, DependentTypes, LogicalTypes, ScopedTypeVariables #-}
module TermProofTransport (transport) where
import Data.Type.Equality ((:~:)(Refl))
import GHC.TerminationMode (L, reflectEq)
import Rows (Join, Length(..), Row)
{-# TERMINATING rightIdentity #-}
rightIdentity :: foreach (n %L :: Length) -> Join n 'Start :~: n
rightIdentity Start = Refl
rightIdentity (Next k) = case rightIdentity k of Refl -> Refl
transport :: forall (n %L :: Length) a. Row (Join n 'Start) a -> Row n a
transport xs = reflectEq (rightIdentity n) xs
HASKELL

refuse_native TrustedProofTransport 'cannot rely on TERMINATING or TRUSTED pragmas' <<'HASKELL'
{-# LANGUAGE DataKinds, DependentTypes, LogicalTypes, ScopedTypeVariables #-}
module TrustedProofTransport (transport) where
import Data.Type.Equality ((:~:)(Refl))
import GHC.TerminationMode (L, reflectEq)
import Rows (Join, Length(..), Row)
{-# TRUSTED rightIdentity #-}
rightIdentity :: foreach (n %L :: Length) -> Join n 'Start :~: n
rightIdentity Start = Refl
rightIdentity (Next k) = case rightIdentity k of Refl -> Refl
transport :: forall (n %L :: Length) a. Row (Join n 'Start) a -> Row n a
transport xs = reflectEq (rightIdentity n) xs
HASKELL
echo "PASS TERMINATING and TRUSTED binding gates"

# 8. Variant A inferred predicative universe stratification gates (Type :: Type / Hurkens).
reject type-arg-arrow GHC-89317 'violates predicative universe stratification' <<'HASKELL'
{-# LANGUAGE DependentTypes, LogicalTypes #-}
module Reject where
import Data.Kind (Type)
import GHC.TerminationMode (L)
bad :: Type %L -> Bool
bad _ = True
HASKELL

reject type-res-arrow GHC-89317 'violates predicative universe stratification' <<'HASKELL'
{-# LANGUAGE DependentTypes, LogicalTypes #-}
module Reject where
import Data.Kind (Type)
import GHC.TerminationMode (L)
bad :: Bool %L -> Type
bad _ = Bool
HASKELL

reject type-erased-forall GHC-43987 'violates predicative universe stratification' <<'HASKELL'
{-# LANGUAGE DataKinds, DependentTypes, LogicalTypes #-}
module Reject where
import Data.Kind (Type)
import Data.Proxy (Proxy(..))
import GHC.TerminationMode (L)
bad :: forall (a %L :: Type). Proxy a
bad = Proxy
HASKELL

reject type-retained-foreach GHC-89317 'violates predicative universe stratification' <<'HASKELL'
{-# LANGUAGE DataKinds, DependentTypes, LogicalTypes #-}
module Reject where
import Data.Kind (Type)
import Data.Proxy (Proxy(..))
import GHC.TerminationMode (L)
bad :: foreach (a %L :: Type) -> Proxy a
bad _ = Proxy
HASKELL

reject type-reflect GHC-93017 'violates predicative universe stratification' <<'HASKELL'
{-# LANGUAGE DependentTypes, LogicalTypes, TypeOperators #-}
module Reject where
import Data.Kind (Type)
import Data.Type.Equality ((:~:)(Refl))
import GHC.TerminationMode (reflectEq)
bad :: Bool
bad = reflectEq (Refl :: Type :~: Type) True
HASKELL

reject proxy-type-reflect GHC-93017 'violates predicative universe stratification' <<'HASKELL'
{-# LANGUAGE DataKinds, DependentTypes, LogicalTypes, TypeOperators #-}
module Reject where
import Data.Kind (Type)
import Data.Proxy (Proxy)
import Data.Type.Equality ((:~:)(Refl))
import GHC.TerminationMode (reflectEq)
bad :: Bool
bad = reflectEq (Refl :: Proxy (Type :: Type) :~: Proxy (Type :: Type)) True
HASKELL

reject maybe-type-arrow GHC-89317 'violates predicative universe stratification' <<'HASKELL'
{-# LANGUAGE DependentTypes, LogicalTypes #-}
module Reject where
import Data.Kind (Type)
import GHC.TerminationMode (L)
bad :: Maybe Type %L -> Bool
bad _ = True
HASKELL

reject rank2-arrow GHC-89317 'violates predicative universe stratification' <<'HASKELL'
{-# LANGUAGE DependentTypes, LogicalTypes, RankNTypes #-}
module Reject where
import Data.Kind (Type)
import GHC.TerminationMode (L)
bad :: (forall (a :: Type). a -> a) %L -> Bool
bad _ = True
HASKELL

reject rank2-reflect GHC-93017 'violates predicative universe stratification' <<'HASKELL'
{-# LANGUAGE DependentTypes, ImpredicativeTypes, LogicalTypes, RankNTypes, TypeOperators #-}
module Reject where
import Data.Kind (Type)
import Data.Type.Equality ((:~:)(Refl))
import GHC.TerminationMode (reflectEq)
bad :: Bool
bad = reflectEq (Refl :: (forall (a :: Type). a -> a) :~: (forall (a :: Type). a -> a)) True
HASKELL

reject imported-hurkens-arrow GHC-89317 'violates predicative universe stratification' <<'HASKELL'
{-# LANGUAGE DependentTypes, LogicalTypes #-}
module Reject where
import GHC.TerminationMode (L)
import OrdinaryProv (HurkensU)
bad :: HurkensU %L -> Bool
bad _ = True
HASKELL

reject imported-hurkens-reflect GHC-93017 'violates predicative universe stratification' <<'HASKELL'
{-# LANGUAGE DependentTypes, LogicalTypes, TypeOperators #-}
module Reject where
import Data.Type.Equality ((:~:)(Refl))
import GHC.TerminationMode (reflectEq)
import OrdinaryProv (HurkensU)
bad :: Bool
bad = reflectEq (Refl :: HurkensU :~: HurkensU) True
HASKELL

reject imported-dyn-arrow GHC-89317 'violates predicative universe stratification' <<'HASKELL'
{-# LANGUAGE DependentTypes, LogicalTypes #-}
module Reject where
import GHC.TerminationMode (L)
import OrdinaryProv (Dyn)
bad :: Dyn %L -> Bool
bad _ = True
HASKELL

reject imported-imp-arrow GHC-89317 'violates predicative universe stratification' <<'HASKELL'
{-# LANGUAGE DependentTypes, LogicalTypes #-}
module Reject where
import GHC.TerminationMode (L)
import OrdinaryProv (Imp)
bad :: Imp %L -> Bool
bad _ = True
HASKELL
echo "PASS Variant A predicative universe stratification gates"
