{-# LANGUAGE DependentTypes, NoListTuplePuns #-}

-- Check that calls constructing or matching dependent pairs (both GHC.Sigma
-- and user-defined retained-field datatypes, including recursive builders and
-- higher-order comparators) reduce in types.
module DepPairInType where

import Data.Type.Equality ((:~:) (Refl))
import GHC.Sigma (Sigma (Pair), first (..))
import GHC.Types (List)

data Nat = Z | S Nat

data Len (xs :: List Nat) where
  LNil  :: Len []
  LCons :: Len xs -> Len (x : xs)

-- (A) A function whose result is a retained dependent sum.
wrapS :: List Nat -> some (ys :: List Nat) | Len ys
wrapS []      = Pair [] LNil
wrapS (_ : _) = Pair [Z] (LCons LNil)

a1 :: first (wrapS []) :~: []
a1 = Refl

a2 :: first (wrapS [Z]) :~: [Z]
a2 = Refl

-- Recursive builder returning a dependent sum.
fromListS :: List Nat -> some (ys :: List Nat) | Len ys
fromListS []       = Pair [] LNil
fromListS (x : xs) = case fromListS xs of
  Pair ys p -> Pair (x : ys) (LCons p)

a3 :: first (fromListS [S Z, Z]) :~: [S Z, Z]
a3 = Refl

-- (B) A user-defined datatype with a retained field.
data NList where
  MkNList :: foreach (xs :: List Nat) -> Len xs -> NList

elemsOf :: NList -> List Nat
elemsOf (MkNList xs _) = xs

wrapD :: List Nat -> NList
wrapD []      = MkNList [] LNil
wrapD (_ : _) = MkNList [Z] (LCons LNil)

consD :: Nat -> NList -> NList
consD x (MkNList xs p) = MkNList (x : xs) (LCons p)

fromListD :: List Nat -> NList
fromListD []       = MkNList [] LNil
fromListD (x : xs) = consD x (fromListD xs)

b1 :: elemsOf (MkNList [Z] (LCons LNil)) :~: [Z]
b1 = Refl

b2 :: elemsOf (wrapD []) :~: []
b2 = Refl

b3 :: elemsOf (consD Z (MkNList [] LNil)) :~: [Z]
b3 = Refl

b4 :: elemsOf (consD (S Z) (wrapD [])) :~: [S Z]
b4 = Refl

b5 :: elemsOf (fromListD [Z, S Z]) :~: [Z, S Z]
b5 = Refl

-- (C) A higher-order comparator building a dependent pair with a proof.
data Entry = MkEntry Nat Nat

cmpNat :: Nat -> Nat -> Ordering
cmpNat Z     Z     = EQ
cmpNat Z     (S _) = LT
cmpNat (S _) Z     = GT
cmpNat (S a) (S b) = cmpNat a b

byKey :: Entry -> Entry -> Ordering
byKey (MkEntry k1 _) (MkEntry k2 _) = cmpNat k1 k2

data NonEmptyOrEmpty (xs :: List a) where
  NEmpty :: NonEmptyOrEmpty []
  NCons  :: NonEmptyOrEmpty xs -> NonEmptyOrEmpty (x : xs)

type PairList a = some (xs :: List a) | NonEmptyOrEmpty xs

insertBy :: (a -> a -> Ordering) -> a -> PairList a -> PairList a
insertBy cmp x (Pair xs p) = case xs of
  [] -> case p of
    NEmpty -> Pair [x] (NCons NEmpty)
  y : ys -> case p of
    NCons py -> case cmp x y of
      LT -> Pair (x : y : ys) (NCons (NCons py))
      EQ -> Pair (y : ys) (NCons py)
      GT -> case insertBy cmp x (Pair ys py) of
        Pair zs pz -> Pair (y : zs) (NCons pz)

setFromList :: (a -> a -> Ordering) -> List a -> PairList a
setFromList _   []       = Pair [] NEmpty
setFromList cmp (x : xs) = insertBy cmp x (setFromList cmp xs)

type FromList (es :: List Entry) = first (setFromList byKey es)

c1 :: FromList [MkEntry (S Z) Z, MkEntry Z Z, MkEntry (S Z) (S Z)]
      :~: [MkEntry Z Z, MkEntry (S Z) (S Z)]
c1 = Refl

c2 :: first (setFromList byKey [MkEntry (S Z) Z, MkEntry Z Z, MkEntry (S Z) (S Z)])
      :~: [MkEntry Z Z, MkEntry (S Z) (S Z)]
c2 = Refl
