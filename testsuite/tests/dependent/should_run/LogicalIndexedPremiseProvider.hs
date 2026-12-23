{-# LANGUAGE DependentTypes, LinearTypes, LogicalTypes, MagicHash, UnboxedTuples #-}

{-# OPTIONS_GHC -Wno-unused-logical-proofs #-}
module LogicalIndexedPremiseProvider
  ( Nat (..), Lt (..), Strict (..), Ur (..), Idx (..), MArr
  , readAt, forward, readNext, strictDepth, strictNext, refined, readGiven, indexFirst, proofFirst, givenIndexFirst, givenProofFirst, ignoreProof, newArr, badProof
  ) where

import Data.Kind (Type)
import GHC.Exts

data Nat = Zero | Succ Nat

data Lt (k :: Nat) (n :: Nat) where
  LtZero :: forall (m :: Nat). Lt Zero (Succ m)
  LtSucc :: forall (k :: Nat) (m :: Nat). Lt k m -> Lt (Succ k) (Succ m)

-- | The same proposition with a strict field.
data Strict (k :: Nat) (n :: Nat) where
  SZero :: forall (m :: Nat). Strict Zero (Succ m)
  SSucc :: forall (k :: Nat) (m :: Nat). !(Strict k m) -> Strict (Succ k) (Succ m)

data Ur a where Ur :: a -> Ur a

-- The constructor is public only for these tests. A library must hide it.
data Idx (k :: Nat) = UnsafeIdx Int#

data MArr (n :: Nat) (a :: Type) where
  UnsafeMArr :: MutableArray# RealWorld a -> MArr n a

-- The headline. The body never forces the proof.
readAt :: forall k n a. Lt k n %L -> Idx k -> MArr n a %1 -> (Ur a, MArr n a)
readAt _proof (UnsafeIdx i) (UnsafeMArr m) =
  case runRW# (readArray# m i) of (# _, x #) -> (Ur x, UnsafeMArr m)
{-# NOINLINE readAt #-}

-- A logical variable can be forwarded at its own type.
forward :: forall k n a. Lt k n %L -> Idx k -> MArr n a %1 -> (Ur a, MArr n a)
forward proof i m = readAt proof i m

-- A constructor field can be a logical variable.
readNext :: forall k n a. Lt k n %L -> Idx (Succ k) -> MArr (Succ n) a %1 -> (Ur a, MArr (Succ n) a)
readNext proof i m = readAt (LtSucc proof) i m

-- The body can inspect the proof.
strictDepth :: forall k n. Strict k n %L -> Int
strictDepth proof = depth proof
  where
    depth :: forall j m. Strict j m -> Int
    depth SZero = 0
    depth (SSucc p) = 1 + depth p

-- A strict constructor evaluates a logical variable before the call.
strictNext :: forall k n. Strict k n %L -> Int
strictNext proof = strictDepth (SSucc proof)

-- A case on the proof refines the indices. The proof stays logical in each branch.
refined :: forall k n a. Lt k n %L -> Idx k -> MArr n a %1 -> (Ur a, MArr n a)
refined proof i m = case proof of
  LtZero -> readAt proof i m
  LtSucc _ -> forward proof i m

-- The proof fixes k to Zero in each call below. It has the true type
-- Lt Zero (Succ m) and needs no equality. The Given k ~ Zero converts only the
-- index. The order of the two arguments makes no difference.
indexFirst :: forall k. Idx k -> Lt k (Succ Zero) %L -> Bool
indexFirst _i _proof = True

proofFirst :: forall k. Lt k (Succ Zero) %L -> Idx k -> Bool
proofFirst _proof _i = True

givenIndexFirst, givenProofFirst :: forall k. (k ~ Zero) => Idx k -> Bool
givenIndexFirst i = indexFirst i LtZero
givenProofFirst i = proofFirst LtZero i

readGiven :: forall k n a. (k ~ Zero) => Idx k -> MArr (Succ n) a %1 -> (Ur a, MArr (Succ n) a)
readGiven i m = readAt LtZero i m

-- No other argument fixes the indices of the proof.
ignoreProof :: forall k n. Lt k n %L -> Bool
ignoreProof _proof = True

-- A bottom of a proof type. The type alone supplies no evidence.
badProof :: forall k n. Lt (Succ k) (Succ n)
badProof = badProof

-- | An array of two elements, 10 and 11.
newArr :: () -> MArr (Succ (Succ Zero)) Int
newArr _ = case runRW# (\s0 -> case newArray# 2# 10 s0 of
    (# s1, m #) -> case writeArray# m 1# 11 s1 of s2 -> (# s2, UnsafeMArr m #)) of
  (# _, m #) -> m
{-# NOINLINE newArr #-}
