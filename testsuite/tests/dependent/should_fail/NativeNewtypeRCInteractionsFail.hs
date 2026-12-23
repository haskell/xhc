{-# LANGUAGE BangPatterns, DataKinds, DependentTypes, GADTs, LinearTypes, PolyKinds, ScopedTypeVariables, TypeFamilies #-}
module NativeNewtypeRCInteractionsFail where

import Data.Coerce (coerce)
import Data.Kind (Type)

data Nat = Z | S Nat
newtype Wrap = MkWrap Nat
newtype Wrap2 = MkWrap2 Nat
newtype WrapT a = MkWrapT a
data Pair a b = MkPair a b

data Proxy' (x :: k) = MkProxy'

-- 1. L11 x L12: representational newtypes stay distinct from nominal DepFunTy domains.
badReprNom :: (foreach (w :: WrapT Nat) -> Proxy' w -> Int)
           -> (foreach (n :: Nat) -> Proxy' n -> Int)
badReprNom h = h

badReprCoerce :: (foreach (w :: WrapT Nat) -> Proxy' w -> Int)
              -> (foreach (n :: Nat) -> Proxy' n -> Int)
badReprCoerce h = coerce h

badDistinctNt :: (foreach (w :: Wrap) -> Proxy' w -> Int)
              -> (foreach (w :: Wrap2) -> Proxy' w -> Int)
badDistinctNt h = h

badDistinctNtCoerce :: (foreach (w :: Wrap) -> Proxy' w -> Int)
                    -> (foreach (w :: Wrap2) -> Proxy' w -> Int)
badDistinctNtCoerce h = coerce h

-- 2. L11 x shared nested field proofs: lazy unbanged nested newtype cannot
-- provide the nominal proof needed by the result index.
data Exists (p :: b -> Type) where
  MkExists :: forall (b :: Type) (p :: b -> Type).
              foreach (y :: b) -> p y -> Exists p

data NtBangRes (p :: Wrap -> Type) (e :: Exists p) where
  MkNtBangRes :: forall (p :: Wrap -> Type) (n :: Nat) (w :: p (MkWrap n)).
                 Int -> NtBangRes p (MkExists (MkWrap n) w)

badLazyNestedNt :: forall (p :: Wrap -> Type).
                   foreach (e :: Exists p) ->
                   NtBangRes p e
badLazyNestedNt (MkExists (MkWrap _) _) = MkNtBangRes 0

-- 3. L11 x L13: overlapping lazy nested newtype and multi-row banged newtypes
-- before %1 must be rejected.
data WTag (w :: Wrap) = MkWTag Int
data WAny (p :: Pair Wrap Bool) = MkWAny Int

useWTag :: WTag w %1 -> Int
useWTag (MkWTag k) = k

useWAny :: WAny p %1 -> Int
useWAny (MkWAny k) = k

badOverlapNtLin :: foreach (p :: Pair Wrap Bool) -> WAny p %1 -> Int
badOverlapNtLin (MkPair (MkWrap Z) True) t = useWAny t
badOverlapNtLin (MkPair (MkWrap _) _)    t = useWAny t

badBangTopLin :: foreach (w :: Wrap) -> WTag w %1 -> Bool %1 -> Int
badBangTopLin !(MkWrap _) t True  = useWTag t + 1
badBangTopLin !(MkWrap _) t False = useWTag t + 2

badBangNestedLin :: foreach (p :: Pair Wrap Bool) -> WAny p %1 -> Bool %1 -> Int
badBangNestedLin (MkPair !(MkWrap _) True)  t True  = useWAny t + 1
badBangNestedLin (MkPair !(MkWrap _) False) t False = useWAny t + 2
