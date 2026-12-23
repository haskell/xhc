{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}

module NativeWorkWrapDropDeadPromoted
  ( Nat(..)
  , Vec(..)
  , RVec(..)
  , Wrap(..)
  , indexed
  , branchIndexed
  , onlyForeachProxy
  , newtypeWrapIndexed
  , dropProxyBool
  , inlinableCaseIndexed
  , inlinableGuardedIndexed
  , recMixed
  , recGrowMixed
  , recSwapKeep
  , keepLivePromoted
  ) where

import Data.Kind (Type)
import Data.Proxy (Proxy(..))

data Nat = Z | S Nat

data Vec (a :: Type) (n :: Nat) where
  VNil  :: Vec a 'Z
  VCons :: a -> Vec a n -> Vec a ('S n)

data RVec (a :: Type) (n :: Nat) where
  RVNil  :: RVec a 'Z
  RVCons :: foreach (m :: Nat) -> a -> RVec a m -> RVec a ('S m)

newtype Wrap (x :: a) = Wrap (Proxy x)

-- CPR unboxes Proxy to (# #), leaving n unreferenced in the worker.
{-# NOINLINE indexed #-}
indexed :: forall a. Num a => foreach (n :: Integer) -> Proxy (fromInteger @a n)
indexed _ = Proxy

-- Multi-branch case returning Proxy should also drop n after CPR folding.
{-# NOINLINE branchIndexed #-}
branchIndexed :: forall a. Num a => Bool -> foreach (n :: Integer) -> Proxy (fromInteger @a n)
branchIndexed True  _ = Proxy
branchIndexed False _ = Proxy

-- Dropping the sole promoted binder must still add Void# for the unboxed unit.
{-# NOINLINE onlyForeachProxy #-}
onlyForeachProxy :: foreach (n :: Integer) -> Proxy n
onlyForeachProxy _ = Proxy

-- Newtype wrapper around Proxy still folds via CPR and drops n.
{-# NOINLINE newtypeWrapIndexed #-}
newtypeWrapIndexed :: forall a. Num a => foreach (n :: Integer) -> Wrap (fromInteger @a n)
newtypeWrapIndexed _ = Wrap Proxy

-- Without result CPR, dropping an absent dependent argument makes n dead.
{-# NOINLINE dropProxyBool #-}
dropProxyBool :: foreach (n :: Nat) -> Proxy n -> Bool -> Bool
dropProxyBool _ _ b = not b

{-# NOINLINE opaqueStep #-}
opaqueStep :: Int -> Int
opaqueStep x = x + 1

-- Stable INLINABLE worker unfolding without local fail joins drops n cleanly
-- while keeping the INLINABLE unfolding well-scoped.
{-# INLINABLE inlinableCaseIndexed #-}
inlinableCaseIndexed :: forall a. Num a => Int -> Int -> foreach (n :: Integer) -> Proxy (fromInteger @a n)
inlinableCaseIndexed x y _ =
  case opaqueStep (opaqueStep (opaqueStep x)) == opaqueStep (opaqueStep y) of
    True  -> case opaqueStep x == opaqueStep y of
      True  -> Proxy
      False -> Proxy
    False -> case opaqueStep y == 0 of
      True  -> Proxy
      False -> Proxy

-- Stable INLINABLE control whose template retains a local guard fail helper
-- mentioning Proxy (fromInteger @a n); worker/wrapper soundly keeps n.
{-# INLINABLE inlinableGuardedIndexed #-}
inlinableGuardedIndexed :: forall a. Num a => Int -> Int -> foreach (n :: Integer) -> Proxy (fromInteger @a n)
inlinableGuardedIndexed x y _
  | x + y + x * y > 100 = Proxy
  | x - y < 0           = Proxy
  | x == y              = Proxy
  | otherwise           = Proxy

-- Tail-recursive worker with one live promoted binder (m) and one dead one (n).
{-# NOINLINE recMixed #-}
recMixed :: foreach (m :: Nat) -> RVec Int m -> foreach (n :: Nat) -> Proxy n
recMixed _ RVNil           _ = Proxy
recMixed _ (RVCons k _ xs) n = recMixed k xs n

-- Recursive worker passing (S n) in the dead promoted slot and re-wrapping Proxy.
{-# NOINLINE recGrowMixed #-}
recGrowMixed :: foreach (m :: Nat) -> RVec Int m -> foreach (n :: Nat) -> Proxy n
recGrowMixed _ RVNil           _ = Proxy
recGrowMixed _ (RVCons k _ xs) n = case recGrowMixed k xs (S n) of Proxy -> Proxy

{-# NOINLINE opaqueRVec #-}
opaqueRVec :: forall (k :: Nat). RVec Int k
opaqueRVec = error "opaque"

-- Recursive control where n flows into the live m slot and must stay promoted.
{-# NOINLINE recSwapKeep #-}
recSwapKeep :: foreach (m :: Nat) -> RVec Int m -> foreach (n :: Nat) -> Proxy n
recSwapKeep _ RVNil          _ = Proxy
recSwapKeep _ (RVCons _ _ _) n = case recSwapKeep n (opaqueRVec @n) Z of Proxy -> Proxy

-- Control: absent foreach index referenced by a remaining argument stays promoted.
{-# NOINLINE keepLivePromoted #-}
keepLivePromoted :: forall a. foreach (n :: Nat) -> Vec a ('S n) -> a
keepLivePromoted _ (VCons x _) = x
