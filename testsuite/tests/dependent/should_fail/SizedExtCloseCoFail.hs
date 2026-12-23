{-# LANGUAGE DependentTypes, SizedTypes, ScopedTypeVariables, TypeApplications, GADTs, RankNTypes #-}
module SizedExtCloseCoFail where

import Data.Kind (Type)
import GHC.Matchability (U)
import GHC.Size

data SList (s :: ExtSize) a where
  SNil  :: forall (s :: ExtSize) a. SList s a
  SCons :: forall (s :: ExtSize) (j :: Size) a. (j <# s) => a -> SList (Fin j) a -> SList s a

{-# COINDUCTIVE Stream #-}
data Stream (s :: ExtSize) a = SConsS
  { shead :: a
  , stail :: Delayed s (\j -> Stream (Fin j) a)
  }

-- 1. closeCo on inductive SList must be rejected (GHC-92855).
badCloseInd :: (forall (i :: Size). SList (Fin i) Int) -> SList Infty Int
badCloseInd f = closeCo @(\s -> SList s Int) f

-- 2. closeCo on a function type must be rejected (GHC-92855).
badCloseFun :: (forall (i :: Size). SList (Fin i) Int -> Int) -> (SList Infty Int -> Int)
badCloseFun f = closeCo @(\s -> SList s Int -> Int) f

-- 3. closeCo on an abstract type variable must be rejected (GHC-92855).
badCloseAbs :: forall (c :: ExtSize %U -> Type). (forall (i :: Size). c (Fin i)) -> c Infty
badCloseAbs f = closeCo @c f

-- 4. closeCo where ExtSize leaks into a payload argument must be rejected (GHC-92855).
badClosePayload :: (forall (i :: Size). Stream (Fin i) (SList (Fin i) Int))
                -> Stream Infty (SList Infty Int)
badClosePayload f = closeCo @(\s -> Stream s (SList s Int)) f
