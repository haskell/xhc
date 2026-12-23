{-# LANGUAGE DependentTypes, SizedTypes, ScopedTypeVariables, TypeApplications, GADTs, AllowAmbiguousTypes #-}
module SizedExtSolverFail where

import GHC.Size

data SList (s :: ExtSize) a where
  SNil  :: forall (s :: ExtSize) a. SList s a
  SCons :: forall (s :: ExtSize) (j :: Size) a. (j <# s) => a -> SList (Fin j) a -> SList s a

{-# COINDUCTIVE Stream #-}
data Stream (s :: ExtSize) a = SConsS
  { shead :: a
  , stail :: Delayed s (\j -> Stream (Fin j) a)
  }

needInftyLeFin :: forall (i :: Size). (Infty <=# Fin i) => ()
needInftyLeFin = ()

-- 1. Infty <=# Fin i is unsolvable.
badInftyLeFin :: forall (i :: Size). ()
badInftyLeFin = needInftyLeFin @i

-- 2. Wrong-direction implicit narrowing on inductive SList must fail.
badNarrowSList :: forall (i :: Size) a. SList Infty a -> SList (Fin i) a
badNarrowSList xs = xs

-- 3. Wrong-direction implicit widening on coinductive Stream must fail.
badWidenStream :: forall (i :: Size) a. Stream (Fin i) a -> Stream Infty a
badWidenStream s = s
