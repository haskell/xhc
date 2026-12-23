{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LogicalTypes #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE SizedTypes #-}
{-# LANGUAGE TypeOperators #-}
module SizedLogicalStratificationFail where

import Data.Type.Equality ((:~:)(Refl))
import GHC.Size
import GHC.TerminationMode (reflectEq)

data SList (s :: ExtSize) a where
  SNil  :: forall (s :: ExtSize) a. SList s a
  SCons :: forall (s :: ExtSize) (j :: Size) a. (j <# s) => a -> SList (Fin j) a -> SList s a

{-# COINDUCTIVE Stream #-}
data Stream (s :: ExtSize) a = MkStream
  { shead :: a
  , stail :: Delayed s (\j -> Stream (Fin j) a)
  }

-- 1. Size and ExtSize live in L1 and cannot instantiate L0 type parameters.
reflMaybeSize :: Maybe Size -> Maybe Size
reflMaybeSize x = reflectEq (Refl :: Maybe Size :~: Maybe Size) x

reflMaybeExtSize :: Maybe ExtSize -> Maybe ExtSize
reflMaybeExtSize x = reflectEq (Refl :: Maybe ExtSize :~: Maybe ExtSize) x

-- 2. Bare Size and ExtSize cannot appear as %L domains.
reflSize :: Size -> Size
reflSize x = reflectEq (Refl :: Size :~: Size) x

reflExtSize :: ExtSize -> ExtSize
reflExtSize x = reflectEq (Refl :: ExtSize :~: ExtSize) x

-- 3. Existential ExtSize in an inductive datatype is rejected (only bounded Size is permitted).
data BadExt where
  MkBadExt :: forall (e :: ExtSize). BadExt

reflBadExt :: BadExt -> BadExt
reflBadExt x = reflectEq (Refl :: BadExt :~: BadExt) x

-- 4. Higher-rank Size quantification inside an L0 datatype field is rejected.
data BadRank2Size = MkBadRank2Size (forall (i :: Size). SList (Fin i) Bool)

reflBadRank2Size :: BadRank2Size -> BadRank2Size
reflBadRank2Size x = reflectEq (Refl :: BadRank2Size :~: BadRank2Size) x

-- 5. Coinductive datatypes (including Delayed) are rejected in %L.
reflStream :: Stream Infty Bool -> Stream Infty Bool
reflStream x = reflectEq (Refl :: Stream Infty Bool :~: Stream Infty Bool) x
