{-# LANGUAGE DependentTypes, SizedTypes, LogicalTypes, ScopedTypeVariables, TypeApplications, GADTs, TypeFamilies, TypeOperators, MagicHash #-}
module SizedAndLogicalProvider
  ( SList(..)
  , Stream(..)
  , addInt
  , lengthS
  , widenList
  , tailS
  , tailInf
  , repeatS
  , repeatInf
  , notL (..)
  , copyL (..)
  , notNotL
  , invertProof
  ) where

import Data.Type.Equality ((:~:)(Refl))
import GHC.Exts (Int(..), (+#))
import GHC.Size

data SList (s :: ExtSize) a where
  SNil  :: forall (s :: ExtSize) a. SList s a
  SCons :: forall (s :: ExtSize) (j :: Size) a. (j <# s) => a -> SList (Fin j) a -> SList s a

{-# COINDUCTIVE Stream #-}
data Stream (s :: ExtSize) a = MkStream
  { shead :: a
  , stail :: Delayed s (\j -> Stream (Fin j) a)
  }

{-# TOTAL addInt #-}
addInt :: Int -> Int -> Int
addInt (I# a) (I# b) = I# (a +# b)

{-# TOTAL lengthS #-}
lengthS :: forall (s :: ExtSize) a. SList s a -> Int
lengthS SNil         = I# 0#
lengthS (SCons _ xs) = addInt (I# 1#) (lengthS xs)

{-# TOTAL widenList #-}
widenList :: forall (i :: Size) a. SList (Fin i) a -> SList Infty a
widenList xs = xs

{-# TOTAL tailS #-}
tailS :: forall (s :: ExtSize) (j :: Size) a. (j <# s) => Stream s a -> Stream (Fin j) a
tailS s = force @s @j (stail s)

{-# TOTAL tailInf #-}
tailInf :: forall a. Stream Infty a -> Stream Infty a
tailInf s = closeCo @(\t -> Stream t a) (\ @i -> force @Infty @i (stail s))

{-# TOTAL repeatS #-}
repeatS :: forall (i :: Size) a. a -> Stream (Fin i) a
repeatS x = MkStream x (delay @(Fin i) (\ @j -> repeatS @j x))

{-# TOTAL repeatInf #-}
repeatInf :: forall a. a -> Stream Infty a
repeatInf x = closeCo @(\t -> Stream t a) (\ @i -> repeatS @i x)

notL :: Bool %L -> Bool
notL b = case b of
  True  -> False
  False -> True

copyL :: Bool %L -> Maybe Bool
copyL b = Just b

type family NotB (b :: Bool) :: Bool where
  NotB 'True  = 'False
  NotB 'False = 'True

{-# TOTAL notNotL #-}
notNotL :: foreach (b %L :: Bool) -> NotB (NotB b) :~: b
notNotL True  = Refl
notNotL False = Refl

invertProof :: Bool %L -> Bool
invertProof b = case notNotL b of
  Refl -> notL b
