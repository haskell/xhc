{-# LANGUAGE DependentTypes, SizedTypes, ScopedTypeVariables, TypeApplications, GADTs, EmptyCase, LambdaCase, MagicHash #-}
module Main where

import GHC.Exts (Int(..), (+#))
import GHC.Size

data SList (s :: ExtSize) a where
  SNil  :: forall (s :: ExtSize) a. SList s a
  SCons :: forall (s :: ExtSize) (j :: Size) a. (j <# s) => a -> SList (Fin j) a -> SList s a

data Rose (s :: ExtSize) a where
  RNode :: forall (s :: ExtSize) (j :: Size) a.
           (j <# s) => a -> SList (Fin j) (Rose (Fin j) a) -> Rose s a

-- Witness type for testing PMC contradiction of (Infty <=# Fin i).
data Impossible (i :: Size) where
  MkImp :: forall (i :: Size). (Infty <=# Fin i) => Impossible i

{-# TOTAL addInt #-}
addInt :: Int -> Int -> Int
addInt (I# a) (I# b) = I# (a +# b)

-- Inductive limit unfolding: lengthS works uniformly at Fin i and Infty.
{-# TOTAL lengthS #-}
lengthS :: forall (s :: ExtSize) a. SList s a -> Int
lengthS SNil         = I# 0#
lengthS (SCons _ xs) = addInt (I# 1#) (lengthS xs)

{-# TOTAL mapS #-}
mapS :: forall (s :: ExtSize) a b. (a -> b) -> SList s a -> SList s b
mapS _ SNil         = SNil
mapS f (SCons x xs) = SCons (f x) (mapS f xs)

{-# TOTAL sumS #-}
sumS :: forall (s :: ExtSize). SList s Int -> Int
sumS SNil         = I# 0#
sumS (SCons x xs) = addInt x (sumS xs)

{-# TOTAL roseSize #-}
roseSize :: forall (s :: ExtSize) a. Rose s a -> Int
roseSize (RNode (_ :: a) (ts :: SList (Fin j) (Rose (Fin j) a))) =
  addInt (I# 1#) (sumForest @(Fin j) ts)
  where
    sumForest :: forall (u :: ExtSize). SList u (Rose (Fin j) a) -> Int
    sumForest SNil         = I# 0#
    sumForest (SCons r rs) = addInt (roseSize @(Fin j) r) (sumForest rs)

{-# TOTAL roseMap #-}
roseMap :: forall (s :: ExtSize) a b. (a -> b) -> Rose s a -> Rose s b
roseMap f (RNode x (ts :: SList (Fin j) (Rose (Fin j) a))) =
  RNode @s @j (f x) (mapForest @(Fin j) ts)
  where
    mapForest :: forall (u :: ExtSize). SList u (Rose (Fin j) a) -> SList u (Rose (Fin j) b)
    mapForest SNil         = SNil
    mapForest (SCons r rs) = SCons (roseMap @(Fin j) f r) (mapForest rs)

{-# TOTAL roseSum #-}
roseSum :: forall (s :: ExtSize). Rose s Int -> Int
roseSum (RNode x (ts :: SList (Fin j) (Rose (Fin j) Int))) =
  addInt x (sumForest @(Fin j) ts)
  where
    sumForest :: forall (u :: ExtSize). SList u (Rose (Fin j) Int) -> Int
    sumForest SNil         = I# 0#
    sumForest (SCons r rs) = addInt (roseSum @(Fin j) r) (sumForest rs)

-- Phase 2a + Phase 3 implicit widening: Fin i <=# Infty without coerceSize.
{-# TOTAL widenList #-}
widenList :: forall (i :: Size) a. SList (Fin i) a -> SList Infty a
widenList xs = xs

{-# TOTAL widenRose #-}
widenRose :: forall (i :: Size) a. Rose (Fin i) a -> Rose Infty a
widenRose r = r

-- PMC contradiction: j <# Fin Size0 makes SCons unreachable.
{-# TOTAL mustBeNil #-}
mustBeNil :: forall a. SList (Fin Size0) a -> Int
mustBeNil SNil = I# 0#

-- PMC contradiction: Infty <=# Fin i makes MkImp unreachable.
{-# TOTAL elimImp #-}
elimImp :: forall (i :: Size). Impossible i -> Int
elimImp = \case {}

type S1 = SizeUp Size0
type S2 = SizeUp S1
type S3 = SizeUp S2

sampleFinite :: SList (Fin S3) Int
sampleFinite = SCons @(Fin S3) @S2 (I# 10#)
                 (SCons @(Fin S2) @S1 (I# 20#)
                   (SCons @(Fin S1) @Size0 (I# 30#) SNil))

sampleInf :: SList Infty Int
sampleInf = SCons @Infty @S2 (I# 1#)
              (SCons @(Fin S2) @S1 (I# 2#)
                (SCons @(Fin S1) @Size0 (I# 3#) SNil))

sampleRose :: Rose (Fin S3) Int
sampleRose =
  RNode @(Fin S3) @S2 (I# 1#)
    (SCons @(Fin S2) @S1 (RNode @(Fin S2) @S1 (I# 2#) SNil)
      (SCons @(Fin S1) @Size0 (RNode @(Fin S2) @S1 (I# 3#) SNil) SNil))

-- First-class predicative SList Infty inside ordinary containers.
infContainer :: [SList Infty Int]
infContainer = [sampleInf, widenList @S3 sampleFinite]

main :: IO ()
main = do
  print (lengthS sampleFinite)
  print (lengthS sampleInf)
  print (sumS (mapS (addInt (I# 1#)) sampleInf))
  print (map (sumS @Infty) infContainer)
  let rInf :: Rose Infty Int
      rInf = widenRose @S3 sampleRose
  print (roseSize rInf)
  print (roseSum (roseMap (addInt (I# 10#)) rInf))
  print (mustBeNil @Int SNil)
