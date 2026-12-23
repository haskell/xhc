{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, GADTs, MagicHash, Modifiers, RankNTypes, ScopedTypeVariables, SizedTypes, TypeApplications #-}
-- Phase 2a: Rigid-size implicit subtyping in tcSubType without manual coerceSize.
-- Verifies inductive widening, coinductive narrowing, SizeMax LUB, function
-- contravariant/covariant subtyping, Delayed AVW17 Sub-Delay, payload meta
-- unification alongside rigid size subtyping, and O(n) fibs sharing at -O0/-O2.
module Main where

import Data.Kind (Type)
import GHC.Exts (Int(..), (+#))
import GHC.Matchability (U)
import GHC.Size

data SList (i :: Size) a where
  SNil  :: forall (i :: Size) a. SList i a
  SCons :: forall (i :: Size) (j :: Size) a. (j <# i) => a -> SList j a -> SList i a

toList :: forall (i :: Size) a. SList i a -> [a]
toList SNil           = []
toList (SCons x xs)   = x : toList xs

{-# TOTAL mapS #-}
mapS :: forall (i :: Size) a b. (a -> b) -> SList i a -> SList i b
mapS _ SNil             = SNil
mapS f (SCons @_ @j x xs) = SCons @i @j (f x) (mapS f xs)

{-# TOTAL filterS #-}
filterS :: forall (i :: Size) a. (a -> Bool) -> SList i a -> SList i a
filterS _ SNil = SNil
filterS p (SCons @_ @j x xs)
  | p x       = SCons @i @j x (filterS @j p xs)
  | otherwise = filterS @j p xs

{-# TOTAL tailOrSelf #-}
tailOrSelf :: forall (i :: Size) a. SList i a -> SList i a
tailOrSelf SNil            = SNil
tailOrSelf (SCons @_ @j _ xs) = xs

{-# TOTAL split #-}
split :: forall (i :: Size) a. SList i a -> (SList i a, SList i a)
split SNil = (SNil, SNil)
split (SCons @_ @j x SNil) = (SCons @i @j x SNil, SNil)
split (SCons @_ @j x (SCons @_ @k y rest)) =
  let (ls, rs) = split rest
  in (SCons @i @k x ls, SCons @i @k y rs)

{-# TOTAL mergeMax #-}
mergeMax :: forall (i :: Size) (j :: Size) a. SList i a -> SList j a -> Bool -> SList (SizeMax i j) a
mergeMax xs ys True  = xs
mergeMax xs ys False = ys

-- Payload meta-variable unification alongside rigid size widening:
mkNil :: forall (j :: Size) a. SList j a
mkNil = SNil

widenPolyNil :: forall (i :: Size) (j :: Size). (j <# i) => SList i Int
widenPolyNil = mkNil @j

-- Coinductive stream and implicit narrowing:
{-# COINDUCTIVE Stream #-}
data Stream (i :: Size) a
  = MkStream a (Delayed i ((\j -> Stream j a) :: Size %U -> Type))

{-# TOTAL headS #-}
headS :: forall (i :: Size) a. Stream i a -> a
headS (MkStream x _) = x

{-# TOTAL tailS #-}
tailS :: forall (i :: Size) a. Stream (SizeUp i) a -> Stream i a
tailS (MkStream _ tl) = force @(SizeUp i) @i tl

{-# TOTAL narrowStream #-}
narrowStream :: forall (i :: Size) (j :: Size) a. (j <# i) => Stream i a -> Stream j a
narrowStream s = s

{-# TOTAL zipWithS #-}
zipWithS :: forall (i :: Size) a b c. (a -> b -> c) -> Stream i a -> Stream i b -> Stream i c
zipWithS f (MkStream x xs) (MkStream y ys) =
  MkStream (f x y) (delay @i (\ @j -> zipWithS @j f (force @i @j xs) (force @i @j ys)))

{-# TOTAL addInt #-}
addInt :: Int -> Int -> Int
addInt (I# a) (I# b) = I# (a +# b)

{-# TOTAL fibsInt #-}
fibsInt :: forall (i :: Size). Stream i Int
fibsInt =
  MkStream (I# 0#) $ delay @i (\ @j ->
    MkStream (I# 1#) $ delay @j (\ @k ->
      zipWithS @k addInt (fibsInt @k) (tailS @k (fibsInt @(SizeUp k)))))

fibs :: forall (i :: Size). Stream i Integer
fibs =
  MkStream 0 $ delay @i (\ @j ->
    MkStream 1 $ delay @j (\ @k ->
      zipWithS @k (+) (fibs @k) (tailS @k (fibs @(SizeUp k)))))

-- Contravariant domain + covariant codomain function subtyping without coerceSize:
fnSub :: forall (i :: Size) (j :: Size) a.
         (j <# i) =>
         (SList i a -> Stream i a) -> (SList j a -> Stream j a)
fnSub f = f

-- AVW17 Sub-Delay without coerceSize:
widenDelayedBody
  :: forall (i :: Size) (m :: Size) a.
     (SizeUp m <=# i) =>
     Delayed i ((\k -> SList k a) :: Size %U -> Type)
  -> Delayed (SizeUp m) ((\_ -> SList m a) :: Size %U -> Type)
widenDelayedBody d = d

takeInf :: Int -> (forall (i :: Size). Stream i a) -> [a]
takeInf n _ | n <= 0 = []
takeInf n s =
  case s @Size0 of
    MkStream x _ -> x : takeInf (n - 1) (\ @i -> tailS @i (s @(SizeUp i)))

nthInf :: Int -> (forall (i :: Size). Stream i a) -> a
nthInf n s
  | n <= 0    = headS (s @Size0)
  | otherwise = nthInf (n - 1) (\ @i -> tailS @i (s @(SizeUp i)))

type S3 = SizeUp (SizeUp (SizeUp Size0))
type S2 = SizeUp (SizeUp Size0)
type S1 = SizeUp Size0

sampleList :: SList S3 Int
sampleList = SCons @S3 @S2 1 (SCons @S2 @S1 2 (SCons @S1 @Size0 3 SNil))

main :: IO ()
main = do
  print (toList (mapS (+ 10) sampleList))
  print (toList (filterS odd sampleList))
  print (toList (tailOrSelf sampleList))
  let (ls, rs) = split sampleList
  print (toList ls, toList rs)
  print (toList (mergeMax @S3 @S1 sampleList (SCons @S1 @Size0 9 SNil) True))
  print (toList (mergeMax @S3 @S1 sampleList (SCons @S1 @Size0 9 SNil) False))
  print (toList (widenPolyNil @S1 @Size0))
  print (headS (narrowStream @S2 @S1 (fibs @S2)))
  print (headS (fnSub @S2 @S1 (\_ -> fibs @S2) (SCons @S1 @Size0 7 SNil)))
  let d0 :: Delayed S2 ((\k -> SList k Int) :: Size %U -> Type)
      d0 = delay @S2 (\ @k -> SNil @k)
      d1 :: Delayed S2 ((\_ -> SList S1 Int) :: Size %U -> Type)
      d1 = widenDelayedBody @S2 @S1 d0
  print (toList (force @S2 @Size0 d1))
  print (takeInf 10 fibs)
  print (nthInf 300 fibs)
