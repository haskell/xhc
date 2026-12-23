{-# LANGUAGE DependentTypes, SizedTypes, ScopedTypeVariables, TypeApplications, GADTs, AllowAmbiguousTypes, Modifiers #-}
module Main where

import Data.Coerce (coerce)
import Data.Monoid (Sum(..))
import GHC.Matchability (U)
import GHC.Size

data SList (i :: Size) a where
  SNil  :: forall (i :: Size) a. SList i a
  SCons :: forall (i :: Size) (j :: Size) a. (j <# i) => a -> SList j a -> SList i a

{-# COINDUCTIVE Stream #-}
data Stream (i :: Size) a = MkStream
  { shead :: a
  , stail :: Delayed i (\j -> Stream j a)
  }

-- Inductive covariance via coerceSize
widenSList :: forall (i :: Size) (j :: Size) a. (i <=# j) => SList i a -> SList j a
widenSList = coerceSize

-- Coinductive contravariance via coerceSize
narrowStream :: forall (i :: Size) (j :: Size) a. (j <=# i) => Stream i a -> Stream j a
narrowStream = coerceSize

-- Delayed subtyping (contravariant in size bound)
narrowDelayed :: forall (i :: Size) (j :: Size) (f :: Size %U -> *). (j <=# i)
              => Delayed i f -> Delayed j f
narrowDelayed = coerceSize

-- Function arrow subtyping (contravariant in domain, covariant in codomain)
adaptFn :: forall (i :: Size) (j :: Size) a b. (i <=# j)
        => (SList j a -> SList i b) -> (SList i a -> SList j b)
adaptFn = coerceSize

-- SizeMax ordering rules
joinSList :: forall (i :: Size) (j :: Size) a. Bool -> SList i a -> SList j a -> SList (SizeMax i j) a
joinSList True  xs _  = coerceSize xs
joinSList False _  ys = coerceSize ys

maxLubCheck :: forall (i :: Size) (j :: Size) (k :: Size) a. (i <=# k, j <=# k)
            => SList (SizeMax i j) a -> SList k a
maxLubCheck = coerceSize

-- Payload representational coercion remains allowed even though Size is Nominal
wrapSum :: forall (i :: Size). SList i Int -> SList i (Sum Int)
wrapSum = coerce

-- PMC contradiction: SCons is unreachable at Size0
{-# TOTAL emptyOnly #-}
emptyOnly :: SList Size0 a -> Int
emptyOnly SNil = 0

constStream :: forall (i :: Size) a. a -> Stream i a
constStream x = MkStream x (delay (\ @j -> constStream @j x))

sHeadOr :: a -> SList i a -> a
sHeadOr d SNil          = d
sHeadOr _ (SCons x _)   = x

main :: IO ()
main = do
  let s1 :: SList (SizeUp Size0) Int
      s1 = SCons @(SizeUp Size0) @Size0 7 (SNil @Size0)
      s2 :: SList (SizeUp (SizeUp Size0)) Int
      s2 = widenSList @(SizeUp Size0) @(SizeUp (SizeUp Size0)) s1
      Sum s3 = sHeadOr (Sum 0) (wrapSum s2)
      f :: SList (SizeUp (SizeUp Size0)) Int -> SList (SizeUp Size0) Int
      f xs = SCons @(SizeUp Size0) @Size0 (sHeadOr 0 xs + 1) SNil
      f' :: SList (SizeUp Size0) Int -> SList (SizeUp (SizeUp Size0)) Int
      f' = adaptFn @(SizeUp Size0) @(SizeUp (SizeUp Size0)) f
      st :: Stream (SizeUp (SizeUp Size0)) Int
      st = constStream 9
      st0 :: Stream Size0 Int
      st0 = narrowStream @(SizeUp (SizeUp Size0)) @Size0 st
      d2 :: Delayed (SizeUp (SizeUp Size0)) (\j -> Stream j Int)
      d2 = stail st
      d1 :: Delayed (SizeUp Size0) (\j -> Stream j Int)
      d1 = narrowDelayed @(SizeUp (SizeUp Size0)) @(SizeUp Size0) d2
      joined = joinSList @(SizeUp Size0) @(SizeUp (SizeUp Size0)) True s1 s2
      lubbed :: SList (SizeUp (SizeUp Size0)) Int
      lubbed = maxLubCheck @(SizeUp Size0) @(SizeUp (SizeUp Size0)) @(SizeUp (SizeUp Size0)) joined
  print (emptyOnly (SNil @Size0 @Int))
  print s3
  print (sHeadOr 0 (f' s1))
  print (shead st0)
  print (shead (force @(SizeUp Size0) @Size0 d1))
  print (sHeadOr 0 lubbed)
