{-# LANGUAGE DependentTypes, MagicHash, NegativeLiterals, NoListTuplePuns, TypeFamilies #-}
module DependentPromotedLiteralsProvider
  ( BigPos
  , BigNeg
  , HalfFive
  , HalfFiveF
  , PrimDoubleTag
  , PrimFloatTag
  , IsTwoPointFive
  , IsBigPos
  , Peano (..)
  , addOneBig (..)
  , halfD (..)
  , polyThree
  , polyIntegral
  , polyFractional
  , scaleDouble
  , incBig
  ) where

import Data.Proxy (Proxy (Proxy))
import GHC.Exts (Double#, Float#)

type BigPos :: Integer
type BigPos = 1267650600228229401496703205376

type BigNeg :: Integer
type BigNeg = -1267650600228229401496703205376

type HalfFive :: Double
type HalfFive = 2.5

type HalfFiveF :: Float
type HalfFiveF = 2.5

type PrimDoubleTag :: Double#
type PrimDoubleTag = 2.5##

type PrimFloatTag :: Float#
type PrimFloatTag = 2.5#

type family IsTwoPointFive (d :: Double#) :: Bool where
  IsTwoPointFive 2.5## = True
  IsTwoPointFive _ = False

type family IsBigPos (n :: Integer) :: Bool where
  IsBigPos 1267650600228229401496703205376 = True
  IsBigPos _ = False

data Peano = Z | S Peano

instance Num Peano where
  Z + m = m
  S n + m = S (n + m)
  _ * _ = Z
  n - _ = n
  abs n = n
  signum n = n
  negate n = n
  fromInteger k = if k <= 0 then Z else S (fromInteger (k - 1))

addOneBig :: Integer -> Integer
addOneBig x = x + 1

halfD :: Double -> Double
halfD x = x / 2

polyThree :: forall a. Num a => Proxy (3 :: a)
polyThree = Proxy

polyIntegral :: forall a. Integral a => Proxy (3 :: a)
polyIntegral = Proxy

polyFractional :: forall a. Fractional a => Proxy (3 :: a)
polyFractional = Proxy

scaleDouble :: foreach (d :: Double) -> Proxy d -> Double
scaleDouble d _ = d * 2

incBig :: foreach (n :: Integer) -> Proxy n -> Integer
incBig n _ = n + 1
