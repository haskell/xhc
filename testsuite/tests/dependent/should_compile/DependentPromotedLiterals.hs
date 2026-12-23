{-# LANGUAGE DependentTypes, MagicHash, NegativeLiterals, NoListTuplePuns #-}
module DependentPromotedLiterals where

import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import DependentPromotedLiteralsProvider
import Numeric.Natural (Natural)

tBigPos :: BigPos :~: 1267650600228229401496703205376
tBigPos = Refl

tBigNeg :: BigNeg :~: (-1267650600228229401496703205376)
tBigNeg = Refl

tIsBigPosHit :: IsBigPos BigPos :~: True
tIsBigPosHit = Refl

tIsBigPosMiss :: IsBigPos BigNeg :~: False
tIsBigPosMiss = Refl

tClosedBig :: addOneBig 1267650600228229401496703205376 :~: 1267650600228229401496703205377
tClosedBig = Refl

tClosedBigNeg :: addOneBig (-1267650600228229401496703205376) :~: (-1267650600228229401496703205375)
tClosedBigNeg = Refl

tDouble :: HalfFive :~: 2.5
tDouble = Refl

tDoubleNeg :: (-2.5 :: Double) :~: (-2.5)
tDoubleNeg = Refl

tDoubleFromInt :: (3 :: Double) :~: 3.0
tDoubleFromInt = Refl

tFloat :: HalfFiveF :~: (2.5 :: Float)
tFloat = Refl

tPrimDoubleHit :: IsTwoPointFive PrimDoubleTag :~: True
tPrimDoubleHit = Refl

tPrimDoubleMiss :: IsTwoPointFive 3.5## :~: False
tPrimDoubleMiss = Refl

tClosedDouble :: halfD 5.0 :~: 2.5
tClosedDouble = Refl

pInt :: Proxy (3 :: Int)
pInt = polyThree @Int

pNat :: Proxy (3 :: Natural)
pNat = polyThree @Natural

pWord :: Proxy (3 :: Word)
pWord = polyThree @Word

pInteger :: Proxy (3 :: Integer)
pInteger = polyThree @Integer

pDouble :: Proxy (3 :: Double)
pDouble = polyThree @Double

pFloat :: Proxy (3 :: Float)
pFloat = polyThree @Float

pPeano :: Proxy (S (S (S Z)))
pPeano = polyThree @Peano

pFromIntegral :: Proxy (3 :: Int)
pFromIntegral = polyIntegral @Int

pFromFractional :: Proxy (3 :: Double)
pFromFractional = polyFractional @Double

rDouble :: Double
rDouble = scaleDouble 2.5 (Proxy :: Proxy 2.5)

rBig :: Integer
rBig = incBig 1267650600228229401496703205376 (Proxy :: Proxy (1267650600228229401496703205376 :: Integer))
