{-# LANGUAGE DependentTypes, MagicHash, NegativeLiterals, NoListTuplePuns #-}
-- Regression test: negative zero (-0.0) must keep its IEEE-754 sign bit across
-- type elaboration, retained fractional arguments, and closed evaluation.
module DependentNegZeroLiterals where

import Data.Proxy (Proxy (..))
import Data.Type.Equality ((:~:) (..))
import GHC.Exts (Double (..), Float (..))

scaleDouble :: foreach (d :: Double) -> Proxy d -> Double
scaleDouble d Proxy = d

scaleFloatVal :: foreach (f :: Float) -> Proxy f -> Float
scaleFloatVal f Proxy = f

useNegZeroDouble :: Double
useNegZeroDouble = scaleDouble (-0.0) (Proxy :: Proxy (-0.0 :: Double))

useNegZeroFloat :: Float
useNegZeroFloat = scaleFloatVal (-0.0) (Proxy :: Proxy (-0.0 :: Float))

negD :: Double -> Double
negD x = negate x

negF :: Float -> Float
negF x = negate x

pNegZeroD :: negD 0.0 :~: (-0.0 :: Double)
pNegZeroD = Refl

pNegZeroF :: negF (0.0 :: Float) :~: (-0.0 :: Float)
pNegZeroF = Refl

pNegZeroDPrim :: 'D# (-0.0##) :~: (-0.0 :: Double)
pNegZeroDPrim = Refl

pNegZeroFPrim :: 'F# (-0.0#) :~: (-0.0 :: Float)
pNegZeroFPrim = Refl
