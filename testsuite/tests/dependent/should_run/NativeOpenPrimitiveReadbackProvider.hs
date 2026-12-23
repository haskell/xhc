{-# LANGUAGE DependentTypes, MagicHash #-}
module NativeOpenPrimitiveReadbackProvider
  ( signed (..), unsigned (..), character (..), fraction (..), negativeZero (..)
  , boxedFraction (..), boxedNegativeZero (..)
  , boxedFractionPair (..), boxedNegativeZeroPair (..) ) where

import GHC.Exts (Char#, Double(D#), Double#, Float#, Int#, Word#)

signed :: Bool -> Int#
signed _ = -7#

unsigned :: Bool -> Word#
unsigned _ = 8##

character :: Bool -> Char#
character _ = 'q'#

fraction :: Bool -> Float#
fraction _ = 1.5#

negativeZero :: Bool -> Double#
negativeZero _ = -0.0##

boxedFraction :: Bool -> Float
boxedFraction _ = 1.5

boxedNegativeZero :: Bool -> Double
boxedNegativeZero b = D# (negativeZero b)

boxedFractionPair :: Bool -> (Bool, Float)
boxedFractionPair b = (b, 1.5)

boxedNegativeZeroPair :: Bool -> (Double, Bool)
boxedNegativeZeroPair b = (D# (-0.0##), b)
