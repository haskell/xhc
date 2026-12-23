{-# LANGUAGE DependentTypes, NegativeLiterals, StandaloneKindSignatures #-}
module Main where

import Data.Type.Equality ((:~:)(Refl))
import SignedNumeral (Signed(..), toSigned, Parity(..))

type MinusThree :: Signed
type MinusThree = -3

negativeThree :: MinusThree :~: 'Negative 2
negativeThree = Refl

positiveThree :: (3 :: Signed) :~: 'Nonnegative 3
positiveThree = Refl

-- The Parity instance has no registered type family equation.
oddParity :: (3 :: Parity) :~: 'Parity 'True
oddParity = Refl

negativeOddParity :: (-3 :: Parity) :~: 'Parity 'True
negativeOddParity = Refl

main :: IO ()
main = case (negativeThree, positiveThree, oddParity, negativeOddParity) of
  (Refl, Refl, Refl, Refl) -> print (toSigned (-3 :: Signed), toSigned (3 :: Signed))
