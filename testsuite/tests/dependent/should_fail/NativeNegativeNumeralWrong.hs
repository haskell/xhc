{-# LANGUAGE DependentTypes, NegativeLiterals #-}
module NativeNegativeNumeralWrong where

import Data.Type.Equality ((:~:)(Refl))
import SignedNumeral (Signed(..))

wrong :: (-3 :: Signed) :~: 'Negative 3
wrong = Refl
