{-# LANGUAGE DependentTypes, DataKinds, TypeOperators #-}
module NaturalSpecialisedCall where

import Data.Type.Equality
import Numeric.Natural

addNum :: Num a => a -> a
addNum x = x + 1

addNatural :: Natural -> Natural
addNatural x = x + 1

-- A call of a 'Num'-polymorphic function at Int and at Natural reduces.
atInt :: addNum (2 :: Int) :~: 3
atInt = Refl

atNatural :: addNum (2 :: Natural) :~: 3
atNatural = Refl

-- A call of a function over Natural reduces.
overNatural :: addNatural 2 :~: 3
overNatural = Refl
