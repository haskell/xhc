{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
-- A promoted list of numerals at kind List Int is a list of Int values,
-- also as the operand and the result of a closed call.
-- See Note [Kind-checking explicit lists] in GHC.Tc.Gen.HsType.
module NativeListIntLiteral where

import Data.List (List)
import Data.Proxy (Proxy (..))
import Data.Type.Equality ((:~:) (Refl))
import Numeric.Natural (Natural)

doubleAll :: List Int -> List Int
doubleAll = map (* 2)

ints :: Proxy ([1, 2, 3] :: List Int)
ints = Proxy

naturals :: Proxy ([1, 2, 3] :: List Natural)
naturals = Proxy

inferred :: Proxy [1, 2, 3]
inferred = Proxy

closedList :: doubleAll [1, 2, 3] :~: [2, 4, 6]
closedList = Refl

sameValue :: ([1, 2] :: List Int) :~: [1 :: Int, 2 :: Int]
sameValue = Refl
