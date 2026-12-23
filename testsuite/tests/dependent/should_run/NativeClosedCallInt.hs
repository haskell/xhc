{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
-- Closed calls over Int in types: Int operands, Int results, lists of Int,
-- negative results, and operands with a kind signature.
-- See Note [Int values in closed calls] in GHC.Tc.Gen.ClosedEval.
module Main where

import Data.List (List)
import GHC.Tuple (Unit)
import Data.Type.Equality ((:~:) (Refl))
import Numeric.Natural (Natural)

data Nat = Z | S Nat

addOne :: Int -> Int
addOne x = x + 1

subTwo :: Int -> Int
subTwo x = x - 2

lowest :: Int -> Int
lowest _ = minBound

fromInt :: Int -> Nat
fromInt 0 = Z
fromInt k = S (fromInt (k - 1))

doubleAll :: List Int -> List Int
doubleAll = map (* 2)

intResult :: addOne 2 :~: 3
intResult = Refl

intOperand :: fromInt 2 :~: S (S Z)
intOperand = Refl

preludeLength :: length [True, False, True] :~: 3
preludeLength = Refl

intList :: doubleAll [1 :: Int, 2 :: Int, 3 :: Int] :~: [2 :: Int, 4 :: Int, 6 :: Int]
intList = Refl

naturalSignature :: compare (2 :: Natural) (3 :: Natural) :~: LT
naturalSignature = Refl

intSignature :: compare (2 :: Int) (3 :: Int) :~: LT
intSignature = Refl

negativeResult :: subTwo 1 :~: negate 1
negativeResult = Refl

wrapResult :: addOne 9223372036854775807 :~: lowest 0
wrapResult = Refl

main :: IO Unit
main = case (intResult, intOperand, preludeLength, intList, naturalSignature, intSignature, negativeResult, wrapResult) of
  (Refl, Refl, Refl, Refl, Refl, Refl, Refl, Refl) -> putStrLn "ok"
