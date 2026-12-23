-- Roadmap card closed-term-evaluator: the card example Vec (length [1, 2, 3]) Bool, and the #378 collatz on Natural, evaluated on closed inputs.
-- Expected: this program compiles and runs.
{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
module Main where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)
import Prelude hiding (length)
import Numeric.Natural (Natural)

data Nat = Z | S Nat

length :: List a -> Nat
length [] = Z
length (_ : xs) = S (length xs)

data Vec :: Nat -> Type -> Type where
  VNil :: Vec Z a
  (:.) :: a -> Vec n a -> Vec (S n) a
infixr 5 :.

vlen :: Vec n a -> Int
vlen VNil = 0
vlen (_ :. xs) = 1 + vlen xs

v :: Vec (length [1, 2, 3]) Bool
v = True :. False :. True :. VNil

step :: Natural -> Natural
step n
  | even n = n `div` 2
  | otherwise = 3 * n + 1

collatz :: Natural -> Natural
collatz 0 = 0
collatz 1 = 0
collatz n = 1 + collatz (step n)

c :: collatz 6 :~: 8
c = Refl

main :: IO Unit
main = case c of Refl -> print (vlen v)
