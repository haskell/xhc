-- Roadmap card function-promotion: structural functions, Prelude list functions, lambdas, a user fold and qualified names reduce in types; a wrong equation is rejected elsewhere.
-- Expected: this module compiles.
{-# LANGUAGE DependentTypes, NoListTuplePuns, AllowAmbiguousTypes #-}
module RoadmapFunctionPromotion where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)
import Prelude
import qualified Prelude as P

data Nat = Z | S Nat

plus :: Nat -> Nat -> Nat
plus Z m = m
plus (S n) m = S (plus n m)

foldrN :: (a -> b -> b) -> b -> List a -> b
foldrN _ z [] = z
foldrN f z (x : xs) = f x (foldrN f z xs)

total :: List Nat -> Nat
total = foldrN (\x acc -> plus x acc) Z

t1 :: plus (S Z) (S Z) :~: S (S Z)
t1 = Refl

t2 :: map (\x -> not x) [True, False] :~: [False, True]
t2 = Refl

t3 :: ([True] ++ [False]) :~: [True, False]
t3 = Refl

t4 :: reverse [True, False] :~: [False, True]
t4 = Refl

t5 :: total [S Z, S Z] :~: S (S Z)
t5 = Refl

t6 :: P.not P.True :~: P.False
t6 = Refl
