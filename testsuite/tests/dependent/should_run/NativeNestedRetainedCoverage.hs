{-# LANGUAGE DependentTypes, ListTuplePuns #-}
{-# OPTIONS_GHC -Wall -Werror #-}
-- Nested retained constructor patterns are checked in place, so the
-- pattern-match checker sees the written rows. Omitted rows that a later
-- argument refutes need no equation.
module Main (main) where

import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)

data Nat = Zero | Succ Nat

data Vec (n :: Nat) a where
  Nil  :: Vec Zero a
  Cons :: a -> Vec n a -> Vec (Succ n) a

add :: Nat -> Nat -> Nat
add Zero m = m
add (Succ n) m = Succ (add n m)

toList :: Vec n a -> [a]
toList Nil = []
toList (Cons x xs) = x : toList xs

-- The rows Zero and Succ (Succ _) are refuted by the witness.
exactlyOne :: foreach (n :: Nat) -> n :~: Succ Zero -> Int
exactlyOne (Succ Zero) Refl = 1

-- The same rows are refuted by reduction of add n Zero.
oneByAdd :: foreach (n :: Nat) -> add n Zero :~: Succ Zero -> Int
oneByAdd (Succ Zero) Refl = 1

-- The result type needs the nested refinement.
replicateUpTo2 :: foreach (n :: Nat) -> a -> Maybe (Vec n a)
replicateUpTo2 Zero _ = Just Nil
replicateUpTo2 (Succ Zero) x = Just (Cons x Nil)
replicateUpTo2 (Succ (Succ Zero)) x = Just (Cons x (Cons x Nil))
replicateUpTo2 (Succ (Succ (Succ _))) _ = Nothing

-- An alias of a nested pattern binds the field.
predecessor :: foreach (n :: Nat) -> Vec n a -> Maybe [a]
predecessor (Succ k@(Succ _)) (Cons _ xs) = Just (toList (dropOne k xs))
predecessor _ _ = Nothing

dropOne :: foreach (n :: Nat) -> Vec n a -> Vec n a
dropOne _ v = v

-- A nested pattern in a later retained column refines the result type.
laterOne :: Bool -> foreach (n :: Nat) -> Maybe (Vec n Bool)
laterOne b (Succ Zero) = Just (Cons b Nil)
laterOne _ _ = Nothing

-- A dependent case with nested patterns, and a refuted inner alternative.
second :: foreach (n :: Nat) -> Vec n a -> Maybe a
second n v = case v of
  Nil -> Nothing
  Cons _ w -> case n of
    Succ (Succ _) -> case w of
      Cons y _ -> Just y
    Succ Zero -> Nothing

main :: IO Unit
main = do
  print (exactlyOne (Succ Zero) Refl, oneByAdd (Succ Zero) Refl)
  print (fmap toList (replicateUpTo2 (Succ (Succ Zero)) 'x'))
  print (fmap toList (replicateUpTo2 (Succ (Succ (Succ Zero))) 'y'))
  print (predecessor (Succ (Succ Zero)) (Cons 'a' (Cons 'b' Nil)))
  print (second (Succ (Succ Zero)) (Cons 'a' (Cons 'b' Nil)))
  print (fmap toList (laterOne True (Succ Zero)))
