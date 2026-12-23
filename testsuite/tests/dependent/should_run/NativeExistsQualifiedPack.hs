{-# LANGUAGE DependentTypes #-}
module Main where

import Data.Kind (Type)
import GHC.Exists
import GHC.Tuple (Tuple2, Unit)
import GHC.Types (List)

-- Checking an expression against C /\ ty emits a Wanted for C, checks the
-- expression against ty, and packs the dictionary with MkCPair (draft
-- proposal #473, rule GenQualified).

render :: (Show a /\ a) -> String
render p = withEvidence p show

mkS :: Int -> Show Int /\ Int
mkS x = x

literal :: Show Int /\ Int
literal = (7 :: Int)

tuple :: Show Bool /\ Tuple2 Int Bool
tuple = (1, True)

list :: Show Int /\ List Int
list = [1, 2]

lambda :: Show Int /\ (Int -> Int)
lambda = \x -> x + 1

data Nat = Z | S Nat

type Vec :: Nat -> Type -> Type
data Vec n a where
  VNil :: Vec Z a
  VCons :: a -> Vec n a -> Vec (S n) a

class Known (n :: Nat) where
  count :: Vec n a -> Int
instance Known Z where
  count _ = 0
instance Known n => Known (S n) where
  count (VCons _ xs) = 1 + count xs

-- The pair is packed under an implicit existential. Inference does not open
-- a pair, so the recursive call uses withEvidence.
toVec :: List a -> exists n. Known n /\ Vec n a
toVec []       = VNil
toVec (x : xs) = withEvidence (toVec xs) (\v -> VCons x v)

knownLength :: (exists n. Known n /\ Vec n a) -> Int
knownLength v = withEvidence v count

-- An existing pair passes through unchanged and is not forced.
forward :: Show Int /\ Int
forward = mkS 3

main :: IO Unit
main = do
  putStrLn (render (mkS 5))
  putStrLn (render literal)
  putStrLn (withEvidence tuple (\t -> show (snd t)))
  putStrLn (withEvidence list show)
  print (withEvidence lambda (\f -> f 1))
  print (knownLength (toVec "abc"))
  putStrLn (render forward)
