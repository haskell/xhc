{-# LANGUAGE DependentTypes #-}
module Main where

data Nat = Z | S Nat deriving (Eq, Show)

data Vec (n :: Nat) a where
  VNil  :: Vec Z a
  VCons :: a -> Vec n a -> Vec (S n) a

-- Field-level AsPat inside a retained constructor pattern (a@b).
asPatField :: foreach (n :: Nat) -> Vec n Int -> (Nat, Nat, Int)
asPatField Z       VNil        = (Z, Z, 0)
asPatField (S a@b) (VCons x _) = (a, b, x)

-- Overloaded literal pattern preceding a retained constructor column.
litBeforeRetained :: Int -> foreach (n :: Nat) -> Vec n Int -> Int
litBeforeRetained 0 Z     VNil        = 10
litBeforeRetained _ Z     VNil        = 20
litBeforeRetained _ (S _) (VCons x _) = x

-- Interior forall with overlapping wildcard and non-exhaustive prefix suffix.
overlapForAll :: foreach (n :: Nat) -> forall a. Bool -> a -> Int
overlapForAll Z True  _ = 1
overlapForAll _ False _ = 2
overlapForAll Z False _ = 3
overlapForAll _ True  _ = 4

-- Fallback branch with where-binding used in a guard plus dictionary context.
fallbackGuardWhere :: foreach (n :: Nat) -> Eq Int => Int -> Bool
fallbackGuardWhere Z 0 = True
fallbackGuardWhere _ x
  | x == y    = True
  | otherwise = False
  where
    y = x

-- SigPat on a retained constructor pattern.
sigPatCon :: foreach (n :: Nat) -> Vec n Int -> Int
sigPatCon (Z :: Nat)   VNil        = 7
sigPatCon (S _ :: Nat) (VCons x _) = x

main :: IO ()
main = print
  ( asPatField (S Z) (VCons 9 VNil)
  , litBeforeRetained 0 Z VNil
  , litBeforeRetained 1 Z VNil
  , overlapForAll Z True ()
  , overlapForAll Z False ()
  , overlapForAll (S Z) True ()
  , fallbackGuardWhere (S Z) 5
  , sigPatCon Z VNil
  , sigPatCon (S Z) (VCons 8 VNil)
  )
