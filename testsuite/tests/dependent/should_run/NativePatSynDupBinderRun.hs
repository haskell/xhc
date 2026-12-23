{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE PatternSynonyms #-}

module Main where

import Data.Type.Equality ((:~:)(..))

data Nat = Z | S Nat deriving Show

pattern P :: Nat -> Nat
pattern P n = S n

bug :: Nat -> Bool -> Nat -> Nat
bug (P x) True  _     = x
bug _     _     (P z) = z
bug _     _     _     = Z

pBug :: bug (S Z) False (S (S Z)) :~: S Z
pBug = Refl

pBugOpen :: foreach (x :: Nat) -> foreach (z :: Nat) -> bug (S x) False (S z) :~: z
pBugOpen _ _ = Refl

pattern MJ :: a -> Maybe a
pattern MJ x = Just x

isZ :: Nat -> Bool
isZ Z     = True
isZ (S _) = False

het :: Maybe Bool -> Bool -> Maybe Nat -> Bool
het (MJ b) True  _      = b
het _      _     (MJ n) = isZ n
het _      _     _      = False

pHet1 :: het (Just True) False (Just Z) :~: True
pHet1 = Refl

pHet2 :: het (Just True) False (Just (S Z)) :~: False
pHet2 = Refl

pHetOpen :: foreach (b :: Bool) -> foreach (n :: Nat) -> het (Just b) False (Just (S n)) :~: False
pHetOpen _ _ = Refl

main :: IO ()
main = print (bug (S Z) False (S (S Z)), het (Just True) False (Just Z), het (Just True) False (Just (S Z)))
