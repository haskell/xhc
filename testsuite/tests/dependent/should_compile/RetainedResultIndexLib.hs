{-# LANGUAGE DependentTypes #-}

-- A variable has a retained sort, and that sort is its result index. The
-- constructor takes its equality proof after its fields.
module RetainedResultIndexLib
  ( Nat (..), Sort (..), Tm (..), shiftVar (..), shiftTm (..), sortOfTm (..)
  ) where

data Nat = Z | S Nat

data Sort = STy | SE

data Tm (s :: Sort) where
  Var :: foreach (s :: Sort) -> Nat -> Tm s
  All :: Tm STy -> Tm STy
  App :: Tm SE -> Tm SE -> Tm SE

shiftVar :: Nat -> Nat -> Nat
shiftVar Z x = S x
shiftVar (S _) Z = Z
shiftVar (S c) (S x) = S (shiftVar c x)

shiftTm :: forall {s :: Sort}. Nat -> Tm s -> Tm s
shiftTm c (Var s x) = Var s (shiftVar c x)
shiftTm c (All b) = All (shiftTm (S c) b)
shiftTm c (App f a) = App (shiftTm c f) (shiftTm c a)

sortOfTm :: forall {s :: Sort}. Tm s -> Sort
sortOfTm (Var s _) = s
sortOfTm (All _) = STy
sortOfTm (App _ _) = SE
