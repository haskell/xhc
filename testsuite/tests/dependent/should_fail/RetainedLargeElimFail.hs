{-# LANGUAGE DependentTypes #-}

-- A large elimination over a retained constructor reduces to the type of
-- its matching equation, and not to another type.
module RetainedLargeElimFail where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))

data Nat = Z | S Nat

data Vec (n :: Nat) (a :: Type) where
  VNil :: Vec Z a
  VCons :: a -> Vec n a -> Vec (S n) a

data D where
  MkD :: foreach (n :: Nat) -> Vec n Bool -> D

bigD :: D -> Type
bigD (MkD n _) = Vec n Bool

wrong :: bigD (MkD Z VNil) :~: Vec (S Z) Bool
wrong = Refl
