{-# LANGUAGE DataKinds, DependentTypes, GADTs, PolyKinds, TypeOperators #-}
-- Regression test: heterogeneous (~~) after a retained field must stay a boxed
-- dictionary binder instead of creating an ill-kinded homogeneous (~#) CoVar.
module RetainedFieldHetEq where

import Data.Type.Equality (type (~~))

data Nat = Z | S Nat

data Vec (n :: Nat) a where
  VNil  :: Vec Z a
  VCons :: a -> Vec n a -> Vec (S n) a

data HetBox (a :: k1) (b :: k2) where
  MkHet :: foreach (n :: Nat) -> (a ~~ b) => Vec n Int -> HetBox a b
