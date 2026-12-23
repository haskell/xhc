{-# LANGUAGE DependentTypes #-}

module CharCaseHiddenConLib where

import Data.Kind (Type)

data Nat = Z | S Nat

data Vec (n :: Nat) (a :: Type) where
  VNil  :: Vec Z a
  VCons :: a -> Vec n a -> Vec (S n) a

data D where
  MkD :: foreach (n :: Nat) -> Vec n Bool -> D

data TeleD where
  MkTele :: foreach (n :: Nat) -> (n ~ Z) => Bool -> TeleD
