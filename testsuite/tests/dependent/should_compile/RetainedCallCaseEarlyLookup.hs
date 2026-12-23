{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}

module RetainedCallCaseEarlyLookup
  ( Nat(..)
  , Fin(..)
  , Box(..)
  , useForceFin
  ) where

import Data.Type.Equality ((:~:)(..))

data Nat = Z | S Nat

data Fin (n :: Nat) where
  FZ :: forall {n :: Nat}. Fin (S n)
  FS :: forall {n :: Nat}. Fin n -> Fin (S n)

data Box (n :: Nat) where
  MkBox :: forall {n :: Nat}. (foreach (i :: Fin n) -> i :~: i) -> Box n

-- Unexported GADT-matching helper certified as an early indexed lookup and
-- never mentioned in any type signature.
forceFin :: forall {n :: Nat}. Fin n -> ()
forceFin FZ = ()
forceFin (FS i) = forceFin i

useForceFin :: forall {n :: Nat}. Box n
useForceFin = MkBox (\i -> case forceFin i of () -> Refl)
