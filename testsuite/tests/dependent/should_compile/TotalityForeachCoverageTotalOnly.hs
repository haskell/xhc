{-# LANGUAGE DataKinds, DependentTypes #-}
-- Check that totality coverage accepts a match whose uncovered ANil row is
-- excluded by an empty Fin k parameter in scope, even when the result type
-- does not mention the index (lookupB).
module TotalityForeachCoverageTotalOnly where

import Data.Kind (Type)

data Nat = Zero | Succ Nat

data Fin (n :: Nat) where
  FZ :: Fin (Succ n)
  FS :: Fin n -> Fin (Succ n)

data Vec (a :: Type) (n :: Nat) where
  VNil  :: Vec a Zero
  VCons :: a -> Vec a n -> Vec a (Succ n)

data Box (b :: Bool) = MkBox

type AllB :: forall (k :: Nat) -> Vec Bool k -> Type
data AllB k bs where
  ANil  :: AllB Zero 'VNil
  ACons :: forall {b :: Bool} {k :: Nat} {bs :: Vec Bool k}.
           Box b -> AllB k bs -> AllB (Succ k) ('VCons b bs)

{-# TOTAL lookupB #-}
lookupB :: AllB k bs -> foreach (i :: Fin k) -> ()
lookupB (ACons _ _)    FZ     = ()
lookupB (ACons _ rest) (FS i) = lookupB rest i
