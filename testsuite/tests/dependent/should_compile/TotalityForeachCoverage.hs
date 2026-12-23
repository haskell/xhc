{-# LANGUAGE DataKinds, DependentTypes #-}
-- Check that totality coverage refutes uncovered clauses excluded by an
-- empty foreach index in scope (lookupA), and that an explicit empty case
-- under a lowered dependent dispatch (lookupC) emits no -Wincomplete-patterns
-- warning.
module TotalityForeachCoverage where

import Data.Kind (Type)

data Nat = Zero | Succ Nat

data Fin (n :: Nat) where
  FZ :: Fin (Succ n)
  FS :: Fin n -> Fin (Succ n)

data Vec (a :: Type) (n :: Nat) where
  VNil  :: Vec a Zero
  VCons :: a -> Vec a n -> Vec a (Succ n)

lookupVec :: Fin n -> Vec a n -> a
lookupVec FZ     (VCons x _)  = x
lookupVec (FS i) (VCons _ xs) = lookupVec i xs

data Box (b :: Bool) = MkBox

type AllB :: forall (k :: Nat) -> Vec Bool k -> Type
data AllB k bs where
  ANil  :: AllB Zero 'VNil
  ACons :: forall {b :: Bool} {k :: Nat} {bs :: Vec Bool k}.
           Box b -> AllB k bs -> AllB (Succ k) ('VCons b bs)

{-# TOTAL lookupA #-}
lookupA :: AllB k bs -> foreach (i :: Fin k) -> Box (lookupVec i bs)
lookupA (ACons x _)    FZ     = x
lookupA (ACons _ rest) (FS i) = lookupA rest i

{-# TOTAL lookupC #-}
lookupC :: AllB k bs -> foreach (i :: Fin k) -> Box (lookupVec i bs)
lookupC ANil           i      = case i of {}
lookupC (ACons x _)    FZ     = x
lookupC (ACons _ rest) (FS i) = lookupC rest i
