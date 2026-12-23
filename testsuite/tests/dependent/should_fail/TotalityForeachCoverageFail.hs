{-# LANGUAGE DataKinds, DependentTypes, TypeData #-}
-- Negative controls for coverage checking under total-argument assumptions:
-- genuinely missing branches, retained Type / type data parameters (which are
-- inhabited at runtime), and partial-application crashes must remain rejected.
module TotalityForeachCoverageFail where

import Data.Kind (Type)
import Data.Void (Void)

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

-- Missing FS branch must stay rejected.
{-# TOTAL badMissingFS #-}
badMissingFS :: AllB k bs -> foreach (i :: Fin k) -> Box (lookupVec i bs)
badMissingFS (ACons x _) FZ = x

-- A foreach (a :: Type) binder is inhabited at runtime in Dependent Haskell,
-- so it must not refute missing Bool cases.
{-# TOTAL badForEachType #-}
badForEachType :: foreach (a :: Type) -> Bool -> Int
badForEachType _ True = 1

-- A type data parameter has no term constructors in GHC's solver, so it must
-- not refute missing Bool cases.
type data TD = TDA | TDB

data ProxyTD (t :: TD) = MkProxyTD

{-# TOTAL badTypeData #-}
badTypeData :: ProxyTD t -> Bool -> Int
badTypeData _ True = 1

-- Missing False crashes on partial application (badPartialApp False) without
-- ever receiving a Void value, so Void in the result arrow must not refute it.
{-# TOTAL badPartialApp #-}
badPartialApp :: Bool -> (Void -> Int)
badPartialApp True = \_ -> 1
