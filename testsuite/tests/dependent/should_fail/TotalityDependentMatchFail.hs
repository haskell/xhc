{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE DataKinds #-}

-- Incomplete dependent matches lowered to generated case trees must still be
-- rejected as missing cases.
module TotalityDependentMatchFail where

import Data.Proxy (Proxy (..))
import Data.Type.Equality ((:~:) (..))

data Nat = Zero | Succ Nat

data Thin (m :: Nat) (n :: Nat) where
  TNil  :: Thin Zero Zero
  TDrop :: Thin m n -> Thin m (Succ n)
  TKeep :: Thin m n -> Thin (Succ m) (Succ n)

compThin :: Thin m n -> Thin k m -> Thin k n
compThin TNil        TNil        = TNil
compThin (TDrop th1) th2         = TDrop (compThin th1 th2)
compThin (TKeep th1) (TDrop th2) = TDrop (compThin th1 th2)
compThin (TKeep th1) (TKeep th2) = TKeep (compThin th1 th2)

congTDrop :: x :~: y -> TDrop x :~: TDrop y
congTDrop Refl = Refl

congTKeep :: x :~: y -> TKeep x :~: TKeep y
congTKeep Refl = Refl

-- Missing (TKeep th1) (TKeep th2) (TDrop th3).
compThinAssocBad ::
  foreach (th1 :: Thin m n) ->
  foreach (th2 :: Thin k m) ->
  foreach (th3 :: Thin j k) ->
  compThin (compThin th1 th2) th3 :~: compThin th1 (compThin th2 th3)
compThinAssocBad TNil TNil TNil = Refl
compThinAssocBad (TDrop th1) th2 th3 = congTDrop (compThinAssocBad th1 th2 th3)
compThinAssocBad (TKeep th1) (TDrop th2) th3 = congTDrop (compThinAssocBad th1 th2 th3)
compThinAssocBad (TKeep th1) (TKeep th2) (TKeep th3) = congTKeep (compThinAssocBad th1 th2 th3)

data Tri = A | B | C

-- Missing (C, True) under column specialization with a wildcard row.
triBoolBad :: foreach (t :: Tri) -> foreach (b :: Bool) -> Proxy t -> Proxy b -> Nat
triBoolBad A True  _ _ = Zero
triBoolBad _ False _ _ = Zero
triBoolBad B True  _ _ = Zero

-- Ordinary incomplete match (control).
predBad :: Nat -> Nat
predBad (Succ n) = n
