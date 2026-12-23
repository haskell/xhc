{-# LANGUAGE AllowAmbiguousTypes, DependentTypes #-}

-- Another module reduces the tables of RetainedResultIndexLib.
module RetainedResultIndex where

import Data.Type.Equality ((:~:) (Refl))
import RetainedResultIndexLib

shiftVarCase :: forall (s :: Sort) (c :: Nat) (x :: Nat).
                shiftTm c (Var s x) :~: Var s (shiftVar c x)
shiftVarCase = Refl

shiftAllCase :: forall (c :: Nat) (b :: Tm STy).
                shiftTm c (All b) :~: All (shiftTm (S c) b)
shiftAllCase = Refl

shiftClosed :: shiftTm Z (App (Var SE Z) (Var SE (S Z)))
               :~: App (Var SE (S Z)) (Var SE (S (S Z)))
shiftClosed = Refl

sortOfVar :: forall (s :: Sort) (x :: Nat). sortOfTm (Var s x) :~: s
sortOfVar = Refl
