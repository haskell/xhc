{-# LANGUAGE AllowAmbiguousTypes, DependentTypes #-}

-- Rebuilding a constructor with a different operator must decline cleanly
-- rather than forging an equality proof in the published branch.
module RetainedTeleZappedFail where

import Data.Type.Equality ((:~:) (Refl))
import RetainedTeleZappedFailLib

swapOpFail :: forall (n :: Nat). swapOp (Var @STy n) :~: Var @STy n
swapOpFail = Refl

resetToAFail :: forall (n :: Nat). resetToA (Var n) :~: Var n
resetToAFail = Refl

mkOpAFail :: forall (as :: Args (arity OpA)). mkOpA as :~: Con OpA as
mkOpAFail = Refl
