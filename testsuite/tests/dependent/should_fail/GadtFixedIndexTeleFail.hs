{-# LANGUAGE AllowAmbiguousTypes, DependentTypes #-}

-- GADT constructors with post-field telescope binders must decline cleanly
-- in conAppFields rather than emitting an ill-kinded branch.
module GadtFixedIndexTeleFail where

import Data.Type.Equality ((:~:) (Refl))
import GadtFixedIndexTeleMid

teleFail :: forall (x :: Nat). mkG Z x :~: MkG Z @Nat x
teleFail = Refl

teleFail2 :: forall (x :: Nat). mkG2 Z x :~: MkG2 Z @Nat x
teleFail2 = Refl
