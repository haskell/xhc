{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes, GADTs, NoListTuplePuns #-}

-- A newtype in a strict field. The term match forces the strict field, and
-- so the field of the newtype. Thus a call with a rigid Bool under the
-- newtype must stay stuck.
module StrictNewtypeLargeElimFail where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))

newtype N = MkN Bool

data SB = MkSB !N

f :: SB -> Type
f (MkSB _) = Int

data SC = MkSC !N | NoSC

g :: SC -> Type
g NoSC = Int
g _ = Bool

rF :: forall (b :: Bool). f (MkSB (MkN b)) :~: Int
rF = Refl

rG :: forall (b :: Bool). g (MkSC (MkN b)) :~: Bool
rG = Refl
