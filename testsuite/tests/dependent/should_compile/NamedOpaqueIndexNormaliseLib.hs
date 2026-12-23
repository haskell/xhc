{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE TypeFamilies #-}
module NamedOpaqueIndexNormaliseLib where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))

data Inspect (lhs :: b) where
  Reveal :: foreach (y :: b) -> (lhs :~: y) -> Inspect lhs

data Op = MkOp Bool

data Hom where
  Base :: Op -> Hom

type family ApplyH (h :: Hom) (u :: ()) :: Bool

type instance ApplyH (Base op) u = True

type family El (b :: Bool) :: Type where
  El True = Integer
  El False = Bool

-- No NOINLINE: withTrue inlines withOp, and a client inlines withTrue.
withOp :: forall {r :: Type}. Op
       -> (forall (op' :: Op). foreach (m :: Hom) -> (m :~: Base op') -> r) -> r
withOp op k = case Reveal op Refl of
  Reveal op' Refl -> k (Base op') Refl

opTrue :: Op
opTrue = MkOp True

withTrue :: forall {r :: Type}.
            (forall (t :: Hom). foreach (m :: Hom) -> (m :~: t)
               -> (forall (u :: ()). ApplyH t u :~: True) -> r) -> r
withTrue k = withOp opTrue (\m Refl -> k m Refl Refl)
