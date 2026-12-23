{-# LANGUAGE DependentTypes #-}
module NamedOpaqueIndexAliasLib where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))

data Inspect (lhs :: b) where
  Reveal :: foreach (y :: b) -> (lhs :~: y) -> Inspect lhs

data Op = MkOp Bool

data Tag (o :: Op) = Tag Int

-- NOINLINE keeps the imported Ids in the Core of a client.
tagOf :: foreach (o :: Op) -> Tag o
tagOf _ = Tag 1
{-# NOINLINE tagOf #-}

tagApp :: foreach (f :: Op -> Op) -> foreach (o :: Op) -> Tag (f o)
tagApp _ _ = Tag 1
{-# NOINLINE tagApp #-}

opTrue :: Op
opTrue = MkOp True
{-# NOINLINE opTrue #-}

opFun :: Op -> Op
opFun x = x
{-# NOINLINE opFun #-}

opCert :: Op -> Op
opCert (MkOp b) = MkOp (not b)

opCert2 :: Bool -> Op -> Op
opCert2 True o = o
opCert2 False (MkOp b) = MkOp (not b)

-- A client that inlines withVal opTrue binds op' to opTrue.
withVal :: forall {r :: Type}. Op -> (foreach (x :: Op) -> r) -> r
withVal op k = case Reveal op Refl of
  Reveal op' Refl -> k op'
{-# INLINE withVal #-}

-- The alternative uses the alias as an index in a term and in a type.
useOp :: forall {r :: Type}. Op
      -> (forall (o :: Op). foreach (x :: Op) -> (x :~: o) -> Tag o -> Bool -> r) -> r
useOp op k = case Reveal op Refl of
  Reveal op' Refl -> case op' of
    MkOp b -> k op' Refl (tagOf op') b
{-# INLINE useOp #-}

withTrue :: forall {r :: Type}.
            (forall (o :: Op). foreach (x :: Op) -> (x :~: o) -> Tag o -> Bool -> r) -> r
withTrue k = useOp opTrue k
{-# INLINE withTrue #-}
