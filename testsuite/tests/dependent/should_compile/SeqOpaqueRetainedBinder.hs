{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}

-- Check that desugaring `seq` on an opaque retained binder (such as Word or
-- a polymorphic type variable) does not shadow the outer binder and break
-- Core Lint in the alternative's target type.
module SeqOpaqueRetainedBinder where

import Data.Type.Equality ((:~:) (..))
import Unsafe.Coerce (unsafeCoerce)

{-# NOINLINE cmpWord #-}
cmpWord :: Word -> Word -> Ordering
cmpWord x y = compare x y

wordRefl :: foreach (x :: Word) -> cmpWord x x :~: EQ
wordRefl x = x `seq` unsafeCoerce (Refl :: EQ :~: EQ)

wordTrans ::
  foreach (x :: Word) ->
  foreach (y :: Word) ->
  foreach (z :: Word) ->
  cmpWord x y :~: LT ->
  cmpWord y z :~: LT ->
  cmpWord x z :~: LT
wordTrans x y z Refl Refl =
  x `seq` y `seq` z `seq` unsafeCoerce (Refl :: EQ :~: EQ)

{-# NOINLINE cmpPoly #-}
cmpPoly :: forall a. a -> a -> Ordering
cmpPoly _ _ = EQ

polyRefl :: forall a. foreach (x :: a) -> cmpPoly x x :~: EQ
polyRefl x = x `seq` unsafeCoerce (Refl :: EQ :~: EQ)
