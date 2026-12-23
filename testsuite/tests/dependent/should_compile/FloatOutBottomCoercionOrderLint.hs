{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE NoListTuplePuns #-}

-- Check that FloatOut keeps a retained term binder before any coercion binder
-- whose type mentions that term binder.
module FloatOutBottomCoercionOrderLint (f) where

data B = T | F

data P (b :: B) where
    PT :: P T
    PF :: P F

data IsB (b :: B) where
    IsB :: foreach (x :: B) -> IsB x

{-# NOINLINE absurd #-}
absurd :: foreach (x :: B) -> P x -> r
absurd _ p = absurdLoop p
  where
    absurdLoop :: P x -> r
    absurdLoop q = absurdLoop q

f :: forall (b :: B) r. IsB b -> P b -> r
f (IsB x) p = absurd x p
