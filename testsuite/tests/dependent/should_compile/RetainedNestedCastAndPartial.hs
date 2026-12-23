{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE TypeOperators #-}

-- | Nested retained operand casts under a Given equality and partial source
-- applications as retained function arguments.
module RetainedNestedCastAndPartial where

import Data.Type.Equality ((:~:) (..))

data Nat = Zero | Succ Nat

data LE (m :: Nat) (n :: Nat) where
  LEZero :: LE Zero n
  LESucc :: LE m n -> LE (Succ m) (Succ n)

leRefl :: foreach (n :: Nat) -> LE n n
leRefl Zero = LEZero
leRefl (Succ n) = LESucc (leRefl n)

data Inspect (x :: k) where
  Reveal :: foreach (y :: k) -> y :~: x -> Inspect x

data Path (m :: Nat) (n :: Nat) where
  PId :: Path m m
  PStep :: LE m n -> Path m n

castUnderMaybe :: forall {m :: Nat}. foreach (mv :: Nat) -> m :~: mv -> Inspect (Just (leRefl m))
castUnderMaybe mv Refl = Reveal (Just (leRefl mv)) Refl

castUnderGadt :: forall {m :: Nat}. foreach (mv :: Nat) -> m :~: mv -> Inspect (PStep (leRefl m))
castUnderGadt mv Refl = Reveal (PStep (leRefl mv)) Refl

castNestedTwo :: forall {m :: Nat}. foreach (mv :: Nat) -> m :~: mv -> Inspect (Just (PStep (leRefl m)))
castNestedTwo mv Refl = Reveal (Just (PStep (leRefl mv))) Refl

castDirect :: forall {m :: Nat}. foreach (mv :: Nat) -> m :~: mv -> Inspect (leRefl m)
castDirect mv Refl = Reveal (leRefl mv) Refl

data Vec a (n :: Nat) where
  VNil :: Vec a Zero
  VCons :: a -> Vec a n -> Vec a (Succ n)

mapVec :: (a -> b) -> Vec a n -> Vec b n
mapVec _ VNil = VNil
mapVec f (VCons x xs) = VCons (f x) (mapVec f xs)

data Iso a b where
  MkIso :: foreach (to :: a -> b) -> foreach (from :: b -> a)
        -> (foreach (x :: a) -> from (to x) :~: x)
        -> (foreach (y :: b) -> to (from y) :~: y)
        -> Iso a b

isoVec :: forall a b (n :: Nat). Iso a b -> Iso (Vec a n) (Vec b n)
isoVec (MkIso f g gf fg) = MkIso (mapVec f) (mapVec g) (go f g gf) (go g f fg)
  where
    go :: forall u v (m :: Nat). foreach (h1 :: u -> v) -> foreach (h2 :: v -> u)
       -> (foreach (x :: u) -> h2 (h1 x) :~: x)
       -> foreach (xs :: Vec u m) -> mapVec h2 (mapVec h1 xs) :~: xs
    go _ _ _ VNil = Refl
    go h1 h2 pf (VCons x xs) = case pf x of Refl -> case go h1 h2 pf xs of Refl -> Refl
