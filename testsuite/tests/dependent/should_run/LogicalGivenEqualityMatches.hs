{-# LANGUAGE DependentTypes, GADTs, LogicalTypes #-}

module LogicalGivenEqualityMatches where

import Data.Type.Equality ((:~:) (Refl))
import LogicalGivenEqualityProvider (reuse)

data IsTrue (b :: Bool) where
  IsTrue :: IsTrue True

data IsFalse (b :: Bool) where
  IsFalse :: IsFalse False

data Payload (b :: Bool) where
  Payload :: forall (b :: Bool). !Int -> !(IsTrue b) -> Payload b

data Pair (a :: Bool) (b :: Bool) where
  Pair :: forall (a :: Bool) (b :: Bool). IsTrue a -> IsFalse b -> Pair a b

small :: foreach (a %L :: Bool) (q :: IsTrue a) -> a :~: True
small a q = case q of IsTrue -> reuse a Refl
{-# INLINE small #-}

-- The proof uses two matched equalities.
chain :: foreach (a %L :: Bool) (b %L :: Bool) (p :: a :~: b) (q :: b :~: True) -> a :~: True
chain a b p q = case p of Refl -> case q of Refl -> reuse a Refl

chained :: foreach (a %L :: Bool) (b %L :: Bool) (p :: IsTrue b) (q :: a :~: b) -> a :~: True
chained a b p q = case p of IsTrue -> case q of Refl -> reuse a Refl
{-# INLINE chained #-}

-- The optimizer can specialise the loop.
loop :: foreach (a %L :: Bool) (p :: Payload a) -> Int -> Int
loop a p i = case p of
  Payload n q -> case q of
    IsTrue -> case reuse a Refl of
      Refl -> if i == 0 then n else 1 + loop a (Payload (n + 1) q) (i - 1)

-- One alternative of this match has evidence for each index.
both :: foreach (a %L :: Bool) (b %L :: Bool) (p :: Pair a b) -> Bool
both a b p = case p of
  Pair IsTrue IsFalse -> case reuse a Refl of
    Refl -> True
