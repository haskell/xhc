{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE RecordWildCards #-}
-- Regression test: strict/unpacked dependent record cases must not fall
-- through to tcIndexedCaseMatches on wildcard/nested/RecordWildCards matches,
-- and SimpleOpt/PMC must treat strict retained record Ids consistently.
module StrictRetainedRecordCaseFallback where

import Data.Kind (Type)
import Data.Proxy (Proxy (..))

data Nat = Z | S Nat

data Vec :: Nat -> Type -> Type where
  VNil :: Vec Z a
  (:>) :: a -> Vec n a -> Vec (S n) a
infixr 5 :>

vlen :: Vec n a -> Int
vlen VNil      = 0
vlen (_ :> xs) = 1 + vlen xs

data Box = MkBox
  { blen   :: Nat
  , bvec   :: Vec blen Char
  , bcount :: {-# UNPACK #-} !Int
  }

depUse :: foreach (b :: Box) -> Proxy b
depUse _ = Proxy
{-# NOINLINE depUse #-}

-- Wildcard case fallback on a strict retained record.
wildCase :: foreach (b :: Box) -> Int
wildCase b = case b of
  _ -> case depUse b of Proxy -> 1

-- Nested constructor match fallback on a strict retained record.
nestedCase :: foreach (b :: Box) -> Int
nestedCase b = case b of
  MkBox Z _ c     -> case depUse b of Proxy -> c
  MkBox (S _) v c -> case depUse b of Proxy -> vlen v + c

-- RecordWildCards match fallback on a strict retained record.
wildCardsCase :: foreach (b :: Box) -> Int
wildCardsCase b = case b of
  MkBox {..} -> case depUse b of Proxy -> vlen bvec + bcount

-- Trivial variable copy of a strict retained record (SimpleOpt/PMC).
copyBox :: foreach (b :: Box) -> Vec (blen b) Char -> Int
copyBox b w =
  let b2 = b
  in case b2 of
       MkBox _ v c -> vlen v + vlen w + c
