{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LinearTypes #-}
{-# LANGUAGE TypeOperators #-}
module NestedConRetainedArg where

import Data.Kind (Type)
import Data.Type.Equality ((:~:)(..))

data Nat = Zero | Succ Nat

data LE (m :: Nat) (n :: Nat) where
  LEZero :: LE Zero n
  LESucc :: LE m n -> LE (Succ m) (Succ n)

data PreorderMor (r :: obj -> obj -> Type) (a :: obj) (b :: obj) where
  PreId   :: PreorderMor r a a
  PreStep :: r a b -> PreorderMor r a b

data NatLECat (m :: Nat) (n :: Nat) where
  MkNatLECat :: foreach (m :: Nat) -> foreach (n :: Nat) -> PreorderMor LE m n -> NatLECat m n

data Box (a :: Type) where
  MkBox :: a -> Box a

data BoxG (a :: Type) where
  MkBoxG :: Maybe (Maybe (Maybe Int)) -> BoxG Int

data Inspect (lhs :: b) where
  Reveal :: foreach (y :: b) -> (lhs :~: y) -> Inspect lhs

-- | Direct nested constructor inside a retained constructor argument.
nestedPreStep ::
  foreach (k :: Nat) ->
  foreach (m :: Nat) ->
  foreach (r :: LE k m) ->
  Inspect (MkNatLECat k m (PreStep r))
nestedPreStep kv mv r = Reveal (MkNatLECat kv mv (PreStep r)) Refl

-- | Doubly nested constructor inside a retained constructor argument.
nestedSuccPreStep ::
  foreach (k :: Nat) ->
  foreach (m :: Nat) ->
  foreach (r :: LE k m) ->
  Inspect (MkNatLECat (Succ k) (Succ m) (PreStep (LESucc r)))
nestedSuccPreStep kv mv r = Reveal (MkNatLECat (Succ kv) (Succ mv) (PreStep (LESucc r))) Refl

-- | Retained constructor wrapped inside an ordinary GADT constructor.
boxedNestedPreStep ::
  foreach (k :: Nat) ->
  foreach (m :: Nat) ->
  foreach (r :: LE k m) ->
  Inspect (MkBox (MkNatLECat k m (PreStep r)))
boxedNestedPreStep kv mv r = Reveal (MkBox (MkNatLECat kv mv (PreStep r))) Refl

-- | Ordinary GADT constructor with deeply nested constructor payload.
nestedOrdinaryGadt ::
  foreach (x :: Int) ->
  Inspect (MkBoxG (Just (Just (Just x))))
nestedOrdinaryGadt x = Reveal (MkBoxG (Just (Just (Just x)))) Refl

data One = OneValue
data Outer = WrapOne One

-- The one row refines the equality proof and consumes it once.
nestedBeforeLinear :: foreach (index :: Outer) -> (index :~: WrapOne OneValue) %1 -> Int
nestedBeforeLinear (WrapOne OneValue) Refl = 7
