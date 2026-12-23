{-# LANGUAGE DependentTypes, DataKinds #-}
-- Representational coercion cannot construct a retained argument or forge
-- a nominal index equality for a newtype domain.
module NativeNewtypeCoerceFail where

import Data.Coerce (coerce)
import Data.Proxy (Proxy (..))
import Data.Type.Equality ((:~:) (..))

data Nat = Zero | Succ Nat
newtype Wrap = MkWrap Nat
newtype Wrap2 = MkWrap2 Nat

f :: foreach (w :: Wrap) -> Proxy w -> Int
f _ _ = 1

badArg :: foreach (n :: Nat) -> Int
badArg n = f (coerce n) Proxy

badCross :: foreach (w :: Wrap2) -> Int
badCross w = f (coerce w) Proxy

badEq :: foreach (n :: Nat) -> Int
badEq n =
  let w :: Wrap
      w = coerce n
      p :: w :~: 'MkWrap n
      p = Refl
  in case p of Refl -> 1
