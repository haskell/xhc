-- The argument still has to match its substituted kind when the body ignores it.
{-# LANGUAGE DataKinds, DependentTypes #-}
module NativeAppliedLambdaUnusedKind where

import Data.Kind (Type)
import Data.Proxy (Proxy)
import GHC.TypeNats (Nat)

type Bad =
  (\(k :: Type) (x :: k) (n :: Nat) -> Proxy (n + 1)) Bool Char (2 :: Nat)
