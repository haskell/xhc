-- The result of substituting an earlier type argument occurs in the next binder's kind.
{-# LANGUAGE DataKinds, DependentTypes, EmptyDataDecls #-}
module NativeAppliedLambdaBinderKind where

import Data.Kind (Type)
import Data.Type.Equality ((:~:)(Refl))
import GHC.TypeNats (Nat)

data Mark (x :: k) (size :: Nat)

type Later (b :: Bool) =
  (\(k :: Type) (x :: k) (n :: Nat) -> Mark x (n + 1)) Bool b (2 :: Nat)

type Unused =
  (\(k :: Type) (x :: k) (n :: Nat) -> Mark True (n + 1)) Bool False (2 :: Nat)

later :: Later b :~: Mark b 3
later = Refl

unused :: Unused :~: Mark True 3
unused = Refl
