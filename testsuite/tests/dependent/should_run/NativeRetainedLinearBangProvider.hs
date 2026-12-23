{-# LANGUAGE DependentTypes, LinearTypes #-}
module NativeRetainedLinearBangProvider where

import Data.Kind (Type)
import Data.Type.Equality ((:~:)(Refl))

data Nat = Zero | Succ Nat
data Scope = Bounds Nat Nat
data Choice = A | B

type Wrapped :: Scope -> Type
data Wrapped scope where
  Wrap :: Choice -> Wrapped (Bounds d n)
  OnlyZero :: Wrapped (Bounds Zero n)
  Other :: Wrapped (Bounds d n)

type Fork :: Scope -> Type
data Fork scope where
  LeftChoice :: Choice -> Fork (Bounds d n)
  RightChoice :: Choice -> Fork (Bounds d n)
  Neither :: Fork (Bounds d n)
  OnlyZeroFork :: Fork (Bounds Zero n)

consume :: foreach (b %1 :: Bool) -> (Bool, b :~: b)
consume b = (b, Refl)
