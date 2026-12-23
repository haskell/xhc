{-# LANGUAGE DependentTypes #-}
-- No -Wimplicit-function-quantification: these variables have the result
-- kind Type, Constraint or a kind variable, or an explicit forall binds them.
-- See Note [Implicitly quantified functions] in GHC.Tc.Gen.HsType.
module NativeImplicitFunctionNone where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))

data N = Z | S N

data P (n :: N) where
  MkP :: P n

-- A higher-kinded variable.
mapIt :: Functor m => (a -> b) -> m a -> m b
mapIt = fmap

-- A motive of kind N -> Type.
base :: p Z -> p Z
base x = x

-- A variable with a kind variable as its result kind.
cong :: x :~: y -> f x :~: f y
cong Refl = Refl

-- A variable that stands for a function, but that the signature does not
-- apply.
data Renamed (r :: N -> N) = Renamed

keep :: Renamed r -> Renamed r
keep x = x

-- An explicit forall.
claim :: forall (double :: N -> N). P (double Z) -> P (double Z)
claim p = p
