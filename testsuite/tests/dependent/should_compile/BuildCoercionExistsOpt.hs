{-# LANGUAGE DependentTypes, GADTs, ImpredicativeTypes, PolyKinds, RankNTypes, ScopedTypeVariables, TypeApplications, TypeOperators #-}
-- Regression test: buildCoercion must handle ExistsTy so coercion
-- optimisation (opt_trans_rule_app) does not panic with buildKindCoercion.
module BuildCoercionExistsOpt where

import Data.Kind (Type)

cast1 :: forall (f :: Type -> Type) g. (f ~ g) => f (exists a. a) -> g (exists a. a)
cast1 x = x
{-# INLINE cast1 #-}

cast2 :: forall (g :: Type -> Type) h. (g ~ h) => g (exists a. a) -> h (exists a. a)
cast2 x = x
{-# INLINE cast2 #-}

boom :: forall (f :: Type -> Type) g h. (f ~ g, g ~ h)
     => f (exists a. a) -> h (exists a. a)
boom x = cast2 @g @h (cast1 @f @g x)
