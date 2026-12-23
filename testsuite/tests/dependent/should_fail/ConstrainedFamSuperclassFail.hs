{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, FlexibleInstances, MultiParamTypeClasses, TypeFamilies, TypeOperators #-}
-- Regression test: class superclasses must not allow constrained type families
-- to reduce without their required domain constraint.
module ConstrainedFamSuperclassFail where

import Data.Kind (Type)

class Impossible a

type F :: Impossible a => a -> Type
type family F a where
  F a = Int

class (F a ~ b) => Sneak a b where
  sneak :: b -> Int

instance Sneak a Int where
  sneak x = x

test1 :: Int
test1 = sneak @() 42
