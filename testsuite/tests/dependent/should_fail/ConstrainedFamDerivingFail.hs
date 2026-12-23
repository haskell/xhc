{-# LANGUAGE DependentTypes, StandaloneDeriving, TypeFamilies, TypeOperators, UndecidableInstances #-}
-- Regression test: standalone deriving instances must check constrained type
-- family domains in their context.
module ConstrainedFamDerivingFail where

import Data.Kind (Type)

class Impossible a

type F :: Impossible a => a -> Type
type family F a where
  F a = Int

newtype Wrap a = Wrap Int

deriving instance (F a ~ Int) => Eq (Wrap a)
