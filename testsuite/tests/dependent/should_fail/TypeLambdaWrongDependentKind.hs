{-# LANGUAGE DependentTypes, EmptyDataDecls, StandaloneKindSignatures #-}
module TypeLambdaWrongDependentKind where

import Data.Kind (Type)
import GHC.Matchability (U)

data Box (x :: k)

type Wrong :: forall (k :: Type) -> @U k %U -> Type
type Wrong = \(k :: Type) (x :: Bool) -> Box x
