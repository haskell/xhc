{-# LANGUAGE DependentTypes #-}
module TotalityClassPositivityModFailClass where

import Data.Kind (Constraint, Type)
import Data.Type.Equality ((:~:))

type Falso = Int :~: Bool

data T (c :: Type -> Constraint) r = C (forall a. c a => a -> r)

class Into a where into :: a -> T Into Falso

class K a where k :: a -> S
data S = D (forall a. K a => a -> Falso)
