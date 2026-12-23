{-# LANGUAGE DependentTypes #-}
module TypeLambdaInferredWrongArgument where

import Data.Kind (Type)
import Data.Type.Equality ((:~:)(Refl))

data Box (x :: k)

wrong :: (\(k :: Type) (x :: k) -> Box x) Bool Int :~: Box 'True
wrong = Refl
