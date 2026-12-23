{-# LANGUAGE DependentTypes, FlexibleContexts, RequiredTypeArguments, RoleAnnotations #-}
module Main where

import Data.Type.Equality ((:~:)(Refl))
import NativePromotedClassHeaderProvider

groundLabel :: pick @Label @Key On :~: True
groundLabel = Refl

groundOther :: pick @Other @Key On :~: False
groundOther = Refl

requiredFirstLabel :: requiredFirst Label @Key On :~: True
requiredFirstLabel = Refl

requiredFirstOther :: requiredFirst Other On :~: False
requiredFirstOther = Refl

requiredLastLabel :: requiredLast @Key Label On :~: True
requiredLastLabel = Refl

type role Tagged nominal
data Tagged (b :: Bool) = Tagged Bool

tag :: foreach (b :: Bool) -> Tagged b
tag b = Tagged @b b

fromGiven :: forall a. Pick a Label => foreach (x :: a) -> Tagged (pick @Label @a x)
fromGiven x = tag (pick @Label @a x)

fromInferredGiven :: forall a. Pick a Label => foreach (x :: a) -> Tagged (pick x)
fromInferredGiven x = tag (pick x)

main :: IO ()
main = case (groundLabel, groundOther, requiredFirstLabel, requiredFirstOther, requiredLastLabel) of
  (Refl, Refl, Refl, Refl, Refl) ->
    case (fromGiven On, fromInferredGiven Off) of
      (Tagged lhs, Tagged rhs) -> print (lhs, rhs)
