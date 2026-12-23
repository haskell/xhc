{-# LANGUAGE DependentTypes #-}
-- | An abstract refinement fit with a dependent composition. Its result type
-- applies the peeled binder f, as in c (f x).
module DepComposeAbstractHoleFit where

import Prelude hiding ((.))
import Data.Kind (Type)
import Data.Type.Equality ((:~:))
import GHC.Matchability (Matchability)

infixr 9 .

(.) ::
    forall {a} {b} {m :: Matchability} (c :: b %m -> Type).
    (foreach (y :: b) -> c y) ->
    foreach (f :: a -> b) ->
    foreach (x :: a) ->
    c (f x)
(g . f) x = g (f x)

p :: foreach (to :: Bool -> Bool) -> foreach (from :: Bool -> Bool) -> foreach (x :: Bool) -> from (to x) :~: x
p to from = _
