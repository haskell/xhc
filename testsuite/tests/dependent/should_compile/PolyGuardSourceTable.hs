{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE TypeOperators #-}

module PolyGuardSourceTable where

import Data.Type.Equality ((:~:) (..))
import PolyGuardSourceTableLib

closedKeep :: keepParamList '[K1, K2] '[R1, R2] '[True, False] :~: '[True]
closedKeep = Refl

openKeep :: forall a (x :: a) (y :: a). keepParamList '[K1, K2] '[R1, R2] '[x, y] :~: '[x]
openKeep = Refl

openExtra ::
  forall a b (u :: a) (v :: a) (x :: b) (y :: b).
  dropWithExtra '[u, v] '[K1, K2] '[R1, R2] '[x, y] :~: '[x]
openExtra = Refl
