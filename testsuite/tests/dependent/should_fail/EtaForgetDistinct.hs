{-# LANGUAGE DependentTypes, AllowAmbiguousTypes #-}
-- Eta families with different equations, or with different arguments,
-- stay different across modules.
module EtaForgetDistinct where

import Data.Type.Equality ((:~:) (..))
import EtaForgetBase
import EtaForgetA

headDiffers :: forall (b :: Bool). KA b :~: k T b
headDiffers = Refl

argDiffers :: forall (b :: Bool). PA b :~: k (P (S Z)) b
argDiffers = Refl

nodeDiffers :: NA :~: FNode T (FLeaf @Z)
nodeDiffers = Refl
