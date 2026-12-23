{-# LANGUAGE DependentTypes, AllowAmbiguousTypes #-}
-- EtaForgetA and EtaForgetB each make their own eta families for S and
-- P Z. The eta families are type lambda roots, so this module can prove
-- the types equal.
module EtaForgetCrossModule where

import Data.Type.Equality ((:~:) (..))
import EtaForgetBase
import EtaForgetA
import EtaForgetB

sameNode :: NA :~: NB
sameNode = Refl

sameK :: forall (b :: Bool). KA b :~: KB b
sameK = Refl

sameP :: forall (b :: Bool). PA b :~: PB b
sameP = Refl

sameLocal :: forall (b :: Bool). KA b :~: k S b
sameLocal = Refl

reduceNode :: applyF NA :~: S Z
reduceNode = Refl

reduceK :: KA True :~: S Z
reduceK = Refl

reduceP :: PB True :~: P Z Z
reduceP = Refl
