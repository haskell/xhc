{-# LANGUAGE DependentTypes #-}
module NestedProof where

import NestedCaller (computed (..), known (..), ordered (..), soleDirect (..), soleComputed (..),
                     soleGhostDirect (..), soleGhostComputed (..))
import Data.Type.Equality ((:~:) (Refl))
import NestedProvider (Ix, flipBit (..), invert (..), pickIndexed (..), pickPhantom (..),
                       produce (..), producePair (..), seed (..))

knownProof :: foreach (b :: Bool) -> foreach (x :: Ix b) -> known b x :~: produce @b (seed @b x)
knownProof _ _ = Refl

computedProof :: foreach (b :: Bool) -> foreach (x :: Ix b) -> computed b x :~: produce @b (seed @b (invert @b x))
computedProof _ _ = Refl

orderProof :: foreach (b :: Bool) -> foreach (x :: Ix b) -> foreach (y :: Ix b)
           -> ordered b x y :~: producePair @b (seed @b x) (seed @b y)
orderProof _ _ _ = Refl

soleDirectProof :: foreach (b :: Bool) -> soleDirect b :~: pickIndexed b b
soleDirectProof _ = Refl

soleComputedProof :: foreach (b :: Bool) -> soleComputed b :~: pickIndexed b (flipBit b)
soleComputedProof _ = Refl

soleGhostDirectProof :: foreach (b :: Bool) -> soleGhostDirect b :~: pickPhantom b b
soleGhostDirectProof _ = Refl

soleGhostComputedProof :: foreach (b :: Bool) -> soleGhostComputed b :~: pickPhantom b (flipBit b)
soleGhostComputedProof _ = Refl

closedSoleProof :: soleComputed False :~: pickIndexed False True
closedSoleProof = Refl

closedGhostProof :: soleGhostComputed True :~: pickPhantom True False
closedGhostProof = Refl
