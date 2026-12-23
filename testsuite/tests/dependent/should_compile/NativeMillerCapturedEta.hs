{-# LANGUAGE GHC2024, AllowAmbiguousTypes, DependentTypes, Modifiers #-}
{-# LANGUAGE UndecidableInstances #-}
module NativeMillerCapturedEta where

import Data.Kind (Type)
import Data.Type.Equality ((:~:)(Refl))
import GHC.Matchability (U)

data Slot (b :: Bool) = Slot

data Callback (f :: Bool %U -> Type) where
  Callback :: (forall b. Slot b -> f b) -> Callback f

apply :: forall (f :: Bool %U -> Type).
         Callback (\b -> f b) -> Bool
apply (Callback k) = k (Slot @'True) `seq` True

type Both = \(b :: Bool) -> (Slot b, Slot b)

inferred :: Callback Both -> Bool
inferred callback = apply callback

explicit :: Callback Both -> Bool
explicit callback = apply @(\(b :: Bool) -> (Slot b, Slot b)) callback

eta :: forall (f :: Bool %U -> Type). (\b -> f b) :~: f
{-# INLINE eta #-}
eta = Refl

data BinaryCallback (f :: Bool %U -> Bool %U -> Type) where
  BinaryCallback :: (forall a b. Slot a -> Slot b -> f a b) -> BinaryCallback f

applyBinary :: forall (f :: Bool %U -> Bool %U -> Type).
               BinaryCallback (\a b -> f a b) -> Bool
applyBinary (BinaryCallback k) = k (Slot @'True) (Slot @'False) `seq` True

type Ordered = \(a :: Bool) (b :: Bool) -> (Slot a, Slot b)

inferredBinary :: BinaryCallback Ordered -> Bool
inferredBinary callback = applyBinary callback

explicitBinary :: BinaryCallback Ordered -> Bool
explicitBinary callback = applyBinary @Ordered callback

etaBinary :: forall (f :: Bool %U -> Bool %U -> Type). (\a b -> f a b) :~: f
{-# INLINE etaBinary #-}
etaBinary = Refl
