{-# LANGUAGE GHC2024, AllowAmbiguousTypes, DependentTypes, Modifiers #-}
{-# LANGUAGE UndecidableInstances #-}
module NativeMillerInvalidPatterns where

import Data.Kind (Type)
import Data.Type.Equality ((:~:)(Refl))
import GHC.Matchability (U)

data Slot (b :: Bool) = Slot

recursive :: forall (f :: Bool %U -> Type).
             (forall b. Slot b -> f b -> (f b, f b)) -> ()
recursive _ = ()

pairList :: forall a b. Slot b -> a -> (a, [a])
pairList _ x = (x, [x])

badOccurs :: ()
badOccurs = recursive pairList

repeated :: forall (f :: Bool %U -> Bool %U -> Type).
            (forall b. Slot b -> f b b) -> ()
repeated _ = ()

badRepeated :: (forall b. Slot b -> (Slot b, Slot b)) -> ()
badRepeated callback = repeated callback

badEta :: forall (f :: Bool %U -> Type). (\(_b :: Bool) -> f 'True) :~: f
badEta = Refl
