{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, NoListTuplePuns #-}
-- The cross-module form of PromotedConEqBinder.
module PromotedConEqBinderClient where

import Data.Type.Equality ((:~:) (Refl))
import PromotedConEqBinderLib

conRefl :: forall (as :: Args (arity OAll)). Con OAll as :~: Con OAll as
conRefl = Refl

conReflNode :: forall (b :: Tm STy).
               Con OAll (ACons (Under (Here b)) ANil)
                 :~: Con OAll (ACons (Under (Here b)) ANil)
conReflNode = Refl
