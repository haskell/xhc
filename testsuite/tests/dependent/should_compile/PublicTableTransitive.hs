{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, TypeFamilies, UndecidableInstances #-}
module PublicTableTransitive where

import Data.Type.Equality ((:~:) (Refl))
import PublicTableTransitiveMid (classify (..))
import PublicTableTransitiveWrap (wrap (..), wrapViaLocal (..))

type family WrapF (b :: Bool) :: Bool
type instance WrapF b = wrap b

type family WrapLocalF (b :: Bool) :: Bool
type instance WrapLocalF b = wrapViaLocal b

openWrap :: forall (b :: Bool). WrapF b :~: classify b
openWrap = Refl

openLocal :: forall (b :: Bool). WrapLocalF b :~: classify b
openLocal = Refl

closedWrap :: WrapF True :~: True
closedWrap = Refl
