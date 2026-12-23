{-# LANGUAGE AllowAmbiguousTypes, DataKinds, PolyKinds, TypeApplications, TypeFamilies #-}
module HomEqRuleHetWanted where

import Data.Kind (Type)
import Data.Proxy (Proxy(..))

type family K a :: Type
type family F (a :: Type) :: K a

g :: forall (k :: Type) (x :: k). Proxy x -> Proxy x
g = id

h :: forall a. Proxy (F a) -> Proxy (F a)
h = id

{-# RULES "het" forall a. forall (x :: Proxy (F a)). g @Type x = h @a x #-}
