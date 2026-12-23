{-# LANGUAGE DataKinds, DependentTypes, ExplicitNamespaces, ListTuplePuns, TypeOperators #-}
module NativeLargeElimMutualCycle where
import Data.Kind (Type)
import Data.Type.Equality ((:~:)(Refl))
data Val = Bot | Arr Val Val
f :: Val -> Type
f Bot       = type ()
f (Arr a b) = type (g (Arr a b))
g :: Val -> Type
g Bot       = type ()
g (Arr a b) = type (f (Arr a b))
bad :: f 'Bot :~: ()
bad = Refl
