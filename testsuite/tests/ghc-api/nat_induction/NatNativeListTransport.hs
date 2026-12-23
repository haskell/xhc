{-# LANGUAGE DataKinds, DependentTypes, LogicalTypes, GADTs, TypeOperators #-}
module NatNativeListTransport (transport) where

import Data.Kind (Type)
import Data.Type.Equality ((:~:)(Refl))
import GHC.TerminationMode (L, reflectEq)
import NativeNatSchema (AppendBits)

rightIdentity :: foreach (xs %L :: [Bool]) -> AppendBits xs '[] :~: xs
rightIdentity [] = Refl
rightIdentity (bit : tail) = case rightIdentity tail of Refl -> Refl

transport :: forall (xs %L :: [Bool]) (p :: [Bool] -> Type). p (AppendBits xs '[]) -> p xs
transport payload = reflectEq (rightIdentity xs) payload
