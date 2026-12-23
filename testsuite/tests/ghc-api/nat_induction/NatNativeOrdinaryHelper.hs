{-# LANGUAGE DependentTypes, LogicalTypes #-}
module Sample.OrdinaryHelper (transport, helper) where

import Data.Type.Equality ((:~:)(Refl))
import GHC.TerminationMode (L, reflectEq)
import Sample.Rows (Join, Length(..), Row)

rightIdentity :: foreach (n %L :: Length) -> Join n 'Start :~: n
rightIdentity Start = Refl
rightIdentity (Next k) = case rightIdentity k of Refl -> Refl

transport :: forall (n %L :: Length) a. Row (Join n 'Start) a -> Row n a
transport xs = reflectEq (rightIdentity n) xs

helper :: Bool -> Int
helper force = if force then error "forced ordinary helper" else 23
