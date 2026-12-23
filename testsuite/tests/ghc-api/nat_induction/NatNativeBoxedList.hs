{-# LANGUAGE DependentTypes, LogicalTypes #-}
module NatNativeBoxedList (appendRight) where

import Data.Type.Equality ((:~:)(Refl))
import GHC.TerminationMode (L, reflectEq)
import NativeNatSchema (AppendBits)

retainedAppendRight :: foreach (xs %L :: [Bool]) -> AppendBits xs '[] :~: xs
retainedAppendRight [] = Refl
retainedAppendRight (_ : rest) =
  case retainedAppendRight rest of Refl -> Refl

appendRight :: forall (xs %L :: [Bool]). AppendBits xs '[] :~: xs
appendRight = reflectEq (retainedAppendRight xs) Refl
