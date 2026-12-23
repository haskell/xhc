{-# LANGUAGE GADTs, Modifiers, NoDependentTypes, ScopedTypeVariables #-}
module NativeRetainedMatchabilityOrdinary where
import GHC.Matchability (Matchability, U)

forward :: forall (ma :: Matchability). ma ~ U => Int %ma -> Int
forward x = x
