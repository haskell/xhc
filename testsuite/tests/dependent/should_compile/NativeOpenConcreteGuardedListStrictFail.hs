{-# LANGUAGE DependentTypes, ListTuplePuns, Modifiers #-}
module NativeOpenConcreteGuardedListStrictFail where

import GHC.Matchability (U)
import NativeOpenConcreteGuardedListStrictLib (dropBool)

type DropBool :: (Bool %U -> Bool) %U -> [Bool] %U -> [Bool]
type DropBool p xs = dropBool p xs
