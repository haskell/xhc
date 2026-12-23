{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE PatternSynonyms #-}

module NativePatSynSourceExistFail where

import Data.Type.Equality ((:~:)(..))
import NativePatSynSourceLib

gEx :: Ex -> Nat
gEx (PatEx _) = Z

badEx :: gEx (MkEx True) :~: Z
badEx = Refl
