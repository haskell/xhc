{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE PatternSynonyms #-}

module NativePatSynSourceWithheldFail where

import Data.Type.Equality ((:~:)(..))
import NativePatSynSourceLib

gDiv :: Nat -> Nat
gDiv BadView = Z
gDiv n       = n

badDivClosed :: gDiv Z :~: Z
badDivClosed = Refl

badWithheld :: fWithheld Z :~: Z
badWithheld = Refl
