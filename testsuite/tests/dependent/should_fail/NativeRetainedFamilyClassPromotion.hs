{-# LANGUAGE DependentTypes #-}
module NativeRetainedFamilyClassPromotion where

import NativeRetainedFamilyClassProvider

type Bad :: Slot Bool
type Bad = 'Ground True
