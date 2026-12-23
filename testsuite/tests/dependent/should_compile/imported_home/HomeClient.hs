{-# LANGUAGE DependentTypes #-}
module HomeClient (flipInvolutive) where

import Data.Type.Equality ((:~:) (..))
import HomeProvider (flipB (..))

flipInvolutive :: foreach (b :: Bool) -> flipB (flipB b) :~: b
flipInvolutive False = Refl
flipInvolutive True = Refl
