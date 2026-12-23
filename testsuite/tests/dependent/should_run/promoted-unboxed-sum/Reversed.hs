{-# LANGUAGE DependentTypes #-}
module Reversed where

import Client (IsLeft, IsLeftData, IsLeftNewtype)
import Data.Type.Equality ((:~:)(Refl))
import Provider (RightData, RightNewtype, RightTrue)

right :: IsLeft RightTrue :~: True
right = Refl

rightData :: IsLeftData RightData :~: True
rightData = Refl

rightNewtype :: IsLeftNewtype RightNewtype :~: True
rightNewtype = Refl
