{-# LANGUAGE DependentTypes #-}
module EvalPluginZappedInput where

import Data.Type.Equality ((:~:)(Refl))
import EvalPluginFamilies

-- Reducing ArgKind 'True inserts a cast on the second argument.
-- The identity rule returns that argument with the same cast.
proof :: DependentIdentity 'True 'True :~: 'True
proof = Refl
