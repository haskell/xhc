{-# LANGUAGE DependentTypes #-}

module LogicalEqualityPremisesBasis (Lamp(..), andBool (..), bothOn (..)) where

andBool :: Bool -> Bool -> Bool
andBool True b = b
andBool False _ = False

data Lamp = On | Off

bothOn :: Lamp -> Lamp -> Lamp
bothOn Off _ = Off
bothOn On b = b
