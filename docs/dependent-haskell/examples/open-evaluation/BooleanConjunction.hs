{-# LANGUAGE DependentTypes #-}

module BooleanConjunction (andBool (..)) where

-- | Export the equations for conjunction at term and type level.
andBool :: Bool -> Bool -> Bool
andBool True b = b
andBool False _ = False
