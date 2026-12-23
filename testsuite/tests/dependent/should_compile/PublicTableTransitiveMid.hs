{-# LANGUAGE DependentTypes #-}
module PublicTableTransitiveMid (classify (..)) where

import PublicTableTransitiveInternal (Tag (..), tagBool (..))

classify :: Bool -> Bool
classify False = tagBool TagFalse
classify True  = tagBool TagTrue
