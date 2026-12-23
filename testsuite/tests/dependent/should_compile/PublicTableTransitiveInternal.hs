{-# LANGUAGE DependentTypes #-}
module PublicTableTransitiveInternal (Tag (..), tagBool (..)) where

data Tag = TagFalse | TagTrue

tagBool :: Tag -> Bool
tagBool TagFalse = False
tagBool TagTrue  = True
