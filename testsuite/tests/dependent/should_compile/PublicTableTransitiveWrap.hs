{-# LANGUAGE DependentTypes #-}
module PublicTableTransitiveWrap (wrap (..), wrapViaLocal (..)) where

import PublicTableTransitiveMid (classify (..))

-- Does not import PublicTableTransitiveInternal or Tag.
wrap :: Bool -> Bool
wrap b = classify b

localStep :: Bool -> Bool
localStep b = classify b

wrapViaLocal :: Bool -> Bool
wrapViaLocal b = localStep b
