module NativeNonPositiveHiddenProvider (NegW (..)) where

import Data.Void (Void)

-- | A newtype whose parameter occurs to the left of an arrow.
newtype NegW a = NegW (a -> Void)
