{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
module NativePromoteClassSubMismatch where

import NativePromoteClassSubMismatchProvider

data Tag = Tag

instance {-# OVERLAPPING #-} Size Tag where
  size _ = S (S Z)

-- SubSize Tag resolves to the provider's SubSize a instance, whose baked
-- superclass slot uses the OVERLAPPABLE Size a (returning S Z), not this
-- module's OVERLAPPING Size Tag (returning S (S Z)). ClassAppMethod must
-- reject the mismatched superclass dictionary instead of reducing size Tag
-- to S (S Z).
bad :: Int
bad = acceptSub Tag ('a' :> ('b' :> VNil))
