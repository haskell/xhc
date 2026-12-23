{-# LANGUAGE DependentTypes #-}
module AllCaller (allForward (..), dropFromResult (..)) where

import AllCallee (Ix, Out, Tag, produceAll (..), tag (..))

allForward :: foreach (b :: Bool) -> foreach (v :: Ix b) -> Out b v
allForward b v = produceAll @b v v

-- v stays a runtime argument. Its type is indexed by b, but its identity
-- does not appear in the result kind.
dropFromResult :: foreach (b :: Bool) -> foreach (v :: Ix b) -> Tag b
dropFromResult b v = tag @b v
