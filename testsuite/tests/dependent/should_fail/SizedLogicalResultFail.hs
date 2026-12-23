{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE LogicalTypes #-}
{-# LANGUAGE SizedTypes #-}
module SizedLogicalResultFail where

import GHC.Size (ExtSize, Size)

badSizeResult :: Bool %L -> Size
badSizeResult = badSizeResult

badExtSizeResult :: Bool %L -> ExtSize
badExtSizeResult = badExtSizeResult
