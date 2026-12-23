{-# LANGUAGE DependentTypes, MagicHash #-}

-- Arbitrary Int# arguments to isTrue# or tagToEnum# must remain rejected
-- as non-total, even though pure comparison primop results are accepted.
module TotalityBadTagToEnumFail where

import GHC.Exts (Int#, isTrue#, tagToEnum#)

{-# TOTAL badIsTrue #-}
badIsTrue :: Int# -> Bool
badIsTrue n = isTrue# n

{-# TOTAL badTagToEnum #-}
badTagToEnum :: Int# -> Bool
badTagToEnum n = tagToEnum# n
