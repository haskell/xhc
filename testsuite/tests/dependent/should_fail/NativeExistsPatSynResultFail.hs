{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE PatternSynonyms #-}
module NativeExistsPatSynResultFail where

import GHC.Exists (data Pack)

-- Matching an explicit existential pattern synonym against a plain Maybe Int
-- must still be rejected.
pattern PBarEmpty :: exists a | Maybe a
pattern PBarEmpty <- Pack @_ Nothing

badMatch :: Maybe Int -> Bool
badMatch PBarEmpty = True
badMatch _         = False
