{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE PatternSynonyms #-}
module NativeExistsPatSynPackInvertFail where

import GHC.Exists (data Pack)

-- A Pack pattern with a wildcard witness is not invertible as an implicitly
-- bidirectional pattern synonym.
pattern BadPack :: exists a | Maybe a
pattern BadPack = Pack _ Nothing
