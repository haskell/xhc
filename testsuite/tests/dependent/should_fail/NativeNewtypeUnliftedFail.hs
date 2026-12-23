{-# LANGUAGE DependentTypes, UnliftedNewtypes, MagicHash #-}
-- An unlifted newtype is not a valid retained binder domain.
module NativeNewtypeUnliftedFail where

import GHC.Exts (Int#)

newtype U = MkU Int#

f :: foreach (u :: U) -> Int
f _ = 1
