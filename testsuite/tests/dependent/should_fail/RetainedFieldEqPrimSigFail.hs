{-# LANGUAGE MagicHash, TypeOperators #-}
-- Source code cannot name the primitive equality (~#). Only the user type
-- of a constructor with an equality context after its retained fields
-- binds it, and GHC prints it as (~).
module RetainedFieldEqPrimSigFail where

import GHC.Exts

f :: (a ~# b) => a -> b
f = undefined
