{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE PatternSynonyms #-}

-- | Each unfolding below eta-reduces to the worker of 'MkT'. The worker
-- has a linear type, and the declared types are unrestricted. A client
-- that reads these unfoldings must accept them.
-- See Note [Multiplicities in the native unfolding type check]
-- in GHC.IfaceToCore.
module NativeLinearConUnfoldingLib where

data T where
    MkT :: (exists a. [a]) -> T

-- | A pattern synonym builder.
pattern Q :: (exists a. [a]) -> T
pattern Q xs = MkT xs

-- | An ordinary function.
mkT :: (exists a. [a]) -> T
mkT xs = MkT xs
