{-# LANGUAGE DependentTypes #-}
module NativeLocalWildcardTypeSynonymFail where

-- The RHS of a wildcard local synonym is still kind-checked.
badKind :: Int
badKind = let type _ = Maybe Int Bool in 42
