{-# LANGUAGE DependentTypes #-}
module OpenTypeEvalO0WithheldFailDef (Nat (..), secret) where

data Nat = Z | S Nat

secret :: Nat
secret = S (S Z)
