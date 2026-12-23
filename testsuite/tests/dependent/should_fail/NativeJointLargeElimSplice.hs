{-# LANGUAGE DependentTypes, TemplateHaskell, GADTs #-}
module NativeJointLargeElimSplice where

data Tag = MkTag
data Nat = Zero | Succ Nat
data Index (n :: Nat) where
  One :: Index (Succ Zero)

data R = R (Index (measure MkTag))
result :: R
result = R One

$(pure [])

measure :: Tag -> Nat
measure MkTag = Succ Zero
