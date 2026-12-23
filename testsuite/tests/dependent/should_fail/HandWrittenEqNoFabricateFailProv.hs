{-# LANGUAGE DataKinds, DependentTypes #-}
module HandWrittenEqNoFabricateFailProv (Unit (..)) where

data Unit = MkUnit

-- Hand-written Eq returns False at runtime; compiler must not fabricate True.
instance Eq Unit where
  _ == _ = (0 :: Int) == (1 :: Int)
