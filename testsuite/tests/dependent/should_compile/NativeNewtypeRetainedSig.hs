{-# LANGUAGE DependentTypes #-}

-- A signature can have a lifted newtype foreach domain.
module NativeNewtypeRetainedSig where

import Data.Proxy (Proxy (Proxy))

data Nat = Zero | Succ Nat

newtype Wrap = MkWrap Nat

f :: foreach (w :: Wrap) -> Proxy w -> Int
f _ _ = 1
