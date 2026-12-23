{-# LANGUAGE DependentTypes #-}
module NativeNewtypeRetainedFieldIfaceProv (Nat (..), Wrap (..), Box (..), mk) where

import Data.Proxy (Proxy (Proxy))

data Nat = Zero | Succ Nat

newtype Wrap = MkWrap Nat

data Box where
  MkBox :: foreach (x :: Wrap) -> Proxy x -> Box

mk :: Box
mk = MkBox (MkWrap Zero) Proxy
