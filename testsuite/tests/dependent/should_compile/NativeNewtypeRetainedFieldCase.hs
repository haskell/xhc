{-# LANGUAGE DependentTypes #-}

-- A retained constructor field can have a lifted newtype domain, and a
-- non-refining match through the newtype compiles cleanly.
module NativeNewtypeRetainedFieldCase where

import Data.Proxy (Proxy (Proxy))

data Nat = Zero | Succ Nat

newtype Wrap = MkWrap Nat

data Box where
  MkBox :: foreach (w :: Wrap) -> Proxy w -> Box

f :: Box -> Bool
f (MkBox (MkWrap (Succ _)) _) = True
f _ = False
