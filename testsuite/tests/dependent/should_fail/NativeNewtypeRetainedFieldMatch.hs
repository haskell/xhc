{-# LANGUAGE DependentTypes #-}

-- An unbanged newtype pattern on a retained field stays lazy and does not
-- refine the field index to 'MkWrap n.
module NativeNewtypeRetainedFieldMatch where

import Data.Proxy (Proxy (Proxy))

data Nat = Zero | Succ Nat

newtype Wrap = MkWrap Nat

data Box where
  MkBox :: foreach (w :: Wrap) -> Proxy w -> Box

toInt :: Nat -> Int
toInt Zero = 0
toInt (Succ k) = 1 + toInt k

useP :: foreach (n :: Nat) -> Proxy ('MkWrap n) -> Int
useP n _ = toInt n

f :: Box -> Int
f (MkBox (MkWrap n) p) = useP n p
