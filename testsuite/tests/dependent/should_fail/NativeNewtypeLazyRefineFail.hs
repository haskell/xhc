{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LinearTypes #-}

-- Unbanged newtype patterns stay lazy and do not refine retained indices.
-- Linear banged newtype matches and cyclic newtype matches are also rejected.
module NativeNewtypeLazyRefineFail where

import Data.Proxy (Proxy (..))

data Nat = Zero | Succ Nat

toInt :: Nat -> Int
toInt Zero = 0
toInt (Succ n) = 1 + toInt n

newtype Wrap = MkWrap Nat
newtype Loop = MkLoop Loop

useWrap :: foreach (n :: Nat) -> Proxy ('MkWrap n) -> Int
useWrap n Proxy = toInt n

useLoop :: foreach (l :: Loop) -> Proxy ('MkLoop l) -> Int
useLoop _ Proxy = 1

badLazyEq :: foreach (w :: Wrap) -> Proxy w -> Int
badLazyEq (MkWrap n) p = useWrap n p

badLazyCase :: foreach (w :: Wrap) -> Proxy w -> Int
badLazyCase w p = case w of
  MkWrap n -> useWrap n p

badTilde :: foreach (w :: Wrap) -> Proxy w -> Int
badTilde ~(MkWrap n) p = useWrap n p

badLinearBang :: foreach (w %1 :: Wrap) -> Proxy w -> Int
badLinearBang !(MkWrap n) p = useWrap n p

badCyclicBang :: foreach (l :: Loop) -> Proxy l -> Int
badCyclicBang !(MkLoop x) p = useLoop x p
