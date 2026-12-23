{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE BangPatterns #-}

-- An acyclic lifted newtype field inside a structural data domain supports
-- constructed retained arguments and strict pattern refinement.
module Main where

import Data.Proxy (Proxy (..))

data Nat = Zero | Succ Nat

toInt :: Nat -> Int
toInt Zero = 0
toInt (Succ n) = 1 + toInt n

newtype Wrap = MkWrap Nat

data Pair = MkPair Wrap Nat

data Box where
  MkBox :: foreach (p :: Pair) -> Proxy p -> Box

useZero :: foreach (m :: Nat) -> Proxy ('MkPair ('MkWrap 'Zero) m) -> Int
useZero m Proxy = 10 + toInt m

useSucc :: foreach (k :: Nat) -> foreach (m :: Nat) -> Proxy ('MkPair ('MkWrap ('Succ k)) m) -> Int
useSucc k m Proxy = 20 + toInt k * 10 + toInt m

useBang :: foreach (n :: Nat) -> foreach (m :: Nat) -> Proxy ('MkPair ('MkWrap n) m) -> Int
useBang n m Proxy = 30 + toInt n * 10 + toInt m

f :: foreach (p :: Pair) -> Proxy p -> Int
f _ _ = 0

g :: Box -> Int
g (MkBox (MkPair (MkWrap (Succ k)) m) px) = useSucc k m px
g (MkBox (MkPair (MkWrap Zero) m) px) = useZero m px

h :: foreach (p :: Pair) -> Proxy p -> Int
h (MkPair (MkWrap Zero) m) px = useZero m px
h (MkPair (MkWrap (Succ k)) m) px = useSucc k m px

hBang :: foreach (p :: Pair) -> Proxy p -> Int
hBang (MkPair !(MkWrap n) m) px = useBang n m px

constructed :: Int
constructed = f (MkPair (MkWrap (Succ Zero)) Zero) Proxy

main :: IO ()
main = do
  let p0 = MkPair (MkWrap Zero) (Succ Zero)
      p1 = MkPair (MkWrap (Succ Zero)) (Succ (Succ Zero))
  print constructed
  print (g (MkBox p0 Proxy))
  print (g (MkBox p1 Proxy))
  print (h p0 Proxy)
  print (h p1 Proxy)
  print (hBang p1 Proxy)
