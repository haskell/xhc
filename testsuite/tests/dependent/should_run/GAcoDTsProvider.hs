{-# LANGUAGE Haskell2010 #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GAcoDTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE StrictData #-}
{-# LANGUAGE NoLazyFieldAnnotations #-}

module GAcoDTsProvider (Stream(..), hd, tl, repeatS, partialS, Nat, Trace, label, next, trace) where

data Stream a where
  hd :: Stream a -> a
  tl :: Stream a -> Stream a

repeatS :: a -> Stream a
hd (repeatS x) = x
tl (repeatS y) = repeatS y

partialS :: a -> Stream Bool
hd (partialS _) = True
tl (partialS _) = error "tail"

data Nat = Zero | Succ Nat

data Trace (n :: Nat) where
  label :: Trace n -> Bool
  next :: Trace n -> Trace ('Succ n)

trace :: Bool -> Trace n
label (trace b) = b
next (trace b) = trace (not b)
