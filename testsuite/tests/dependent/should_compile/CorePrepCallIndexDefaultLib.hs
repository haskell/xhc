{-# LANGUAGE DependentTypes #-}
{-# OPTIONS_GHC -fwrite-source-equations #-}

module CorePrepCallIndexDefaultLib
  ( N (..), M (..), U (..)
  , mS (..), sh (..), th (..), sv (..), lazyTh (..)
  ) where

data N = Z | S N

data M = Nop | Val N

data U = V N

mS :: M -> M
mS Nop = Nop
mS (Val x) = Val (S x)

sh :: N -> N -> N
sh Z x = S x
sh (S _) Z = Z
sh (S c) (S x) = S (sh c x)

th :: N -> N -> M
th Z Z = Nop
th Z (S x) = Val x
th (S _) Z = Val Z
th (S c) (S x) = mS (th c x)

sv :: U -> M -> U
sv s Nop = s
sv _ (Val y) = V y

lazyTh :: N -> N -> M
lazyTh Z _ = Nop
lazyTh (S _) y = Val y
