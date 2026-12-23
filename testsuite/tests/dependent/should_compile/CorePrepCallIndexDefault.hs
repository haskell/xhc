{-# LANGUAGE DependentTypes #-}

module CorePrepCallIndexDefault (Witness (..), lem, witnessMixed, witnessLazy) where

import CorePrepCallIndexDefaultLib
import Data.Type.Equality ((:~:) (Refl))

data Witness (m :: M) where
  WNop :: Witness Nop
  WVal :: foreach (y :: N) -> Witness (Val y)

lem :: foreach (c :: N) (x :: N) -> sv (V c) (th c (sh (S c) x)) :~: V x
lem Z Z = Refl
lem Z (S _) = Refl
lem (S _) Z = Refl
lem (S c) (S x) = case th c (sh (S c) x) of
  Nop -> case lem c x of
    Refl -> Refl
  Val _ -> case lem c x of
    Refl -> Refl

witnessMixed :: foreach (c :: N) (x :: N) -> Witness (th (S c) (sh (S c) x))
witnessMixed c x = case th (S c) (sh (S c) x) of
  Nop -> WNop
  Val y -> WVal y

witnessLazy :: foreach (c :: N) (x :: N) -> Witness (lazyTh c (sh (S c) x))
witnessLazy c x = case lazyTh c (sh (S c) x) of
  Nop -> WNop
  Val y -> WVal y
