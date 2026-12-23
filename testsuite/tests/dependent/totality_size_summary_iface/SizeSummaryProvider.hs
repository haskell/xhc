{-# LANGUAGE DependentTypes, EmptyCase #-}
{-# OPTIONS_GHC -fno-worker-wrapper #-}

module SizeSummaryProvider
  ( Nat(..)
  , Void
  , minus
  , div2
  , safeTail
  , myFilter
  , myTake
  , myDrop
  , split
  , myFst
  , mySnd
  , absurdVoid
  , polyNullary
  , minusTerm
  , minusTrust
  , minusPart
  , ruledMinus
  ) where

type List a = [a]

data Nat = Z | S Nat
data Void

{-# NOINLINE minus #-}
minus :: Nat -> Nat -> Nat
minus Z     _     = Z
minus m     Z     = m
minus (S m) (S n) = minus m n

{-# NOINLINE div2 #-}
div2 :: Nat -> Nat
div2 Z         = Z
div2 (S Z)     = Z
div2 (S (S n)) = S (div2 n)

{-# NOINLINE safeTail #-}
safeTail :: List a -> List a
safeTail []       = []
safeTail (_ : xs) = xs

{-# NOINLINE myFilter #-}
myFilter :: (a -> Bool) -> List a -> List a
myFilter _ [] = []
myFilter p (x : xs)
  | p x       = x : myFilter p xs
  | otherwise = myFilter p xs

{-# NOINLINE myTake #-}
myTake :: Nat -> List a -> List a
myTake Z     _        = []
myTake (S _) []       = []
myTake (S n) (x : xs) = x : myTake n xs

{-# NOINLINE myDrop #-}
myDrop :: Nat -> List a -> List a
myDrop Z     xs       = xs
myDrop (S _) []       = []
myDrop (S n) (_ : xs) = myDrop n xs

{-# NOINLINE split #-}
split :: List a -> (List a, List a)
split []           = ([], [])
split [x]          = ([x], [])
split (x : y : zs) =
  let (ls, rs) = split zs
  in (x : ls, y : rs)

{-# NOINLINE myFst #-}
myFst :: (a, b) -> a
myFst (x, _) = x

{-# NOINLINE mySnd #-}
mySnd :: (a, b) -> b
mySnd (_, y) = y

{-# NOINLINE absurdVoid #-}
absurdVoid :: Void -> Nat
absurdVoid v = case v of {}

{-# NOINLINE polyNullary #-}
polyNullary :: a -> Nat
polyNullary _ = Z

{-# NOINLINE minusTerm #-}
{-# TERMINATING minusTerm #-}
minusTerm :: Nat -> Nat -> Nat
minusTerm Z     _     = Z
minusTerm m     Z     = m
minusTerm (S m) (S n) = minusTerm m n

{-# NOINLINE minusTrust #-}
{-# TRUSTED minusTrust #-}
minusTrust :: Nat -> Nat -> Nat
minusTrust Z     _     = Z
minusTrust m     Z     = m
minusTrust (S m) (S n) = minusTrust m n

{-# NOINLINE minusPart #-}
{-# PARTIAL minusPart #-}
minusPart :: Nat -> Nat -> Nat
minusPart Z     _     = Z
minusPart m     Z     = m
minusPart (S m) (S n) = minusPart m n

{-# NOINLINE ruledMinus #-}
ruledMinus :: Nat -> Nat -> Nat
ruledMinus Z     _     = Z
ruledMinus m     Z     = m
ruledMinus (S m) (S n) = ruledMinus m n

{-# RULES "bad-minus" forall m n. ruledMinus m n = S m #-}
