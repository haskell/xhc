{-# OPTIONS_GHC -Wno-missing-methods -Werror=non-total #-}
{-# LANGUAGE DependentTypes #-}

-- Non-total and unchecked class instances must still be rejected.
module TotalityInstancesFail where

import TotalityInstancesFailUnchecked (T, C (..))

data Nat = Z | S Nat
data List a = Nil | Cons a (List a)

plus :: Nat -> Nat -> Nat
plus Z     y = y
plus (S x) y = S (plus x y)

class Size a where
  sz :: a -> Nat

instance Size a => Size (List a) where
  sz Nil         = Z
  sz (Cons x xs) = plus (sz x) (sz xs)

data BadLoop = BadLoop

instance Size BadLoop where
  sz x = sz x

data BadBot = BadBot

instance Size BadBot where
  sz _ = error "boom"

data BadMiss = B1 | B2

instance Size BadMiss where
  sz B1 = Z

class MyEq a where
  meq :: a -> a -> Bool
  meq x y = case mneq x y of
    True  -> False
    False -> True
  mneq :: a -> a -> Bool
  mneq x y = case meq x y of
    True  -> False
    False -> True

data BadCirc = BadCirc

instance MyEq BadCirc

class PairOp a where
  goodOp :: a -> Nat
  badOp  :: a -> Nat

instance PairOp Nat where
  goodOp n = n
  badOp  _ = error "partial"

polyPair :: PairOp a => a -> Nat
polyPair x = badOp x

useLoop :: BadLoop -> Nat
useLoop x = sz x

useBottom :: BadBot -> Nat
useBottom x = sz x

useMissing :: BadMiss -> Nat
useMissing x = sz x

useParamBad :: List BadLoop -> Nat
useParamBad xs = sz xs

useCircDefault :: BadCirc -> BadCirc -> Bool
useCircDefault x y = meq x y

usePolyPartial :: Nat -> Nat
usePolyPartial x = polyPair x

useUnchecked :: T -> T
useUnchecked x = uncheckedOp x
