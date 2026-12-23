{-# LANGUAGE DependentTypes #-}
-- An invisible retained binder comes before a required type binder. The
-- expected result type determines the invisible argument.
module Main where

import Data.Kind (Type)
import Data.List (List)

data Nat = Z | S Nat

add :: Nat -> Nat -> Nat
add Z     n = n
add (S m) n = S (add m n)

infixr 4 :>
data Vec (n :: Nat) (x :: Type) where
  V0   :: Vec Z x
  (:>) :: x -> Vec n x -> Vec (S n) x

toL :: Vec n x -> List x
toL V0        = []
toL (x :> xs) = x : toL xs

vtake :: foreach (m :: Nat) -> forall (n :: Nat) -> Vec (add m n) x -> Vec m x
vtake Z     _ _         = V0
vtake (S m) n (x :> xs) = x :> vtake m n xs

vrep :: forall x. foreach (n :: Nat). x -> Vec n x
vrep x = case n of
  Z   -> V0
  S _ -> x :> vrep x

trunc :: forall x. foreach (m :: Nat). forall (n :: Nat) -> Vec (add m n) x -> Vec m x
trunc n xs = vtake m n xs

-- No type family in the argument.
fill :: forall x. foreach (m :: Nat). forall (n :: Nat) -> Vec n x -> x -> Vec m x
fill _ _ x = vrep x

-- The result mentions the required binder, so only an argument type can
-- determine m.
grid :: forall x. foreach (m :: Nat). forall (n :: Nat) -> Vec m x -> Vec n x -> Vec m (Vec n x)
grid _ _ row = vrep row

v4 :: Vec (S (S (S (S Z)))) Int
v4 = 1 :> 2 :> 3 :> 4 :> V0

t1 :: Vec (S (S Z)) Int
t1 = trunc (S (S Z)) v4

-- The invisible argument comes from the caller's retained binder.
t2 :: foreach (m :: Nat). forall (n :: Nat) -> Vec (add m n) Int -> Vec m Int
t2 n xs = trunc n xs

t3 :: Vec (S Z) Char
t3 = fill (S (S Z)) ('a' :> 'b' :> V0) 'z'

v2 :: Vec (S (S Z)) Bool
v2 = False :> False :> V0

t4 :: Vec (S (S Z)) (Vec (S Z) Bool)
t4 = grid (S Z) v2 (True :> V0)

main = do
  print (toL t1)
  print (toL (t2 @(S Z) (S (S (S Z))) v4))
  print (toL t3)
  print (map toL (toL t4))
