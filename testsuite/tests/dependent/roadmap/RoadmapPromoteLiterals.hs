-- Roadmap card promote-literals: Int numerals (also negative) at kind Int, Char and Symbol literals, and numerals at a user Peano type through its Num instance.
-- Expected: this program compiles and runs.
{-# LANGUAGE DependentTypes, NoListTuplePuns, NegativeLiterals #-}
module Main where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import GHC.Types (List)
import GHC.TypeLits (symbolVal, charVal)

data Nat = Z | S Nat

data Vec :: Nat -> Type -> Type where
  VNil :: Vec Z a
  (:>) :: a -> Vec n a -> Vec (S n) a
infixr 5 :>

vlen :: Vec n a -> Int
vlen VNil = 0
vlen (_ :> xs) = 1 + vlen xs

data X (a :: Int) (b :: Int) = X

fi :: foreach (n :: Int) -> Proxy n -> Int
fi n _ = n * 10

three :: (3 :: Int) :~: 3
three = Refl

plus :: Nat -> Nat -> Nat
plus Z m = m
plus (S n) m = S (plus n m)

instance Num Nat where
  (+) = plus
  _ * _ = Z
  n - _ = n
  abs n = n
  signum n = n
  negate n = n
  fromInteger k
    | k < 0 = error "negative"
    | k == 0 = Z
    | otherwise = S (fromInteger (k - 1))

v :: Vec 2 Char
v = 'a' :> 'b' :> VNil

main :: IO Unit
main = do
  print (fi (-1) (Proxy :: Proxy (-1 :: Int)))
  case three of Refl -> putStrLn (symbolVal (Proxy :: Proxy "abc"))
  print (charVal (Proxy :: Proxy 'x'))
  print (vlen v)
