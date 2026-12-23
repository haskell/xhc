{-# LANGUAGE DependentTypes #-}
-- Functions with constructor patterns use explicit instances of the same
-- module. An instance method or main calls them.
module Main where

import Data.Foldable (toList)
import Data.Kind (Type)
import Data.List (List)

data Nat = Z | S Nat

infixr 4 :>
data Vec (n :: Nat) (x :: Type) where
  V0   :: Vec Z x
  (:>) :: x -> Vec n x -> Vec (S n) x

instance Functor (Vec n) where
  fmap _ V0        = V0
  fmap f (x :> xs) = f x :> fmap f xs

instance Foldable (Vec n) where
  foldr _ z V0        = z
  foldr f z (x :> xs) = f x (foldr f z xs)

vtail :: Vec (S n) x -> Vec n x
vtail (_ :> xs) = xs

-- Uses Functor (Vec n) under the Givens of the two patterns.
diagonal :: Vec n (Vec n x) -> Vec n x
diagonal V0                = V0
diagonal ((x :> _) :> xss) = x :> diagonal (vtail <$> xss)

-- An instance method calls diagonal.
class Joinable (f :: Type -> Type) where
  join' :: f (f a) -> f a

instance Joinable (Vec n) where
  join' = diagonal

data Matrix (a :: Type) (w :: Nat) (h :: Nat) where
  Mat :: Vec h (Vec w a) -> Matrix a w h

-- Uses Foldable (Vec w) and Foldable (Vec h). main calls it.
rows :: Matrix a w h -> List (List a)
rows (Mat vs) = map toList (toList vs)

m22 :: Matrix Int (S (S Z)) (S (S Z))
m22 = Mat ((1 :> 2 :> V0) :> (3 :> 4 :> V0) :> V0)

main = do
  print (rows m22)
  case m22 of Mat vs -> print (toList (join' vs))
