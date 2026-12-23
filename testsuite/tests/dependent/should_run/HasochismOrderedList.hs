{-# LANGUAGE DependentTypes, FlexibleInstances, MultiParamTypeClasses #-}
-- Lindley and McBride, Hasochism (Haskell 2013), section 4.
-- https://personal.cis.strath.ac.uk/conor.mcbride/pub/hasochism.pdf#page=5
-- The runtime field is a Nat. The order constraint follows that field.
module HasochismOrderedList
  ( Nat(..), Bound(..), OList(..), OWOTO(..), owoto, values, left, right ) where

infixr 5 :<

data Nat = Z | S Nat

class LeN (m :: Nat) (n :: Nat)
instance LeN 'Z n
instance LeN m n => LeN ('S m) ('S n)

data OWOTO (m :: Nat) (n :: Nat) where
  LE :: LeN m n => OWOTO m n
  GE :: LeN n m => OWOTO m n

owoto :: foreach (m :: Nat) -> foreach (n :: Nat) -> OWOTO m n
owoto Z _ = LE
owoto (S _) Z = GE
owoto (S m) (S n) = case owoto m n of
  LE -> LE
  GE -> GE

data Bound a = Bot | Val a | Top

class LeB (a :: Bound Nat) (b :: Bound Nat)
instance LeB 'Bot b
instance LeN x y => LeB ('Val x) ('Val y)
instance LeB ('Val x) 'Top
instance LeB 'Top 'Top

data OList (l :: Bound Nat) (u :: Bound Nat) where
  ONil :: LeB l u => OList l u
  (:<) :: forall l u. foreach (x :: Nat) -> LeB l ('Val x) => OList ('Val x) u -> OList l u

natValue :: Nat -> Int
natValue Z = 0
natValue (S n) = 1 + natValue n

values :: OList l u -> [Int]
values ONil = []
values (x :< xs) = natValue x : values xs

left, right :: OList 'Bot 'Top
left  = Z :< S (S Z) :< S (S Z) :< ONil
right = S Z :< S (S Z) :< S (S (S Z)) :< ONil
