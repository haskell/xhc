{-# LANGUAGE DependentTypes, TypeFamilies #-}
-- Each declaration needs a name that GHC makes: an eta family, a type lambda, a
-- case expression in a type, a function for an argument, a source table, a method
-- and a local function.
module Names where

import Data.Proxy (Proxy (..))
import Data.Type.Equality ((:~:) (..))

data Nat = Z | S Nat | P Nat Nat

k :: (Nat -> Nat) -> Bool -> Nat
k f True = f Z
k _ False = Z

type EtaS (b :: Bool) = k S b
type EtaP (b :: Bool) = k (P Z) b
type Lam (b :: Bool) = k (\x -> P x x) b

caseExpr (_ :: Proxy (b :: Bool)) = (Proxy :: Proxy (case b of { True -> Int; False -> Bool }))

data Iso a b where
  MkIso
    :: foreach (to :: a -> b)
    -> foreach (from :: b -> a)
    -> (foreach (x :: a) -> from (to x) :~: x)
    -> (foreach (y :: b) -> to (from y) :~: y)
    -> Iso a b

isoId :: forall a. Iso a a
isoId = MkIso (\x -> x) (\y -> y) (\_ -> Refl) (\_ -> Refl)

isoNot :: Iso Bool Bool
isoNot = MkIso flip' flip' back back
  where
    back :: foreach (b :: Bool) -> flip' (flip' b) :~: b
    back True = Refl
    back False = Refl

flip' :: Bool -> Bool
flip' True = False
flip' False = True

plus :: Nat -> Nat -> Nat
plus Z m = m
plus (S n) m = S (plus n m)
plus (P a b) m = P a (plus b m)

class Twice a where twice :: a -> a
instance Twice Nat where twice n = plus n n
instance Twice Bool where
  twice b = go b
    where
      go True = True
      go False = other False
      other c = if c then go c else c

-- The cast uses two datatypes that are not positive. The verdict names one of them.
data Bad1 = Bad1 (Bad1 -> Nat)
data Bad2 = Bad2 (Bad2 -> Nat)
type family Bad (b :: Bool) where
  Bad True = (Bad1, Bad2)
  Bad False = Nat

toBad :: (Bad1, Bad2) -> Bad True
toBad b = b
