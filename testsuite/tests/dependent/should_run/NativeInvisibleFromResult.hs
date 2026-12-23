{-# LANGUAGE DependentTypes #-}
module Main where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import GHC.Tuple (Unit)
import GHC.Types (List)

data Nat = Zero | Succ Nat

data Vec (n :: Nat) a where
  Nil  :: Vec Zero a
  (:>) :: a -> Vec n a -> Vec (Succ n) a
infixr 5 :>

toList :: Vec n a -> List a
toList Nil = []
toList (x :> xs) = x : toList xs

toInt :: Nat -> Int
toInt Zero = 0
toInt (Succ n) = 1 + toInt n

-- GHC Proposal #378 (section 4.8), with forall {a}. (the forall-or-nothing
-- rule applies to an outermost foreach .). The recursive call gets its
-- invisible argument from the expected result type.
vReplicateImplicit :: forall {a}. foreach (n :: Nat). a -> Vec n a
vReplicateImplicit x = case n of   -- n is in scope from -XScopedTypeVariables
  Zero   -> Nil
  Succ _ -> x :> vReplicateImplicit x

-- A value argument that does not mention n comes first.
tag :: foreach (n :: Nat). Bool -> Proxy n
tag _ = Proxy

natOf :: foreach (n :: Nat). Proxy n -> Nat
natOf _ = n

-- A required type argument follows the invisible binder.
mix :: foreach (m :: Nat). forall (a :: Type) -> Proxy m -> a -> Nat
mix _ _ _ = m

main :: IO Unit
main = do
  putStrLn (toList (vReplicateImplicit 'x' :: Vec (Succ (Succ Zero)) Char))
  print (toInt (natOf (tag True :: Proxy (Succ Zero))))
  print (toInt (mix Bool (Proxy :: Proxy (Succ (Succ Zero))) True))
