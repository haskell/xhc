{-# LANGUAGE DependentTypes #-}
module Main where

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

-- The two ways to bind a next to an outermost invisible foreach.
vriBraces :: forall {a}. foreach (n :: Nat). a -> Vec n a
vriBraces @Zero     _ = Nil
vriBraces @(Succ _) x = x :> vriBraces x

vriAfter :: foreach (n :: Nat). forall a. a -> Vec n a
vriAfter @Zero     @_ _ = Nil
vriAfter @(Succ k) @_ x = x :> vriAfter @k x

-- An outermost visible foreach quantifies a implicitly, first and specified.
tagged :: foreach (n :: Nat) -> a -> Proxy n
tagged _ _ = Proxy

main :: IO Unit
main = do
  putStrLn (toList (vriBraces @(Succ (Succ Zero)) 'x'))
  putStrLn (toList (vriAfter @(Succ Zero) 'y'))
  case tagged @Int Zero 3 of
    Proxy -> putStrLn "tagged"
