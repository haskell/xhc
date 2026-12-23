{-# LANGUAGE DependentTypes #-}
module Provider (Nat(..), app (..), kon (..), konPair (..), konStrict (..), observe (..), Select(..), choose (..)) where

import Data.Proxy (Proxy)

data Nat = Z | S Nat
  deriving Show

app :: (Nat -> Nat) -> Nat -> Nat
app f x = f x

kon :: Nat -> Nat -> Nat
kon y _ = y

konPair :: Nat -> Nat -> Nat -> Nat
konPair _ z Z = z
konPair y _ (S _) = y

konStrict :: Nat -> Nat -> Nat
konStrict Z _ = Z
konStrict (S _) _ = S Z

observe :: (Nat -> Nat) -> Nat -> Bool
observe f x = case f x of
  Z -> True
  S _ -> False

class Select a where
  select :: Proxy a -> Nat

choose :: Select a => Proxy a -> Nat -> Nat
choose a _ = select a
