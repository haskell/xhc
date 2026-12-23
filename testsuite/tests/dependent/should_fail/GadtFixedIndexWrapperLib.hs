{-# LANGUAGE DependentTypes #-}

-- Strict, UNPACK, newtype, eta-reduced, and partial GADT wrapper functions.
-- None of these may publish a table that drops strictness.
module GadtFixedIndexWrapperLib
  ( Nat (..), Sort (..), STm (..), Pair (..), UTm (..), BoxN (..), SNTm (..), WrapS (..)
  , mkS (..), twice (..), mkTwice (..), mkTwiceApp (..)
  , mkU (..), mkUEta (..), mkSN (..), mkWrapS (..)
  ) where

data Nat = Z | S Nat

data Sort = STy | SE

data STm (s :: Sort) where
  SVar :: !Nat -> STm STy
  SEVar :: Nat -> STm SE

data Pair = Pair !Nat !Nat

data UTm (s :: Sort) where
  UVar :: {-# UNPACK #-} !Pair -> UTm STy

newtype BoxN = MkBoxN Nat

data SNTm (s :: Sort) where
  SNVar :: !BoxN -> SNTm STy

newtype WrapS = MkWrapS (STm STy)

mkS :: Nat -> STm STy
mkS = SVar

twice :: (Nat -> STm STy) -> Nat -> STm STy
twice f Z = f Z
twice f (S n) = f n

mkTwice :: Nat -> STm STy
mkTwice = twice SVar

mkTwiceApp :: Nat -> STm STy
mkTwiceApp x = twice SVar x

mkU :: Pair -> UTm STy
mkU p = UVar p

mkUEta :: Pair -> UTm STy
mkUEta = UVar

mkSN :: BoxN -> SNTm STy
mkSN b = SNVar b

mkWrapS :: Nat -> WrapS
mkWrapS y = MkWrapS (SVar y)
