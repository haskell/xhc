{-# LANGUAGE DependentTypes #-}
module OpenTypeEvalO0Def
  ( Nat (..)
  , plus (..)
  , two (..)
  , four (..)
  , applyTwice (..)
  , noInlineWrap (..)
  , secret
  ) where

data Nat = Z | S Nat

plus :: Nat -> Nat -> Nat
plus Z     m = m
plus (S n) m = S (plus n m)

two :: Nat
two = S (S Z)

four :: Nat
four = plus two two

-- Private local helper (not exported) called by an exported open-eval function.
applyOnce :: (a -> a) -> a -> a
applyOnce f x = f x

applyTwice :: (a -> a) -> a -> a
applyTwice f x = applyOnce f (applyOnce f x)

{-# NOINLINE noInlineWrap #-}
noInlineWrap :: Nat -> Nat
noInlineWrap n = S n

-- Exported without (..), so its body must stay withheld even at -O0.
secret :: Nat
secret = S (S Z)
