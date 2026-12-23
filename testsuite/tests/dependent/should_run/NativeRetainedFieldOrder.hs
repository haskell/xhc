{-# LANGUAGE DependentTypes #-}
-- Retained constructors whose fields mention the datatype parameters in
-- another order. A wrapper reorders the quantifiers.
module Main where

import Data.Kind (Type)

data Nat = Z | S Nat

toInt :: Nat -> Int
toInt Z = 0
toInt (S n) = 1 + toInt n

type P :: Nat -> Nat -> Type
data P x y where
  MkP :: P x y

-- Implicit quantification: the first use of 'e' comes before 'a'.
type R :: Nat -> Nat -> Type
data R a e where
  MkR :: foreach (v :: Nat) -> P e v -> P a v -> R a e

-- An explicit forall in another order than the datatype.
type Q :: Nat -> Nat -> Type
data Q a e where
  MkQ :: forall e a. foreach (v :: Nat) -> P e v -> P a v -> Q a e

projR :: R a e -> Nat
projR (MkR v _ _) = v

projQ :: Q a e -> Nat
projQ (MkQ v _ _) = v

mkR :: Nat -> R Z (S Z)
mkR n = MkR n MkP MkP

mkQ :: Nat -> Q Z (S Z)
mkQ n = MkQ @(S Z) @Z n MkP MkP

main = do
  print (toInt (projR (mkR (S (S Z)))))
  print (toInt (projQ (mkQ (S Z))))
