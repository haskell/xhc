{-# LANGUAGE DependentTypes, TemplateHaskell #-}
module NativeSourceCallQuote where

import Data.Kind (Type)
import Data.Type.Equality ((:~:)(Refl))

data Nat = Zero | Succ Nat

data Fin (n :: Nat) where
  FZ :: Fin (Succ n)

finSucc :: Nat -> Type
finSucc x = Fin (Succ x)

-- The quote refers to the closed family of finSucc.
-- The splice must convert it back to the same type.
quoted :: $([t| finSucc Zero |])
quoted = FZ

reduced :: $([t| finSucc Zero |]) :~: Fin (Succ Zero)
reduced = Refl
