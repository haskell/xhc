{-# LANGUAGE DependentTypes #-}

-- A field bound by a case alternative can appear in a type, as a field
-- bound by an equation can.
module NativeCaseFieldLargeElim where

import Data.Kind (Type)

data Nat = Zero | Succ Nat

data Fin (n :: Nat) where
  FZ :: Fin (Succ n)
  FS :: Fin n -> Fin (Succ n)

predFin :: Nat -> Type
predFin x = case x of
  Zero -> Fin Zero
  Succ n -> Fin n

localSig :: Nat -> Int
localSig x = case x of
  Zero -> 0
  Succ n ->
    let v :: Maybe (Fin (Succ n))
        v = Just FZ
    in maybe 0 (const 1) v
