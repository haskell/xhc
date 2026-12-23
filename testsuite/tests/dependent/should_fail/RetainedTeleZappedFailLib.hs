{-# LANGUAGE DependentTypes #-}

-- Functions that rebuild a telescope constructor with a different operator
-- produce a zapped UnivCo whose endpoints do not match the row's pattern CoVar.
-- None of these may publish a table.
module RetainedTeleZappedFailLib
  ( Nat (..), Sort (..), Op (..)
  , sortOf (..), arity (..), Args (..), Tm (..)
  , swapOp (..), resetToA (..), mkOpA (..)
  ) where

data Nat = Z | S Nat

data Sort = STy | SE

data Op = OpA | OpB | OpE

sortOf :: Op -> Sort
sortOf OpA = STy
sortOf OpB = STy
sortOf OpE = SE

arity :: Op -> Nat
arity OpA = Z
arity OpB = Z
arity OpE = Z

data Args (n :: Nat) where
  ANil :: Args Z

data Tm (s :: Sort) where
  Var :: Nat -> Tm s
  Con :: foreach (o :: Op) -> (s ~ sortOf o) => Args (arity o) -> Tm s

-- Matches OpA (cv :: s ~# sortOf OpA) and rebuilds OpB (s ~# sortOf OpB).
-- Different operator: must decline, not forge s ~# sortOf OpB.
swapOp :: forall {s :: Sort}. Tm s -> Tm s
swapOp (Var n)      = Var n
swapOp (Con OpA as) = Con OpB as
swapOp (Con OpB as) = Con OpA as
swapOp (Con OpE as) = Con OpE as

-- Matches any operator at fixed sort STy and rebuilds OpA.
resetToA :: Tm STy -> Tm STy
resetToA (Var n)   = Var n
resetToA (Con _ _) = Con OpA ANil

-- Builds OpA at fixed sort STy with no pattern CoVar in scope.
mkOpA :: Args (arity OpA) -> Tm STy
mkOpA as = Con OpA as
