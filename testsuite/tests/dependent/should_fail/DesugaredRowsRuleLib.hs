{-# LANGUAGE DependentTypes #-}
{-# OPTIONS_GHC -Wno-inline-rule-shadowing #-}

-- Three owners affected by local rules at -O1. None of them may get a table.
-- The module itself has no error.
--
-- sizeR: compiles in final Core, but has an active local rule on itself.
-- countR: CSE makes countR an alias of sizeR, which has a rule. The rule
-- cannot match the recursive call in sizeR.
-- sizeTm2: the Simplifier inlines sizeArgs, which has a rule.
module DesugaredRowsRuleLib where

data Nat = Z | S Nat

data R (n :: Nat) where
  RLeaf :: R n
  RNode :: foreach (k :: Nat) -> R n -> R n

sizeR, countR :: forall {n :: Nat}. R n -> Nat
sizeR RLeaf = Z
sizeR (RNode _ t) = S (sizeR t)
countR RLeaf = Z
countR (RNode _ t) = S (countR t)

{-# RULES "sizeR/node" forall t. sizeR (RNode Z t) = Z #-}

arity :: Nat -> Nat
arity Z = Z
arity (S k) = S (S k)

data Args (m :: Nat) (n :: Nat) where
  ANil  :: Args Z n
  ACons :: Tm n -> Args m n -> Args (S m) n

data Tm (n :: Nat) where
  Var :: Nat -> Tm n
  Con :: foreach (k :: Nat) -> Args (arity k) n -> Tm n

sizeArgs :: forall {m :: Nat} {n :: Nat}. Args m n -> Nat
sizeArgs ANil = Z
sizeArgs (ACons _ _) = S Z

{-# RULES "sizeArgs/nil" sizeArgs ANil = Z #-}

sizeTm2 :: forall {n :: Nat}. Tm n -> Nat
sizeTm2 (Var _) = Z
sizeTm2 (Con _ as) = sizeArgs as
