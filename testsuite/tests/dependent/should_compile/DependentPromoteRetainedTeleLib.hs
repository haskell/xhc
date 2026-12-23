{-# LANGUAGE DependentTypes, TypeFamilies #-}
{-# OPTIONS_GHC -O1 #-}
-- Provider module exporting retained constructors with post-field equality
-- and type telescopes and computed result indices for cross-module promotion
-- and type-family pattern matching.
module DependentPromoteRetainedTeleLib
  ( Nat(..)
  , plus(..)
  , Vec(..)
  , Tag(..)
  , Q(..)
  , Cmp(..)
  , CmpA(..)
  , Framed(..)
  , Expr(..)
  , eval(..)
  , StepResult(..)
  , Ix(..)
  , IxReq(..)
  , IxEq(..)
  , UnLT
  , UnFramed
  , UnIx
  , ExLT
  , ExLTA
  , ExFramed
  , ExStepped
  , ExIx
  , ExIxReq
  , ExIxEq
  ) where

data Nat = Z | S Nat

plus :: Nat -> Nat -> Nat
plus Z n = n
plus (S m) n = S (plus m n)

data Vec (n :: Nat) a where
  VNil  :: Vec Z a
  VCons :: a -> Vec n a -> Vec (S n) a

data Tag (n :: Nat) = MkTag

data Q (n :: Nat) (t :: Tag n) where
  MkQ :: Q n MkTag

-- Post-field equality referencing a retained field and a promoted function.
data Cmp (m :: Nat) (n :: Nat) where
  LTNat :: foreach (z :: Nat) -> (n ~ plus m (S z)) => Cmp m n

-- Computed result index (EqSpec, no post-field CoVar).
data CmpA (m :: Nat) (n :: Nat) where
  LTNatA :: foreach (z :: Nat) -> CmpA m (plus m (S z))

-- Mid-field equality between a retained field and a payload field.
data Framed (n :: Nat) where
  Framed :: foreach (k :: Nat) -> (n ~ S k) => Vec n Bool -> Framed n

-- Thesis §3.1 Stepped form.
data Expr where
  Lit :: Nat -> Expr
  Add :: Expr -> Expr -> Expr

eval :: Expr -> Nat
eval (Lit n)   = n
eval (Add a b) = plus (eval a) (eval b)

data StepResult (e :: Expr) where
  Stepped :: foreach (e' :: Expr) -> (eval e ~ eval e') => StepResult e

-- Post-field type binders (specified, required, and combined with equality).
data Ix where
  MkIx :: foreach (n :: Nat) -> forall (t :: Tag n). Q n t -> Ix

data IxReq where
  MkIxReq :: foreach (n :: Nat) -> forall (t :: Tag n) -> Q n t -> IxReq

data IxEq (m :: Nat) where
  MkIxEq :: foreach (n :: Nat) -> (m ~ S n) => forall (t :: Tag n). Q n t -> IxEq m

-- Type families pattern-matching on promoted constructors with post-field equalities.
type family UnLT (c :: Cmp m n) :: Nat where
  UnLT ('LTNat z) = z

type family UnFramed (f :: Framed n) :: Nat where
  UnFramed ('Framed k _) = k

type family UnIx (x :: Ix) :: Nat where
  UnIx ('MkIx n _) = n

-- Exported promoted types checked across module boundaries.
type ExLT      = ('LTNat 'Z :: Cmp (S Z) (S (S Z)))
type ExLTA     = ('LTNatA 'Z :: CmpA (S Z) (S (S Z)))
type ExFramed  = ('Framed 'Z ('VCons 'True 'VNil) :: Framed (S Z))
type ExStepped = ('Stepped ('Lit (S (S Z))) :: StepResult ('Add ('Lit (S Z)) ('Lit (S Z))))
type ExIx      = ('MkIx (S Z) @'MkTag 'MkQ :: Ix)
type ExIxReq   = ('MkIxReq (S Z) 'MkTag 'MkQ :: IxReq)
type ExIxEq    = ('MkIxEq (S Z) @'MkTag 'MkQ :: IxEq (S (S Z)))
