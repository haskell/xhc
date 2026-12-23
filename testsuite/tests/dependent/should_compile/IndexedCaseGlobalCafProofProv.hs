{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
-- Provider module exporting top-level GADT CAF values used as scrutinees of
-- proof-bearing dependent case expressions after beta-reduction.
module IndexedCaseGlobalCafProofProv
  ( Nat(..)
  , Fin(..)
  , UTerm(..)
  , IsLam(..)
  , idTerm
  , idTermAlias
  ) where

data Nat = Z | S Nat

data Fin (n :: Nat) where
  FZ :: Fin (S n)
  FS :: Fin n -> Fin (S n)

data UTerm (n :: Nat) where
  UVar :: Fin n -> UTerm n
  ULam :: UTerm (S n) -> UTerm n
  UApp :: UTerm n -> UTerm n -> UTerm n

data IsLam (t :: UTerm Z) where
  MkIsLam :: IsLam (ULam b)

idTerm :: UTerm Z
idTerm = ULam (UVar FZ)

idTermAlias :: UTerm Z
idTermAlias = idTerm
{-# INLINE idTermAlias #-}
