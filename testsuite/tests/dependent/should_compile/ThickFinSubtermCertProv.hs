{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# OPTIONS_GHC -fwrite-source-equations -fno-enable-rewrite-rules #-}
module ThickFinSubtermCertProv
  ( Nat (..)
  , Fin (..)
  , MaybeFin (..)
  , stepFS
  , idFinViaHelper
  , maybeFinFS (..)
  , recMF (..)
  ) where

data Nat = Zero | Succ Nat

data Fin (n :: Nat) where
    FZ :: Fin (Succ n)
    FS :: Fin n -> Fin (Succ n)

data MaybeFin (n :: Nat) = MFNothing | MFJust (Fin n)

stepFS :: forall {n :: Nat}. Fin n -> Fin (Succ n)
stepFS i = FS i

idFinViaHelper :: forall {n :: Nat}. Fin n -> Fin n
idFinViaHelper FZ = FZ
idFinViaHelper (FS i) = stepFS (idFinViaHelper i)

maybeFinFS :: forall {n :: Nat}. MaybeFin n -> MaybeFin (Succ n)
maybeFinFS MFNothing = MFNothing
maybeFinFS (MFJust i) = MFJust (FS i)

recMF :: forall {n :: Nat}. Fin (Succ n) -> MaybeFin n
recMF FZ = MFNothing
recMF (FS FZ) = MFJust FZ
recMF (FS (FS i)) = maybeFinFS (recMF (FS i))
