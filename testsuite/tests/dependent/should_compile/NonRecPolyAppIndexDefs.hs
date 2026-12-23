{-# LANGUAGE DependentTypes, NoListTuplePuns #-}

-- Definitions for NonRecPolyAppIndex: non-recursive functions on a polymorphic
-- datatype applied to an indexed type.
module NonRecPolyAppIndexDefs (
    Nat (..),
    Fin (..),
    MaybeFin (..),
    maybeId (..),
    maybeFinSuccMF (..),
    maybeFinId (..),
    maybeFinSucc (..),
) where

data Nat = Z | S Nat

data Fin (n :: Nat) where
    FZ :: Fin (S n)
    FS :: Fin n -> Fin (S n)

data MaybeFin (n :: Nat) where
    MFNone :: MaybeFin n
    MFJust :: Fin n -> MaybeFin n

maybeId :: Maybe a -> Maybe a
maybeId Nothing = Nothing
maybeId (Just x) = Just x

maybeFinSuccMF :: MaybeFin n -> MaybeFin (S n)
maybeFinSuccMF MFNone = MFNone
maybeFinSuccMF (MFJust x) = MFJust (FS x)

maybeFinId :: Maybe (Fin n) -> Maybe (Fin n)
maybeFinId Nothing = Nothing
maybeFinId (Just x) = Just x

maybeFinSucc :: Maybe (Fin n) -> Maybe (Fin (S n))
maybeFinSucc Nothing = Nothing
maybeFinSucc (Just x) = Just (FS x)
