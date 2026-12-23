{-# LANGUAGE DependentTypes, NoListTuplePuns #-}

-- Definitions for MutRecIndexedCert: mutually recursive functions over an
-- indexed GADT receive checked source tables.
module MutRecIndexedCertDefs (
    Nat (..),
    Fin (..),
    Poly (..),
    shiftPoly (..),
    shiftPolys (..),
    Idxs (..),
    shiftIdx (..),
    shiftIdxs (..),
) where

import GHC.List (List)

data Nat = Z | S Nat

data Fin (n :: Nat) where
    FZ :: Fin (S n)
    FS :: Fin n -> Fin (S n)

data Poly a = PVar a | PCon (List (Poly a))

shiftPoly :: a -> Poly a -> Poly a
shiftPoly _ (PVar x) = PVar x
shiftPoly c (PCon xs) = PCon (shiftPolys c xs)

shiftPolys :: a -> List (Poly a) -> List (Poly a)
shiftPolys _ [] = []
shiftPolys c (x : xs) = shiftPoly c x : shiftPolys c xs

data Idxs (n :: Nat) where
    IVar :: Fin n -> Idxs n
    ICon :: List (Idxs n) -> Idxs n

shiftIdx :: Idxs n -> Idxs n
shiftIdx (IVar x) = IVar x
shiftIdx (ICon xs) = ICon (shiftIdxs xs)

shiftIdxs :: List (Idxs n) -> List (Idxs n)
shiftIdxs [] = []
shiftIdxs (x : xs) = shiftIdx x : shiftIdxs xs
