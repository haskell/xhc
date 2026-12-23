{-# LANGUAGE DependentTypes #-}

module NativeTotalityWarnings where

import Data.List (List)
import Data.Void (Void)

-- Non-positive declarations that must warn under -Wnon-positive-datatypes.
data Bad = MkBad (Bad -> Void)

newtype BadNew = MkBadNew (BadNew -> Void)

type Not a = a -> Void
data BadSyn = MkBadSyn (Not BadSyn)

data MutA = MkMutA (MutB -> Void)
data MutB = MkMutB MutA

newtype NegWrap a = MkNegWrap (a -> Void)
data BadWrap = MkBadWrap (NegWrap BadWrap)

-- Strictly positive declarations that must stay silent.
newtype PosNew = MkPosNew Int
data Rose a = Rose a (List (Rose a))
data InfTree = InfLeaf | InfNode (Int -> InfTree)
newtype Id a = MkId a
data PosWrap = MkPosWrap (Id PosWrap)

data Nat = Z | S Nat

-- Structurally total binding that must stay silent under -Wnon-total-bindings.
add :: Nat -> Nat -> Nat
add Z     n = n
add (S m) n = S (add m n)

-- Non-total bindings that must warn under -Wnon-total-bindings.
{-# NOINLINE selfApp #-}
selfApp :: Bad -> Void
selfApp b = case b of MkBad f -> f b

boom :: Void
boom = selfApp (MkBad selfApp)
