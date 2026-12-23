{-# LANGUAGE DependentTypes, AllowAmbiguousTypes #-}

-- A call in a type that GHC cannot reduce is an opaque type that is equal
-- only to itself (GHC Proposal #378, section 4.6).
module NativeOpaqueUncertifiedCalls where

import Data.Kind (Type)
import Data.Proxy (Proxy (..))
import GHC.List (List)
import GHC.Tuple (Unit)

data Nat = Zero | Succ Nat

-- Partial large elimination.
pm :: Nat -> Type
pm Zero = Int

usePm :: foreach (n :: Nat) -> pm n -> Unit
usePm _ _ = ()

-- Divergent function.
bad :: Nat -> Nat
bad x = bad (Succ x)

divergent :: Proxy (bad Zero) -> Proxy (bad Zero)
divergent x = x

-- Uncertified at -O2, and the call has a rigid operand.
rev :: List Bool -> List Bool
rev [] = []
rev (x : xs) = app (rev xs) [x]

app :: List Bool -> List Bool -> List Bool
app [] ys = ys
app (x : xs) ys = x : app xs ys

data T (xs :: List Bool) = MkT

reversed :: forall xs. T (rev xs) -> Int
reversed _ = 1
