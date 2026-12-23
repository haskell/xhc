{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
-- A dependent case on a retained list after a GADT match that makes the
-- list a cons. The pattern-match checker refutes the omitted [] alternative.
module NativeDependentCaseUnreachableNil where

import Data.Kind (Type)
import GHC.List (List)

data Nat = Zero | Succ Nat

data Insert (c :: Nat) (en :: Nat) (g :: List Nat) (g' :: List Nat) where
  InsZ :: Insert Zero en g (en : g)
  InsS :: Insert c en g g' -> Insert (Succ c) en (b : g) (b : g')

data Look (g :: List Nat) where
  Here :: Look (e : g)
  There :: Look g -> Look (b : g)

-- g is retained (foreach); a match on InsS makes g a cons.
wk :: foreach (g :: List Nat) -> Insert c en g g' -> Look g -> Look g'
wk g ins l = case ins of
  InsZ -> There l
  -- No [] alternative: it is unreachable, and stock GHC reports it as redundant.
  InsS (ins' :: Insert c0 en g0 g0') -> case g of
    _ : g1 -> case l of
      Here -> Here
      There l' -> There (wk g1 ins' l')
