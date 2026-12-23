{-# LANGUAGE NoListTuplePuns, DependentTypes, AllowAmbiguousTypes #-}
-- The early table of size calls the table of helper on a recursive
-- result. A closed call in a signature uses the table, so the interface
-- must keep it.
-- See Note [Withdrawing source tables after the Simplifier] in GHC.Driver.Main.Passes.
module EarlyClosureCalleeIface where

import Data.Kind (Type)
import Data.List (List)
import Data.Type.Equality ((:~:)(..))

data N = Z | S N
data Ty = Unit | Arr Ty Ty

data Expr :: List Ty -> Ty -> Type where
  Lam :: Expr (arg : ctx) res -> Expr ctx (Arr arg res)
  App :: Expr ctx (Arr arg res) -> Expr ctx arg -> Expr ctx res
  TT  :: Expr ctx Unit

helper :: N -> N
helper Z = Z
helper (S n) = n

size :: Expr ctx t -> N
size (Lam b) = S (size b)
size (App f _) = helper (size f)
size TT = Z

closedOnly :: size (App (Lam TT) TT) :~: Z
closedOnly = Refl
