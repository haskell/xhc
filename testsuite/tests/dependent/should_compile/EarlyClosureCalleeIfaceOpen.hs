{-# LANGUAGE NoListTuplePuns, DependentTypes, AllowAmbiguousTypes #-}
-- An open call in a signature uses the early table of size, which calls
-- the table of helper. The interface must keep the table.
-- See Note [Withdrawing source tables after the Simplifier] in GHC.Driver.Main.Passes.
module EarlyClosureCalleeIfaceOpen where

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

closed :: size (App (Lam TT) TT) :~: Z
closed = Refl

open :: forall (e :: Expr [Unit] Unit). size (App (Lam e) TT) :~: size e
open = Refl
