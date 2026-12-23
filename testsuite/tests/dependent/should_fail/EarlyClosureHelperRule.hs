{-# LANGUAGE DependentTypes #-}
-- An active rule can change the result of helper, so GHC still refuses
-- the early table of size.
-- See Note [Certifying a checked source closure] in GHC.Tc.Gen.SourceClosure.
module EarlyClosureHelperRule where

import Data.Kind (Type)
import Data.Type.Equality ((:~:)(..))

data N = Z | S N
data Ty = Unit | Arr Ty Ty

data Expr :: Ty -> Type where
  App :: Expr (Arr arg res) -> Expr arg -> Expr res
  TT  :: Expr Unit

helper :: N -> N
helper Z = Z
helper (S n) = n
{-# NOINLINE helper #-}
{-# RULES "helper/S" forall n. helper (S n) = Z #-}

size :: Expr t -> N
size (App f _) = helper (size f)
size TT = Z

data D (e :: Expr Unit) where
  MkD :: size e :~: Z -> D e

mkD :: D TT
mkD = MkD Refl
