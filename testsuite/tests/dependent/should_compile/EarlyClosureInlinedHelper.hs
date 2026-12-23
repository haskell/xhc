{-# LANGUAGE DependentTypes #-}
-- The Simplifier inlines helper into size. GHC still accepts the early
-- table of size, and its equations reduce.
-- See Note [Certifying a checked source closure] in GHC.Tc.Gen.SourceClosure.
module EarlyClosureInlinedHelper where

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

size :: Expr t -> N
size (App f _) = helper (size f)
size TT = Z

-- The data declaration needs the table of size early.
data D (e :: Expr Unit) where
  MkD :: size e :~: Z -> D e

mkD :: D TT
mkD = MkD Refl

same :: size TT :~: size TT
same = Refl

reduced :: size TT :~: Z
reduced = Refl
