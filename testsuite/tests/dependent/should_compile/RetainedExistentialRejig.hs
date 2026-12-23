{-# LANGUAGE DataKinds, DependentTypes, GADTs, PolyKinds, RankNTypes #-}
-- Regression test: retained binders in a GADT constructor must be substituted
-- alongside existential and universal renamings from rejigConRes so their types
-- and TermVarTy references match the rejigged constructor telescope.
module RetainedExistentialRejig where

import Data.Proxy (Proxy(..))

data Box where
  MkBox :: forall b. foreach (x :: b) -> Proxy x -> Box

data PolyBox a where
  MkPolyBox :: forall b. foreach (x :: b) -> Proxy x -> PolyBox b

mkBox :: forall a. a -> Box
mkBox v = MkBox v Proxy

mkPolyBox :: forall a. a -> PolyBox a
mkPolyBox v = MkPolyBox v Proxy

unPolyBox :: forall a. PolyBox a -> a
unPolyBox (MkPolyBox x _) = x
