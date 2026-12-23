{-# LANGUAGE NoListTuplePuns, DependentTypes, AllowAmbiguousTypes #-}
-- An importer uses the early table of size from the interface of its
-- provider. The table calls the table of helper.
-- See Note [Withdrawing source tables after the Simplifier] in GHC.Driver.Main.Passes.
module EarlyClosureCalleeIfaceImporter where

import Data.Type.Equality ((:~:)(..))
import EarlyClosureCalleeIfaceProvider

mk2 :: D TT
mk2 = MkD Refl

open :: forall (e :: Expr [Unit] Unit). size (App (Lam e) TT) :~: size e
open = Refl
