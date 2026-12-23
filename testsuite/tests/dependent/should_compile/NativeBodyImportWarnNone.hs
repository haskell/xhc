{-# LANGUAGE DependentTypes #-}
-- No -Wmissing-body-imports here. See Note [Exporting function bodies] in
-- GHC.Tc.Gen.SourceTable.
module NativeBodyImportWarnNone where

import NativeBodyImportWarnProv (Nat (..), Vec (..), pr, twice (..))
import qualified NativeBodyImportWarnProv as P

-- The item twice (..) imports the body of twice. The type reduces pr only
-- inside the reduction of twice, so it does not use the body of pr.
dropTwo :: Vec a (Succ (Succ n)) -> Vec a (twice (Succ (Succ n)))
dropTwo (_ :> _ :> t) = t

-- An import without a list imports all bodies.
dropOne :: Vec a (Succ n) -> Vec a (P.pr (Succ n))
dropOne (_ :> t) = t

-- A term can use pr without its body.
predecessor :: Nat -> Nat
predecessor = pr
