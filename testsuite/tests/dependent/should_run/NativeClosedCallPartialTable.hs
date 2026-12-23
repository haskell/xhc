{-# LANGUAGE DependentTypes #-}
-- The table equation reduces the covered call.
-- The closed evaluator runs the call that no equation covers.
module Main where

import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import NativeClosedCallPartialTableProv

covered :: accPlus Zero (Succ Zero) :~: Succ Zero
covered = Refl

uncovered :: accPlus (Succ Zero) Zero :~: Succ Zero
uncovered = Refl

main :: IO Unit
main = case (covered, uncovered) of (Refl, Refl) -> putStrLn "ok"
