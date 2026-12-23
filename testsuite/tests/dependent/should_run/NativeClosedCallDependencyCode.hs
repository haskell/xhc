{-# LANGUAGE DependentTypes #-}
-- The closed call runs the provider's code while GHC checks this module.
-- The driver must build that code first, without -dynamic.
module Main where

import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import NativeClosedCallDependencyCodeProv

r :: accPlus (Succ Zero) Zero :~: Succ Zero
r = Refl

main :: IO Unit
main = case r of Refl -> putStrLn "ok"
