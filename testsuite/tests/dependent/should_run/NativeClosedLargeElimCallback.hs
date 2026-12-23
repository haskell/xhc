{-# LANGUAGE DependentTypes #-}
-- The provider's code is loadable, but the call returns a type.
-- So the source family must reduce it, not the interpreter.
module Main where

import Data.Type.Equality ((:~:) (Refl))
import GHC.Tuple (Unit)
import NativeClosedLargeElimCallbackProv

t :: applyT finSuccP Zero :~: Fin (Succ Zero)
t = Refl

main :: IO Unit
main = case t of Refl -> putStrLn "ok"
