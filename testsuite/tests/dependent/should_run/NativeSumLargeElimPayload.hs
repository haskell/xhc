{-# LANGUAGE DependentTypes #-}

-- The payload of a dependent sum can call a large elimination. The family
-- that GHC generates for the payload must not need UndecidableInstances.
module Main where

import Data.Kind (Type)
import Data.Void (Void, absurd)
import GHC.Sigma (Sigma (Pair))
import GHC.Tuple (Unit)

data Nat = Zero | Succ Nat

isZT :: Nat -> Type
isZT Zero = type Unit
isZT (Succ _) = type Void

f :: (some (n :: Nat) | isZT n) -> String
f (Pair Zero _) = "zero"
f (Pair (Succ _) v) = absurd v

main :: IO Unit
main = putStrLn (f (Pair Zero ()))
