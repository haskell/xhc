{-# LANGUAGE GHC2024, DependentTypes, ExplicitLevelImports #-}
module DependentExplicitLevelClosedFail where

import Data.Proxy (Proxy(..))
import Data.Type.Equality ((:~:)(Refl))

data Nat = Z | S Nat

plus :: Nat -> Nat -> Nat
plus Z     n = n
plus (S m) n = S (plus m n)

-- Certified open equations continue to work under ExplicitLevelImports.
openOk :: plus (S Z) Z :~: S Z
openOk = Refl

-- Same-module closed calls must report GHC-70565 under ExplicitLevelImports.
inc :: Int -> Int
inc x = x + 1

closedBad :: Proxy (inc 1)
closedBad = Proxy
