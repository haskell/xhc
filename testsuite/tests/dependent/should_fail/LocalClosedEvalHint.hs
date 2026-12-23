{-# LANGUAGE DependentTypes #-}
module LocalClosedEvalHint where

import Data.Type.Equality ((:~:)(Refl))

data Nat = Z | S Nat

twice :: (a -> a) -> a -> a
twice f x = f (f x)

addTwo :: Nat -> Nat
addTwo n = twice S n

same :: addTwo (S Z) :~: S (S (S Z))
same = Refl
