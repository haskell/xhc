{-# LANGUAGE DependentTypes #-}
module Proof where
import Data.Type.Equality ((:~:)(..))
import Function
import Table

proof :: foreach (n :: Nat) -> g (S n) :~: S (g n)
proof _ = Refl
