{-# LANGUAGE DependentTypes, BangPatterns, AllowAmbiguousTypes #-}
module OpenWhnfNewtypeBangFail where

import Data.Type.Equality ((:~:)(Refl))

data Nat = Z | S Nat

newtype Wrap = MkWrap Nat

constStrict :: Wrap -> Nat
constStrict !(MkWrap _) = Z

-- MkWrap bottom diverges under a bang pattern, so constStrict must not reduce
-- on an open newtype-wrapped variable.
bad :: forall (n :: Nat). constStrict ('MkWrap n) :~: Z
bad = Refl
