{-# LANGUAGE GHC2024, AllowAmbiguousTypes, DependentTypes, BangPatterns #-}
module DependentBangPatternSoundnessFail where

import Data.Type.Equality ((:~:)(Refl))

data Nat = Z | S Nat

plusStrictArg :: Nat -> Nat -> Nat
plusStrictArg Z     !m = m
plusStrictArg (S n) !m = S (plusStrictArg n m)

bad1 :: plusStrictArg Z n :~: n
bad1 = Refl

bad2 :: plusStrictArg (S n) m :~: S (plusStrictArg n m)
bad2 = Refl
