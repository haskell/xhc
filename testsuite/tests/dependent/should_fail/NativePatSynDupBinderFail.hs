{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE PatternSynonyms #-}

module NativePatSynDupBinderFail where

import Data.Type.Equality ((:~:)(..))

data Nat = Z | S Nat

pattern P :: Nat -> Nat
pattern P n = S n

bug :: Nat -> Bool -> Nat -> Nat
bug (P x) True  _     = x
bug _     _     (P z) = z
bug _     _     _     = Z

bad :: bug (S Z) False (S (S Z)) :~: Z
bad = Refl
