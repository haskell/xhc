{-# LANGUAGE DependentTypes #-}
module RetainedAppBracesParseFail where

data Nat = Zero | Succ Nat

idNat :: foreach (n :: Nat). Nat
idNat @n = n

bad :: Nat
bad = idNat @{Zero}
