{-# LANGUAGE DependentTypes #-}

module TotalityPluginRefute where

data Nat = Zero | Succ Nat

{-# TOTAL refutedFn #-}
refutedFn :: Nat -> Nat
refutedFn Zero     = Zero
refutedFn (Succ n) = refutedFn (Succ n)
