{-# LANGUAGE DependentTypes #-}
-- A retained function with a missing equation is partial. It gets no
-- checked equations, and a call outside its equations does not reduce in a
-- type.
module NativePartialRetainedOpaque where

import Data.Type.Equality ((:~:) (Refl))

data Nat = Zero | Succ Nat

pick :: foreach (n :: Nat) -> Nat
pick Zero = Zero

claim :: pick (Succ Zero) :~: Zero
claim = Refl
