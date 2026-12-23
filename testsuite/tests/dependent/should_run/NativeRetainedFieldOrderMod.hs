{-# LANGUAGE DependentTypes, NoListTuplePuns, ScopedTypeVariables, TypeAbstractions #-}
-- Construct and match an imported retained constructor with reordered
-- quantifiers.
module Main where

import Data.Type.Equality ((:~:)(Refl))
import GHC.List (List)
import NativeRetainedFieldOrderProv

local :: R a e -> Nat
local (MkR v _ _) = S v

view :: forall (op :: Op) (args :: List Term). Split op args -> Bool
view (Sat @_ @lhs @_ rhs rest (_ :: Rule op lhs rhs) _) = isLeaf rhs rest
view (SatExplicit @_ @lhs @_ rhs rest (_ :: Rule op lhs rhs) _) = isLeaf rhs rest

isLeaf :: Term -> List Term -> Bool
isLeaf Leaf [] = True
isLeaf _ _ = False

inferredSat :: Split I [Leaf]
inferredSat = Sat @I @(App (Comb I) Leaf) @([Leaf]) Leaf [] IRule Refl

explicitSat :: Split I [Leaf]
explicitSat = SatExplicit @I @(App (Comb I) Leaf) @([Leaf]) Leaf [] IRule Refl

main = do
  print (toInt (projR (MkR (S Z) MkP MkP :: R Z (S Z))))
  print (toInt (local (MkR Z MkP MkP :: R (S Z) Z)))
  print (view inferredSat, view explicitSat)
