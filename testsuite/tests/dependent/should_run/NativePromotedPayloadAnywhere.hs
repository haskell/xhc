{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
-- Promote, construct and match retained constructors whose later fields
-- mention the retained binder anywhere, from another module.
module Main where

import Data.Type.Equality ((:~:) (Refl))
import NativePromotedPayloadAnywhereProv

decl :: P (MkDecl (S Z) [Var, Arr Var Var])
decl = P

sameArity :: arity (MkDecl (S Z) [Var]) :~: S Z
sameArity = Refl

samePinned :: pinnedIndex (MkPinned (S Z) ('Two Var (S (S Z)))) :~: S Z
samePinned = Refl

main = do
  print (toInt (arity (MkDecl (S (S Z)) [Var, Var])))
  print (fieldCount (MkDecl (S Z) [Var, Arr Var Var, Var]))
  print (toInt (pinned (MkPinned (S Z) (Two (Arr Var Var) (S Z)))))
  print (toInt (usesDecl (MkDecl (S Z) [Var, Arr Var Var]) decl))
