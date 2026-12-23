{-# LANGUAGE DependentTypes, NoListTuplePuns, AllowAmbiguousTypes #-}
-- Proofs over Prelude map and (++) with rewrite rules on (-O1). The rules
-- of base for these functions are trusted.
-- See Note [Rewrite rules and final-Core tables] in GHC.Tc.Gen.SourceTable.
module NativePreludeRulesProof where

import Data.List (List)
import Data.Type.Equality ((:~:) (Refl))

mapCons :: forall (f :: Bool -> Bool) (x :: Bool) (xs :: List Bool).
           map f (x : xs) :~: (f x : map f xs)
mapCons = Refl

appendLit :: ([True] ++ [False]) :~: [True, False]
appendLit = Refl

appendCons :: forall (x :: Bool) (xs :: List Bool) (ys :: List Bool).
              ((x : xs) ++ ys) :~: (x : (xs ++ ys))
appendCons = Refl
