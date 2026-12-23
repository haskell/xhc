{-# LANGUAGE DependentTypes #-}
module PairBuilderLet where

import Data.Type.Equality ((:~:)(Refl))
import PairBuilderLetLib

build :: Bool -> Bool -> Tree
build l r = let out = index l r in Both out (inner out)

law :: foreach (l :: Bool) (r :: Bool) -> build l r :~: Both (index l r) (inner (index l r))
law _ _ = Refl

buildShadowed :: Bool -> Bool -> Tree
buildShadowed l r =
  let out = index r l
      tree = inner out
  in let out = index l r in Both out tree

shadowing :: foreach (l :: Bool) (r :: Bool) -> buildShadowed l r :~: Both (index l r) (inner (index r l))
shadowing _ _ = Refl
