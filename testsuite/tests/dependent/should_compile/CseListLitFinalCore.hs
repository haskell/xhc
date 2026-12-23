{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE NoListTuplePuns #-}
-- Regression test: under -O2, CSE shares a top-level closed 0-ary constructor
-- binding `c = Node [V Z, V Z]` into a build-desugared FinalCoreSourceTable
-- function `f`. Post-Simplifier verification must expand `c` safely instead of
-- withdrawing `f`'s source table.
module CseListLitFinalCore where

import Data.Type.Equality ((:~:) (Refl))
import GHC.List (List)

data N = Z | S N
data U = V N | Node (List U)

c :: U
c = Node [V Z, V Z]

f :: List U -> N -> U
f [] _ = Node [V Z, V Z]
f (x : _) Z = x
f (_ : xs) (S n) = f xs n

g :: U -> U
g (V n) = V n
g (Node xs) = Node (gs xs)

gs :: List U -> List U
gs [] = []
gs (x : xs) = g x : gs xs

lem :: foreach (xs :: List U) (n :: N) -> g (f xs n) :~: f (gs xs) n
lem [] _ = Refl
lem (_ : _) Z = Refl
lem (_ : xs) (S n) = lem xs n
