{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE NoListTuplePuns #-}
module CseListLitFinalCoreRuleProv where

import GHC.List (List)

data N = Z | S N
data U = V N | Node (List U)

c :: U
c = Node [V Z, V Z]

{-# RULES "evil" [~0] c = V Z #-}

f :: List U -> N -> U
f [] _ = Node [V Z, V Z]
f (x : _) Z = x
f (_ : xs) (S n) = f xs n
