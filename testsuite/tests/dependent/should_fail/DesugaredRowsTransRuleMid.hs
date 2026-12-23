{-# LANGUAGE DependentTypes #-}
{-# OPTIONS_GHC -Wno-inline-rule-shadowing -Wno-orphans #-}

-- Defines an active local rule on an indirect imported callee (inner).
-- Both stepR (compiled final Core, 1 hop via outer) and sizeTm2 (desugared
-- fallback when sizeArgs inlines on computed index arity k, 2 hops via
-- sizeArgs -> outer -> inner) must get no table.
module DesugaredRowsTransRuleMid where

import DesugaredRowsTransRuleLib

{-# RULES "inner/z" forall x. inner x = Z #-}

data R (n :: Nat) where
  RLeaf :: R n
  RNode :: foreach (k :: Nat) -> R n -> R n

stepR :: forall {n :: Nat}. R n -> Nat
stepR RLeaf = Z
stepR (RNode k _) = outer k

sizeTm2 :: forall {n :: Nat}. Tm n -> Nat
sizeTm2 (Var _) = Z
sizeTm2 (Con _ as) = sizeArgs as
