{-# LANGUAGE DependentTypes #-}
module NativeForEachForallOrNothingFail where

data Nat = Zero | Succ Nat

data Vec (n :: Nat) a where
  Nil  :: Vec Zero a
  (:>) :: a -> Vec n a -> Vec (Succ n) a
infixr 5 :>

-- GHC Proposal #378, section 4.8, verbatim. An outermost invisible foreach
-- obeys the forall-or-nothing rule (section 4.14), so a is not in scope.
vReplicateImplicit :: foreach (n :: Nat). a -> Vec n a
vReplicateImplicit @Zero     _ = Nil
vReplicateImplicit @(Succ _) x = x :> vReplicateImplicit x
