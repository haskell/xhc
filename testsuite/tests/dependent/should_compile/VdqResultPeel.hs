{-# LANGUAGE DependentTypes, RequiredTypeArguments #-}

-- Check that retained spine pre-unification looks through a leading Required
-- forall in an unapplied or partially-applied result type.
module VdqResultPeel where

data Nat = Z | S Nat
data Proxy a = Proxy
data Tag (x :: a) = MkTag

mkTag :: forall a. foreach (x :: a) -> forall b -> Proxy b -> Tag x
mkTag _ (type _) Proxy = MkTag

-- Partially applied: expected result starts with a Required forall.
usePartial :: forall b -> Proxy b -> Tag Z
usePartial = mkTag Z

mkTag0 :: forall a. foreach (n :: Nat) -> forall b -> Proxy b -> (a, Tag n)
mkTag0 _ (type _) Proxy = (error "unused", MkTag)

useAfterRetained :: foreach (n :: Nat) -> forall b -> Proxy b -> (Int, Tag n)
useAfterRetained n = mkTag0 n
