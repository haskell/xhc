{-# LANGUAGE DependentTypes #-}

module Provider (Index (..), sub (..), identity, identityShared, SameName, select (..), QA, SA) where

import Data.Type.Equality ((:~:) (Refl))

data Index = Var Bool | Marker Bool

sub :: (Bool -> Index) -> Index -> Index
sub subst (Var b) = subst b
sub _ (Marker b) = Marker b

identity :: foreach (x :: Index) -> sub Var x :~: x
identity (Var _) = Refl
identity (Marker _) = Refl

sameModule :: foreach (x :: Index) -> sub Var x :~: x
sameModule x = case identity x of Refl -> Refl

type SameName (b :: Bool) = Var b

identityShared :: foreach (x :: Index) -> sub SameName x :~: x
identityShared (Var _) = Refl
identityShared (Marker _) = Refl

-- Keep two different family heads stuck at a neutral Index.
select :: (Bool -> Index) -> Index -> Index
select f (Var b) = f b
select _ (Marker b) = Var b

type QA (x :: Index) = select Var x
type SA (x :: Index) = sub Var x
