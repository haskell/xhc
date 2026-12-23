{-# LANGUAGE AllowAmbiguousTypes, CPP, DependentTypes, TypeFamilies #-}

module Client where

import Data.Type.Equality ((:~:) (Refl))
#if defined(CYCLE)
import Other (QB, SB)
#endif
import Provider (Index (..), SameName, identity, identityShared, QA, SA, sub (..))

#if defined(CYCLE)
unit :: forall (x :: Index). (SA x ~ QB x, QA x ~ SB x) => sub Var x :~: Var False
unit = Refl
#elif defined(OPAQUE)
type family Unchecked (b :: Bool) :: Index

unit :: foreach (x :: Index) -> sub Unchecked x :~: x
unit x = case identity x of Refl -> Refl
#elif defined(WRONG_INDEX)
unit :: foreach (x :: Index) -> foreach (y :: Index) -> sub Var y :~: x
unit x _ = case identity x of Refl -> Refl
#elif defined(REPEATED)
unit :: foreach (x :: Index) -> sub Var x :~: sub Var x
unit _ = Refl
#elif defined(SHARED)
unit :: foreach (x :: Index) -> sub SameName x :~: x
unit x = case identityShared x of Refl -> Refl
#elif defined(WRONG)
unit :: foreach (x :: Index) -> sub Marker x :~: x
unit x = case identity x of Refl -> Refl
#else
unit :: foreach (x :: Index) -> sub Var x :~: x
#ifdef DIRECT
unit x = identity x
#else
unit x = case identity x of Refl -> Refl
#endif
#endif

#ifdef OUTSIDE
outside :: foreach (x :: Index) -> sub Var x :~: x
outside _ = Refl
#endif
