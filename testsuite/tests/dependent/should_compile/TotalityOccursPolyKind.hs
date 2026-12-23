{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, PolyKinds, TypeFamilies #-}

module TotalityOccursPolyKind where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))
import GHC.Matchability (M, U, Matchability)

type Ignore (x :: Type) = Maybe
type ConstFirst (x :: Type) (y :: Type) = x

type PolySpine :: forall k. Bool -> k
type family PolySpine tag where
  PolySpine @(Type %U -> Type %M -> Type) True = Ignore
  PolySpine @(Type %U -> Type %U -> Type) True = ConstFirst

type PolyMatchUnmatch :: forall k. Bool -> k
type family PolyMatchUnmatch tag

type ForallSpine :: Bool -> forall (b :: Bool) -> Type %U -> Type %M -> Type
type family ForallSpine tag

-- A later matchable arrow on an oversaturated kind-polymorphic family still
-- proves the empty match unreachable.
{-# TOTAL polyMatchableTail #-}
polyMatchableTail :: forall (tag :: Bool) a.
  PolySpine @(Type %U -> Type %M -> Type) tag a a :~: a -> Bool
polyMatchableTail p = case p of {}

-- An outer unmatchable arrow can discard an earlier matchable argument.
{-# TOTAL polyMatchUnmatchTail #-}
polyMatchUnmatchTail :: forall (tag :: Bool) a.
  PolyMatchUnmatch @(Type %M -> Type %U -> Type) tag a a :~: a -> Bool
polyMatchUnmatchTail Refl = True

-- An outer unmatchable arrow on a kind-polymorphic family stays reachable.
{-# TOTAL polyUnmatchableTail #-}
polyUnmatchableTail :: forall (tag :: Bool) a.
  PolySpine @(Type %U -> Type %U -> Type) tag a a :~: a -> Bool
polyUnmatchableTail Refl = True

-- An unknown matchability on the outer arrow stays reachable.
{-# TOTAL polyUnknownTail #-}
polyUnknownTail :: forall (m :: Matchability) (tag :: Bool) a.
  PolySpine @(Type %U -> Type %m -> Type) tag a a :~: a -> Bool
polyUnknownTail Refl = True

-- A visible forall step along an oversaturated family spine advances cleanly.
{-# TOTAL forallMatchableTail #-}
forallMatchableTail :: forall (tag :: Bool) a.
  ForallSpine tag True a a :~: a -> Bool
forallMatchableTail p = case p of {}

inhabited :: (Bool, Bool)
inhabited =
  ( polyUnmatchableTail @True @Bool Refl
  , polyUnknownTail @U @True @Bool Refl
  )
