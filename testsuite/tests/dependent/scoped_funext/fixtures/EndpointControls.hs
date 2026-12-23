{-# LANGUAGE DependentTypes, LogicalTypes #-}
module EndpointControls (Nat(..), Defined, Partial, definedAt, partialAt, defined (..), partial (..)) where

import Data.Type.Equality ((:~:)(Refl))
import Indexed (Nat(..))

{-# NOINLINE defined #-}
defined :: Nat -> Nat
defined n = n

{-# NOINLINE partial #-}
partial :: Nat -> Nat
partial n = partial n

type Defined :: Nat %L -> Nat
type Defined = \n -> defined n

type Partial :: Nat %L -> Nat
type Partial = \n -> partial n

definedAt :: foreach (n %L :: Nat) -> Defined n :~: Defined n
definedAt _ = Refl

partialAt :: foreach (n %L :: Nat) -> Partial n :~: Partial n
partialAt _ = Refl
