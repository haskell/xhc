{-# LANGUAGE MagicHash #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE Safe #-}
{-# LANGUAGE TypeOperators #-}

-- | Termination modes and checked equality reflection. Use 'L' for the
-- logical mode and 'P' for the programmatic mode.
module GHC.TerminationMode
  ( TerminationMode (..)
  , L
  , P
  , reflectEq
  , funext
  , funextAt
  ) where

import GHC.Internal.Data.Type.Equality ((:~:)(Refl))
import GHC.Internal.Err (errorWithoutStackTrace)
import qualified GHC.Internal.Types as Rebindable (unpackCString#, unpackCStringUtf8#)
import GHC.Internal.Types (TerminationMode(..))

-- | The logical mode.
type L = Logical

-- | The programmatic mode.
type P = Programmatic

-- | Use a checked proof of nominal equality in the body.
-- Enable @LogicalTypes@ and supply both arguments. Write the witness as an
-- explicitly typed @Refl@ or compose such witnesses with @sym@, @trans@ or @apply@
-- from @Data.Type.Equality@. The compiler checks the witness before it
-- checks the body under the equality. The checked call uses a nominal
-- coercion and has no runtime witness.
reflectEq :: forall {k} (a :: k) (b :: k) r. (a :~: b) -> ((a ~ b) => r) -> r
reflectEq Refl body = body

-- | Check a pointwise proof under logical premises.
-- In a signed logical declaration, write @funext \@f \@g proof (\w -> body)@
-- to check the endpoints and proof for the scope of @w@. Use @w@ in a
-- saturated call of 'funextAt'. The declaration can return one projection
-- at a retained logical index. The proof is shared within the scope.
-- The compiler checks this syntax separately from the summary type below.
funext :: forall {k1} {k2} (f :: k1 -> k2) (g :: k1 -> k2) w r.
          (forall (x :: k1). f x :~: g x) -> (w -> r) -> r
funext _ _ = errorWithoutStackTrace "GHC.TerminationMode.funext: the compiler checks each use"

-- | Project a checked pointwise proof at a logical index.
-- The first argument is the bare witness bound by 'funext'. The compiler
-- checks the index and applies the pointwise proof. Matching the result
-- demands the proof at that index.
funextAt :: w -> n -> r
funextAt _ _ = errorWithoutStackTrace "GHC.TerminationMode.funextAt: the compiler checks each use"
