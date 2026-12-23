{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE Safe #-}

-- | Matchability of arrows in types and kinds. Use 'Matchable' (or 'M') for
-- a matchable arrow and 'Unmatchable' (or 'U') for an unmatchable arrow.
module GHC.Matchability
  ( Matchability(..)
  , type Matchable
  , type Unmatchable
  , M
  , U
  ) where

import GHC.Internal.Types (Matchability(..), type Matchable, type Unmatchable)

-- | The matchable arrow annotation.
type M = Matchable

-- | The unmatchable arrow annotation.
type U = Unmatchable
