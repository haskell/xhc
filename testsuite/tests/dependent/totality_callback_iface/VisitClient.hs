{-# LANGUAGE DependentTypes #-}

module VisitClient (bad) where

import VisitProvider (N(..), visit)

-- A smaller child of a freshly constructed argument need not be smaller than
-- the caller's own argument. This is a compilation-only negative control.
bad :: foreach (n :: N) -> N
bad Z = visit bad (S Z)
bad (S _) = Z
