{-# LANGUAGE DependentTypes, Logical #-}
module LogicalPartialBreakpoint where

import Data.Type.Equality ((:~:)(Refl))

bad :: %L foreach (b %L :: Bool) -> (b :~: b) %L -> b :~: b
bad b _eq = let local = b in case local of
  True -> Refl
