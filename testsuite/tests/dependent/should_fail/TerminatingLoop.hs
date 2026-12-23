{-# LANGUAGE DependentTypes #-}

-- A false TERMINATING assertion: spin never stops. Reduction in the type
-- stops at the reduction-depth limit with an error. GHC does not hang.
module TerminatingLoop where

import Data.Type.Equality ((:~:) (Refl))

data N = Z | S N

{-# TERMINATING spin #-}
spin :: N -> N
spin Z = spin (S Z)
spin (S n) = spin (S (S n))

data D (n :: N) where
  MkD :: spin n :~: Z -> D n

stuck :: D Z
stuck = MkD Refl
