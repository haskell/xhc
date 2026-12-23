{-# LANGUAGE DependentTypes #-}

-- Without a TERMINATING pragma, log2 has no equations in types, because
-- size-change termination cannot prove that it terminates.
module TerminatingMissing where

import Data.Type.Equality ((:~:) (Refl))

data N = Z | S N

half :: N -> N
half Z = Z
half (S Z) = Z
half (S (S n)) = S (half n)

log2 :: N -> N
log2 Z = Z
log2 (S n) = S (log2 (half n))

data D (n :: N) where
  MkD :: log2 n :~: S (S Z) -> D n

four :: D (S (S (S (S Z))))
four = MkD Refl
