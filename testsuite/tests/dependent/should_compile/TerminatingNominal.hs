{-# LANGUAGE DependentTypes #-}

-- A TERMINATING pragma publishes the equations of a function that
-- size-change termination cannot prove: log2 recurses on half n, which is
-- not a subterm of its argument. The data declaration and the retained
-- argument both use the equations. -Wterminating-pragmas still reports log2.
module TerminatingNominal where

import Data.Type.Equality ((:~:) (Refl))

data N = Z | S N

half :: N -> N
half Z = Z
half (S Z) = Z
half (S (S n)) = S (half n)

{-# TERMINATING log2 #-}
log2 :: N -> N
log2 Z = Z
log2 (S n) = S (log2 (half n))

data D (n :: N) where
  MkD :: log2 n :~: S (S Z) -> D n

four :: D (S (S (S (S Z))))
four = MkD Refl

keep :: foreach (n :: N) -> n :~: n
keep _ = Refl

retained :: log2 (S (S (S (S Z)))) :~: S (S Z)
retained = keep (log2 (S (S (S (S Z)))))
