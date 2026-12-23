{-# LANGUAGE DependentTypes #-}
-- A row with a nested retained pattern is checked in place, so GHC does not
-- copy the right-hand side of a wildcard row into one alternative for each
-- constructor. The empty case is checked only where its row can match, and
-- there is no warning. 'withErased' is the same function with an erased
-- argument.
module NativeEmptyCaseWildcardRows where

data B = T | F

data P = MkP B B

-- | A step that forces the first component to 'T'.
data Step (p :: P) where
  OnlyT :: Step (MkP T b)
  Other :: Step p

-- | A derivation that is empty when the first component is 'T'.
data Deriv (p :: P) where
  NotT :: Deriv (MkP F b)

data R (p :: P) where
  R :: R p

withRetained :: foreach (p :: P) -> Step p -> Deriv p -> R p
withRetained (MkP T T) Other _ = R
withRetained (MkP _ _) OnlyT d = case d of {}
withRetained (MkP _ _) Other _ = R

withErased :: forall (p :: P). Step p -> Deriv p -> R p
withErased OnlyT d = case d of {}
withErased Other _ = R
