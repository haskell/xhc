{-# LANGUAGE AllowAmbiguousTypes, GADTs, SizedTypes #-}
-- Regression test: mutual non-regular container parameter swaps and nested
-- non-regular self-recursion must fail closed to SizeInvariant.
module SizedMutualNonRegularPolarityFail where

import GHC.Size

data Void

data NonEmpty (i :: Size) where
  MkNE :: forall (i :: Size) (j :: Size). (j <# i) => NonEmpty i

-- Mutually recursive parameter-swapping containers hiding a negative occurrence.
data G1 a b = MkG1 (G2 b a)
data G2 a b = G20 a | G21 (G1 b (a -> Void))

data BadMutual (i :: Size) = MkBadMutual (G1 (NonEmpty i) Void)

-- Direct non-regular self-recursion applying a contravariant transformation.
data NestNeg a = N0 a | N1 (NestNeg (a -> Void))

data BadNest (i :: Size) = MkBadNest (NestNeg (NonEmpty i))
