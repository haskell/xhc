{-# LANGUAGE AllowAmbiguousTypes, GADTs, SizedTypes #-}
-- Regression test: fixed-point size variance inference on a single datatype
-- with 6 Size parameters must run enough iterations to propagate variance
-- through all 6 parameters (not stop at 2 * length group_tcs + 2 = 4).
module SizedMultiParamVarianceFail where

import GHC.Size

data Void

data NonEmpty (i :: Size) where
  MkNE :: forall (i :: Size) (j :: Size). (j <# i) => NonEmpty i

-- Contravariance enters at i6 and propagates across 5 cyclic hops to i1.
-- All six size parameters (i1..i6) must be reported as invalid variance.
data Shift6 (i1 :: Size) (i2 :: Size) (i3 :: Size) (i4 :: Size) (i5 :: Size) (i6 :: Size)
  = Base6 (NonEmpty i6 -> Void)
  | Step6 (Shift6 i2 i3 i4 i5 i6 i1)
