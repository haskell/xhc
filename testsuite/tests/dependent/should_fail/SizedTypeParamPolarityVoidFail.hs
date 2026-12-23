{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, EmptyCase, GADTs, ScopedTypeVariables, SizedTypes, TypeApplications #-}
-- Regression test: non-regular / parameter-swapping strictly positive container
-- must fail closed to SizeInvariant rather than SizeIrrelevant, rejecting `Bad`
-- so `coerceSize` cannot widen a contravariant position and inhabit `Void`.
module SizedTypeParamPolarityVoidFail where

import GHC.Size

data Void

data NonEmpty (i :: Size) where
  MkNE :: forall (i :: Size) (j :: Size). (j <# i) => NonEmpty i

-- `a` occurs negatively at depth 1 (`a -> Void`) via parameter swap in `G1`.
data G a b c = G0 b | G1 (G c (a -> Void) c)

data Bad (i :: Size) = MkBad (G (NonEmpty i) Void ())

{-# TOTAL elimEmpty #-}
elimEmpty :: NonEmpty Size0 -> Void
elimEmpty x = case x of {}

{-# TOTAL elimUnit #-}
elimUnit :: G () (() -> Void) () -> Void
elimUnit (G0 f) = f ()
elimUnit (G1 g) = elimUnit g

{-# TOTAL boom #-}
boom :: Void
boom =
  let bad0 :: Bad Size0
      bad0 = MkBad (G1 (G0 elimEmpty))
      bad1 :: Bad (SizeUp Size0)
      bad1 = coerceSize @(Bad Size0) @(Bad (SizeUp Size0)) bad0
  in case bad1 of
       MkBad (G0 v)      -> v
       MkBad (G1 (G0 f)) -> f (MkNE @(SizeUp Size0) @Size0)
       MkBad (G1 (G1 g)) -> elimUnit g
