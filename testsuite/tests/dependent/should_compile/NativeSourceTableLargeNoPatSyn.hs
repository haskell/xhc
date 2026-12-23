{-# LANGUAGE DataKinds, DependentTypes, GADTs #-}
-- | Regression test: large functions without pattern synonyms must not hit
-- the pattern-synonym expansion node cap in 'expandPatSynCalls'.
module NativeSourceTableLargeNoPatSyn where

import Data.Type.Equality ((:~:) (Refl))
import NativeSourceTableLargeNoPatSynProv (Box, FallbackBox, N, Tag (..), selectTag (..))

proofT0 :: foreach (x :: Box) -> selectTag T0 x :~: x
proofT0 _ = Refl

proofT1 :: foreach (n :: N) -> foreach (x :: Box) -> selectTag (T1 n) x :~: FallbackBox
proofT1 _ _ = Refl

proofT34 :: foreach (n :: N) -> foreach (x :: Box) -> selectTag (T34 n) x :~: FallbackBox
proofT34 _ _ = Refl
