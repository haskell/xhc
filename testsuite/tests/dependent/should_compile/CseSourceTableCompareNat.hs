{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
module CseSourceTableCompareNat where

import Data.Type.Equality ((:~:)(..))
import CseSourceTableCompareNatLib

eqZero :: compareNat Zero Zero :~: EQ
eqZero = Refl

ltOne :: compareNat Zero (Succ Zero) :~: LT
ltOne = Refl

gtOne :: compareNat (Succ Zero) Zero :~: GT
gtOne = Refl

eqTwo :: compareNat (Succ (Succ Zero)) (Succ (Succ Zero)) :~: EQ
eqTwo = Refl

ltStep :: compareNat (Succ Zero) (Succ (Succ Zero)) :~: LT
ltStep = Refl

tagStep :: OrdTag LT
tagStep = useCompare (Succ Zero) (Succ (Succ Zero))
