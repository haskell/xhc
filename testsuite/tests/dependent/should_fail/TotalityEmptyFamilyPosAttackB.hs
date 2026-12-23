{-# LANGUAGE DataKinds, DependentTypes #-}
-- Client module checking that withheld T: and U: families stay opaque in
-- strict-positivity checking.
module TotalityEmptyFamilyPosAttackB where

import Data.Type.Equality ((:~:) (..))
import TotalityEmptyFamilyPosAttackA

data BadWithheldT (b :: Bool) where
  MkBadWithheldT :: badTypeFun b -> BadWithheldT b

data BadWithheldU (n :: N) a (spec :: F n -> a) (x :: a) where
  MkBadWithheldU :: (foreach (i :: F n) -> badUninterpFun x i :~: spec i) -> BadWithheldU n a spec x
