{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}

module UnrelatedRulesFinalCoreSourceTable where

import Data.Type.Equality ((:~:) (..))
import UnrelatedRulesFinalCoreSourceTableProv

appendNilLeft :: forall a (n :: Nat) (xs :: Vec a n). appendVec VNil xs :~: xs
appendNilLeft = Refl
