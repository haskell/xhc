{-# LANGUAGE DependentTypes, TypeFamilies #-}
module RetainedConstraintFamilyProv where

import Data.Kind (Constraint)
import Data.Proxy (Proxy(..))

class Known (b :: Bool) where
  known :: Proxy b -> Int

instance Known True where
  known _ = 11

instance Known False where
  known _ = 7

type family Requirement (b :: Bool) :: Constraint where
  Requirement b = Known b

type Via b = Requirement b

closed :: foreach (b :: Bool) -> Via b => Proxy b -> Int
closed b p = known p

ordinary :: foreach (b :: Bool) -> Known b => Proxy b -> Int
ordinary b p = known p
