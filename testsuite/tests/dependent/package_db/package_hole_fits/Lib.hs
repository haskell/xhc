{-# LANGUAGE DependentTypes, NoListTuplePuns #-}
-- | The interface of this module mentions the table of fst, which the
-- interface of GHC.Internal.Data.Tuple does not declare.
module Lib (fstEq) where

import Data.Type.Equality ((:~:) (Refl))

fstEq :: foreach (x :: Bool) -> foreach (y :: Bool) -> fst (x, y) :~: x
fstEq _ _ = Refl
