{-# LANGUAGE DependentTypes #-}
module OpenTypeEvalO0WithheldFail where

import Data.Type.Equality ((:~:) (..))
import OpenTypeEvalO0WithheldFailDef (Nat (..), secret)

bad :: secret :~: S (S Z)
bad = Refl
