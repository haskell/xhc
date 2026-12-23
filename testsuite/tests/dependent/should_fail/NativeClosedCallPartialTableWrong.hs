{-# LANGUAGE DependentTypes #-}
-- The closed evaluator gives Succ Zero, so the equation is wrong.
module NativeClosedCallPartialTableWrong where

import Data.Type.Equality ((:~:) (Refl))
import NativeClosedCallPartialTableProv

wrong :: accPlus (Succ Zero) Zero :~: Zero
wrong = Refl
