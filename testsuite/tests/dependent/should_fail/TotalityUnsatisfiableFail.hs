{-# LANGUAGE DataKinds, DependentTypes #-}
-- Negative control for Unsatisfiable totality: forging an Unsatisfiable
-- dictionary with error or unsafeCoerce must still fail TOTAL.
module TotalityUnsatisfiableFail where

import Data.Kind (Constraint)
import GHC.TypeError (ErrorMessage (..), Unsatisfiable, unsatisfiable)
import Unsafe.Coerce (unsafeCoerce)

data Dict (c :: Constraint) where
  Dict :: c => Dict c

{-# TOTAL badUnsatErr #-}
badUnsatErr :: Int
badUnsatErr = case error "boom" :: Dict (Unsatisfiable (Text "forged")) of
  Dict -> unsatisfiable @(Text "forged")

{-# TOTAL badUnsatCoerce #-}
badUnsatCoerce :: Int
badUnsatCoerce = case unsafeCoerce () :: Dict (Unsatisfiable (Text "forged")) of
  Dict -> unsatisfiable @(Text "forged")
