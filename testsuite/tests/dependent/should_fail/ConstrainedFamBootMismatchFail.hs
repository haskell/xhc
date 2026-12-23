{-# LANGUAGE DependentTypes, TypeFamilies #-}
module ConstrainedFamBootMismatchFail where

import Data.Kind (Type)
import ConstrainedFamBootMismatchFail_aux ()

class Collects c
class Other c

-- Mismatched constraint premise compared to the .hs-boot declaration.
type ElemTop :: Other c => c -> Type
type family ElemTop c
