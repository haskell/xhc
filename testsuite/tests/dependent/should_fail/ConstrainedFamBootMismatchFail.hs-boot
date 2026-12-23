{-# LANGUAGE DependentTypes, TypeFamilies #-}
module ConstrainedFamBootMismatchFail where

import Data.Kind (Type)

class Collects c
class Other c

type ElemTop :: Collects c => c -> Type
type family ElemTop c
