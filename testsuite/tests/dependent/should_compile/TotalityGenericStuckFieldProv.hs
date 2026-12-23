{-# LANGUAGE DependentTypes, DeriveGeneric, TypeFamilies #-}
module TotalityGenericStuckFieldProv where

import GHC.Generics

type family Field a

-- Field Int is stuck, so Stuck is non-positive and its instance is not total.
data Stuck = Stuck (Field Int) Int deriving Generic
