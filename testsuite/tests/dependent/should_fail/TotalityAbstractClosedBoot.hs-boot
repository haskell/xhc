{-# LANGUAGE TypeFamilies #-}
module TotalityAbstractClosedBoot where

import Data.Kind (Type)

type family AbsClosed (x :: Type) :: Type where ..
