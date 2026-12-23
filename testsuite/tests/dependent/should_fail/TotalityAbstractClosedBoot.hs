{-# LANGUAGE TypeFamilies #-}
module TotalityAbstractClosedBoot where

import Data.Kind (Type)
import Data.Void (Void)
import TotalityAbstractClosedFail (BadAbstract)

type family AbsClosed (x :: Type) :: Type where
  AbsClosed _ = BadAbstract -> Void
