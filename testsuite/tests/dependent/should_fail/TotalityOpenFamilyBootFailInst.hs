{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, TypeFamilies, UndecidableInstances #-}
module TotalityOpenFamilyBootFailInst where

import TotalityOpenFamilyModFailClass
import {-# SOURCE #-} TotalityOpenFamilyBootFailBox

-- Box is abstract here.
instance K () where
  type R () = Box
  k = elim
