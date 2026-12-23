{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, TypeFamilies, UndecidableInstances #-}
-- The module of the instance sees Box only through a boot file, so it cannot
-- see that Box holds the dictionary. The instance must not be total.
module TotalityOpenFamilyBootFail where

import TotalityOpenFamilyModFailClass
import TotalityOpenFamilyBootFailBox
import TotalityOpenFamilyBootFailInst ()

{-# TOTAL bad #-}
bad :: Falso
bad = elim Box
