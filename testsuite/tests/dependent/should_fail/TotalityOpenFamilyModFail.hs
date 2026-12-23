{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, TypeFamilies, UndecidableInstances #-}
-- No module sees the whole cycle at the instance. The recorded verdicts of the
-- instances must reject the proofs here.
module TotalityOpenFamilyModFail where

import TotalityOpenFamilyModFailClass
import TotalityOpenFamilyModFailA ()
import TotalityOpenFamilyModFailB ()
import TotalityOpenFamilyModFailLate ()

{-# TOTAL badSplit #-}
badSplit :: Falso
badSplit = ka @() BoxB BoxA

data Box = K () => Box
type instance Late Int = Box
instance Neg Outer where
  neg o = case o of Outer (Inner b) -> case b of Box -> k @() o

{-# TOTAL badLate #-}
badLate :: Falso
badLate = neg (Outer (Inner Box))
