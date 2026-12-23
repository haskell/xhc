{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, TypeFamilies, UndecidableInstances #-}
module TotalityOpenFamilyBootFailBox where

import TotalityOpenFamilyModFailClass
import TotalityOpenFamilyBootFailInst ()

data Box = K () => Box

elim :: Box -> Falso
elim b = case b of Box -> k @() b
