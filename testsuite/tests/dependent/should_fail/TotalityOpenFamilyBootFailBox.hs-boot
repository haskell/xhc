{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, TypeFamilies, UndecidableInstances #-}
module TotalityOpenFamilyBootFailBox where

import TotalityOpenFamilyModFailClass (Falso)

data Box
elim :: Box -> Falso
