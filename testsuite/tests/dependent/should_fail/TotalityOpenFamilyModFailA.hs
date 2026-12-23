{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, TypeFamilies, UndecidableInstances #-}
-- FB () is stuck here: its instance is in another module.
module TotalityOpenFamilyModFailA where

import TotalityOpenFamilyModFailClass

type instance FA () = BoxB
instance A () where ka a b = case a of BoxB -> kb @() b a
