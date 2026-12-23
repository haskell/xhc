{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, TypeFamilies, UndecidableInstances #-}
-- FA () is stuck here: its instance is in another module.
module TotalityOpenFamilyModFailB where

import TotalityOpenFamilyModFailClass

type instance FB () = BoxA
instance B () where kb b a = case b of BoxA -> ka @() a b
