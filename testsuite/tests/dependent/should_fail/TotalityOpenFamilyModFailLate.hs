{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, TypeFamilies, UndecidableInstances #-}
-- The type of the dictionary reaches Late Int through two datatypes. No
-- constructor of these datatypes occurs here.
module TotalityOpenFamilyModFailLate where

import TotalityOpenFamilyModFailClass

instance Neg Outer => K () where
  type R () = Outer
  k = neg
