{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, TypeFamilies, UndecidableInstances #-}
-- F Int is stuck here.
module TotalityLaterInstanceFailG where

import TotalityLaterInstanceFailDecls

type instance G Int = E1

mkD2 :: E1 -> D2
mkD2 x = D2 x

unD2 :: D2 -> E1
unD2 (D2 x) = x
