{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, TypeFamilies, UndecidableInstances #-}
-- G Int is stuck here.
module TotalityLaterInstanceFailF where

import TotalityLaterInstanceFailDecls

type instance F Int = E2 -> Falso

mkD1 :: (E2 -> Falso) -> D1
mkD1 f = D1 f

unD1 :: D1 -> E2 -> Falso
unD1 (D1 f) = f
