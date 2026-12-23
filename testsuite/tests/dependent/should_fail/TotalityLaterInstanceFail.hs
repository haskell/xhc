{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, TypeFamilies, UndecidableInstances #-}
-- A datatype with a stuck field is non-positive in its own module. A module
-- that sees the equation must not accept the datatype: no module sees the whole
-- cycle, and both proofs loop.
module TotalityLaterInstanceFail where

import TotalityLaterInstanceFailDecls
import TotalityLaterInstanceFailK
import TotalityLaterInstanceFailF
import TotalityLaterInstanceFailG

-- The cycle goes through a class constraint.
useK :: K a => a -> Falso
useK x = unW (unD (k x)) x

{-# TOTAL badClass #-}
badClass :: Falso
badClass = useK (mkD (mkW useK))

-- The cycle goes through datatypes only. Two modules have one equation each.
useD1 :: D1 -> Falso
useD1 x = unD1 x (E2 (mkD2 (E1 x)))

{-# TOTAL badData #-}
badData :: Falso
badData = useD1 (mkD1 (\e2 -> case e2 of E2 d2 -> case unD2 d2 of E1 d1 -> useD1 d1))
