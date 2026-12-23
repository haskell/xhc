{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, TypeFamilies, UndecidableInstances #-}
-- F () is visible here. This module does not use Box.
module TotalityLaterInstanceFailK where

import TotalityLaterInstanceFailDecls

type instance F () = W

mkD :: W -> D
mkD w = D w

unD :: D -> W
unD (D w) = w

instance K D where k d = d
