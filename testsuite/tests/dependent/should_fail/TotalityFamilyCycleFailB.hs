{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, TypeFamilies, UndecidableInstances #-}
module TotalityFamilyCycleFailB where

import TotalityFamilyCycleFailFams

type instance G () = F ()

toG :: F () -> G ()
toG x = x

fromG :: G () -> F ()
fromG x = x

type instance F Bool = G Bool

toFBool :: G Bool -> F Bool
toFBool x = x

fromFBool :: F Bool -> G Bool
fromFBool x = x

-- The application of G is an argument of a stuck application of Neg.
type instance F Int = Neg (P (G Int))

toFInt :: Neg (P (G Int)) -> F Int
toFInt x = x

fromFInt :: F Int -> Neg (P (G Int))
fromFInt x = x
