{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, TypeFamilies, UndecidableInstances #-}
module TotalityFamilyCycleFailC where

import TotalityFamilyCycleFailFams

type instance G Bool = Closed ()

toGBool :: Closed () -> G Bool
toGBool x = x

fromGBool :: G Bool -> Closed ()
fromGBool x = x

type instance G Int = F Int

toGInt :: F Int -> G Int
toGInt x = x

fromGInt :: G Int -> F Int
fromGInt x = x
