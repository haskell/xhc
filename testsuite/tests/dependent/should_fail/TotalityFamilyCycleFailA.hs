{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, TypeFamilies, UndecidableInstances #-}
module TotalityFamilyCycleFailA where

import Data.Type.Equality ((:~:) (..))
import TotalityFamilyCycleFailFams

type instance F () = G () -> Falso

mkF :: (G () -> Falso) -> F ()
mkF f = f

unF :: F () -> G () -> Falso
unF f = f

type instance Neg (P a) = a -> Falso

mkNeg :: (a -> Falso) -> Neg (P a)
mkNeg f = f

unNeg :: Neg (P a) -> a -> Falso
unNeg f = f

-- The application `F a` does not reduce. The local equality selects the equation.
unFAt :: a :~: () -> F a -> G () -> Falso
unFAt Refl f = f
