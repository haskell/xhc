{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, TypeFamilies, UndecidableInstances #-}
module TotalityFamilyCycleFailFams where

import Data.Type.Equality ((:~:))

type Falso = Int :~: Bool

type family F a
type family G a

-- F Bool is stuck in this equation, to the left of an arrow.
type family Closed a where Closed () = F Bool -> Falso

mkClosed :: (F Bool -> Falso) -> Closed ()
mkClosed f = f

unClosed :: Closed () -> F Bool -> Falso
unClosed f = f

-- Neg uses its argument to the left of an arrow. P is positive in its argument.
type family Neg a
data P a = P a
