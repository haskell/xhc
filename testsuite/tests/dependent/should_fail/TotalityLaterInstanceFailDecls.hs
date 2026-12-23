{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, TypeFamilies, UndecidableInstances #-}
module TotalityLaterInstanceFailDecls where

import Data.Type.Equality ((:~:))

type Falso = Int :~: Bool

-- F () and G () are stuck here, so D, D1 and D2 are non-positive.
type family F a
type family G a

data D = D (F ())
data D1 = D1 (F Int)
data D2 = D2 (G Int)

-- Wrappers that do not name a family.
data E1 = E1 D1
data E2 = E2 D2

-- K and Box lead back to D only through an equation for F ().
class K a where k :: a -> D
data Box = Box (forall a. K a => a -> Falso)
data W = W Box

mkW :: (forall a. K a => a -> Falso) -> W
mkW f = W (Box f)

unW :: K a => W -> a -> Falso
unW (W (Box f)) x = f x
