{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes, StandaloneDeriving, TypeFamilies, NoListTuplePuns #-}

-- The data family comes from another module. The instance, the large
-- elimination and its uses are in this module.
module DataFamLargeElimHead where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))
import DataFamLargeElimHeadLib

data instance DF Bool = DT | DU Bool

g :: DF Bool -> Type
g DT = Int
g (DU _) = Bool

pg :: g DT :~: Int
pg = Refl

pgU :: forall (b :: Bool). g (DU b) :~: Bool
pgU = Refl

-- A later batch still needs the standalone deriving declaration. The
-- instance head for Show T has no dependency on DF.
data T = MkT
deriving instance Show T

direct :: DF Bool -> Bool
direct DT = True
direct _  = null (show MkT)

type Direct = direct (DU True)

data Colour = Red | Green

viaConstructor :: Colour -> Bool
viaConstructor Red = True
viaConstructor _ = case DT of
  DT   -> null (show MkT)
  DU _ -> False

type ViaConstructor = viaConstructor Green

-- The wrapped type depends on the imported family head through its field.
data Wrapped = Wrap (DF Bool) | Empty

choose :: Wrapped -> Type
choose (Wrap DT) = Int
choose _ = Bool

pWrap :: choose (Wrap DT) :~: Int
pWrap = Refl

viaField :: Wrapped -> Bool
viaField Empty = True
viaField _     = null (show MkT)

type ViaField = viaField Empty
