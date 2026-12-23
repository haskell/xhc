{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes, GADTs, TypeFamilies, NoListTuplePuns #-}

-- A large elimination over a data family instance, used in a type of the
-- module that declares the instance.
module DataFamLargeElimLocal where

import Data.Kind (Type)
import Data.Proxy (Proxy)
import Data.Type.Equality ((:~:) (Refl))

data family DF a

data instance DF Bool = DT | DU Bool
data instance DF Int = DI

g :: DF Bool -> Type
g DT = Int
g (DU b) = Proxy b

h :: DF Int -> Type
h DI = Char

gc :: DF Bool -> Type
gc DT = Int
gc _ = Bool

-- A datatype uses a promoted constructor of the instance.
data SDF (x :: DF Bool) where
  SDT :: SDF DT

pg :: g DT :~: Int
pg = Refl

pgU :: forall (b :: Bool). g (DU b) :~: Proxy b
pgU = Refl

ph :: h DI :~: Char
ph = Refl

pgc :: forall (b :: Bool). gc (DU b) :~: Bool
pgc = Refl

ps :: SDF x -> g x :~: Int
ps SDT = Refl
