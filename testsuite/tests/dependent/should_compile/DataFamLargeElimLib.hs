{-# LANGUAGE DataKinds, DependentTypes, GADTs, TypeFamilies, NoListTuplePuns #-}

-- Large eliminations over data family instances. DataFamLargeElim uses
-- their rows from another module.
module DataFamLargeElimLib where

import Data.Kind (Type)
import Data.Proxy (Proxy)

data family DF a

data instance DF Bool = DT | DU Bool

g :: DF Bool -> Type
g DT = Int
g (DU True) = Bool
g (DU False) = Char

-- A catch-all row expands into the constructors of the instance.
gc :: DF Bool -> Type
gc DT = Int
gc _ = Bool

-- A parametric instance.
data family DP a

data instance DP (Maybe b) = DPN | DPC b

gp :: DP (Maybe Bool) -> Type
gp DPN = Int
gp (DPC b) = Proxy b

-- An instance with a strict field.
data family DS a

data instance DS Bool = DSN | DSJ !Bool

gs :: DS Bool -> Type
gs DSN = Int
gs _ = Bool

-- A field of an ordinary datatype has an instance type.
data H = MkH (DF Bool)

gh :: H -> Type
gh (MkH DT) = Int
gh _ = Bool

-- A row variable has an instance type.
gv :: H -> Type
gv (MkH x) = Proxy x

-- The function does not match the parameter of the instance type.
k :: DF Bool -> Bool -> Type
k _ True = Int
k _ False = Bool

-- An instance in GADT syntax.
data instance DF Int where
  DI :: DF Int
  DJ :: Bool -> DF Int

gi :: DF Int -> Type
gi DI = Int
gi (DJ _) = Bool

-- A domain with a type variable in the instance argument.
gq :: forall b. DP (Maybe b) -> Type
gq DPN = Int
gq (DPC _) = Bool
