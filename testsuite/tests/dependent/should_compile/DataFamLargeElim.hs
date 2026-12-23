{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes, TypeFamilies, NoListTuplePuns #-}

module DataFamLargeElim where

import Data.Proxy (Proxy)
import Data.Type.Equality ((:~:) (Refl))
import DataFamLargeElimLib

pg :: g DT :~: Int
pg = Refl

pgU :: g (DU False) :~: Char
pgU = Refl

pgc :: forall (b :: Bool). gc (DU b) :~: Bool
pgc = Refl

pgp :: forall (b :: Bool). gp (DPC b) :~: Proxy b
pgp = Refl

pgs :: gs (DSJ True) :~: Bool
pgs = Refl

pgh :: gh (MkH DT) :~: Int
pgh = Refl

pghU :: forall (b :: Bool). gh (MkH (DU b)) :~: Bool
pghU = Refl

pgv :: gv (MkH DT) :~: Proxy DT
pgv = Refl

pk :: forall (x :: DF Bool). k x True :~: Int
pk = Refl

pgi :: gi (DJ True) :~: Bool
pgi = Refl

pgq :: forall (b :: Bool). gq (DPC b) :~: Bool
pgq = Refl
