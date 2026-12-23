{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, StandaloneKindSignatures #-}
-- Ill-typed nominal equalities and unsupported retained constructors are
-- rejected when passed directly as retained arguments.
module RetainedSortedConArgFail where

import Data.Kind (Type)
import Data.Proxy (Proxy(..))
import RetainedSortedRefineLib

data Fin (n :: Nat) where
  FZ :: forall n. Fin (S n)

-- 1. Ill-typed post-field equality (Add has sort Expr, not Ty).
useTmEq :: forall (s :: Sort). foreach (t :: TmEq s) -> Proxy t
useTmEq _ = Proxy

badSortEq :: Bool
badSortEq = case useTmEq @Ty (ConEq Add (AConsEq (VarEq HasExpr Z) (AConsEq (VarEq HasExpr Z) ANilEq))) of
  Proxy -> True

-- 2. Strict field on a post-field equality constructor.
data StrictEq (s :: Sort) where
  StrictEqCon :: foreach (o :: Op) -> (s ~ sortOf o) => !Nat -> StrictEq s

useStrictEq :: forall (s :: Sort). foreach (x :: StrictEq s) -> Proxy x
useStrictEq _ = Proxy

badStrictEq :: Bool
badStrictEq = case useStrictEq @Expr (StrictEqCon Add Z) of Proxy -> True

-- 3. Post-field class dictionary constraint.
class C (o :: Op) where
  tagC :: Proxy o -> Int

instance C Add where
  tagC _ = 0

data DictTele (s :: Sort) where
  DictTeleCon :: foreach (o :: Op) -> C o => Nat -> DictTele s

useDictTele :: forall (s :: Sort). foreach (x :: DictTele s) -> Proxy x
useDictTele _ = Proxy

badDictTele :: Bool
badDictTele = case useDictTele @Expr (DictTeleCon Add Z) of Proxy -> True

-- 4. Late existential type binder in a retained constructor.
data ExTele (s :: Sort) where
  ExTeleCon :: foreach (o :: Op) -> forall a. a -> ExTele s

useExTele :: forall (s :: Sort). foreach (x :: ExTele s) -> Proxy x
useExTele _ = Proxy

badExTele :: Bool
badExTele = case useExTele @Expr (ExTeleCon Add Z) of Proxy -> True

-- 5. Heterogeneous transported result proof (dataConRetainedResultProofs).
type AtHet :: forall (n :: Nat) -> Fin n -> Type
data AtHet n i where
  AtHet :: foreach (n :: Nat) -> forall (i :: Fin n) -> AtHet n i

useAtHet :: forall (n :: Nat) (i :: Fin n). foreach (x :: AtHet n i) -> Proxy x
useAtHet _ = Proxy

badAtHet :: Bool
badAtHet = case useAtHet @(S Z) @FZ (AtHet (S Z) FZ) of Proxy -> True
