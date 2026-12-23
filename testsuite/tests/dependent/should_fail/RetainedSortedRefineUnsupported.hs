{-# LANGUAGE DependentTypes, StandaloneKindSignatures #-}
module RetainedSortedRefineUnsupported where

import Data.Kind (Type)
import Data.Proxy (Proxy)

data Nat = Z | S Nat
data Sort = Expr | Ty
data Op = Add | Arr

sortOf :: Op -> Sort
sortOf Add = Expr
sortOf Arr = Ty

data Fin (n :: Nat) where
  FZ :: forall n. Fin (S n)

-- 1. Strict and unpacked fields on post-field equality constructors.
data Box = Box Int

data StrictEq (s :: Sort) where
  StrictEqLeaf :: StrictEq s
  StrictEqCon  :: foreach (o :: Op) -> (s ~ sortOf o) => !Nat -> StrictEq s

useStrictEq :: forall (s :: Sort). foreach (x :: StrictEq s) -> Proxy x
useStrictEq StrictEqLeaf      = error "leaf"
useStrictEq (StrictEqCon _ _) = error "con"

data UnpackEq (s :: Sort) where
  UnpackEqLeaf :: UnpackEq s
  UnpackEqCon  :: foreach (o :: Op) -> (s ~ sortOf o) => {-# UNPACK #-} !Box -> UnpackEq s

useUnpackEq :: forall (s :: Sort). foreach (x :: UnpackEq s) -> Proxy x
useUnpackEq UnpackEqLeaf      = error "leaf"
useUnpackEq (UnpackEqCon _ _) = error "con"

-- 2. Prefix and late existential type binders in retained constructors.
data PrefixEx (s :: Sort) where
  PrefixExLeaf :: PrefixEx s
  PrefixExCon  :: forall s a. foreach (o :: Op) -> a -> PrefixEx s

usePrefixEx :: forall (s :: Sort). foreach (x :: PrefixEx s) -> Proxy x
usePrefixEx PrefixExLeaf      = error "leaf"
usePrefixEx (PrefixExCon _ _) = error "con"

data ExTele (s :: Sort) where
  ExTeleLeaf :: ExTele s
  ExTeleCon  :: foreach (o :: Op) -> forall a. a -> ExTele s

useExTele :: forall (s :: Sort). foreach (x :: ExTele s) -> Proxy x
useExTele ExTeleLeaf      = error "leaf"
useExTele (ExTeleCon _ _) = error "con"

-- 3. Class-dictionary constraint in a post-field telescope.
class C (o :: Op) where
  tagC :: Proxy o -> Int

data DictTele (s :: Sort) where
  DictTeleLeaf :: DictTele s
  DictTeleCon  :: foreach (o :: Op) -> C o => Nat -> DictTele s

useDictTele :: forall (s :: Sort). foreach (x :: DictTele s) -> Proxy x
useDictTele DictTeleLeaf      = error "leaf"
useDictTele (DictTeleCon _ _) = error "con"

-- 4. Heterogeneous transported result proof (dataConRetainedResultProofs).
type AtHet :: forall (n :: Nat) -> Fin n -> Type
data AtHet n i where
  AtHet :: foreach (n :: Nat) -> forall (i :: Fin n) -> AtHet n i

useAtHet :: forall (n :: Nat) (i :: Fin n). foreach (x :: AtHet n i) -> Proxy x
useAtHet (AtHet _ _) = error "at"
