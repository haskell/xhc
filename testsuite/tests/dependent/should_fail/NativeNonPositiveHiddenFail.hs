{-# LANGUAGE DependentTypes, TypeFamilies, ExplicitNamespaces #-}

-- Recursive occurrences that the field types do not name.
module NativeNonPositiveHiddenFail where

import Data.Kind (Type)
import Data.Proxy (Proxy)
import Data.Type.Equality ((:~:))
import Type.Reflection (TypeRep)
import Data.Void (Void)
import GHC.Tuple (Unit)
import GHC.TypeNats (Nat, type (+))
import NativeNonPositiveHiddenProvider (NegW (..))

-- A closed type family hides the occurrence.
type family Self where
  Self = Fam

data Fam = MkFam (Self -> Void)

-- A large elimination hides the occurrence.
data Large where
  MkLarge :: foreach (u :: Bool) -> largeField u -> Large

largeField :: Bool -> Type
largeField True  = type (Large -> Large)
largeField False = type Bool

-- Another module can give an instance Open Int = OpenNeg.
type family Open a

data OpenNeg = MkOpenNeg (Open Int -> Void)

-- A GADT index can equate the existential c with Idx itself.
data Idx (a :: Type) where
  MkIdx :: (c (c Unit) -> Void) -> Idx (c Unit)

-- The same, with the application inside another TyCon.
newtype Ap c = Ap (c (c Unit))

data IdxAp (a :: Type) where
  MkIdxAp :: (Ap c -> Void) -> IdxAp (c Unit)

-- The newtype comes from another module.
data Imp = MkImp (NegW Imp)

-- Controls: declarations that must stay silent.
data Codens m a = Codens (forall b. (a -> m b) -> m b)

type family Pos where
  Pos = Int

data Safe = SafeNil | SafeCons Pos Safe

data N = Z | S N

-- The index determines n, but a type of kind N is not the type of a value.
data ByNat (m :: N) where
  MkByNat :: (Proxy n -> Bool) -> ByNat (S n)

-- A family application of kind Nat is not the type of a value.
data Plus (n :: Nat) = MkPlus (Proxy (n + 1) -> Bool)

-- The index determines x and y, but they occur only in strictly positive
-- positions.
data Elems (p :: Type -> Type) (a :: Type) where
  Elem :: p x -> Elems p (Maybe x)
  More :: p x -> Elems p y -> Elems p (Either x y)

-- Containers with an existential variable and with a retained field. Box is
-- not strictly positive, because its existential b is to the left of an
-- arrow; UsesBox and UsesDep are.
data Box a where
  Box :: b -> (b -> a) -> Box a

data UsesBox = UsesBox (Box UsesBox)

data Dep a where
  Dep :: foreach (u :: Bool) -> a -> Dep a

data UsesDep = UsesDep (Dep UsesDep)

-- Index variables whose kinds mention only data kinds hold no types.
data Fin (n :: N) where
  FZ :: Fin (S n)
  FS :: Fin n -> Fin (S n)

data UTerm (n :: N) where
  UVar :: Fin n -> UTerm n
  ULam :: UTerm (S n) -> UTerm n

type FinW :: forall (n :: N). Fin n -> Type
data FinW x where
  WFZ :: forall (m :: N). FinW (FZ :: Fin (S m))
  WFS :: forall (m :: N) (x :: Fin m). FinW x -> FinW (FS x)

type TermW :: forall (n :: N). UTerm n -> Type
data TermW t where
  WVar :: FinW x -> TermW (UVar x)
  WLam :: TermW b -> TermW (ULam b)

-- A data kind can carry a type: the index can make b equal to K BoxR.
data Kinded = K (Type -> Type)

data Tag (b :: Kinded)

type family ApK (b :: Kinded) :: Type where
  ApK (K c) = c (Tag (K c))

data BoxR (a :: Type) where
  MkBoxR :: (ApK b -> Void) -> BoxR (Tag b)

-- Evidence in a field can determine an existential variable too.
data EqS = forall b. MkEqS (b :~: EqS) (b -> N)

data RepS = forall b. MkRepS (TypeRep b) (b -> N)
