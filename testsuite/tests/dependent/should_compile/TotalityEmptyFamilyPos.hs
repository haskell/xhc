{-# LANGUAGE DataKinds, DependentTypes, EmptyCase, TypeFamilies, UndecidableInstances #-}
-- Check that equationless user closed type families, local empty-equation
-- certified source tables, and non-withheld uninterpreted term families
-- (such as absurd and functions over indexed arguments) are not treated as
-- opaque in strict-positivity checking.
module TotalityEmptyFamilyPos where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (..))
import Data.Void (Void, absurd)
import TotalityEmptyFamilyPosLib (N (..), F (..), constImported)

-- 1. User closed type family with no equations.
type family Emp (x :: Type) :: Type where {}

data UsesEmp = MkUsesEmp (Emp Int)

-- 2. Closed type family referencing Data.Void.absurd (U:absurd).
data Sel = SelVoid | SelId

type family Ev (s :: Sel) (x :: Type) (v :: Void) :: Type where
  Ev 'SelVoid x v = absurd v
  Ev 'SelId   x v = x

data UsesEv (s :: Sel) (v :: Void) where
  MkUsesEv :: (Ev s Int v :~: Ev s Bool v) -> UsesEv s v

-- 2b. Closed type family referencing a local empty-domain function (T:myAbsurd).
data Empty

myAbsurd :: Empty -> a
myAbsurd e = case e of {}

type family EvLocal (s :: Sel) (x :: Type) (v :: Empty) :: Type where
  EvLocal 'SelVoid x v = myAbsurd v
  EvLocal 'SelId   x v = x

data UsesEvLocal (s :: Sel) (v :: Empty) where
  MkUsesEvLocal :: (EvLocal s Int v :~: EvLocal s Bool v) -> UsesEvLocal s v

-- 3. Local and imported uninterpreted term calls over an indexed argument.
constLocal :: forall {n :: N} {a}. a -> F n -> a
constLocal x _ = x

data UsesLocal (n :: N) a (spec :: F n -> a) (x :: a) where
  MkUsesLocal :: (foreach (i :: F n) -> constLocal x i :~: spec i) -> UsesLocal n a spec x

data UsesImported (n :: N) a (spec :: F n -> a) (x :: a) where
  MkUsesImported :: (foreach (i :: F n) -> constImported x i :~: spec i) -> UsesImported n a spec x

{-# TOTAL idUsesEmp #-}
idUsesEmp :: UsesEmp -> UsesEmp
idUsesEmp x = x

{-# TOTAL idUsesEv #-}
idUsesEv :: UsesEv s v -> UsesEv s v
idUsesEv x = x

{-# TOTAL idUsesEvLocal #-}
idUsesEvLocal :: UsesEvLocal s v -> UsesEvLocal s v
idUsesEvLocal x = x

{-# TOTAL idUsesLocal #-}
idUsesLocal :: UsesLocal n a spec x -> UsesLocal n a spec x
idUsesLocal x = x

{-# TOTAL idUsesImported #-}
idUsesImported :: UsesImported n a spec x -> UsesImported n a spec x
idUsesImported x = x
