{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, TypeFamilies, UndecidableInstances #-}
module TotalityOpenFamilyModFailClass where

import Data.Type.Equality ((:~:))

type Falso = Int :~: Bool

class K a where
  type R a
  k :: R a -> Falso

-- Two classes whose methods use both families.
type family FA a
type family FB a

class A a where ka :: FA a -> FB a -> Falso
class B a where kb :: FB a -> FA a -> Falso

data BoxA = A () => BoxA
data BoxB = B () => BoxB

-- A family that only a later module defines, inside two datatypes.
type family Late a
data Inner = Inner (Late Int)
data Outer = Outer Inner

class Neg a where neg :: a -> Falso
