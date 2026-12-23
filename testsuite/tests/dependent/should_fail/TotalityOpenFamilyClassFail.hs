{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, TypeFamilies, UndecidableInstances, UndecidableSuperClasses #-}

-- The methods of these classes use an open family. The class alone does not
-- show the cycle, but the equation of the instance does. Every closed proof
-- below loops, so none of them is total.
module TotalityOpenFamilyClassFail where

import Data.Kind (Constraint, Type)
import Data.Type.Equality ((:~:))

type Falso = Int :~: Bool

-- 1. The associated type is a box that holds the dictionary.
class K1 a where
  type R1 a
  k1 :: R1 a -> Falso
data Box1 = K1 () => Box1
instance K1 () where
  type R1 () = Box1
  k1 b = case b of Box1 -> k1 @() b

{-# TOTAL bad1 #-}
bad1 :: Falso
bad1 = k1 @() Box1

-- 2. The box takes the class as a parameter, so it does not name K2.
class K2 a where
  type R2 a
  k2 :: R2 a -> Falso
data Box2 (c :: Type -> Constraint) = c () => Box2
instance K2 () where
  type R2 () = Box2 K2
  k2 b = case b of Box2 -> k2 @() b

{-# TOTAL bad2 #-}
bad2 :: Falso
bad2 = k2 @() (Box2 :: Box2 K2)

-- 3. The instance of K3a reaches only K3b. The associated type of K3b is the
-- box with the dictionary of K3a.
class K3a a where
  type R3a a
  k3 :: R3a a -> Falso
class K3b a where
  type R3b a
  mk3 :: R3b a
data Box3b = K3b () => Box3b
data Box3a = K3a () => Box3a
instance K3a () where
  type R3a () = Box3b
  k3 b = case b of Box3b -> case mk3 @() of Box3a -> k3 @() b
instance K3b () where
  type R3b () = Box3a
  mk3 = Box3a

{-# TOTAL bad3 #-}
bad3 :: Falso
bad3 = k3 @() Box3b

-- 4. The open family is not associated with the class.
type family F4 a
class K4 a where k4 :: F4 a -> Falso
data Box4 = K4 () => Box4
type instance F4 () = Box4
instance K4 () where k4 b = case b of Box4 -> k4 @() b

{-# TOTAL bad4 #-}
bad4 :: Falso
bad4 = k4 @() Box4

-- 5. The family is a data family.
class K5 a where
  data R5 a
  k5 :: R5 a -> Falso
instance K5 () where
  data R5 () = K5 () => Box5
  k5 b = case b of Box5 -> k5 @() b

{-# TOTAL bad5 #-}
bad5 :: Falso
bad5 = k5 @() Box5

-- 6. The instance is polymorphic.
class K6 a where
  type R6 a
  k6 :: R6 a -> Falso
data Box6 a = K6 (Maybe a) => Box6
instance K6 (Maybe a) where
  type R6 (Maybe a) = Box6 a
  k6 b = case b of Box6 -> k6 @(Maybe a) b

{-# TOTAL bad6 #-}
bad6 :: Falso
bad6 = k6 @(Maybe ()) Box6

-- 7. The cycle goes through an instance argument. A family in the superclass
-- of L7 hides that argument.
newtype Id7 a = Id7 a
type family F7 a
class Neg7 a where neg7 :: a -> Falso
class K7 a where
  type R7 a
  k7 :: R7 a -> Falso
instance Neg7 a => K7 (Id7 a) where
  type R7 (Id7 a) = a
  k7 = neg7
class K7 (F7 a) => L7 a
data Box7 = L7 () => Box7
type instance F7 () = Id7 Box7
instance L7 ()
instance Neg7 Box7 where neg7 b = case b of Box7 -> k7 @(F7 ()) b

{-# TOTAL bad7 #-}
bad7 :: Falso
bad7 = neg7 Box7

-- 8. Another method is bottom. That failure must not hide the failure of the
-- dictionary itself from a function that uses only k8.
class K8 a where
  type R8 a
  k8   :: R8 a -> Falso
  junk :: a -> Falso
data Box8 = K8 () => Box8
instance K8 () where
  type R8 () = Box8
  k8 b = case b of Box8 -> k8 @() b
  junk _ = undefined

callK8 :: forall a. K8 a => R8 a -> Falso
callK8 b = k8 @a b

{-# TOTAL bad8 #-}
bad8 :: Box8 -> Falso
bad8 b = callK8 @() b
