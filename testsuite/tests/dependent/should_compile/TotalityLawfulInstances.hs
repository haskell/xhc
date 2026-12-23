{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, TypeFamilies, UndecidableInstances #-}
-- Classes of algebraic laws. Open families give the operations, and a type-level
-- lambda or a superclass mentions them. At each instance, all families reduce.
module TotalityLawfulInstances where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (..))
import GHC.Matchability (U)

data Nat = Z | S Nat

data Some (a :: Type) (b :: a %U -> Type) = forall (x :: a). MkSome (b x)

-- 1. A lambda in an argument of a datatype.
type family Unit (w :: Type) :: w
type family Op (w :: Type) (x :: w) (y :: w) :: w

type IsUnit (w :: Type) = \(e :: w) -> e :~: Unit w

class LawfulMonoid (w :: Type) where
  hasUnit :: Some w (IsUnit w)
  rightUnit :: forall (x :: w). Op w x (Unit w) :~: Op w x (Unit w)

type instance Unit Nat = 'Z
type instance Op Nat x y = x

instance LawfulMonoid Nat where
  hasUnit = MkSome @_ @_ @'Z Refl
  rightUnit = Refl

type instance Unit [a] = '[]
type instance Op [a] x y = y

instance LawfulMonoid [a] where
  hasUnit = MkSome @_ @_ @'[] Refl
  rightUnit = Refl

-- 2. A lambda in an argument of a family.
type family Spec (m :: Type -> Type) (a :: Type) :: Type
type family Pure (m :: Type -> Type) (a :: Type) (x :: a) :: Spec m a
type family Bind (m :: Type -> Type) (a :: Type) (b :: Type) (x :: Spec m a) (k :: a %U -> Spec m b) :: Spec m b

type PureFun (m :: Type -> Type) (a :: Type) = \(x :: a) -> Pure m a x

class LawfulMonad (m :: Type -> Type) where
  leftUnit :: forall a b (x :: a) (k :: a %U -> Spec m b). Bind m a b (Pure m a x) k :~: k x
  rightPure :: forall a (x :: a). Bind m a a (Pure m a x) (PureFun m a) :~: Pure m a x

type family BindMaybe (x :: Maybe a) (k :: a %U -> Maybe b) :: Maybe b where
  BindMaybe 'Nothing k = 'Nothing
  BindMaybe ('Just x) k = k x

type instance Spec Maybe a = Maybe a
type instance Pure Maybe a x = 'Just x
type instance Bind Maybe a b x k = BindMaybe x k

instance LawfulMonad Maybe where
  leftUnit = Refl
  rightPure = Refl

-- 3. The families are in a superclass.
type family Throw (m :: Type -> Type) (a :: Type) :: Spec m a
type instance Throw Maybe a = 'Nothing

class LawfulMonad m => LawfulError (m :: Type -> Type) where
  leftZero :: forall a b (k :: a %U -> Spec m b). Bind m a b (Throw m a) k :~: Throw m b

instance LawfulError Maybe where
  leftZero = Refl

-- These functions take the dictionary, so each use needs a positive instance.
unit :: LawfulMonoid w => Some w (IsUnit w)
unit = hasUnit

purePure :: forall m a (x :: a). LawfulMonad m => Bind m a a (Pure m a x) (PureFun m a) :~: Pure m a x
purePure = rightPure @m @a @x

pureError :: forall m a (x :: a). LawfulError m => Bind m a a (Pure m a x) (PureFun m a) :~: Pure m a x
pureError = purePure @m @a @x

{-# TOTAL unitNat #-}
unitNat :: Some Nat (IsUnit Nat)
unitNat = unit

{-# TOTAL unitList #-}
unitList :: Some [a] (IsUnit [a])
unitList = unit

{-# TOTAL pureMaybe #-}
pureMaybe :: forall a (x :: a). Bind Maybe a a ('Just x) (PureFun Maybe a) :~: 'Just x
pureMaybe = purePure @Maybe @a @x

{-# TOTAL errorMaybe #-}
errorMaybe :: forall a (x :: a). Bind Maybe a a ('Just x) (PureFun Maybe a) :~: 'Just x
errorMaybe = pureError @Maybe @a @x
