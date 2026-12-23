{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, TypeFamilies, UndecidableInstances, UndecidableSuperClasses #-}
-- A type-level lambda or a superclass hides a cycle or a stuck family from the
-- check of an instance.
module TotalityLawfulInstancesFail where

import Data.Kind (Type)
import GHC.Matchability (U)

data Void

data App (a :: Type) (f :: a %U -> Type) (x :: a) = MkApp (f x)

-- 1. The lambda gives the datatype that closes the cycle.
type family R1 a :: Type
type Fun1 a = \(e :: Type) -> R1 a -> e

class K1 a where
  k1 :: App Type (Fun1 a) Void

data Box1 = K1 () => MkBox1

type instance R1 () = Box1

instance K1 () where
  k1 = MkApp (\b -> case b of MkBox1 -> case k1 @() of MkApp f -> f b)

{-# TOTAL bad1 #-}
bad1 :: Void
bad1 = case k1 @() of MkApp f -> f MkBox1

-- 2. The equation of a superclass gives the datatype. It mentions the subclass.
class K2 a where
  type R2 a :: Type
  k2 :: R2 a -> Void

class K2 a => C2 a where
  c2 :: R2 a -> Void

data Box2 = C2 () => MkBox2

instance K2 () where
  type R2 () = Box2
  k2 b = case b of MkBox2 -> c2 @() b

instance C2 () where
  c2 b = case b of MkBox2 -> k2 @() b

{-# TOTAL bad2 #-}
bad2 :: Void
bad2 = c2 @() MkBox2

-- 3. The family under the lambda is stuck at the type of the instance, so a
-- later equation can close the cycle.
type family Later a :: Type

type family R3 a :: Type
type Fun3 a = \(e :: Type) -> R3 a -> a -> a

class K3 a where
  k3 :: App Type (Fun3 a) Void

type instance R3 Int = Later Int

instance K3 Int where
  k3 = MkApp (\_ x -> x)

{-# TOTAL stuck3 #-}
stuck3 :: App Type (Fun3 Int) Void
stuck3 = via3 (0 :: Int)

via3 :: forall a. K3 a => a -> App Type (Fun3 a) Void
via3 _ = k3 @a

-- 4. The same behind a superclass.
class K3 a => C4 a where
  c4 :: a -> a

instance C4 Int where
  c4 x = x

viaSuper4 :: forall a. C4 a => a -> App Type (Fun3 a) Void
viaSuper4 _ = k3 @a

{-# TOTAL stuck4 #-}
stuck4 :: App Type (Fun3 Int) Void
stuck4 = viaSuper4 (0 :: Int)
