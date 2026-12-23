{-# LANGUAGE DependentTypes #-}
module NativeSourceTypeApp where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))
import GHC.Types (List)
import NativeSourceTypeAppProv (provId (..), provTypeId (..))

localId :: forall a. a -> a
localId x = x

localConst :: forall a b. a -> b -> a
localConst x _ = x

localTypeId :: Type -> Type
localTypeId x = x

n1 :: localId Int
n1 = 10

n2 :: localId @Type Int
n2 = 10

n4 :: localId @Type (List Int)
n4 = [1, 2, 3]

n5 :: localId @Type (Int -> Int)
n5 x = x

n6 :: localConst @Type @Type Int Bool
n6 = 10

n7 :: localId @Bool True :~: True
n7 = Refl

openLocal :: forall a. localId @Type a -> a
openLocal x = x

n8 :: localTypeId Int
n8 = 10

openLocalType :: forall a. localTypeId a -> a
openLocalType x = x

p1 :: provId Int
p1 = 10

p2 :: provId @Type Int
p2 = 10

p4 :: provId @Bool True :~: True
p4 = Refl

openProv :: forall a. provId @Type a -> a
openProv x = x

p5 :: provTypeId Int
p5 = 10

openProvType :: forall a. provTypeId a -> a
openProvType x = x
