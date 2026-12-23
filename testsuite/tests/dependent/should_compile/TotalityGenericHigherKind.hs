{-# LANGUAGE DependentTypes, DeriveGeneric, MagicHash, PolyKinds, TypeFamilies #-}
-- The Rep of these types applies a type constructor that is a parameter of the
-- datatype. It only gives the field types, so the instances stay total.
module TotalityGenericHigherKind where

import Data.Kind (Type)
import GHC.Exts (Char#)
import GHC.Generics

data T (f :: Type -> Type) = MkT (f Int) [f Bool] deriving Generic

{-# TOTAL tripT #-}
tripT :: T f -> T f
tripT x = to (from x)

data H (f :: Type -> Type) a = MkH (f (Maybe a)) deriving (Generic, Generic1)

{-# TOTAL tripH #-}
tripH :: H f a -> H f a
tripH x = to (from x)

{-# TOTAL tripH1 #-}
tripH1 :: Functor f => H f a -> H f a
tripH1 x = to1 (from1 x)

newtype App (f :: k -> Type) a = MkApp (f a) deriving (Generic, Generic1)

{-# TOTAL tripApp #-}
tripApp :: App f a -> App f a
tripApp x = to (from x)

{-# TOTAL tripApp1 #-}
tripApp1 :: App f a -> App f a
tripApp1 x = to1 (from1 x)

{-# TOTAL field #-}
field :: Rep (App f a) x -> f a
field (M1 (M1 (M1 (K1 y)))) = y

data Both (f :: Type -> Type) (g :: Type -> Type) a = MkBoth (f a) | MkOther (g a) a deriving (Generic, Generic1)

{-# TOTAL tripBoth #-}
tripBoth :: Both f g a -> Both f g a
tripBoth x = to (from x)

{-# TOTAL tripBoth1 #-}
tripBoth1 :: Both f g a -> Both f g a
tripBoth1 x = to1 (from1 x)

newtype Arrow (m :: Type -> Type) a b = MkArrow (a -> m b) deriving Generic

{-# TOTAL tripArrow #-}
tripArrow :: Arrow m a b -> Arrow m a b
tripArrow x = to (from x)

newtype Tag a b = MkTag a deriving (Generic, Generic1)

{-# TOTAL tripTag #-}
tripTag :: Tag a b -> Tag a b
tripTag x = to1 (from1 x)

-- The field uses a data family, which is not saturated in the Rep.
data Prim = MkPrim Char# deriving Generic

{-# TOTAL tripPrim #-}
tripPrim :: Prim -> Prim
tripPrim x = to (from x)

{-# TOTAL equal #-}
equal :: T f -> T f
equal x = trip x
  where
    trip :: Generic a => a -> a
    trip y = to (from y)
