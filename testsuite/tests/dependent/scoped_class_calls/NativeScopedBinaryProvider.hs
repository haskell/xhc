{-# LANGUAGE DataKinds, DependentTypes, GADTs, ScopedTypeVariables #-}
module NativeScopedBinaryProvider
    (Tagged(..), tag, eqTagged, maxTagged, appendTagged, Select3, selectTagged) where

data Tagged (v :: a) where
    Tagged :: a -> Tagged (v :: a)

tag :: forall a. foreach (v :: a) -> Tagged v
tag v = Tagged @a @v v

eqTagged :: forall a. Eq a => foreach (x :: a) -> foreach (y :: a)
         -> Tagged (x == y)
eqTagged x y = tag (x == y)

maxTagged :: forall a. Ord a => foreach (x :: a) -> foreach (y :: a)
          -> Tagged (max x y)
maxTagged x y = tag (max x y)

appendTagged :: forall a. Semigroup a => foreach (x :: a) -> foreach (y :: a)
             -> Tagged (x <> y)
appendTagged x y = tag (x <> y)

class Select3 a where
    select3 :: Bool -> Bool -> a -> a

instance Select3 Bool where
    select3 x y z = (x && y) || z

selectTagged :: forall a. Select3 a => foreach (x :: Bool) -> foreach (y :: Bool)
             -> foreach (z :: a) -> Tagged (select3 x y z)
selectTagged x y z = tag (select3 x y z)
