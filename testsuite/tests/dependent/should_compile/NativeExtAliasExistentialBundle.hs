{-# LANGUAGE ExistentialTypes #-}
module NativeExtAliasExistentialBundle where

import Data.Kind (Type)

type Box :: Type -> Type
data Box a where
  MkBox :: a -> Box a

typeId :: forall a -> a -> a
typeId _ x = x

packed :: exists a. Box a
packed = MkBox True
