{-# LANGUAGE DependentTypes #-}
module NativeSourceTypeAppFail where

import Data.Kind (Type)

localId :: forall a. a -> a
localId x = x

badKind :: localId @Int Bool
badKind = undefined

tooMany :: localId @Type @Bool Int
tooMany = undefined

localTypeId :: Type -> Type
localTypeId x = x

monoTypeApp :: localTypeId @Type Int
monoTypeApp = undefined
