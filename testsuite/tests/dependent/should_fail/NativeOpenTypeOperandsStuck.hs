{-# LANGUAGE DependentTypes, TypeFamilies #-}

-- An open or stuck operand of kind Type stays opaque. No call may decide
-- it, because F b can later reduce to Int, and a can be Int.
module NativeOpenTypeOperandsStuck where

import Data.Kind (Type)
import Data.Proxy (Proxy (..))
import Data.Type.Equality ((:~:) (Refl))

type family F (a :: Type) :: Type

localId :: forall a. a -> a
localId x = x

stuckId :: forall b. Proxy b -> localId @Type (F b) :~: Int
stuckId _ = Refl

rigidId :: forall a. Proxy a -> localId @Type a :~: Int
rigidId _ = Refl
