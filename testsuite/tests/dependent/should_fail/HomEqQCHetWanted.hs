{-# LANGUAGE PolyKinds, QuantifiedConstraints, TypeFamilies, TypeOperators #-}
module HomEqQCHetWanted where

import Data.Kind (Type)
import Data.Type.Equality ((:~~:)(..), type (~~))

type family F a :: k

f :: (forall k1 k2 (a :: k1) (b :: k2). a ~~ b)
  => (F Int :: Type) :~~: (F Bool :: Type -> Type)
f = HRefl
