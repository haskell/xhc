{-# LANGUAGE AllowAmbiguousTypes, DataKinds, DependentTypes, NoListTuplePuns #-}

-- Calls of a case-defined large elimination that must stay stuck.
module LargeElimCaseOfFail where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))

data B = B1 | B2

pc :: B -> Type
pc x = case x of
  B1 -> Int
  B2 -> Bool

-- A rigid argument.
rPc :: forall (b :: B). pc b :~: Int
rPc = Refl
