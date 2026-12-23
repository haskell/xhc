{-# LANGUAGE AllowAmbiguousTypes, DependentTypes #-}

-- Neither sizeEx nor sizeStrict has a table, so neither reduces in types.
module RetainedTeleProofFail where

import Data.Type.Equality ((:~:) (Refl))
import RetainedTeleProofFailLib

exFail :: forall (s :: Sort) (o :: Op) (x :: Nat).
          sizeEx ('ExCon @s o x) :~: Z
exFail = Refl

strictFail :: forall (s :: Sort) (n :: Nat).
              sizeStrict ('LazyCon @s n) :~: n
strictFail = Refl
