{-# LANGUAGE DataKinds, DependentTypes, MagicHash, NoListTuplePuns, PolyKinds, TypeApplications #-}
module HomEqUnliftedKindDeferred where

import Data.Kind (Type)
import GHC.Exts (Int#, TYPE)
import GHC.TypeError (ErrorMessage(Text), Unsatisfiable)

data Prox :: forall {r} (k :: TYPE r). k -> Type where
  MkProx :: forall {r} (k :: TYPE r) (a :: k). Prox a

badDefer :: Prox @Int# 0# -> Prox @Bool True
badDefer p = p

badUnsat :: Unsatisfiable (Text "mixed rep") => Prox @Int# 0# -> Prox @Bool True
badUnsat p = p
