{-# LANGUAGE DataKinds, KindSignatures, Modifiers, NoDependentTypes, RankNTypes #-}
module NativeOpenMatchabilityFixed (Varianced) where
import Data.Kind (Type)
import GHC.Matchability (U)
data Var = Op
type Varianced = forall (var :: Var). @U Type
