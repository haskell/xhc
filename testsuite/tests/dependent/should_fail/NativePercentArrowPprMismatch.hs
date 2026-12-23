{-# LANGUAGE DataKinds, NoDependentTypes, TypeApplications, TypeOperators #-}
module NativePercentArrowPprMismatch where
import Data.Type.Equality ((:~:)(Refl))
import GHC.Exts (FUN, Multiplicity(One))
import GHC.Matchability (M, U)

bad :: FUN @M 'One Int Bool :~: FUN @U 'One Int Bool
bad = Refl
