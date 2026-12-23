{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, NoListTuplePuns, StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Werror=non-total #-}
-- Mutual induction on sorted datatypes with post-field nominal equalities
-- and homogeneous retained result equalities passes totality checking.
module RetainedSortedRefineTotal where

import Data.Kind (Type)
import Data.Type.Equality ((:~:)(Refl))
import RetainedSortedRefineLib

totalTmEq :: forall (s :: Sort). foreach (t :: TmEq s)
          -> revTree (ShapeTmEq t) :~: RevShapeTmEq t
totalTmEq (VarEq _ _)  = Refl
totalTmEq (ConEq _ as) = case totalArgsEq as of
  Refl -> Refl

totalArgsEq :: forall (ss :: Sorts). foreach (as :: ArgsEq ss)
            -> revTree (ShapeArgsEq as) :~: RevShapeArgsEq as
totalArgsEq ANilEq = Refl
totalArgsEq (AConsEq t rest) = case totalTmEq t of
  Refl -> case totalArgsEq rest of
    Refl -> Refl

totalTmMix :: forall (s :: Sort). foreach (t :: TmMix s)
           -> revTree (ShapeTmMix t) :~: RevShapeTmMix t
totalTmMix (VarMix _ _)  = Refl
totalTmMix (ConMix _ as) = case totalArgsMix as of
  Refl -> Refl

totalArgsMix :: forall (ss :: Sorts). foreach (as :: ArgsMix ss)
             -> revTree (ShapeArgsMix as) :~: RevShapeArgsMix as
totalArgsMix ANilMix = Refl
totalArgsMix (AConsMix t rest) = case totalTmMix t of
  Refl -> case totalArgsMix rest of
    Refl -> Refl

type TotalResWitness :: forall (s :: Sort). TmRes s -> Type
data TotalResWitness t where
  TWVarRes :: TotalResWitness ('VarRes s x)
  TWConRes :: TotalArgsWitness as -> TotalResWitness ('ConRes o as)

type TotalArgsWitness :: forall (ss :: Sorts). ArgsRes ss -> Type
data TotalArgsWitness as where
  TWANilRes  :: TotalArgsWitness 'ANilRes
  TWAConsRes :: TotalResWitness t -> TotalArgsWitness as -> TotalArgsWitness ('AConsRes t as)

totalTmRes :: forall (s :: Sort). foreach (t :: TmRes s) -> TotalResWitness t
totalTmRes (VarRes _ _)  = TWVarRes
totalTmRes (ConRes _ as) = TWConRes (totalArgsRes as)

totalArgsRes :: forall (ss :: Sorts). foreach (as :: ArgsRes ss) -> TotalArgsWitness as
totalArgsRes ANilRes         = TWANilRes
totalArgsRes (AConsRes t rs) = TWAConsRes (totalTmRes t) (totalArgsRes rs)
