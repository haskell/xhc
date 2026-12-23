{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, NoListTuplePuns, StandaloneKindSignatures #-}
-- Dependent branch refinement on sorted datatypes with post-field nominal
-- equalities and homogeneous retained result equalities.
module RetainedSortedRefine
  ( isVarEqCheck, lawTmEq, lawArgsEq, lawTmEqE, lawArgsEqE
  , TmEqShape(..), tmEqShape, checkOwnEq, checkWrappedEq
  , lawTmMix, lawArgsMix, lawTmMixE, lawArgsMixE
  , TmMixShape(..), tmMixShape, checkOwnMix
  , TmResWitness(..), ArgsResWitness(..), witnessTmRes, witnessArgsRes
  , witnessTmResE, witnessArgsResE, checkOwnRes, checkOwnResHet
  , lawTmTrail, lawTmTrailE, TmTrailShape(..), tmTrailShape, checkOwnTrail
  , BothShape(..), bothShape, checkBoth
  ) where

import Data.Kind (Type)
import Data.Type.Equality ((:~:)(Refl), (:~~:)(HRefl))
import RetainedSortedRefineLib

-- 1. Ordinary Var with post-field nominal equality Con (case and equations).
isVarEqCheck :: forall (s :: Sort). foreach (t :: TmEq s) -> Bool
isVarEqCheck t = case t of
  VarEq _ _ -> case (Refl :: IsVarEq t :~: True) of Refl -> True
  ConEq _ _ -> case (Refl :: IsVarEq t :~: False) of Refl -> False

lawTmEq :: forall (s :: Sort). foreach (t :: TmEq s)
        -> revTree (ShapeTmEq t) :~: RevShapeTmEq t
lawTmEq t = case t of
  VarEq _ _  -> Refl
  ConEq _ as -> case lawArgsEq as of
    Refl -> Refl

lawArgsEq :: forall (ss :: Sorts). foreach (as :: ArgsEq ss)
          -> revTree (ShapeArgsEq as) :~: RevShapeArgsEq as
lawArgsEq as = case as of
  ANilEq -> Refl
  AConsEq t rest -> case lawTmEq t of
    Refl -> case lawArgsEq rest of
      Refl -> Refl

lawTmEqE :: forall (s :: Sort). foreach (t :: TmEq s)
         -> revTree (ShapeTmEq t) :~: RevShapeTmEq t
lawTmEqE (VarEq _ _)  = Refl
lawTmEqE (ConEq _ as) = case lawArgsEqE as of
  Refl -> Refl

lawArgsEqE :: forall (ss :: Sorts). foreach (as :: ArgsEq ss)
           -> revTree (ShapeArgsEq as) :~: RevShapeArgsEq as
lawArgsEqE ANilEq = Refl
lawArgsEqE (AConsEq t rest) = case lawTmEqE t of
  Refl -> case lawArgsEqE rest of
    Refl -> Refl

type TmEqShape :: forall (s :: Sort). TmEq s -> Type
data TmEqShape t where
  VarEqShape :: TmEqShape ('VarEq h x)
  ConEqShape :: TmEqShape ('ConEq o as)

tmEqShape :: forall (s :: Sort). foreach (t :: TmEq s) -> TmEqShape t
tmEqShape (VarEq _ _) = VarEqShape
tmEqShape (ConEq _ _) = ConEqShape

needConEq :: foreach (o :: Op) (t :: TmEq (sortOf o)) (as :: ArgsEq (arity o))
          -> (t :~: 'ConEq o as) -> Bool
needConEq _ _ _ Refl = True

checkOwnEq :: forall (s :: Sort). foreach (t :: TmEq s) -> Bool
checkOwnEq t = case t of
  VarEq _ _  -> True
  ConEq o as -> needConEq o t as Refl

checkWrappedEq :: forall (s :: Sort). foreach (t :: TmEq s) -> Bool
checkWrappedEq t = case t of
  ConEq !(o :: Op) !(as :: ArgsEq (arity o)) | True -> needConEq o t as Refl
  _ -> True

-- 2. Retained-result Var with post-field nominal equality Con.
lawTmMix :: forall (s :: Sort). foreach (t :: TmMix s)
         -> revTree (ShapeTmMix t) :~: RevShapeTmMix t
lawTmMix t = case t of
  VarMix _ _  -> Refl
  ConMix _ as -> case lawArgsMix as of
    Refl -> Refl

lawArgsMix :: forall (ss :: Sorts). foreach (as :: ArgsMix ss)
           -> revTree (ShapeArgsMix as) :~: RevShapeArgsMix as
lawArgsMix as = case as of
  ANilMix -> Refl
  AConsMix t rest -> case lawTmMix t of
    Refl -> case lawArgsMix rest of
      Refl -> Refl

lawTmMixE :: forall (s :: Sort). foreach (t :: TmMix s)
          -> revTree (ShapeTmMix t) :~: RevShapeTmMix t
lawTmMixE (VarMix _ _)  = Refl
lawTmMixE (ConMix _ as) = case lawArgsMixE as of
  Refl -> Refl

lawArgsMixE :: forall (ss :: Sorts). foreach (as :: ArgsMix ss)
            -> revTree (ShapeArgsMix as) :~: RevShapeArgsMix as
lawArgsMixE ANilMix = Refl
lawArgsMixE (AConsMix t rest) = case lawTmMixE t of
  Refl -> case lawArgsMixE rest of
    Refl -> Refl

type TmMixShape :: forall (s :: Sort). TmMix s -> Type
data TmMixShape t where
  VarMixShape :: TmMixShape ('VarMix s x)
  ConMixShape :: TmMixShape ('ConMix o as)

tmMixShape :: forall (s :: Sort). foreach (t :: TmMix s) -> TmMixShape t
tmMixShape (VarMix _ _) = VarMixShape
tmMixShape (ConMix _ _) = ConMixShape

needVarMix :: foreach (s :: Sort) (t :: TmMix s) (x :: Nat) -> (t :~: 'VarMix s x) -> Bool
needVarMix _ _ _ Refl = True

needConMix :: foreach (o :: Op) (t :: TmMix (sortOf o)) (as :: ArgsMix (arity o))
           -> (t :~: 'ConMix o as) -> Bool
needConMix _ _ _ Refl = True

checkOwnMix :: forall (s :: Sort). foreach (t :: TmMix s) -> Bool
checkOwnMix t = case t of
  VarMix s' x -> needVarMix s' t x Refl
  ConMix o as -> needConMix o t as Refl

-- 3. Retained-result Var and computed-result Con.
type TmResWitness :: forall (s :: Sort). TmRes s -> Type
data TmResWitness t where
  WVarRes :: TmResWitness ('VarRes s x)
  WConRes :: ArgsResWitness as -> TmResWitness ('ConRes o as)

type ArgsResWitness :: forall (ss :: Sorts). ArgsRes ss -> Type
data ArgsResWitness as where
  WANilRes  :: ArgsResWitness 'ANilRes
  WAConsRes :: TmResWitness t -> ArgsResWitness as -> ArgsResWitness ('AConsRes t as)

witnessTmRes :: forall (s :: Sort). foreach (t :: TmRes s) -> TmResWitness t
witnessTmRes t = case t of
  VarRes _ _  -> WVarRes
  ConRes _ as -> WConRes (witnessArgsRes as)

witnessArgsRes :: forall (ss :: Sorts). foreach (as :: ArgsRes ss) -> ArgsResWitness as
witnessArgsRes as = case as of
  ANilRes -> WANilRes
  AConsRes t rest -> WAConsRes (witnessTmRes t) (witnessArgsRes rest)

witnessTmResE :: forall (s :: Sort). foreach (t :: TmRes s) -> TmResWitness t
witnessTmResE (VarRes _ _)  = WVarRes
witnessTmResE (ConRes _ as) = WConRes (witnessArgsResE as)

witnessArgsResE :: forall (ss :: Sorts). foreach (as :: ArgsRes ss) -> ArgsResWitness as
witnessArgsResE ANilRes         = WANilRes
witnessArgsResE (AConsRes t rs) = WAConsRes (witnessTmResE t) (witnessArgsResE rs)

needVarRes :: foreach (s :: Sort) (t :: TmRes s) (x :: Nat) -> (t :~: 'VarRes s x) -> Bool
needVarRes _ _ _ Refl = True

needConRes :: foreach (o :: Op) (t :: TmRes (sortOf o)) (as :: ArgsRes (arity o))
           -> (t :~: 'ConRes o as) -> Bool
needConRes _ _ _ Refl = True

checkOwnRes :: forall (s :: Sort). foreach (t :: TmRes s) -> Bool
checkOwnRes t = case t of
  VarRes s' x -> needVarRes s' t x Refl
  ConRes o as -> needConRes o t as Refl

needConResHet :: forall (s :: Sort).
                 foreach (t :: TmRes s) (o :: Op) (as :: ArgsRes (arity o))
              -> (t :~~: 'ConRes o as) -> Bool
needConResHet _ _ _ HRefl = True

checkOwnResHet :: forall (s :: Sort). foreach (t :: TmRes s) -> Bool
checkOwnResHet t = case t of
  VarRes _ _  -> True
  ConRes o as -> needConResHet t o as HRefl

-- 4. Trailing post-field nominal equality.
lawTmTrail :: forall (s :: Sort). foreach (t :: TmTrail s)
           -> revTree (ShapeTmTrail t) :~: RevShapeTmTrail t
lawTmTrail t = case t of
  VarTrail _ _  -> Refl
  ConTrail _ as -> case lawArgsEq as of
    Refl -> Refl

lawTmTrailE :: forall (s :: Sort). foreach (t :: TmTrail s)
            -> revTree (ShapeTmTrail t) :~: RevShapeTmTrail t
lawTmTrailE (VarTrail _ _)  = Refl
lawTmTrailE (ConTrail _ as) = case lawArgsEqE as of
  Refl -> Refl

type TmTrailShape :: forall (s :: Sort). TmTrail s -> Type
data TmTrailShape t where
  VarTrailShape :: TmTrailShape ('VarTrail h x)
  ConTrailShape :: TmTrailShape ('ConTrail o as)

tmTrailShape :: forall (s :: Sort). foreach (t :: TmTrail s) -> TmTrailShape t
tmTrailShape (VarTrail _ _) = VarTrailShape
tmTrailShape (ConTrail _ _) = ConTrailShape

needConTrail :: foreach (o :: Op) (t :: TmTrail (sortOf o)) (as :: ArgsEq (arity o))
             -> (t :~: 'ConTrail o as) -> Bool
needConTrail _ _ _ Refl = True

checkOwnTrail :: forall (s :: Sort). foreach (t :: TmTrail s) -> Bool
checkOwnTrail t = case t of
  VarTrail _ _  -> True
  ConTrail o as -> needConTrail o t as Refl

-- 5. Combined post-field equality with retained result equality and multiple
-- post-field equalities.
type BothShape :: forall (m :: Nat) (s :: Sort). BothTm m s -> Type
data BothShape t where
  SBase :: BothShape ('BothBase s x)
  SCon  :: BothShape ('BothCon o x :: BothTm (S Z) (sortOf o))
  STwo  :: BothShape ('BothTwo o n :: BothTm (S n) (sortOf o))

bothShape :: forall (m :: Nat) (s :: Sort). foreach (t :: BothTm m s) -> BothShape t
bothShape t = case t of
  BothBase _ _ -> SBase
  BothCon  _ _ -> SCon
  BothTwo  _ _ -> STwo

needBothCon :: foreach (o :: Op) (x :: Nat) (t :: BothTm (S Z) (sortOf o))
            -> (t :~: 'BothCon o x) -> Bool
needBothCon _ _ _ Refl = True

needBothTwo :: foreach (o :: Op) (n :: Nat) (t :: BothTm (S n) (sortOf o))
            -> (t :~: 'BothTwo o n) -> Bool
needBothTwo _ _ _ Refl = True

checkBoth :: forall (m :: Nat) (s :: Sort). foreach (t :: BothTm m s) -> Bool
checkBoth t = case t of
  BothBase _ _ -> True
  BothCon o x  -> needBothCon o x t Refl
  BothTwo o n  -> needBothTwo o n t Refl
