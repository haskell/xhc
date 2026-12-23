{-# LANGUAGE AllowAmbiguousTypes, DependentTypes, NoListTuplePuns, StandaloneKindSignatures, TypeFamilies #-}
-- Retained constructors with post-field nominal equalities and homogeneous
-- retained result equalities can be passed directly as retained arguments.
module RetainedSortedConArg where

import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))
import RetainedSortedRefineLib
import RetainedSortedRefine

-- 1. Post-field nominal equality constructors (TmEq).
appConEqAdd
  :: revTree (ShapeTmEq ('ConEq Add ('AConsEq ('VarEq HasExpr Z) ('AConsEq ('VarEq HasExpr (S Z)) 'ANilEq)) :: TmEq Expr))
  :~: RevShapeTmEq ('ConEq Add ('AConsEq ('VarEq HasExpr Z) ('AConsEq ('VarEq HasExpr (S Z)) 'ANilEq)) :: TmEq Expr)
appConEqAdd = lawTmEq (ConEq Add (AConsEq (VarEq HasExpr Z) (AConsEq (VarEq HasExpr (S Z)) ANilEq)))

appConEqAddVta
  :: revTree (ShapeTmEq ('ConEq Add ('AConsEq ('VarEq HasExpr Z) ('AConsEq ('VarEq HasExpr Z) 'ANilEq)) :: TmEq Expr))
  :~: RevShapeTmEq ('ConEq Add ('AConsEq ('VarEq HasExpr Z) ('AConsEq ('VarEq HasExpr Z) 'ANilEq)) :: TmEq Expr)
appConEqAddVta = lawTmEq (ConEq @Expr Add (AConsEq (VarEq HasExpr Z) (AConsEq (VarEq HasExpr Z) ANilEq)))

appConEqAddInfer :: Bool
appConEqAddInfer =
  case lawTmEq (ConEq Add (AConsEq (VarEq HasExpr Z) (AConsEq (VarEq HasExpr (S Z)) ANilEq))) of
    Refl -> True

appConEqBranch :: forall (s :: Sort). foreach (t :: TmEq s) -> Bool
appConEqBranch t = case t of
  VarEq _ _  -> True
  ConEq o as -> case lawTmEq @s (ConEq o as) of
    Refl -> True

appConEqBoxed :: forall (s :: Sort). foreach (o :: Op) -> (s ~ sortOf o) => foreach (as :: ArgsEq (arity o)) -> Bool
appConEqBoxed o as = case lawTmEq @s (ConEq o as) of
  Refl -> True

-- 2. Retained-result Var with post-field nominal equality Con (TmMix).
appVarMix :: revTree (ShapeTmMix ('VarMix Expr Z)) :~: RevShapeTmMix ('VarMix Expr Z)
appVarMix = lawTmMix (VarMix Expr Z)

appVarMixInfer :: Bool
appVarMixInfer = case lawTmMix (VarMix Ty (S Z)) of
  Refl -> True

appConMixAdd
  :: revTree (ShapeTmMix ('ConMix Add ('AConsMix ('VarMix Expr Z) ('AConsMix ('VarMix Expr (S Z)) 'ANilMix)) :: TmMix Expr))
  :~: RevShapeTmMix ('ConMix Add ('AConsMix ('VarMix Expr Z) ('AConsMix ('VarMix Expr (S Z)) 'ANilMix)) :: TmMix Expr)
appConMixAdd = lawTmMix (ConMix Add (AConsMix (VarMix Expr Z) (AConsMix (VarMix Expr (S Z)) ANilMix)))

appConMixBranch :: forall (s :: Sort). foreach (t :: TmMix s) -> Bool
appConMixBranch t = case t of
  VarMix s' x -> case lawTmMix @s (VarMix s' x) of Refl -> True
  ConMix o as -> case lawTmMix @s (ConMix o as) of Refl -> True

-- 3. Retained-result Var and computed-result Con (TmRes).
appVarRes :: TmResWitness ('VarRes Expr Z)
appVarRes = witnessTmRes (VarRes Expr Z)

appConResAdd
  :: TmResWitness ('ConRes Add ('AConsRes ('VarRes Expr Z) ('AConsRes ('VarRes Expr (S Z)) 'ANilRes)))
appConResAdd = witnessTmRes (ConRes Add (AConsRes (VarRes Expr Z) (AConsRes (VarRes Expr (S Z)) ANilRes)))

appConResAddInfer :: Bool
appConResAddInfer =
  case witnessTmRes (ConRes Add (AConsRes (VarRes Expr Z) (AConsRes (VarRes Expr Z) ANilRes))) of
    WConRes _ -> True

appConResBranch :: forall (s :: Sort). foreach (t :: TmRes s) -> Bool
appConResBranch t = case t of
  VarRes s' x -> case witnessTmRes @s (VarRes s' x) of WVarRes   -> True
  ConRes o as -> case witnessTmRes @s (ConRes o as) of WConRes _ -> True

appConResBoxed :: forall (s :: Sort). foreach (o :: Op) -> (s ~ sortOf o) => foreach (as :: ArgsRes (arity o)) -> Bool
appConResBoxed o as = case witnessTmRes @s (ConRes o as) of
  WConRes _ -> True

-- 4. Trailing post-field nominal equality (TmTrail).
appConTrailAdd
  :: revTree (ShapeTmTrail ('ConTrail Add ('AConsEq ('VarEq HasExpr Z) ('AConsEq ('VarEq HasExpr Z) 'ANilEq)) :: TmTrail Expr))
  :~: RevShapeTmTrail ('ConTrail Add ('AConsEq ('VarEq HasExpr Z) ('AConsEq ('VarEq HasExpr Z) 'ANilEq)) :: TmTrail Expr)
appConTrailAdd = lawTmTrail (ConTrail Add (AConsEq (VarEq HasExpr Z) (AConsEq (VarEq HasExpr Z) ANilEq)))

appConTrailBranch :: forall (s :: Sort). foreach (t :: TmTrail s) -> Bool
appConTrailBranch t = case t of
  VarTrail _ _  -> True
  ConTrail o as -> case lawTmTrail @s (ConTrail o as) of Refl -> True

-- 5. Combined post-field equality with retained result equality, and multiple
-- post-field equalities (BothTm).
appBothBase :: BothShape ('BothBase Expr Z :: BothTm Z Expr)
appBothBase = bothShape @Z @Expr (BothBase Expr Z)

appBothConAdd :: BothShape ('BothCon Add Z :: BothTm (S Z) Expr)
appBothConAdd = bothShape @(S Z) @Expr (BothCon Add Z)

appBothConBranch :: forall (m :: Nat) (s :: Sort). foreach (t :: BothTm m s) -> Bool
appBothConBranch t = case t of
  BothBase s' x -> case bothShape @m @s (BothBase s' x) of SBase -> True
  BothCon o x   -> case bothShape @m @s (BothCon o x)   of SCon  -> True
  BothTwo o n   -> case bothShape @m @s (BothTwo o n)   of STwo  -> True

appBothTwoAdd :: BothShape ('BothTwo Add Z :: BothTm (S Z) Expr)
appBothTwoAdd = bothShape @(S Z) @Expr (BothTwo Add Z)

appBothTwoBranch :: foreach (o :: Op) (n :: Nat) -> Bool
appBothTwoBranch o n = case bothShape @(S n) @(sortOf o) (BothTwo o n) of
  STwo -> True

-- 6. Non-nullary operator constructor exercising non-reflexive CorePrep
-- transport across telescope coercions, dependent fields, and result casts.
data Op2 = BaseOp | Custom Nat

sortOf2 :: Op2 -> Sort
sortOf2 BaseOp     = Expr
sortOf2 (Custom _) = Ty

arity2 :: Op2 -> Sorts
arity2 BaseOp     = SNil
arity2 (Custom _) = SCons Ty SNil

data TmEq2 (s :: Sort) where
  VarEq2 :: foreach (s :: Sort) -> Nat -> TmEq2 s
  ConEq2 :: foreach (o :: Op2) -> (s ~ sortOf2 o) => ArgsEq2 (arity2 o) -> TmEq2 s

data ArgsEq2 (ss :: Sorts) where
  ANilEq2  :: ArgsEq2 SNil
  AConsEq2 :: TmEq2 s -> ArgsEq2 ss -> ArgsEq2 (SCons s ss)

type Eq2Witness :: forall (s :: Sort). TmEq2 s -> Type
data Eq2Witness t where
  WEq2Var :: Eq2Witness ('VarEq2 s x)
  WEq2Con :: Eq2Witness ('ConEq2 o as)

witnessEq2 :: forall (s :: Sort). foreach (t :: TmEq2 s) -> Eq2Witness t
witnessEq2 (VarEq2 _ _) = WEq2Var
witnessEq2 (ConEq2 _ _) = WEq2Con

data TmRes2 (s :: Sort) where
  VarRes2 :: foreach (s :: Sort) -> Nat -> TmRes2 s
  ConRes2 :: foreach (o :: Op2) -> ArgsRes2 (arity2 o) -> TmRes2 (sortOf2 o)

data ArgsRes2 (ss :: Sorts) where
  ANilRes2  :: ArgsRes2 SNil
  AConsRes2 :: TmRes2 s -> ArgsRes2 ss -> ArgsRes2 (SCons s ss)

type Res2Witness :: forall (s :: Sort). TmRes2 s -> Type
data Res2Witness t where
  WRes2Var :: Res2Witness ('VarRes2 s x)
  WRes2Con :: Res2Witness ('ConRes2 o as)

witnessRes2 :: forall (s :: Sort). foreach (t :: TmRes2 s) -> Res2Witness t
witnessRes2 (VarRes2 _ _) = WRes2Var
witnessRes2 (ConRes2 _ _) = WRes2Con

appConEq2Custom :: Eq2Witness ('ConEq2 ('Custom (S Z)) ('AConsEq2 ('VarEq2 Ty Z) 'ANilEq2) :: TmEq2 Ty)
appConEq2Custom = witnessEq2 (ConEq2 (Custom (S Z)) (AConsEq2 (VarEq2 Ty Z) ANilEq2))

appConRes2Custom :: Res2Witness ('ConRes2 ('Custom (S Z)) ('AConsRes2 ('VarRes2 Ty Z) 'ANilRes2))
appConRes2Custom = witnessRes2 (ConRes2 (Custom (S Z)) (AConsRes2 (VarRes2 Ty Z) ANilRes2))

-- Parametrized by a runtime Nat so the non-nullary Op2 constructor cannot float
-- to a CAF at -O2, forcing non-reflexive CorePrep transport at every -O level.
appConEq2CustomVar
  :: foreach (n :: Nat)
  -> Eq2Witness ('ConEq2 ('Custom (S n)) ('AConsEq2 ('VarEq2 Ty n) 'ANilEq2) :: TmEq2 Ty)
appConEq2CustomVar n = witnessEq2 (ConEq2 (Custom (S n)) (AConsEq2 (VarEq2 Ty n) ANilEq2))

appConRes2CustomVar
  :: foreach (n :: Nat)
  -> Res2Witness ('ConRes2 ('Custom (S n)) ('AConsRes2 ('VarRes2 Ty n) 'ANilRes2))
appConRes2CustomVar n = witnessRes2 (ConRes2 (Custom (S n)) (AConsRes2 (VarRes2 Ty n) ANilRes2))

caseConEq2Custom :: Bool
caseConEq2Custom = case ConEq2 @Ty (Custom (S Z)) (AConsEq2 (VarEq2 Ty Z) ANilEq2) of
  ConEq2 o _ -> case o of
    Custom _ -> True

caseConRes2Custom :: Bool
caseConRes2Custom = case ConRes2 (Custom (S Z)) (AConsRes2 (VarRes2 Ty Z) ANilRes2) of
  ConRes2 o _ -> case o of
    Custom _ -> True
