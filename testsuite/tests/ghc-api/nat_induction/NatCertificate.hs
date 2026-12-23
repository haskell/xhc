module NatCertificate
  ( Schema, Endo(..), Certificate, Verified
  , schema, zero, successor, logicalVar, applyEndo
  , fromEquations, verify, claim, specialize, stepAt
  ) where

import Control.Monad (unless)
import Data.Bifunctor (first)
import GHC.Builtin.WiredIn.Types (liftedTypeKind, unmatchableDataConTy)
import GHC.Core.Coercion
import GHC.Core.Coercion.Axiom (ClosedTyFam(..), CoAxiomRule(..), coAxiomBranches, coAxiomName, numBranches)
import GHC.Core.DataCon (dataConFullSig, promoteDataCon)
import GHC.Core.FamInstEnv (emptyFamInstEnvs, reduceTyFamApp_maybe)
import GHC.Core.Lint (LintConfig, lintCoercion_InScope)
import GHC.Core.Reduction (Reduction(..))
import GHC.Core.TyCo.Compare (eqType)
import GHC.Core.TyCo.FVs (tyCoVarsOfCo)
import GHC.Core.TyCo.Rep (Type(..), Coercion(..), MCoercion(..), scaledThing)
import GHC.Core.TyCon
import GHC.Core.Type (isNativeClosedIndexType, mkForAllTy, mkTyConApp,
                      mkTyConTy, mkTyVarTy, typeKind)
import GHC.Data.Bag (isEmptyBag)
import GHC.Data.Pair (Pair(..))
import GHC.Types.Name (Name)
import GHC.Types.Var
import GHC.Types.Var.Env (emptyInScopeSet)
import GHC.Types.Var.Set (isEmptyVarSet)

data Schema = Schema { domain :: Type, zeroCon :: TyCon, succCon :: TyCon, proxyCon :: TyCon }
data Endo = Identity | Family TyCon [Type] [Type]
type Certificate = (Coercion, Coercion, Coercion)
data Verified = Verified Schema Endo Endo Certificate

require :: String -> Bool -> Either String ()
require label condition = unless condition (Left label)

-- | Admit the exact lifted shape with one nullary and one recursive unary constructor.
schema :: TyCon -> TyCon -> Either String Schema
schema nat proxy = do
  let natKind = mkTyConTy nat
      sig con = case dataConFullSig con of
        ([], [], [], [], fields, result) | eqType result natKind -> Just (map scaledThing fields)
        _ -> Nothing
      fields = [(promoteDataCon con, sig con) | con <- tyConDataCons nat]
  require "Nat domain is not closed structural data" (tyConArity nat == 0 && isNativeClosedIndexType natKind)
  case ([con | (con, Just []) <- fields], [con | (con, Just [child]) <- fields, eqType child natKind]) of
    ([z], [s]) -> do
      require "unexpected promoted Nat constructor arity"
        (length fields == 2 && tyConArity z == 0 && tyConArity s == 1)
      require "unexpected lifted Proxy wrapper" (tyConArity proxy == 2 && isAlgTyCon proxy
        && isGenerativeTyCon proxy Nominal && eqType (typeKind (mkTyConApp proxy [natKind, mkTyConTy z])) liftedTypeKind)
      pure (Schema natKind z s proxy)
    _ -> Left "expected one zero constructor and one unary recursive constructor"

zero :: Schema -> Type
zero s = mkTyConTy (zeroCon s)

successor :: Schema -> Type -> Type
successor s n = mkTyConApp (succCon s) [n]

logicalVar :: TyVar -> TyVar
logicalVar = setVarTermMode LogicalMode

applyEndo :: Endo -> Type -> Type
applyEndo Identity n = n
applyEndo (Family family before after) n = mkTyConApp family (before ++ [n] ++ after)

checkEndo :: Schema -> Endo -> Either String ()
checkEndo _ Identity = Right ()
checkEndo s f@(Family family before after) = do
  require "expected a saturated ordinary closed family"
    (tyConArity family == length before + 1 + length after
      && case closedTypeFamily_maybe family of
           Just (CTF (Just _)) -> True
           _ -> False)
  require "fixed arguments must be closed Nat constructor trees"
    (all (finite s) (before ++ after))
  require "expected a Nat endomorphism" (eqType (typeKind (applyEndo f (zero s))) (domain s))

finite :: Schema -> Type -> Bool
finite s (TyConApp con []) = con == zeroCon s
finite s (TyConApp con [n]) = con == succCon s && finite s n
finite _ _ = False

wrap :: Schema -> Type -> Type
wrap s n = mkTyConApp (proxyCon s) [domain s, n]

modeFlag :: TyVar -> ForAllTyFlag
modeFlag v = InvisibleForAll (varTermMode v) SpecifiedSpec

packStep :: Schema -> TyVar -> Coercion -> Coercion
packStep s k co = mkForAllCo k (modeFlag k) (modeFlag k) (mkNomReflCo unmatchableDataConTy) MRefl $
  mkTyConAppCo Nominal (proxyCon s) [mkNomReflCo (domain s), co]

reduce :: Endo -> Type -> Either String Coercion
reduce Identity n = Right (mkNomReflCo n)
reduce (Family family before after) n =
  case reduceTyFamApp_maybe emptyFamInstEnvs Nominal family (before ++ [n] ++ after) of
    Just (Reduction co _) -> Right co
    Nothing -> Left "ordinary GHC family reduction has no branch"

-- | Obtain premises from the compiler's ordinary closed-family reducer.
fromEquations :: Schema -> TyVar -> Endo -> Endo -> Either String Certificate
fromEquations s k f g = do
  checkEndo s f
  checkEndo s g
  require "step binder must have kind Nat" (isTyVar k && eqType (varType k) (domain s))
  atZeroF <- reduce f (zero s)
  atZeroG <- reduce g (zero s)
  require "base reductions end at different Nat terms"
    (eqType (coercionRKind atZeroF) (coercionRKind atZeroG))
  let next = successor s (mkTyVarTy k)
  stepF <- reduce f next
  stepG <- reduce g next
  pure (mkTransCo atZeroF (mkSymCo atZeroG), packStep s k stepF, packStep s k stepG)

-- | Replay the ordinary proof syntax with the axioms from the selected families.
-- Types in the certificate contain no embedded coercions or casts.
ordinaryProof :: [Endo] -> Coercion -> Either String Coercion
ordinaryProof fs = go
  where
    unsupported = "unsupported coercion or unlisted family axiom"
    go co@(Refl ty) = require unsupported (plain ty) >> pure co
    go co@(GRefl Nominal ty MRefl) = require unsupported (plain ty) >> pure co
    go (TyConAppCo Nominal tc cs) = TyConAppCo Nominal tc <$> traverse go cs
    go co@ForAllCo{fco_tcv=k, fco_ma=ma, fco_kind=MRefl, fco_body=body} = do
      require unsupported (isTyVar k && plain (varType k))
      ma' <- go ma
      body' <- go body
      pure co { fco_ma = ma', fco_body = body' }
    go (AxiomCo (BranchedAxiom supplied index) cs) =
      case [ax | Family family _ _ <- fs,
                Just ax <- [closedFamilyTyConCoAxiom_maybe family],
                coAxiomName ax == coAxiomName supplied] of
        ax : _ -> do
          require unsupported (index >= 0 && index < numBranches (coAxiomBranches ax))
          AxiomCo (BranchedAxiom ax index) <$> traverse go cs
        [] -> Left unsupported
    go (SymCo co) = SymCo <$> go co
    go (TransCo left right) = TransCo <$> go left <*> go right
    go _ = Left unsupported
    plain (TyVarTy v) = isTyVar v
    plain (TyConApp _ args) = all plain args
    plain (ForAllTy ma (Bndr v _) body) = isTyVar v && plain (varType v) && plain ma && plain body
    plain _ = False

checkCoercion :: LintConfig -> [Endo] -> Coercion -> Either String Coercion
checkCoercion _ _ SubCo{} = Left "expected nominal coercion"
checkCoercion config fs supplied = do
  co <- ordinaryProof fs supplied
  require "expected nominal coercion" (coercionRole co == Nominal)
  require "free variable in certificate" (isEmptyVarSet (tyCoVarsOfCo co))
  require "Core Lint rejected the premise" (isEmptyBag (snd (lintCoercion_InScope config emptyInScopeSet co)))
  pure co

expectedStep :: Schema -> Endo -> TyVar -> Pair Type
expectedStep s f k =
  let n = mkTyVarTy k
  in Pair (wrap s (applyEndo f (successor s n))) (wrap s (successor s (applyEndo f n)))

checkStep :: LintConfig -> Schema -> Endo -> Coercion -> Either String Coercion
checkStep config s endo supplied = do
  co <- checkCoercion config [endo] supplied
  case coercionKind co of
    Pair (ForAllTy ml (Bndr kl fl) left) (ForAllTy mr (Bndr kr fr) right) -> do
      require "expected specified logical Nat binders" (validBinder ml kl fl && validBinder mr kr fr)
      let Pair wantLeft _ = expectedStep s endo kl
          Pair _ wantRight = expectedStep s endo kr
      require "step has the wrong endpoints" (eqType left wantLeft && eqType right wantRight)
      pure co
    _ -> Left "expected quantified lifted step"
  where
    validBinder ma k flag = isTyVar k && varTermMode k == LogicalMode
      && cmpForAllTyFlagExactly flag (InvisibleForAll LogicalMode SpecifiedSpec) == EQ
      && eqType (varType k) (domain s) && eqType ma unmatchableDataConTy

-- | Verify the base and the two independent uniform steps.
verify :: LintConfig -> Schema -> Endo -> Endo -> Certificate -> Either String Verified
verify config s f g (base, sf, sg) = do
  checkEndo s f
  checkEndo s g
  base' <- first ("base: " ++) (checkCoercion config [f,g] base)
  let z = zero s
      Pair left right = coercionKind base'
  require "base has the wrong endpoints" (eqType left (applyEndo f z) && eqType right (applyEndo g z))
  sf' <- first ("left step: " ++) (checkStep config s f sf)
  sg' <- first ("right step: " ++) (checkStep config s g sg)
  pure (Verified s f g (base', sf', sg'))

-- | Describe the neutral claim. This does not construct an FC coercion.
claim :: Verified -> Name -> Pair Type
claim (Verified s f g _) fresh =
  let k = logicalVar (mkTyVar fresh (domain s))
      endpoint h = mkForAllTy unmatchableDataConTy (Bndr k (modeFlag k)) (wrap s (applyEndo h (mkTyVarTy k)))
  in Pair (endpoint f) (endpoint g)

-- | Recover an ordinary step coercion at a checked finite argument.
stepAt :: Verified -> Bool -> Type -> Either String (Coercion, Coercion)
stepAt (Verified s _ _ (_, sf, sg)) left n = do
  require "instantiation needs a closed finite Nat" (finite s n)
  let step = if left then sf else sg
  pure (InstCo step (mkNomReflCo n), projectStep step n)

projectStep :: Coercion -> Type -> Coercion
projectStep step n = mkSelCo (SelTyCon 1 Nominal) (mkInstCo step (mkNomReflCo n))

-- | Replay induction on a closed constructor tree using nominal FC evidence.
specialize :: Verified -> Type -> Either String Coercion
specialize (Verified s _ _ (base, sf, sg)) = go
  where
    go (TyConApp con []) | con == zeroCon s = Right base
    go (TyConApp con [predecessor]) | con == succCon s = do
      ih <- go predecessor
      let left = projectStep sf predecessor
          right = projectStep sg predecessor
      pure (mkTransCo left (mkTransCo (mkTyConAppCo Nominal (succCon s) [ih]) (mkSymCo right)))
    go _ = Left "induction needs a closed finite Nat"
