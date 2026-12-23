module Main (main) where

import Prelude
import Control.Monad (forM_, unless)
import Data.Either (isRight)
import Data.Maybe (isJust, isNothing)
import GHC (getSession, getSessionDynFlags, runGhc, setSessionDynFlags)
import GHC.Builtin.WiredIn.Prim (proxyPrimTyCon)
import GHC.Builtin.WiredIn.Types (boolTy, intTy, justDataCon, liftedTypeKind, manyDataConTy, maybeTyCon, trueDataCon, unmatchableDataConTy)
import GHC.Core (Alt(..), AltCon(..), Bind(..), Expr (..))
import GHC.Core.Coercion
import GHC.Core.DataCon (dataConWorkId, promoteDataCon)
import GHC.Core.Dependent (hasNativeDependentExprRhs)
import GHC.Core.Lint (lintExpr)
import GHC.Core.Map.Type (emptyTypeMap, extendTypeMap, lookupTypeMap)
import GHC.Core.Predicate (mkEqPredRole)
import GHC.Core.TyCo.Compare (eqType)
import GHC.Core.TyCo.Rep (Coercion (GRefl, InstCo, Refl), Type (..), mkForAllTy, mkFunTy, mkTyCoForAllTy)
import GHC.Core.Unify (tcUnifyTy)
import GHC.Core.Utils (exprType)
import GHC.CoreToIface (toIfaceExpr, toIfaceType)
import GHC.Data.FastString (fsLit)
import GHC.Data.IOEnv (tryM)
import GHC.Data.Pair (Pair (..))
import GHC.Driver.Config.Core.Lint (initLintConfig)
import GHC.Driver.Env (hsc_dflags)
import GHC.Iface.Load (synthUninterpretedFamilySpec)
import GHC.Iface.Syntax (IfaceExpr (..))
import GHC.Iface.Type (IfaceForAllTyFlag (..))
import GHC.IfaceToCore (tcIfaceExpr)
import GHC.Tc.Errors.Ppr ()
import GHC.Tc.Gen.SourceTable (sameTemplateType)
import GHC.Tc.Module (runTcInteractive)
import GHC.Tc.Types (IfL)
import GHC.Tc.Types.ErrCtxt (ReportRedundantConstraints(NoRRC), UserTypeCtxt(ExprSigCtxt))
import GHC.Tc.Types.Origin (CtOrigin(OccurrenceOf))
import GHC.Tc.Utils.Instantiate (tcInstInvisibleTyBindersN, topInstantiate)
import GHC.Tc.Utils.Monad (TcMPluginHandling(NoTcMPlugins), initIfaceLcl, initIfaceLoad)
import GHC.Tc.Utils.TcMType (newInferExpType)
import GHC.Tc.Utils.TcType (ExpPatType(ExpForAllPatTy), ExpType(Infer),
                           InferInstFlag(IIF_DeepRho), mkInvisExpPatType)
import GHC.Tc.Utils.Unify (DeepSubsumptionDepth(TopSub), DeepSubsumptionFlag(Deep), fillInferResult, tcSubTypeAmbiguity)
import GHC.Types.Error (Diagnostic(diagnosticCode), DiagnosticCode(..), errMsgDiagnostic, getMessages, isEmptyMessages)
import GHC.Types.Id (mkSysLocal)
import GHC.Types.Name (mkSysTvName, mkSystemVarName)
import GHC.Types.Unique (mkUniqueGrimilyWithTag)
import GHC.Types.Var
import GHC.Unit.Module (IsBootInterface (NotBoot), mainUnit, mkModule, mkModuleName)
import GHC.Utils.Binary
import GHC.Utils.Outputable (text)
import System.Environment (getArgs)

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)

flags :: [ForAllTyFlag]
flags =
  [ setForAllTermMode mode vis
  | mode <- [ProgrammaticMode, LogicalMode]
  , vis <- [Required, Specified, Inferred]
  ]

checkFlags :: IO ()
checkFlags =
  forM_ (zip [0 ..] flags) $ \(tag, flag) -> do
    writer <- openBinMem 16
    begin <- tellBinWriter writer
    put_ writer (IfaceForAllTyFlag flag)
    end <- tellBinWriter writer
    reader <- freezeWriteHandle writer
    seekBinReader reader begin
    raw <- getByte reader
    check "interface tag" (raw == tag)
    seekBinReader reader begin
    IfaceForAllTyFlag decoded <- get reader
    consumed <- tellBinReader reader
    check "interface decode" (cmpForAllTyFlagExactly decoded flag == EQ && consumed == end)
    let ordinary = case flag of
          Required -> True
          Specified -> True
          Inferred -> True
          _ -> False
    check "default patterns" (ordinary == (forAllTermMode flag == ProgrammaticMode))
    forM_ (zip [0 ..] flags) $ \(otherTag, other) -> do
      let same =
            forAllTermMode flag == forAllTermMode other
              && isInvisibleForAllTyFlag flag == isInvisibleForAllTyFlag other
      check "visibility equality" (eqForAllVis flag other == same)
      check "visibility ordering" ((cmpForAllVis flag other == EQ) == same)
      check
        "exact interface comparison"
        ((compare (IfaceForAllTyFlag flag) (IfaceForAllTyFlag other) == EQ) == (tag == otherTag))

main :: IO ()
main = do
  [libdir] <- getArgs
  env <- runGhc (Just libdir) $ do
    dflags <- getSessionDynFlags
    setSessionDynFlags dflags
    getSession
  checkFlags
  let tv unique = mkTyVar (mkSysTvName (mkUniqueGrimilyWithTag 'q' unique) (fsLit "b")) boolTy
      a = tv 1
      b = tv 2
      forallTy flag v body = mkForAllTy unmatchableDataConTy (Bndr v flag) body
      ty v flag = forallTy flag v intTy
      key flag = (isVisibleForAllTyFlag flag, forAllTermMode flag)
      table = foldl (\m flag -> extendTypeMap m (ty a flag) (key flag)) emptyTypeMap flags
      lint expr = check "Core Lint" (isNothing (lintExpr (initLintConfig (hsc_dflags env) []) expr))
      testModule = mkModule mainUnit (mkModuleName "ForAllBinderMode")
      decodeInTest :: IfL a -> IO a
      decodeInTest action =
        initIfaceLoad env $
          initIfaceLcl testModule (text "ForAllBinderMode") NotBoot action
      decode = decodeInTest . tcIfaceExpr
      cv tag role =
        mkCoVar
          (mkSystemVarName (mkUniqueGrimilyWithTag 'q' tag) (fsLit "proof"))
          (mkEqPredRole role intTy intTy)
      coVar = cv 3 Nominal
      promotedTrue = TyConApp (promoteDataCon trueDataCon) []
      logicalLambda = Lam (setVarTermMode LogicalMode a) (Var (dataConWorkId trueDataCon))
      forward mode = let index = setVarTermMode mode b
                     in Lam index (App logicalLambda (Type (TyVarTy index)))
      unknown = tv 7
      callback = mkSysLocal (fsLit "callback") (mkUniqueGrimilyWithTag 'q' 8) manyDataConTy
                   (FunTy FTF_Logical unmatchableDataConTy manyDataConTy boolTy boolTy)
      checkCall index = lintExpr (initLintConfig (hsc_dflags env) [callback, unknown])
                                 (Coercion (mkNomReflCo index))
      left = setVarTermMode LogicalMode a
      right = setVarTermMode LogicalMode b
      same = mkCoVar (mkSystemVarName (mkUniqueGrimilyWithTag 'q' 9) (fsLit "same"))
                     (mkEqPredRole Nominal (TyVarTy left) (TyVarTy right))
      callCo = mkTermAppCo callback (mkCoVarCo same)
      local tag name = mkSysLocal (fsLit name) (mkUniqueGrimilyWithTag 'q' tag) manyDataConTy
      actual = Var (dataConWorkId trueDataCon)
      field = local 11 "field" boolTy
      callAt operand = App (Lam a actual) (Type (TermAppTy callback (TermVarTy operand)))
      lintCallback = lintExpr (initLintConfig (hsc_dflags env) [callback])
      project mode =
        let parentTy = TyConApp maybeTyCon [boolTy]
            input = setVarTermMode mode (local 12 "input" parentTy)
        in Lam input (Case (Var input) (local 13 "scrut" parentTy) boolTy
                     [Alt DEFAULT [] actual, Alt (DataAlt justDataCon) [field] (callAt field)])
  lint (App logicalLambda (Type promotedTrue))
  let instantiate mode proof =
        Coercion (InstCo (Refl (forallTy (InvisibleForAll mode SpecifiedSpec) a intTy)) proof)
      atIndex mode binder = Lam binder (instantiate mode (Refl (TyVarTy binder)))
      atPair mode_l mode_r =
        let index tag name mode = setVarTermMode mode $
              mkTyVar (mkSysTvName (mkUniqueGrimilyWithTag 'q' tag) (fsLit name)) boolTy
            l = index 13 "leftIndex" mode_l
            r = index 14 "rightIndex" mode_r
            equality = mkCoVar
              (mkSystemVarName (mkUniqueGrimilyWithTag 'q' 15) (fsLit "indexEquality"))
              (mkEqPredRole Nominal (TyVarTy l) (TyVarTy r))
        in Lam l (Lam r (Lam equality (instantiate LogicalMode (mkCoVarCo equality))))
      nested binder =
        let poly = forallTy Specified (tv 16) $
                     forallTy (InvisibleForAll LogicalMode SpecifiedSpec) a intTy
            operand = Refl (TyVarTy binder)
        in Lam binder (Coercion (InstCo (InstCo (Refl poly) operand) operand))
      checkDecode (label, accepted, expr) = do
        result <- decodeInTest (tryM (tcIfaceExpr (toIfaceExpr expr)))
        check label (isRight result == accepted)
        case result of
          Right decoded -> lint decoded
          Left _ -> pure ()
  mapM_ checkDecode
    [ ("closed logical coercion operand", True, instantiate LogicalMode (Refl promotedTrue))
    , ("logical coercion forwards an index", True, atIndex LogicalMode (setVarTermMode LogicalMode b))
    , ("ordinary coercion forwards an index", True, atIndex ProgrammaticMode b)
    , ("logical coercion rejects an ordinary index", False, atIndex LogicalMode b)
    , ("logical coercion accepts two logical indices", True, atPair LogicalMode LogicalMode)
    , ("logical coercion rejects an ordinary left index", False, atPair ProgrammaticMode LogicalMode)
    , ("logical coercion rejects an ordinary right index", False, atPair LogicalMode ProgrammaticMode)
    , ("nested coercion forwards a logical index", True, nested (setVarTermMode LogicalMode b))
    , ("nested coercion rejects an ordinary index", False, nested b)
    , ("logical coercion requires a nominal operand", False,
        instantiate LogicalMode (GRefl Representational promotedTrue MRefl))
    , ("logical coercion checks operand kind", False, instantiate LogicalMode (Refl intTy))
    ]
  check "unused logical argument triggers interface unfolding checks"
    (hasNativeDependentExprRhs logicalLambda)
  lint (forward LogicalMode)
  check "an ordinary type variable supplies no logical evidence"
    (isJust (lintExpr (initLintConfig (hsc_dflags env) []) (forward ProgrammaticMode)))
  check "closed logical index call" (isNothing (checkCall (TermAppTy callback promotedTrue)))
  check "unknown logical index call" (isJust (checkCall (TermAppTy callback (TyVarTy unknown))))
  check "nonrecursive finite value at a type-level call"
    (isNothing (lintCallback (Let (NonRec field actual) (callAt field))))
  check "finite constructor field at a type-level call"
    (isNothing (lintCallback (project LogicalMode)))
  check "ordinary case analysis supplies no finite-field evidence"
    (isJust (lintCallback (project ProgrammaticMode)))
  let checkInstantiation label mode errors result =
        check label $ case mode of
          ProgrammaticMode -> isJust result && isEmptyMessages errors
          LogicalMode -> isNothing result && any unavailable (getMessages errors)
      unavailable message =
        diagnosticCode (errMsgDiagnostic message) == Just (DiagnosticCode "GHC" 43987)
  forM_ [ProgrammaticMode, LogicalMode] $ \mode ->
    forM_ [SpecifiedSpec, InferredSpec] $ \visibility -> do
      let flag = InvisibleForAll mode visibility
          argTy = mkFunTy FTF_T_T unmatchableDataConTy manyDataConTy boolTy (ty a flag)
          premise = setVarTermMode mode a
      case mkInvisExpPatType (unmatchableDataConTy, Bndr premise visibility) of
        ExpForAllPatTy _ (Bndr bound actual) ->
          check "invisible pattern retains mode and specificity"
            (cmpForAllTyFlagExactly actual flag == EQ && varTermMode bound == mode)
        _ -> fail "expected an erased binder pattern"
      (deepErrors, deepResult) <- runTcInteractive NoTcMPlugins env $ do
        Infer result <- newInferExpType IIF_DeepRho
        fillInferResult (Deep TopSub) (OccurrenceOf (varName a)) argTy result
      checkInstantiation "implicit erased deep instantiation" mode deepErrors deepResult
      (termErrors, termResult) <- runTcInteractive NoTcMPlugins env $
        topInstantiate (OccurrenceOf (varName a)) (ty a flag)
      checkInstantiation "implicit erased term instantiation" mode termErrors termResult
      (ambiguityErrors, ambiguityResult) <- runTcInteractive NoTcMPlugins env $
        tcSubTypeAmbiguity (ExprSigCtxt NoRRC) (ty a flag)
      check "ambiguity analysis pairs the signature's own logical skolems"
        (isJust ambiguityResult && isEmptyMessages ambiguityErrors)
      (kindErrors, kindResult) <- runTcInteractive NoTcMPlugins env $
        tcInstInvisibleTyBindersN Nothing 1 (forallTy flag a liftedTypeKind)
      checkInstantiation "implicit erased kind instantiation" mode kindErrors kindResult
  forM_ [Let (NonRec field actual) (callAt field), project LogicalMode] $ \body -> do
    let closed = Lam callback body
    decoded <- decode (toIfaceExpr closed)
    lint decoded
    check "unfolding preserves the type of a shared or projected logical index"
      (exprType closed `eqType` exprType decoded)
  check "logical callback preserves equality between two logical operands" $
    isNothing (lintExpr (initLintConfig (hsc_dflags env) [callback]) $
               Lam left (Lam right (Lam same (Coercion callCo))))
  check "logical callback result kind" $
    coercionLKind (mkKindCo callCo) `eqType` boolTy &&
    coercionRKind (mkKindCo callCo) `eqType` boolTy
  forM_ flags $ \flag -> do
    let mode = forAllTermMode flag
        bound = setVarTermMode mode a
        lhs = ty a flag
    spec <- initIfaceLoad env (synthUninterpretedFamilySpec lhs)
    check "synthetic family preserves argument obligations"
      (isJust spec == (mode == ProgrammaticMode))
    check "alpha-equivalent map lookup" (lookupTypeMap table (ty b flag) == Just (key flag))
    check "source template comparison preserves termination mode"
      (sameTemplateType lhs (ty b flag)
        && not (sameTemplateType lhs (ty b (setForAllTermMode
          (case mode of ProgrammaticMode -> LogicalMode; LogicalMode -> ProgrammaticMode) flag))))
    forM_ flags $ \other -> do
      check "alpha-equivalent type comparison" (eqType lhs (ty b other) == (key flag == key other))
      check "unification preserves mode" (isJust (tcUnifyTy lhs (ty b other)) == (mode == forAllTermMode other))
    Type decoded <- decode (IfaceType (toIfaceType lhs))
    check "forall type interface" (hasFlag mode flag decoded)
    let logicalOrDefault = setForAllTermMode mode Specified
        typedLambda = Lam bound (Var (dataConWorkId trueDataCon))
    check "lambda type" (hasFlag mode logicalOrDefault (exprType typedLambda))
    decodedLambda <- decode (toIfaceExpr typedLambda)
    check "lambda interface" (hasFlag mode logicalOrDefault (exprType decodedLambda))
    lint typedLambda
    forM_ [(cv 4 Nominal, Nominal), (cv 5 Representational, Representational)] $ \(proof, role) -> do
      let rhs_flag = if role == Nominal then flag else logicalOrDefault
          co = mkForAllCo a flag rhs_flag (mkNomReflCo unmatchableDataConTy) MRefl (mkCoVarCo proof)
          expr = Lam proof (Coercion co)
      checkEndpoints mode flag rhs_flag co
      checkEndpoints mode rhs_flag flag (mkSymCo co)
      lint expr
      Lam _ (Coercion decodedCo) <- decode (toIfaceExpr expr)
      checkEndpoints mode flag rhs_flag decodedCo
    let phantomBody = mkPhantomCo (mkNomReflCo liftedTypeKind) intTy boolTy
        phantom = mkForAllCo a flag flag (mkNomReflCo unmatchableDataConTy) MRefl phantomBody
        proxy = mkTyConAppCo Representational proxyPrimTyCon [mkNomReflCo liftedTypeKind, phantom]
    checkEndpoints mode flag flag phantom
    lint (Coercion proxy)
    Coercion decodedProxy <- decode (toIfaceExpr (Coercion proxy))
    check "phantom argument interface" (sameKinds (coercionKindRole decodedProxy) (coercionKindRole proxy))
  case mkTyCoForAllTy unmatchableDataConTy coVar Specified intTy of
    FunTy{} -> pure ()
    _ -> fail "programmatic unused coercion-variable binder"
 where
  sameKinds (Pair a b, role) (Pair c d, other) = role == other && eqType a c && eqType b d

hasFlag :: TerminationMode -> ForAllTyFlag -> Type -> Bool
hasFlag mode vis (ForAllTy _ (Bndr v actual) _) =
  varTermMode v == mode && cmpForAllTyFlagExactly actual vis == EQ
hasFlag _ _ _ = False

checkEndpoints :: TerminationMode -> ForAllTyFlag -> ForAllTyFlag -> Coercion -> IO ()
checkEndpoints mode left right co = do
  let Pair lhs rhs = coercionKind co
  check "coercion endpoint binders" (hasFlag mode left lhs && hasFlag mode right rhs)
