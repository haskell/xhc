module GHC.Tc.Gen.OpenTypeEval
  ( OpenTypeFailure(..)
  , DefinitionFailure(MissingTemplate)
  , openTypeFailureReason
  , observeOpenType, observeOpenTypeWith
  , tryTypeEvalPlugin
  , instantiateOpenTypeFunction
  , openTypeFunctionSignature
  , openTypeConstantSignature, isOpenIndexedConstantKind
  , instantiateOpenMethod
  , instantiateOpenDictMethod
  , readOpenMethodWorker
  , readOpenDefinition
  ) where

import GHC.Prelude

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Control.Monad (foldM, guard, when)
import Data.List (elemIndex, sortBy, unsnoc)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (runExceptT, throwE)
import GHC.Builtin.WiredIn.Types
  ( anyTypeOfKind, liftedTypeKind, manyDataConTy, unmatchableDataConTy )
import GHC.Core.Class (Class, classAllSelIds, classTyCon)
import GHC.Core (Alt(..), AltCon(..), CoreExpr, Expr(..), maybeUnfoldingTemplate, mkApps, mkLams)
import GHC.Core.Coercion (coercionLKind, coercionRKind, mkSubCo, mkSymCo, mkUnbranchedAxInstCo)
import GHC.Core.Coercion.Axiom (Role(Representational), coAxBranchLHS, coAxBranchRHS, coAxiomBranches, fromBranches)
import GHC.Core.Reduction (Reduction(..))
import GHC.Core.DataCon
  ( DataCon, classDataCon, dataConHasPromotedRetained, dataConName, dataConRepArgTys, dataConTyCon
  , dataConUnivTyVars, dataConUserTyVars, dataConWorkId, dataConWrapId, instRetainedFieldType
  , isVanillaDataCon, splitPromotedDataConApp )
import GHC.Core.InstEnv (instanceDFunId, isIncoherent, lookupUniqueInstEnv)
import GHC.Core.Lint (validateTypeEvalPluginRewrite)
import GHC.Core.TyCon
  ( closedFamilyTyConCoAxiom_maybe, isBoxedDataTyCon, isNewTyCon, newTyConCo_maybe
  , tyConArity, tyConDataCons, tyConName )
import GHC.Core.Predicate (classMethodInstTy, getClassPredTys_maybe, isUnaryClass)
import GHC.Core.TyCo.FVs (anyFreeVarsOfType, tyCoVarsOfType, tyCoVarsOfTypeList)
import GHC.Core.TyCo.Rep (Coercion, Scaled(..), scaledThing, Type(AppTy, CastTy, TermAppTy, TermVarTy, TyVarTy))
import GHC.Core.Type (Kind, PredType, Type, FunTyFlag(FTF_T_T), getTyVar_maybe, isLiftedDataOrNewTyCon, isLiftedTypeKind, isManyTy,
                      isNativeOpaqueValueId, mkTyConApp, mkTyVarTy, mkVisFunTyManyU,
                      splitForAllForAllTyBinders, splitForAllTyVars, splitFunTy_maybe, splitTyConApp_maybe,
                      substTyWith, tcIsLiftedTypeKind, typeKind)
import GHC.Core.Utils (exprType, mkCast)
import GHC.Core.TyCo.Subst (lookupTyVar, substTheta, substTy, zipTvSubst)
import GHC.Core.Unify (tcMatchTys)
import GHC.Data.FastString (fsLit)
import GHC.Data.Maybe (MaybeErr(..), isJust, isNothing, listToMaybe)
import GHC.Driver.Config.Core.Lint (initLintConfig)
import GHC.Driver.DynFlags (HasDynFlags(getDynFlags), ghcMode, isOneShot, reductionDepth)
import GHC.Driver.Env (HscEnv, hsc_HUG, hsc_all_home_unit_ids, hsc_dflags)
import GHC.Iface.Env (lookupOrig)
import GHC.Iface.Load (findAndReadIface)
import GHC.Iface.Syntax (IfaceBindingX(..), IfaceDecl(..), IfaceExpr(..), IfaceIdDetails(..),
                         IfaceInfoItem(..), IfaceMaybeRhs(..), IfaceOneShot(..), IfaceTopBndrInfo(..),
                         IfaceTypeEvalBodies(..), IfaceUnfolding(..))
import GHC.IfaceToCore (tcIfaceExpr, tcIfaceGlobal)
import GHC.Rename.Env (DeprecationWarnings(NoDeprecationWarnings), addUsedGREs)
import GHC.Tc.Gen.SourceTable (groundFirstHead, isImportedTableWithoutEquations, ordinaryRecordSelectorMultiplicity,
                               readCachedTypeEvalBodies, recordReadBodies, sameTemplateType, sourceTableCoreTemplate)
import GHC.Tc.Types (IfL, SourceCheckState(..), TypeEvalResult(..), TypeEvalStep)
import GHC.Tc.Types.Constraint (ExpectedSourceDFun(..))
import GHC.Tc.Utils.Env (tcGetInstEnvs, tcLookupGlobal)
import GHC.Tc.Utils.Monad (TcM, getGblEnv, getTopEnv, initIfaceLcl, initIfaceTcRn,
                           liftIO, liftZonkM, mkTypeEvalCtx, newTcRef, newUnique, readTcRef, tcg_imports,
                           tcg_mod, tcg_rdr_env, tcg_semantic_mod, tcg_local_open_defs,
                           tcg_local_open_owners, tcg_source_check,
                           traceTc, tryTcDiscardingErrs, updTcRef)
import GHC.Tc.Utils.TcType (TcTyVarDetails(SkolemTv), isMetaTyVar, isTyFamFree, noFreeVarsOfType, tcEqType, tcSplitDFunTy, tcSplitSigmaTy)
import GHC.Tc.Zonk.TcType (zonkCo, zonkTcType)
import GHC.Types.Basic (IntWithInf, mkIntWithInf)
import GHC.Types.Id (Id, idInlinePragma, idName, idType, isClassOpId_maybe, isWithheldBodyId, mkSysLocal, realIdUnfolding, sourceTableId_maybe)
import GHC.Types.InlinePragma (isOpaquePragma)
import GHC.Types.Id.Make (mkDictSelRhs)
import GHC.Types.Name (Name, getOccName, getOccString, isBuiltInSyntax, isExternalName, nameModule_maybe,
                       nameOccName, sourceTableTermOcc, stableNameCmp)
import GHC.Types.TyThing (TyThing(AnId))
import GHC.Types.Name.Env (emptyNameEnv, extendNameEnv_C, lookupNameEnv, nonDetNameEnvElts)
import GHC.Types.Name.Reader (gre_imp, isLocalGRE, is_decl, is_isboot, lookupGRE_Name)
import GHC.Types.Name.Set (NameSet, emptyNameSet, isEmptyNameSet, mkNameSet, nameSetElemsStable,
                           unionNameSet, unitNameSet)
import GHC.Types.SourceFile (isHsBootOrSig)
import GHC.Types.Var (TyVar, Var, TerminationMode(ProgrammaticMode), ForAllTyFlag(Invisible), VarBndr(..), isGlobalId, isTcTyVar, isTyVar,
                      tcTyVarDetails, tyVarKind, varName, varType)
import GHC.Types.Var.Env (VarEnv, emptyVarEnv, extendVarEnv, lookupVarEnv, mkInScopeSet)
import GHC.Types.Var.Set (VarSet, unionVarSet)
import GHC.Core.OpenWhnf
import qualified GHC.Unit.Home.Graph as HUG
import GHC.Unit.Home.ModInfo (hm_iface)
import GHC.Unit.Module (GenWithIsBoot(..), InstalledModule, IsBootInterface(..), Module,
                        getModuleInstantiation, isHoleModule, isInteractiveModule,
                        lookupInstalledModuleEnv, moduleUnit, toUnitId)
import GHC.Unit.Module.Deps (imp_boot_mods)
import GHC.Unit.Module.ModIface (ModIface, mi_decls, mi_hsc_src,
                                 mi_sc_extra_decls, mi_semantic_module, mi_simplified_core)
import GHC.Utils.Misc (equalLength)
import GHC.Utils.Outputable (ppr, text, ($$))

-- | Try the active plugins at a stuck nominal family application.
-- See Note [Type-evaluation plugins].
tryTypeEvalPlugin :: [TypeEvalStep] -> IntWithInf -> VarSet -> Type -> TcM (Maybe Reduction)
tryTypeEvalPlugin [] _ _ _ = pure Nothing
tryTypeEvalPlugin plugins fuel given_scope ty = do
  lhs <- liftZonkM (zonkTcType ty)
  dflags <- getDynFlags
  let scope = tyCoVarsOfType lhs `unionVarSet` given_scope
      in_scope = mkInScopeSet scope
      lint_config = initLintConfig dflags []
  ctx <- mkTypeEvalCtx scope (typeKind lhs) fuel
  let go [] = pure Nothing
      go (step : rest) = do
        outcome <- liftIO (step ctx lhs)
        case outcome of
          TypeEvalNoRewrite -> go rest
          TypeEvalRewriteTo co0 rhs0 -> do
            (co, rhs) <- liftZonkM ((,) <$> zonkCo co0 <*> zonkTcType rhs0)
            case validateTypeEvalPluginRewrite lint_config in_scope lhs co rhs of
              Left reason -> do
                traceTc "Type-evaluation plugin rejected a rewrite" (ppr lhs $$ reason)
                go rest
              Right () | rhs `tcEqType` lhs -> go rest
                       | otherwise -> pure (Just (Reduction co rhs))
  go plugins

{- Note [Type-evaluation plugins]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A typed source case becomes a closed type family. When its scrutinee is a
stuck family application, the rewriter can ask a type-evaluation plugin for
nominal equality with a more informative scrutinee. The rewriter composes
the returned proof with congruence and the selected case axiom. An open
source call without a type-family representation has no redex here.
Open Core observation only reads back a value. It does not supply equality
evidence for a plugin step.

The family rewriter tries its existing reducers before it calls this hook.
It uses the usual reduction-depth step to rewrite an accepted RHS. When
the user disables the solver depth limit, the plugin dispatch still has a
finite limit. An unchanged RHS does not count as progress. At zero fuel,
the callback can decline. Report exhaustion only if it supplies a valid
step that would make progress. The limit counts accepted reductions.
It cannot bound the execution of the callback itself.

A plugin receives the lexical variables of the checked redex and the
solver's in-scope Given coercion variables and their kinds. Use that scope
to validate the returned proof and RHS together. Record the dependencies
of accepted evidence. Keep that proof unzapped through the enclosing
reduction, and keep any reduction that reaches a stuck family or carries free
variables out of the family application cache. Pure ground native reductions
that never reach a stuck family still zap and cache normally.
See Note [Type-evaluation plugins and rewrite caching] in GHC.Tc.Solver.Rewrite.
The axiom-only and source certification paths do not call this hook.
-}

-- | An open application did not produce a checked source type.
data OpenTypeFailure
  = InvalidInput
  | UnavailableDefinition Name DefinitionFailure
  | CannotReduce EvalFailure
  | RigidCase Name
  | GroundTypeCase
  | UnexpectedNeutral
  | HiddenConstructor Name

-- | A checked source argument and its lazy constructor fields.
data OpenArgument
  = OpenRigid Var [OpenArgument]
  | OpenGroundType Type
  | OpenKnownFun CoreExpr
  | OpenCasted OpenArgument Coercion
  | OpenConstructor DataCon [CoreExpr] [OpenArgument]

-- | Symbol table mapping rigid skolems to Core operand Ids and back to source types.
data OperandState = OperandState !(VarEnv Id) !(VarEnv Type)

-- | Apply the instantiated function to symbolic operands of the checked kind.
observeOpenType :: Bool -- ^ Local-call flag passed to 'openReadbackM'.
                -> Bool -- ^ Check known indexed constructor cases.
                -> CoreExpr -> Kind -> [Type]
                -> TcM (Either OpenTypeFailure (Type, [(Name, Maybe Name)], NameSet))
observeOpenType local_call indexed instantiated result_kind operands =
  observeOpenTypeWith local_call indexed instantiated result_kind (map Left operands)

-- | In addition to ordinary type operands, accept checked Core callbacks.
-- The caller supplies only callbacks reflected from a checked type lambda.
observeOpenTypeWith :: Bool -> Bool -> CoreExpr -> Kind -> [Either Type CoreExpr]
                    -> TcM (Either OpenTypeFailure (Type, [(Name, Maybe Name)], NameSet))
observeOpenTypeWith local_call indexed instantiated result_kind operands
  | Just init_args <- traverse (either checkedOperand (Just . OpenKnownFun)) operands = do
      first_outcome <- runAttempt init_args
      case first_outcome of
        Left failure | is_callback_blocked failure -> do
          env <- getGblEnv
          resolved <- traverse (resolveCallbackArg env) init_args
          if any fst resolved
            then runAttempt (map snd resolved)
            else pure first_outcome
        _ -> pure first_outcome
  where
    is_callback_blocked GroundTypeCase    = True
    is_callback_blocked UnexpectedNeutral = True
    is_callback_blocked _                 = False

    runAttempt args = runExceptT $ do
      depth <- reductionDepth <$> lift getDynFlags
      let limit | indexed = min (depth * mkIntWithInf 8) (mkIntWithInf 2048)
                | otherwise = depth
      (OperandState _ origins, revArgs) <- lift $
        foldM buildArgument (OperandState emptyVarEnv emptyVarEnv, []) args
      let coreArgs = reverse revArgs
          expected = foldr (mkVisFunTyManyU . exprType) result_kind coreArgs
          application = mkApps instantiated coreArgs
      if exprType instantiated `tcEqType` expected
         && exprType application `tcEqType` result_kind
        then do
          definitions <- lift (newTcRef emptyVarEnv)
          uses <- lift (newTcRef emptyNameEnv)
          env <- lift getGblEnv
          let locals = tcg_local_open_defs env
              record name first = lift $ updTcRef uses $ \seen ->
                let !entry = (name, maybe emptyNameSet unitNameSet first)
                    !seen' = extendNameEnv_C combine seen name entry
                in seen'
              combine new@(name, kinds) old@(_, old_kinds)
                | isEmptyNameSet kinds = new
                | isEmptyNameSet old_kinds = old
                | otherwise =
                    let !merged = kinds `unionNameSet` old_kinds
                    in (name, merged)
              local v = case lookupNameEnv (tcg_local_open_owners env) (idName v) of
                Nothing -> pure ()
                Just owner -> record (idName owner) Nothing
              remember v rhs = do
                lift $ updTcRef definitions $ \cache ->
                  let !cache' = extendVarEnv cache v rhs in cache'
                pure (Just rhs)
              obtain v first_type = do
                known <- lift (readTcRef definitions)
                result <- case lookupVarEnv known v of
                  Just rhs -> pure (Just rhs)
                  Nothing
                    | Just (_, rhs) <- lookupNameEnv locals (idName v) ->
                        if sameTemplateType (exprType rhs) (idType v)
                          then remember v rhs
                          else throwE (UnavailableDefinition (idName v) WrongTemplateType)
                    | Just cls <- isClassOpId_maybe v
                    , not (isUnaryClass cls)
                    , Just tmpl <- maybeUnfoldingTemplate (realIdUnfolding v)
                    , sameTemplateType (exprType tmpl) (idType v) ->
                        remember v tmpl
                    | Just cls <- isClassOpId_maybe v
                    , isUnaryClass cls -> do
                        mb_tmpl <- lift (unaryClassSelRhs cls)
                        case mb_tmpl of
                          Just tmpl | sameTemplateType (exprType tmpl) (idType v) -> remember v tmpl
                          _ -> throwE (UnavailableDefinition (idName v) WrongTemplateType)
                    | Just cls <- isClassOpId_maybe v
                    , not (isUnaryClass cls)
                    , Just val_index <- elemIndex v (classAllSelIds cls) ->
                        let tmpl = mkDictSelRhs cls val_index
                        in if sameTemplateType (exprType tmpl) (idType v)
                             then remember v tmpl
                             else throwE (UnavailableDefinition (idName v) WrongTemplateType)
                    | not (isGlobalId v) -> pure Nothing
                    | otherwise -> do
                        definition <- lift (readOpenDefinition v)
                        case definition of
                          Left failure -> throwE (UnavailableDefinition (idName v) failure)
                          Right rhs -> remember v rhs
                case result of
                  Just _ | isExternalName (idName v) ->
                    record (idName v) (first_type >>= groundFirstHead . (:[]))
                  _ -> pure ()
                pure result
          let origin v = lookupVarEnv origins v
              constructorGRE con = lookupGRE_Name (tcg_rdr_env env) (dataConName con)
              visible con = pure $ isBuiltInSyntax (dataConName con) || case constructorGRE con of
                Just gre -> isLocalGRE gre || any ((== NotBoot) . is_isboot . is_decl) (gre_imp gre)
                Nothing -> False
          outcome <- openReadbackM local_call indexed limit obtain local origin visible result_kind application
          case outcome of
            Left (ReadbackEvaluation failure) -> throwE (CannotReduce failure)
            Left (ReadbackHidden con) -> throwE (HiddenConstructor (tyConName (dataConTyCon con)))
            Left (ReadbackOpaque (Neutral (CaseBlocked n _)))
              | Just actual <- neutralRigidVar n
              , Just ty <- origin actual ->
                  case ty of
                    TyVarTy skolem -> throwE (RigidCase (varName skolem))
                    TermVarTy idx  -> throwE (RigidCase (varName idx))
                    _              -> throwE GroundTypeCase
            Left (ReadbackOpaque _) -> throwE UnexpectedNeutral
            Right (result, constructors) -> do
              dependencies <- lift (readTcRef uses)
              let ordered = sortBy (\(n, _) (m, _) -> stableNameCmp n m) (nonDetNameEnvElts dependencies)
                  flatten (n, kinds)
                    | isEmptyNameSet kinds = [(n, Nothing)]
                    | otherwise = [(n, Just k) | k <- nameSetElemsStable kinds]
                  declarations = mkNameSet
                    [ name | con <- constructors, name <- [dataConName con, tyConName (dataConTyCon con)] ]
              lift (addUsedGREs NoDeprecationWarnings
                [gre | con <- constructors, Just gre <- [constructorGRE con]])
              pure (result, concatMap flatten ordered, declarations)
        else throwE InvalidInput

    rigid v
      | isTyVar v
      = isTcTyVar v && (case tcTyVarDetails v of { SkolemTv{} -> True; _ -> False })
        && isLiftedTypeKind (typeKind (tyVarKind v))
      | otherwise
      = isNativeOpaqueValueId v && isLiftedTypeKind (typeKind (varType v))

    splitOpenRigid (TyVarTy tv) | rigid tv = Just (tv, [])
    splitOpenRigid (TermVarTy v) | rigid v = Just (v, [])
    splitOpenRigid (TermAppTy f a) | rigid f = Just (f, [a])
    splitOpenRigid (AppTy fun arg) = do
      (hd, args) <- splitOpenRigid fun
      pure (hd, args ++ [arg])
    splitOpenRigid _ = Nothing

    kindsMatch tys expected =
      equalLength tys expected &&
      and (zipWith (\t exp_k -> typeKind t `tcEqType` exp_k) tys expected)

    checkedOperand ty
      | Just (v, args) <- splitOpenRigid ty
      = OpenRigid v <$> checkArgs (varType v) args
      | Just (con, rest_args) <- splitPromotedDataConApp ty
      , Just (parent, parameters) <- splitTyConApp_maybe (typeKind ty)
      , parent == dataConTyCon con
      , Just field_types <- openDataConFieldTypes con parameters
      , let (prefix, fields) = splitAt (length parameters) rest_args
      , equalLength prefix parameters
      , and (zipWith tcEqType prefix parameters)
      , kindsMatch fields field_types
      = OpenConstructor con (map Type parameters) <$> traverse checkedOperand fields
      | indexed
      , Just (con, rest_args) <- splitPromotedDataConApp ty
      , let (source, fields) = splitAt (length (dataConUserTyVars con)) rest_args
      , Just (worker, proofs, field_types) <- openIndexedDataCon con (typeKind ty) source
      , kindsMatch fields field_types
      = OpenConstructor con (map Type worker ++ map Coercion proofs) <$> traverse checkedOperand fields
      | indexed
      , CastTy inner co <- ty
      , let lhs = openFamilyReduction (coercionLKind co)
            rhs = openFamilyReduction (coercionRKind co)
      , reductionReducedType lhs `tcEqType` reductionReducedType rhs
      = (`OpenCasted` co) <$> checkedOperand inner
      | indexed
      , Just (con, rest_args) <- splitPromotedDataConApp ty
      , let (univ_args, fields) = splitAt (length (dataConUnivTyVars con)) rest_args
      , Just telescope <- openRetainedDataCon con (typeKind ty) univ_args
      , length fields == length telescope
      , let retainedKindsMatch _ [] [] = True
            retainedKindsMatch pairs ((mb_w, raw_k) : rest_t) (arg : rest_a) =
              let expected_k = instRetainedFieldType pairs raw_k
                  arg_k      = typeKind arg
                  ok         = arg_k `tcEqType` expected_k
                               || reductionReducedType (openFamilyReduction arg_k)
                                    `tcEqType` reductionReducedType (openFamilyReduction expected_k)
                  pairs'     = case mb_w of
                                 Just w  -> (w, arg) : pairs
                                 Nothing -> pairs
              in ok && retainedKindsMatch pairs' rest_t rest_a
            retainedKindsMatch _ _ _ = False
      , retainedKindsMatch [] telescope fields
      = OpenConstructor con (map Type univ_args) <$> traverse checkedOperand fields
      -- See Note [Type operands of open calls].
      | isLiftedTypeKind (typeKind ty)
      , not (anyFreeVarsOfType isMetaTyVar ty)
      = Just (OpenGroundType ty)
      -- See Note [Ground type operands of local calls].
      | Just (FTF_T_T, _, mult, _, _) <- splitFunTy_maybe (typeKind ty)
      , isManyTy mult, noFreeVarsOfType ty
      = Just (OpenGroundType ty)
      | otherwise = Nothing

    resolveCallbackArg env orig@(OpenGroundType ty)
      | Just (FTF_T_T, _, mult, _, _) <- splitFunTy_maybe (typeKind ty)
      , isManyTy mult = do
          mb_expr <- resolveGroundCallback env ty
          pure $ case mb_expr of
            Just expr -> (True, OpenKnownFun expr)
            Nothing   -> (False, orig)
    resolveCallbackArg env (OpenConstructor con erased fields) = do
      pairs <- traverse (resolveCallbackArg env) fields
      pure (any fst pairs, OpenConstructor con erased (map snd pairs))
    resolveCallbackArg env (OpenCasted inner co) = do
      (changed, inner') <- resolveCallbackArg env inner
      pure (changed, OpenCasted inner' co)
    resolveCallbackArg _ other = pure (False, other)

    resolveGroundCallback env ty
      | TermVarTy fn <- ty
      , not (isWithheldBodyId fn)
      , not (maybe False (isImportedTableWithoutEquations (tcg_semantic_mod env)) (sourceTableId_maybe fn))
      , varType fn `tcEqType` typeKind ty
      = pure (Just (Var fn))
      | Just (tc, ty_args) <- splitTyConApp_maybe ty
      , Just term_occ <- sourceTableTermOcc (nameOccName (tyConName tc))
      , not (isImportedTableWithoutEquations (tcg_semantic_mod env) tc)
      = do mb_fn <- case nameModule_maybe (tyConName tc) of
             Just md | md == tcg_semantic_mod env ->
               pure $ case [ owner | (owner, _) <- nonDetNameEnvElts (tcg_local_open_defs env)
                                   , nameOccName (idName owner) == term_occ ] of
                 [owner] -> Just owner
                 _       -> Nothing
             Just md ->
               tryTcDiscardingErrs (pure Nothing) $ do
                 nm <- lookupOrig md term_occ
                 thing <- tcLookupGlobal nm
                 pure $ case thing of
                   AnId fn | not (isWithheldBodyId fn) -> Just fn
                   _                                   -> Nothing
             Nothing -> pure Nothing
           pure $ do
             fn <- mb_fn
             let (tvs, _) = splitForAllTyVars (varType fn)
             -- Do not pass value arguments of a partial source family as Core
             -- Type arguments; only instantiate leading forall type binders.
             guard (length ty_args <= length tvs)
             let expr = mkApps (Var fn) (map Type ty_args)
             expr <$ guard (exprType expr `tcEqType` typeKind ty)
      | otherwise = pure Nothing

    -- Reflect the same unmatchable applications that readback can produce.
    -- See Note [Readback of a rigid callback application] in GHC.Core.OpenWhnf.
    checkArgs _ [] = Just []
    checkArgs kind (arg : rest) = do
      (FTF_T_T, ma, mult, domain, result) <- splitFunTy_maybe kind
      guard (ma `tcEqType` unmatchableDataConTy && isManyTy mult && typeKind arg `tcEqType` domain)
      (:) <$> checkedOperand arg <*> checkArgs result rest

    buildArgument (!state, args) operand = do
      (!state', arg) <- buildOperand state operand
      pure (state', arg : args)

    buildOperand state (OpenRigid v args) = do
      (state', head_expr) <- symbolFor state v
      (final, revArgs) <- foldM buildArgument (state', []) args
      pure (final, mkApps head_expr (reverse revArgs))
    -- See Note [Ground type operands of local calls].
    buildOperand (OperandState symbols origins) (OpenGroundType ty) = do
      symbol <- freshSymbol (typeKind ty)
      pure (OperandState symbols (extendVarEnv origins symbol ty), Var symbol)
    buildOperand state (OpenKnownFun expr) = pure (state, expr)
    buildOperand state (OpenCasted inner co) = do
      (state', inner_expr) <- buildOperand state inner
      pure (state', mkCast inner_expr (mkSubCo co))
    buildOperand state (OpenConstructor con erased fields) = do
      (state', revFields) <- foldM buildArgument (state, []) fields
      let fieldExprs = reverse revFields
          tc         = dataConTyCon con
      case (newTyConCo_maybe tc, traverse (\case Type t -> Just t; _ -> Nothing) erased, fieldExprs) of
        (Just nt_ax, Just tys, [fieldExpr]) | isNewTyCon tc ->
          pure (state', mkCast fieldExpr (mkSymCo (mkUnbranchedAxInstCo Representational nt_ax tys [])))
        _ ->
          pure (state', mkApps (Var (dataConWorkId con)) (erased ++ fieldExprs))

    symbolFor state@(OperandState symbols origins) v =
      case lookupVarEnv symbols v of
        Just symbol -> pure (state, Var symbol)
        Nothing -> do
          symbol <- freshSymbol (varType v)
          let src_ty = if isTyVar v then mkTyVarTy v else TermVarTy v
          pure (OperandState (extendVarEnv symbols v symbol)
                             (extendVarEnv origins symbol src_ty),
                Var symbol)

    freshSymbol kind = do
      unique <- newUnique
      pure (mkSysLocal (fsLit "open-type-operand") unique manyDataConTy kind)
observeOpenTypeWith _ _ _ _ _ = pure (Left InvalidInput)

{- Note [Type operands of open calls]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
An operand of kind Type is opaque to the observer, so any such operand is
admitted: Fin One, Fin (Succ Zero), Fin (Succ n) for a rigid n, and a call
such as T:finSucc Zero. Readback returns the operand unchanged, because it
cannot apply or inspect it. So a free variable of the operand cannot meet a
binder of the callee, and a family in the operand stays for the solver.
'tcTryOpenTypeCall' first rewrites the operand with the family axioms, so a
reducible call such as T:add One Zero becomes the constructor Succ One, which
the observer can match.

The open path in 'tcTermAppInType' admits every operand built from type
constructors, promoted constructors, and rigid variables. If an operand
still has no representation, for example a Nat-valued call that does not
reduce, the observer reports InvalidInput, and GHC tries the closed path, as
it did before. A function-valued operand must be closed; see
Note [Readback of a rigid callback application] in "GHC.Core.OpenWhnf".
-}

{- Note [Ground type operands of local calls]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A checked local definition can project an ordinary type such as Bool.
Like a skolem of kind Type, the type is an opaque operand of the
observer. Store its checked source type as the symbol's origin.
Readback can return that exact type. Evaluation cannot inspect the
source type or treat it as a runtime constructor. A case demanding
its value remains stuck. Keep runtime literal evaluation on the
ordinary imported-code path.

A closed operand of a function kind is opaque in the same way. Examples are
an unsaturated family such as T:finSucc, a partial application such as
T:f2 Zero, and the eta family that stands for Fin or Succ at an unmatchable
arrow. The callee can apply the operand, as in apply f x = f x. Readback
turns the application of its symbol into the application of the operand,
T:finSucc x (see Note [Readback of a rigid callback application] in
"GHC.Core.OpenWhnf"). The solver then reduces this application with the
equations of the operand. Such an operand can contain a family, because the
observer never looks inside it.
-}

-- | A demanded external definition was unavailable to the observer.
data DefinitionFailure
  = UnavailableModule
  | UnavailableLocalMethod
  | CannotReadInterface
  | MissingTemplate
  | WrongTemplateType
  deriving (Eq, Show)

-- | Recover the polymorphic or monomorphic signature of an open source function.
openTypeFunctionSignature :: Bool -> Id -> Maybe ([TyVar], [Kind], Kind, CoreExpr -> CoreExpr)
openTypeFunctionSignature = openTypeSignature False

-- | Recover the polymorphic or monomorphic signature of a 0-ary top-level constant.
-- See Note [Bare top-level constants in source types] in GHC.Rename.Env.
openTypeConstantSignature :: Bool -> Id -> Maybe ([TyVar], Kind, CoreExpr -> CoreExpr)
openTypeConstantSignature local_families constant = do
  (tvs, domains, result, wrap) <- openTypeSignature True local_families constant
  guard (null domains && isNothing (splitFunTy_maybe result))
  pure (tvs, result, wrap)

-- | Recover the signature of an open source function or 0-ary constant.
openTypeSignature :: Bool -> Bool -> Id -> Maybe ([TyVar], [Kind], Kind, CoreExpr -> CoreExpr)
openTypeSignature allow_nullary local_families function
  | all liftedUniversal binders
  = do (wrap, (domains, result)) <- case termKinds body of
         Just kinds -> Just (id, kinds)
         Nothing | local_families -> do
           let Reduction _ reduced = openFamilyReduction body
           kinds <- termKinds reduced
           let wrap expr =
                 let Reduction co _ = openFamilyReduction (exprType expr)
                 in mkCast expr (mkSubCo co)
           pure (wrap, kinds)
         _ -> Nothing
       guard (allow_nullary || not (null domains))
       pure (tvs, domains, result, wrap . apply_mult)
  | otherwise = Nothing
  where
    (binders0, body0) = splitForAllForAllTyBinders (idType function)
    -- Apply Many after the ordinary type arguments. Keep the actual selector Id.
    -- See Note [Certifying imported record selectors] in GHC.Tc.Gen.SourceTable.
    (binders, body, apply_mult)
      | Just (params, (_, Bndr mult _)) <- unsnoc binders0
      , ordinaryRecordSelectorMultiplicity function == Just mult =
          (params, substTyWith [mult] [manyDataConTy] body0, \e -> App e (Type manyDataConTy))
      | otherwise = (binders0, body0, id)
    tvs = [v | (_, Bndr v _) <- binders]
    binder_tys = map mkTyVarTy tvs
    bound ty = any (tcEqType ty) binder_tys
    domainKind = openKind False
    openKind allow_indexed ty
      | bound ty || tcIsLiftedTypeKind ty = Just ty
      | Just (FTF_T_T, ma, mult, a, b) <- splitFunTy_maybe ty
      , ma `tcEqType` unmatchableDataConTy
      , isManyTy mult
      = mkVisFunTyManyU <$> domainKind a <*> domainKind b
      | Just (con, parameters) <- splitTyConApp_maybe ty
      , isLiftedDataOrNewTyCon con
      , tyConArity con == length parameters
      , all openDataCon (tyConDataCons con)
        || (allow_indexed && isBoxedDataTyCon con)
      = mkTyConApp con <$> traverse paramKind parameters
      | otherwise = Nothing
    paramKind p
      | Just d <- domainKind p = Just d
      | isTyFamFree p && all (`elem` tvs) (tyCoVarsOfTypeList p) = Just p
      | Just (fam, fargs) <- splitTyConApp_maybe p
      , isJust (closedFamilyTyConCoAxiom_maybe fam)
      , all (`elem` tvs) (tyCoVarsOfTypeList p)
      , all (isJust . paramKind) fargs
      = Just p
      | otherwise = Nothing
    termKinds ty
      | Just (FTF_T_T, matchability, multiplicity, domain, result) <- splitFunTy_maybe ty
      , matchability `tcEqType` unmatchableDataConTy
      , isManyTy multiplicity = do
          input <- domainKind domain
          (inputs, output) <- termKinds result
          pure (input : inputs, output)
      -- See Note [Open primitive literal results] in GHC.Core.OpenWhnf.
      | not allow_nullary
      , isOpenPrimitiveResultKind ty
      = Just ([], ty)
      -- A bare constant can use indexed constructor readback.
      -- See Note [Observing indexed constructor cases] in GHC.Core.OpenWhnf.
      | otherwise = ([],) <$> openKind allow_nullary ty

-- | Check for a saturated boxed kind that needs indexed constructor readback.
isOpenIndexedConstantKind :: Kind -> Bool
isOpenIndexedConstantKind ty
  | Just (con, args) <- splitTyConApp_maybe ty
  = isBoxedDataTyCon con && tyConArity con == length args
    && any (not . openDataCon) (tyConDataCons con)
  | otherwise = False

-- | Check whether the ordinary open signature admits the constructor.
openDataCon :: DataCon -> Bool
openDataCon con = isVanillaDataCon con || dataConHasPromotedRetained con

-- | Instantiate the type binders at 'Type' (or 'Any' at their instantiated kind) and recover the checked input and result kinds.
instantiateOpenTypeFunction :: Bool -> Id -> Maybe (CoreExpr, [Kind], Kind)
instantiateOpenTypeFunction local_families function = do
  (tvs, domains, result, wrap) <- openTypeFunctionSignature local_families function
  let chooseInst acc tv =
        let k = substTyWith (map fst acc) (map snd acc) (tyVarKind tv)
            t = if tcIsLiftedTypeKind k then liftedTypeKind else anyTypeOfKind k
        in acc ++ [(tv, t)]
      inst_pairs = foldl' chooseInst [] tvs
      inst_tys   = map snd inst_pairs
      inst       = substTyWith tvs inst_tys
      applied    = foldl' (\expr t -> App expr (Type t)) (Var function) inst_tys
  pure (wrap applied, map inst domains, inst result)

-- | Instantiate a selected binary method using the kinds of both operands.
instantiateOpenMethod :: Id -> Kind -> Kind -> Maybe (CoreExpr, Kind)
instantiateOpenMethod worker left right = do
    let (binders, body) = splitForAllForAllTyBinders (idType worker)
    guard (all liftedUniversal binders)
    (FTF_T_T, _, _, callback, rest) <- splitFunTy_maybe body
    (FTF_T_T, _, _, receiver, result) <- splitFunTy_maybe rest
    subst <- tcMatchTys [callback, receiver] [left, right]
    args <- traverse (\(_, Bndr v _) -> lookupTyVar subst v) binders
    guard (all (isLiftedTypeKind . typeKind) args)
    let method = mkApps (Var worker) (map Type args)
        result_kind = substTy subst result
    guard (exprType method `tcEqType` mkVisFunTyManyU left (mkVisFunTyManyU right result_kind))
    pure (method, result_kind)

-- | Specialize a class method by recursively resolving its dictionary constraints
-- in 'InstEnv' so 'observeOpenType' can unfold the dictionary directly in Core.
-- Returns the specialized Core expression, the '(PredType, ExpectedSourceDFun)'
-- pairs that the caller must verify against lexical Givens via 'DE_SourceMethod',
-- and all resolved 'DFunId's for active-rule checks.
instantiateOpenDictMethod
  :: Id -> [Type] -> [Kind] -> Kind
  -> TcM (Maybe (CoreExpr, [(PredType, ExpectedSourceDFun)], [Id]))
instantiateOpenDictMethod fun ty_args doms result_kind
  | let (ma_tvs, theta, _) = tcSplitSigmaTy (idType fun)
        tvs                = map snd ma_tvs
  , equalLength tvs ty_args
  , not (null theta) = do
      let inst_theta = substTheta (zipTvSubst tvs ty_args) theta
          expected   = foldr mkVisFunTyManyU result_kind doms
      mb_dicts <- traverse (resolveDict 16) inst_theta
      pure $ do
        resolved <- sequence mb_dicts
        let dicts  = [ d | (d, _, _) <- resolved ]
            checks = zip inst_theta [ ex | (_, ex, _) <- resolved ]
            dfuns  = concat [ ds | (_, _, ds) <- resolved ]
            specialized = mkApps (Var fun) (map Type ty_args ++ dicts)
        (specialized, checks, dfuns) <$ guard (exprType specialized `tcEqType` expected)
  | otherwise = pure Nothing
  where
    resolveDict :: Int -> PredType -> TcM (Maybe (CoreExpr, ExpectedSourceDFun, [Id]))
    resolveDict depth pred_ty
      | depth <= 0 = pure Nothing
      | Just (cls, tys) <- getClassPredTys_maybe pred_ty
      , all isTyFamFree tys = do
          insts <- tcGetInstEnvs
          env   <- getGblEnv
          case lookupUniqueInstEnv insts cls tys of
            Right (inst, inst_ty_args)
              | not (isIncoherent inst) -> do
                  let dfun      = instanceDFunId inst
                      dfun_name = idName dfun
                      is_local  = nameModule_maybe dfun_name == Just (tcg_semantic_mod env)
                  if is_local && isNothing (lookupNameEnv (tcg_local_open_defs env) dfun_name)
                    then pure Nothing
                    else do
                      let (d_ma_tvs, d_theta, _) = tcSplitSigmaTy (idType dfun)
                          d_tvs                  = map snd d_ma_tvs
                      if not (equalLength d_tvs inst_ty_args)
                        then pure Nothing
                        else do
                          let sub_preds = substTheta (zipTvSubst d_tvs inst_ty_args) d_theta
                          mb_subs <- traverse (resolveDict (depth - 1)) sub_preds
                          pure $ do
                            subs <- sequence mb_subs
                            let sub_exprs = [ d | (d, _, _) <- subs ]
                                sub_exps  = [ ex | (_, ex, _) <- subs ]
                                sub_dfuns = concat [ ds | (_, _, ds) <- subs ]
                                d_expr    = mkApps (Var dfun) (map Type inst_ty_args ++ sub_exprs)
                            (d_expr, ExpectedSourceDFun dfun sub_exps, dfun : sub_dfuns)
                              <$ guard (exprType d_expr `tcEqType` pred_ty)
            _ -> pure Nothing
      | otherwise = pure Nothing

-- | An ordinary erased parameter of lifted or small kind.
liftedUniversal :: (Type, VarBndr TyVar ForAllTyFlag) -> Bool
liftedUniversal (_, Bndr v (Invisible _)) =
    isTyVar v && (tyVarKind v `tcEqType` liftedTypeKind || tcIsLiftedTypeKind (typeKind (tyVarKind v)))
liftedUniversal _ = False

{- Note [Observing an imported method worker]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The kind of a mapping operand determines the class parameter. It does
not determine the dictionary. The caller uses the solver with the
signature and lexical Givens. It must select the exact imported DFun.

Read the DFun from its full interface, which keeps the unfolding even
when the reader ignores interface pragmas. The unfolding stores the
constructor arguments in class selector order. Accept a dictionary
with no binders, and use the selector's slot only when it names an
imported worker of the specialized method type.

The caller records the selector, dictionary, and worker for rule checks
and recompilation. The observer reads the worker body on demand and
records any further calls it follows. A method can return a constructor
without inspecting its callback. A rigid callback with a type-variable origin
can also occur in a returned field. The next call can use that field as
a symbolic input. A case that needs its value remains stuck.
-}

-- | Read the direct method field of the imported ground dictionary.
-- See Note [Observing an imported method worker].
readOpenMethodWorker :: Id -> Id -> TcM (Either OpenTypeFailure Id)
readOpenMethodWorker dfun selector = do
    tcgEnv <- getGblEnv
    info <- readOpenIdInfo dfun
    let this_mod = tcg_semantic_mod tcgEnv
        worker_ok w = isGlobalId w
                      && not (isWithheldBodyId w)
                      && not (maybe False (isImportedTableWithoutEquations this_mod) (sourceTableId_maybe w))
    case info of
      Left failure -> unavailable failure
      Right (iface, items)
        | Just (cls, [domain]) <- getClassPredTys_maybe (idType dfun)
        , let mod = mi_semantic_module iface
              selectors = classAllSelIds cls
        -> case [ops | HsUnfold _ (IfDFunUnfold [] ops) <- items] of
             [parameter : fields]
               | equalLength selectors fields
               , Just field@IfaceExt{} <- lookup selector (zip selectors fields) -> do
                   args <- readOpenIfaceExpr mod (traverse tcIfaceExpr [parameter, field])
                   case args of
                     [Type actual, Var worker]
                       | actual `tcEqType` domain, worker_ok worker
                       , sameTemplateType (idType worker) (classMethodInstTy selector [domain]) ->
                           pure (Right worker)
                     _ -> unavailable WrongTemplateType
             _ -> do
               -- Fall back to the cached ghc.type-eval-bodies.v1 field when
               -- -O0 omitted IfDFunUnfold from mi_decls.
               mb_teb <- readCachedTypeEvalBodies iface
               case mb_teb >>= lookup (getOccName dfun) . iteb_dfuns >>= lookup (idName selector) of
                 Just worker_name -> do
                   thing <- readOpenIfaceExpr mod (tcIfaceGlobal worker_name)
                   case thing of
                     AnId worker
                       | worker_ok worker
                       , sameTemplateType (idType worker) (classMethodInstTy selector [domain]) ->
                           pure (Right worker)
                     _ -> unavailable WrongTemplateType
                 Nothing -> unavailable MissingTemplate
      _ -> unavailable MissingTemplate
  where
    unavailable = pure . Left . UnavailableDefinition (idName dfun)

-- | Read the checked expression for one demanded ordinary import.
-- Use a full interface because EPS may discard the optimizer's IdInfo.
-- The caller records the Id Name when it consumes the returned definition.
readOpenDefinition :: Id -> TcM (Either DefinitionFailure CoreExpr)
readOpenDefinition identifier = do
  tcgEnv <- getGblEnv
  let this_mod = tcg_semantic_mod tcgEnv
      can_cache = not (isInteractiveModule (tcg_mod tcgEnv))
                  && isGlobalId identifier
                  && nameModule_maybe (idName identifier) /= Just this_mod
  if isWithheldBodyId identifier
     || isOpaquePragma (idInlinePragma identifier)
     || maybe False (isImportedTableWithoutEquations this_mod) (sourceTableId_maybe identifier)
    then pure (Left MissingTemplate)
    else do
      cached <- if can_cache
                  then (\s -> lookupVarEnv (scs_open_eval_defs s) identifier)
                         <$> readTcRef (tcg_source_check tcgEnv)
                  else pure Nothing
      case cached of
        Just body -> pure (Right body)
        Nothing -> do
          res <- readOpenDefinitionUncached identifier
          case res of
            Right body | can_cache ->
              updTcRef (tcg_source_check tcgEnv) $ \s ->
                let !defs' = extendVarEnv (scs_open_eval_defs s) identifier body
                in s { scs_open_eval_defs = defs' }
            _ -> pure ()
          pure res

readOpenDefinitionUncached :: Id -> TcM (Either DefinitionFailure CoreExpr)
readOpenDefinitionUncached identifier = do
      hscEnv <- getTopEnv
      info <- readOpenIdInfo identifier
      let fallback = do
            mb_st <- case sourceTableId_maybe identifier of
              Just table -> sourceTableCoreTemplate identifier table
              Nothing    -> pure Nothing
            pure $ maybe (Left MissingTemplate) Right mb_st
          try_simplified iface =
            let mod = mi_semantic_module iface
                is_home = toUnitId (moduleUnit mod) `Set.member` hsc_all_home_unit_ids hscEnv
                mb_rhs = listToMaybe
                  [ rhs
                  | not is_home
                  , bind <- maybe [] mi_sc_extra_decls (mi_simplified_core iface)
                  , (IfGblTopBndr nm, IfRhs rhs) <- case bind of
                      IfaceNonRec b r -> [(b, r)]
                      IfaceRec prs    -> prs
                  , nm == idName identifier ]
            in case mb_rhs of
                 Nothing -> pure Nothing
                 Just rhs -> tryTcDiscardingErrs (pure Nothing) $ do
                   body <- readOpenIfaceExpr mod (tcIfaceExpr rhs)
                   pure $ if sameTemplateType (exprType body) (idType identifier)
                            then Just body else Nothing
      case info of
        Left MissingTemplate -> pure (Left MissingTemplate)
        Left failure -> do
          fb <- fallback
          pure $ case fb of
            Right tmpl -> Right tmpl
            Left _     -> Left failure
        Right (iface, items)
          | let mod = mi_semantic_module iface
          , [template] <- [template | HsUnfold _ (IfCoreUnfold _ _ _ template) <- items] -> do
              body <- readOpenIfaceExpr mod (tcIfaceExpr template)
              pure $ if sameTemplateType (exprType body) (idType identifier)
                then Right body
                else Left WrongTemplateType
          | let mod = mi_semantic_module iface
          , [IfDFunUnfold bs ops] <- [df | HsUnfold _ df@IfDFunUnfold{} <- items]
          , let (_, _, cls, _) = tcSplitDFunTy (idType identifier)
                con_name       = idName (dataConWrapId (classDataCon cls))
                iface_rhs      = foldr (\b e -> IfaceLam (b, IfaceNoOneShot, ProgrammaticMode) e)
                                       (foldl' IfaceApp (IfaceExt con_name) ops) bs -> do
              body <- readOpenIfaceExpr mod (tcIfaceExpr iface_rhs)
              pure $ if sameTemplateType (exprType body) (idType identifier)
                then Right body
                else Left WrongTemplateType
          | otherwise -> do
              -- Check the cached ghc.type-eval-bodies.v1 field when HsUnfold is
              -- absent (for example at -O0 or on NOINLINE / recursive definitions).
              mb_teb <- readCachedTypeEvalBodies iface
              case mb_teb >>= lookup (getOccName identifier) . iteb_bodies of
                Just template -> do
                  body <- readOpenIfaceExpr (mi_semantic_module iface) (tcIfaceExpr template)
                  pure $ if sameTemplateType (exprType body) (idType identifier)
                    then Right body
                    else Left WrongTemplateType
                Nothing -> do
                  mb_sc <- try_simplified iface
                  case mb_sc of
                    Just body -> pure (Right body)
                    Nothing   -> fallback

-- | Synthesize the dictionary-unwrap selector expression for a unary class method.
unaryClassSelRhs :: Class -> TcM (Maybe CoreExpr)
unaryClassSelRhs cls
  | isUnaryClass cls
  , let tc = classTyCon cls
  , [data_con] <- tyConDataCons tc
  , [Scaled _ field_ty] <- dataConRepArgTys data_con
  = do
      u1 <- newUnique
      u2 <- newUnique
      let tvs      = dataConUnivTyVars data_con
          tv_tys   = map mkTyVarTy tvs
          pred_ty  = mkTyConApp tc tv_tys
          dict_id  = mkSysLocal (fsLit "dict") u1 manyDataConTy pred_ty
          field_id = mkSysLocal (fsLit "meth") u2 manyDataConTy field_ty
          rhs_body = case newTyConCo_maybe tc of
            Just nt_ax -> mkCast (Var dict_id) (mkUnbranchedAxInstCo Representational nt_ax tv_tys [])
            Nothing    -> Case (Var dict_id) dict_id field_ty [Alt (DataAlt data_con) [field_id] (Var field_id)]
      pure (Just (mkLams tvs (Lam dict_id rhs_body)))
  | otherwise = pure Nothing

-- | Read an imported declaration with its interface and optimizer information.
readOpenIdInfo :: Id -> TcM (Either DefinitionFailure (ModIface, [IfaceInfoItem]))
readOpenIdInfo identifier = do
  hscEnv <- getTopEnv
  tcgEnv <- getGblEnv
  let requested = idName identifier
      this_mod = tcg_semantic_mod tcgEnv
  if isWithheldBodyId identifier
     || isOpaquePragma (idInlinePragma identifier)
     || maybe False (isImportedTableWithoutEquations this_mod) (sourceTableId_maybe identifier)
    then pure (Left MissingTemplate)
    else case nameModule_maybe requested of
      Just mod
        | mod == this_mod, Just _ <- isClassOpId_maybe identifier
        -> pure (Left UnavailableLocalMethod)
      Just mod
        | mod /= this_mod
        , not (isHoleModule mod)
        , not (isInteractiveModule mod)
        , (installed, Nothing) <- getModuleInstantiation mod
        , not (isBootImport tcgEnv installed) -> do
            recordReadBodies [requested]
            let can_cache = not (isInteractiveModule (tcg_mod tcgEnv))
            cached <- if can_cache
                        then Map.lookup mod . scs_open_eval_ifaces <$> readTcRef (tcg_source_check tcgEnv)
                        else pure Nothing
            readResult <- case cached of
              Just entry -> pure (Right entry)
              Nothing -> do
                loaded <- liftIO (openDefinitionIface hscEnv mod installed)
                case loaded of
                  Left failure -> pure (Left failure)
                  Right iface
                    | isHsBootOrSig (mi_hsc_src iface) -> pure (Left UnavailableModule)
                    | otherwise -> do
                        let !decl_env = indexIfaceIdDecls iface
                            entry = (iface, decl_env)
                        when can_cache $
                          updTcRef (tcg_source_check tcgEnv) $ \s ->
                            s { scs_open_eval_ifaces = Map.insert mod entry (scs_open_eval_ifaces s) }
                        pure (Right entry)
            case readResult of
              Left failure -> pure (Left failure)
              Right (iface, decl_env) ->
                case lookupNameEnv decl_env requested of
                  Just [(dets, info)]
                    | not (is_withheld_dets dets)
                    , not (any is_opaque_item info) -> pure (Right (iface, info))
                  _ -> pure (Left MissingTemplate)
      _ -> pure (Left UnavailableModule)
  where
    indexIfaceIdDecls iface =
      foldl' add_decl emptyNameEnv (mi_decls iface)
      where
        add_decl acc (_, IfaceId { ifName = name, ifIdDetails = dets, ifIdInfo = info }) =
          extendNameEnv_C (++) acc name [(dets, info)]
        add_decl acc _ = acc
    is_withheld_dets IfWithheldBodyId           = True
    is_withheld_dets (IfUninterpTableId _ True) = True
    is_withheld_dets _                          = False
    is_opaque_item (HsInline prag) = isOpaquePragma prag
    is_opaque_item _               = False
    isBootImport env installed =
      case lookupInstalledModuleEnv (imp_boot_mods (tcg_imports env)) installed of
        Just dep -> gwib_isBoot dep == IsBoot
        Nothing -> False

-- | Read an expression in the module that supplied its interface.
readOpenIfaceExpr :: Module -> IfL a -> TcM a
readOpenIfaceExpr mod readExpr = initIfaceTcRn $
    initIfaceLcl mod (text "open term definition") NotBoot readExpr

-- | Read a complete interface without repopulating the external package table.
-- The compilation manager already has complete interfaces for its loaded
-- home modules. Do not reopen unloaded home modules from disk in that mode.
openDefinitionIface :: HscEnv -> Module -> InstalledModule -> IO (Either DefinitionFailure ModIface)
openDefinitionIface hscEnv mod installed = do
  fromHome <- HUG.lookupHugByModule mod (hsc_HUG hscEnv)
  case fromHome of
    Just hmi -> pure (Right (hm_iface hmi))
    Nothing
      | not (isOneShot (ghcMode (hsc_dflags hscEnv)))
      , toUnitId (moduleUnit mod) `Set.member` hsc_all_home_unit_ids hscEnv ->
          pure (Left UnavailableModule)
      | otherwise -> do
          loaded <- findAndReadIface hscEnv (text "open term definition") installed mod NotBoot
          case loaded of
            Failed _ -> pure (Left CannotReadInterface)
            Succeeded (iface, _) -> pure (Right iface)

-- | Describe why a candidate cannot elaborate to a type.
openTypeFailureReason :: OpenTypeFailure -> (Maybe Name, String)
openTypeFailureReason InvalidInput =
  (Nothing, "The open evaluator could not represent an operand at the required kind. " ++
    "Use rigid variables or ordinary boxed constructors with lazy fields for symbolic inputs. " ++
    "The evaluator instantiates lifted polymorphic parameters at Type.")
openTypeFailureReason (UnavailableDefinition name failure) =
  (Just name, case failure of
    UnavailableModule -> "A referenced definition does not come from an ordinary imported module."
    UnavailableLocalMethod -> "Evaluation needs a local class method whose definition is unavailable at this call."
    CannotReadInterface -> "The interface for a referenced definition could not be read."
    MissingTemplate -> "The interface for a referenced definition contains no usable Core unfolding. " ++
      "Use an interface that exposes the unfolding or provides a checked equation for this call."
    WrongTemplateType -> "The type of a referenced unfolding disagrees with its declared type.")
openTypeFailureReason (CannotReduce failure) =
  (Nothing, case failure of
    Exhausted -> "Reduction exceeded the open evaluation step limit (-freduction-depth)."
    UnsupportedCore -> "Reduction reached an unsupported Core expression."
    MissingAlternative -> "Reduction reached a case without a matching alternative.")
openTypeFailureReason (RigidCase scrutinee) =
  (Nothing, "Reduction stopped at a case on the rigid argument " ++ getOccString scrutinee ++
    ". A checked equation can retain this case until the argument's constructor is known.")
openTypeFailureReason GroundTypeCase =
  (Nothing, "Reduction cannot inspect the value of a type operand. A type operand supplies no runtime value.")
openTypeFailureReason (HiddenConstructor name) =
  (Nothing, "A result constructor of " ++ getOccString name ++ " is not in scope through an ordinary import.")
openTypeFailureReason UnexpectedNeutral =
  (Nothing, "Reduction did not produce a supplied rigid variable, an application of a supplied type-level callback, or a finite constructor value with supported fields.")

{- Note [Open source calls]
~~~~~~~~~~~~~~~~~~~~~~~~~~~
When a type expression applies a term function to open operands (rigid type
variables or constructors with symbolic fields), 'observeOpenType' evaluates
the instantiated Core unfolding symbolically to weak head normal form and
reads back a 'Type' (see Eisenberg and Stolarek, "Promoting Functions to Type
Families in Haskell", Haskell Symposium 2014).

Admit a lifted invisible @forall@ telescope and saturated unrestricted arrows,
instantiating each parameter at 'Type'. Construct a symbolic pair only when the
source supplies a pair constructor; a bare variable of pair kind stays neutral
so projections on it block. Each distinct skolem receives a fresh symbolic 'Id'
in the observer and reifies back by identity without emitting residual Core.

Read unfoldings directly from full module interfaces so observation remains
independent of @-fignore-interface-pragmas@ at @-O0@. Record only definitions
unfolded during evaluation for rewrite-rule validation and recompilation
tracking, and bound evaluation steps by @-freduction-depth@.
-}
