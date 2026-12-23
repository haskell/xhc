{-# LANGUAGE TypeFamilies #-}

{-
(c) The University of Glasgow 2006
(c) The GRASP/AQUA Project, Glasgow University, 1992-1998
-}

-- | Compile-time evaluation of closed term applications in types.
module GHC.Tc.Gen.ClosedEval
  ( tcRunClosedCall
  , tcPrepareClosedApplication
  , tcPrepareClosedFunctionValue
  , tcPrepareClosedResult
  , tcCheckClosedCallContext
  , tcPreflightClosedCall
  , tcDecodeClosedCallOperand
  , tcHasClosedCallExecutable
  , tcHasClosedValueShape
  , rewriteSameModuleClosedExpr
  , desugarStagedExpr
  , tcTopSpliceExprWith
  , checkClosedCallLocalRules
  ) where

import GHC.Prelude

import GHC.Driver.Config.Diagnostic (initDiagOpts, initDsMessageOpts)
import GHC.Driver.DynFlags
import GHC.Driver.Env
import GHC.Driver.Errors (printMessages)
import GHC.Driver.Main (hscCompileCoreExpr)
import GHC.Driver.Main.Passes (hscLoadSameModuleClosedBcos)
import GHC.Driver.Ppr (showPpr, showSDocForUser)
import GHC.Driver.Session (packageTrustOn, safeInferOn, safeLanguageOn)

import GHC.Hs

import GHC.Tc.Errors.Types
import GHC.Tc.Gen.Expr (tcCheckMonoExpr)
import GHC.Tc.Gen.OpenTypeEval (readOpenDefinition, readOpenMethodWorker)
import GHC.Tc.Gen.SourceTable
  ( captureSourceMethodProof, closedSourceProofArgs, coreRuleTrustedOrVerified
  , currentImportedId, desugarLocalDefsForRuleCheck, isImportedTableWithoutEquations
  , readCachedTypeEvalBodies, sourceRuleOwners, unfoldingTemplateOrDFun
  , unloadedSourceRuleHeads, unverifiedLocalRuleOwners, visibleSourceMethodRules )
import GHC.Tc.Solver (simplifyTopNoDefaulting)
import GHC.Tc.Types.Constraint (WantedConstraints)
import GHC.Tc.Types.Evidence (EvBind, TcEvBinds(..))
import GHC.Tc.Utils.Env (tcGetInstEnvs, tcLookupClass, tcLookupId, tcLookupIdMaybe, tcLookupTyCon)
import GHC.Tc.Utils.Monad
import GHC.Tc.Utils.TcType
import GHC.Tc.Zonk.Type (zonkTopLExpr)

import qualified GHC.Core as Core
import GHC.Core.Class (classMethods, className)
import GHC.Core.Coercion
  ( coercionLKind, coercionRKind, coercionRole, liftCoSubstWith
  , mkCoVarCo, mkSelCo, mkSubCo, mkSymCo, mkUnbranchedAxInstCo )
import GHC.Core.Coercion.Axiom (Role(Nominal, Representational))
import GHC.Core.DataCon as DataCon
import GHC.Core.FVs (exprSomeFreeVarsList)
import GHC.Core.Map.Expr (emptyCoreMap, extendCoreMap, lookupCoreMap)
import GHC.Core.InstEnv (instanceDFunId, lookupUniqueInstEnv)
import GHC.Core.Make
  ( mkCharExpr, mkConsExpr, mkCoreApp, mkCoreApps, mkCoreConWrapApps
  , mkDoubleExpr, mkFloatExpr, mkIntExpr, mkIntegerExpr, mkListExpr, mkNaturalExpr, mkWordExpr )
import GHC.Types.Literal.Floating ( doubleToLitFloating, floatToLitFloating )
import Data.Word ( Word32, Word64 )
import GHC.Float ( castDoubleToWord64, castFloatToWord32, castWord32ToFloat, castWord64ToDouble )
import GHC.Platform ( Platform, platformInIntRange, platformInWordRange )
import GHC.Core.Predicate (getClassPredTys_maybe)
import GHC.Core.Rules (RuleEnv, emptyRuleEnv, getRules)
import GHC.Core.Rules.Trust (bootRuleUnit, ruleReach, trustedClosedRule)
import GHC.Core.TyCo.Rep as TyCoRep
import GHC.Core.TyCon
import GHC.Core.Type as Type
import GHC.Core.Utils (dataConRepInstPat, exprType, mkCast, mkLamType)

import GHC.Builtin.KnownOccs (eitherTyConOcc, returnIOIdOcc)
import GHC.Builtin.Modules (gHC_INTERNAL_BASE, gHC_TYPES, mkGhcInternalModule, mkInteractiveModule)
import GHC.Builtin.WiredIn.Types

import GHC.HsToCore.Expr (dsLExpr)
import GHC.HsToCore.Monad (initDsTc)
import GHC.Iface.Env (lookupOrig)
import GHC.Iface.Load (findAndReadIface, loadInterfaceForName, loadModuleInterface)
import GHC.Iface.Syntax
  ( IfaceDecl(..), IfaceIdDetails(..), IfaceInfoItem(..), IfaceTypeEvalBodies(..)
  , IfaceUnfolding(..), freeNamesIfExpr )
import GHC.Linker.Loader (executableDependenciesAvailable)
import GHC.Linker.Types (LoadedPkgInfo(loaded_pkg_uid), PkgsLoaded)
import GHC.Rename.Env (DeprecationWarnings(..), addUsedGREs)
import GHC.Runtime.Context (extendInteractiveContextWithIds)
import GHC.Runtime.Interpreter (Interp, evalStringInterruptible)
import GHC.Types.SafeHaskell (SafeHaskellMode(..), getSafeMode)
import GHC.Unit.Home (isHomeModule)
import GHC.Unit.Home.Graph (lookupHugByModule)
import GHC.Unit.Home.ModInfo (hm_iface)
import GHC.Unit.Module (Module, getModuleInstantiation, isHoleModule, isInteractiveModule, moduleUnit)
import GHC.Unit.Module.Deps (dep_direct_mods, dep_direct_pkgs, dep_trusted_pkgs, imp_mods)
import GHC.Unit.Module.Imported (imv_is_safe, importedByUser)
import GHC.Unit.Module.ModIface (ModIface, mi_decls, mi_deps, mi_hsc_src, mi_trust, mi_trust_pkg)
import GHC.Unit.State (GenericUnitInfo(unitDepends), isUnitIdTrusted, isUnitTrusted, lookupUnitId)
import GHC.Unit.Types (Definite(Definite), GenUnit(RealUnit), GenWithIsBoot(gwib_mod), UnitId, mkModule, moduleUnitId)
import GHC.Data.Maybe (MaybeErr(..))

import GHC.Types.Error (errorsOrFatalWarningsFound, singleMessage)
import GHC.Utils.Error (mkPlainMsgEnvelope, putMsg)
import GHC.Types.Id
import GHC.Types.Name
import GHC.Types.Name.Env
import GHC.Types.Name.Reader
import GHC.Types.Name.Set
import GHC.Types.SourceFile (isHsBootOrSig)
import GHC.Types.SrcLoc
import GHC.Types.Unique.DFM (eltsUDFM, emptyUDFM, plusUDFM)
import GHC.Types.Unique.Supply (getUniquesM)
import GHC.Types.Var
import GHC.Types.Var.Env (emptyInScopeSet, emptyVarEnv, extendVarEnv, lookupVarEnv)
import GHC.Types.Var.Set

import GHC.Data.Bag (Bag)
import GHC.Data.FastString (fsLit)
import qualified GHC.LanguageExtensions as LangExt

import GHC.Utils.Exception (Exception(..), bracket)
import GHC.Utils.Logger (Logger, getLogger, logVerbAtLeast)
import GHC.Utils.Misc (equalLength, lengthIs)
import GHC.Utils.Outputable

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Monad
import qualified Control.Monad.Trans.Class as Trans
import qualified Control.Monad.Trans.State.Strict as State
import Data.List (find, stripPrefix)
import qualified Data.Map.Strict as Map
import Data.Maybe
import qualified Data.Set as Set
import Numeric.Natural (Natural)
import Text.Read (readMaybe)

-- | Check a staged expression and attach the evidence from the supplied solver.
tcTopSpliceExprWith :: (WantedConstraints -> TcM (Bag EvBind))
                    -> SpliceType -> TcM (LHsExpr GhcTc) -> TcM (LHsExpr GhcTc)
tcTopSpliceExprWith solve isTypedSplice tc_action
  = checkNoErrs $
    setThLevel (Splice isTypedSplice Comp) $
    do { (mb_expr', wanted) <- tryCaptureConstraints tc_action
       ; const_binds <- solve wanted
       ; case mb_expr' of
           Nothing    -> failM
           Just expr' -> return $ mkHsDictLet (EvBinds const_binds) expr' }

-- | Desugar code that runs during compilation and report diagnostics before evaluation.
desugarStagedExpr :: LHsExpr GhcTc -> TcM Core.CoreExpr
desugarStagedExpr expr = do
  (messages, result) <- initDsTc (dsLExpr expr)
  logger <- getLogger
  flags <- getDynFlags
  liftIO $ printMessages logger (initDsMessageOpts flags) (initDiagOpts flags) messages
  when (errorsOrFatalWarningsFound messages) failM
  maybe failM pure result

-- | Reconstruct a runtime operand from a checked ground literal type.
tcDecodeClosedCallOperand :: Name -> Type -> TcM (Maybe Core.CoreExpr)
tcDecodeClosedCallOperand owner operand = do
  platform <- targetPlatform <$> getDynFlags
  rdr_env <- tcg_rdr_env <$> getGblEnv
  case decode platform rdr_env operand of
    Left UnsupportedClosedShape -> return Nothing
    Left err -> reportClosedShapeError owner err
    Right (value, gres)
      | exprType value `tcEqType` typeKind operand -> do
          addUsedGREs NoDeprecationWarnings (filter isImportedGRE (nonDetNameEnvElts gres))
          return (Just value)
      | otherwise -> return Nothing
  where
    decode platform rdr_env ty
      | Just atom <- closedScalar (typeKind ty) =
          maybe (Left UnsupportedClosedShape) (\value -> Right (value, emptyNameEnv))
                (decodeScalar platform atom ty)
      | otherwise = do
          let kind = typeKind ty
          (tc, kinds) <- maybe (Left UnsupportedClosedShape) Right (splitTyConApp_maybe kind)
          (promoted, args) <- maybe (Left UnsupportedClosedShape) Right (splitTyConApp_maybe ty)
          con <- maybe (Left UnsupportedClosedShape) Right (isPromotedDataCon_maybe promoted)
          ensure (dataConTyCon con == tc)
          own_gres <- if closedBuiltinData tc
            then return emptyNameEnv
            else do
              ensure (ordinaryClosedTyCon tc kinds)
              case closedImportedGRE rdr_env con of
                Just gre -> return (unitNameEnv (dataConName con) gre)
                Nothing -> Left (InaccessibleClosedOperand tc)
          rest_args <- maybe (Left UnsupportedClosedShape) Right
                         (stripPromotedDataConMatchabilityArgs con args)
          let (type_args, values) = splitAt (length (dataConUserTyVars con)) rest_args
          if null (dataConRepArgBinders con)
            then do
              (ClosedConstructorPlan source_args _, fields) <-
                closedConstructorPlan (Just type_args) kind kinds con
              ensure (closedConstructorArgumentsMatch fields values)
              found <- traverse (decode platform rdr_env) values
              return (mkCoreConWrapApps con (map Core.Type source_args ++ map fst found),
                      plusNameEnvList (own_gres : map snd found))
            else do
              (source_args, witnesses) <-
                closedRetainedOperandPlan type_args kind con values
              found <- traverse (decode platform rdr_env) values
              forM_ witnesses $ \(w_idx, witness_val, witness_kind) ->
                case drop w_idx found of
                  (witness_core, _) : _ ->
                    -- Reject witnesses that Core.retainedArgIndex does not
                    -- recognize, so applyTypeToArgs in exprType cannot panic.
                    ensure (maybe False (\idx -> idx `tcEqType` witness_val
                                              && typeKind idx `eqType` witness_kind)
                                  (Core.retainedArgIndex witness_core))
                  [] -> Left UnsupportedClosedShape
              return (mkCoreConWrapApps con (map Core.Type source_args ++ map fst found),
                      plusNameEnvList (own_gres : map snd found))

    ensure ok = unless ok (Left UnsupportedClosedShape)

    decodeScalar platform ClosedNatural ty = do
      number <- isNumLitTy ty
      guard (number >= 0)
      return (mkNaturalExpr platform number)
    decodeScalar _ ClosedChar ty = mkCharExpr <$> isCharLitTy ty
    decodeScalar platform ClosedInt ty = mkIntExpr platform <$> closedIntLitTy ty
    decodeScalar platform ClosedWord ty = mkWordExpr platform <$> closedWordLitTy ty
    decodeScalar platform ClosedInteger ty =
      mkIntegerExpr platform <$> closedIntegerLitTy ty
    decodeScalar _ ClosedDouble ty =
      mkDoubleExpr . doubleToLitFloating . castWord64ToDouble <$> closedDoubleLitTy ty
    decodeScalar _ ClosedFloat ty =
      mkFloatExpr . floatToLitFloating . castWord32ToFloat <$> closedFloatLitTy ty
    decodeScalar _ ClosedBool ty = do
      (tc, []) <- splitTyConApp_maybe ty
      con <- isPromotedDataCon_maybe tc
      guard (dataConTyCon con == boolTyCon)
      pure (Core.Var (dataConWorkId con))

-- | Scalar types with a checked runtime and promoted representation.
-- See Note [Int values in closed calls].
data ClosedCallScalar
  = ClosedNatural | ClosedChar | ClosedBool | ClosedInt | ClosedWord | ClosedInteger
  | ClosedDouble | ClosedFloat

-- | Value shapes supported in both directions by the closed-call evaluator.
data ClosedCallShape
  = ClosedScalar ClosedCallScalar
  | ClosedScalarList ClosedCallScalar
  | ClosedData TyCon [Kind] [ClosedConstructor]
  | ClosedRef Kind

-- | Check source arity and field kinds before applying the constructor.
closedConstructorArgumentsMatch :: [Kind] -> [Type] -> Bool
closedConstructorArgumentsMatch fields values =
  equalLength fields values && and (zipWith tcEqType fields (map typeKind values))

-- | An independently quantified datatype whose one index changes in recursion.
data ClosedOpenShape = ClosedOpenShape TyVar TyCon [Type] [ClosedOpenAlternative]

-- | Nothing denotes the one recursive field at the case-bound predecessor.
data ClosedOpenAlternative = ClosedOpenAlternative DataCon ClosedOpenIndex [Maybe ClosedWitnessField]

-- | The promoted constructor that fixes the index or extends a predecessor.
data ClosedOpenIndex
  = ClosedFixedIndex { closedIndexCon :: DataCon }
  | ClosedSuccessor  { closedIndexCon :: DataCon }

-- | A finite graph of codecs keyed by their exact instantiated kinds.
data ClosedCodec = ClosedCodec ClosedCallShape [(Kind, ClosedCallShape)]

lookupCodecNode :: Kind -> [(Kind, a)] -> Maybe a
lookupCodecNode kind nodes = snd <$> find (tcEqType kind . fst) nodes

-- | The wire tag (absent for a product), constructor, and field codecs.
data ClosedConstructor
  = ClosedConstructor (Maybe String) DataCon ClosedConstructorFields

-- | Field codecs use static indices or recover indices from constructor fields.
data ClosedConstructorFields
  = ClosedStaticFields ClosedConstructorPlan [ClosedCallShape]
  | ClosedWitnessedFields [TyVar] [ClosedWitnessField]

-- | An indexed field determines one index from its constructors.
data ClosedWitnessField
  = AtWitnessIndex ClosedOpenShape
  | AtGroundType ClosedCallShape

-- | Source type arguments and nominal paths for the case-bound existentials.
data ClosedConstructorPlan = ClosedConstructorPlan [Type] [ClosedIndex]

-- | Recover the kind at a leaf of the result.
closedScalarKind :: ClosedCallScalar -> Kind
closedScalarKind ClosedNatural = naturalTy
closedScalarKind ClosedChar = charTy
closedScalarKind ClosedBool = boolTy
closedScalarKind ClosedInt = intTy
closedScalarKind ClosedWord = wordTy
closedScalarKind ClosedInteger = integerTy
closedScalarKind ClosedDouble = doubleTy
closedScalarKind ClosedFloat = floatTy

-- | The value of an Int in a type, 'I# n#.
-- See Note [Int values in closed calls].
closedIntLitTy :: Type -> Maybe Integer
closedIntLitTy ty = do
  (tc, [LitTy (IntPrimTyLit n)]) <- splitTyConApp_maybe ty
  con <- isPromotedDataCon_maybe tc
  n <$ guard (con == intDataCon)

-- | The type of an Int value, 'I# n#, as for an Int numeral in a type.
-- See Note [Int literals in types] in GHC.Tc.Gen.HsType.
closedIntTy :: Integer -> Type
closedIntTy n = mkPromotedDataConApp intDataCon [LitTy (IntPrimTyLit n)]

-- | The value of a Word in a type, 'W# w##.
closedWordLitTy :: Type -> Maybe Integer
closedWordLitTy ty = do
  (tc, [LitTy (WordPrimTyLit w)]) <- splitTyConApp_maybe ty
  con <- isPromotedDataCon_maybe tc
  w <$ guard (con == wordDataCon)

-- | The type of a Word value, 'W# w##, within target Word range.
closedWordTy :: Platform -> Integer -> Maybe Type
closedWordTy platform w
  | platformInWordRange platform w
  = Just (mkPromotedDataConApp wordDataCon [LitTy (WordPrimTyLit w)])
  | otherwise = Nothing

-- | The value of an Integer in a type ('IS n#, 'IP bn, or 'IN bn).
closedIntegerLitTy :: Type -> Maybe Integer
closedIntegerLitTy ty = case splitTyConApp_maybe ty of
  Just (tc, [LitTy (IntPrimTyLit n)])
    | Just con <- isPromotedDataCon_maybe tc, con == integerISDataCon -> Just n
  Just (tc, [LitTy (BigNatPrimTyLit n)])
    | Just con <- isPromotedDataCon_maybe tc, con == integerIPDataCon -> Just n
    | Just con <- isPromotedDataCon_maybe tc, con == integerINDataCon -> Just (negate n)
  _ -> Nothing

-- | The type of an Integer value ('IS n#, 'IP bn, or 'IN bn).
closedIntegerTy :: Platform -> Integer -> Maybe Type
closedIntegerTy platform n
  | platformInIntRange platform n
  = Just (mkPromotedDataConApp integerISDataCon [LitTy (IntPrimTyLit n)])
  | n < 0
  = Just (mkPromotedDataConApp integerINDataCon [LitTy (BigNatPrimTyLit (negate n))])
  | otherwise
  = Just (mkPromotedDataConApp integerIPDataCon [LitTy (BigNatPrimTyLit n)])

-- | The IEEE-754 bit pattern of a Double in a type, 'D# d##.
closedDoubleLitTy :: Type -> Maybe Word64
closedDoubleLitTy ty = do
  (tc, [LitTy (DoublePrimTyLit w)]) <- splitTyConApp_maybe ty
  con <- isPromotedDataCon_maybe tc
  w <$ guard (con == doubleDataCon)

-- | The type of a Double value, 'D# d##.
closedDoubleTy :: Double -> Type
closedDoubleTy d = mkPromotedDataConApp doubleDataCon [LitTy (DoublePrimTyLit (castDoubleToWord64 d))]

-- | The IEEE-754 bit pattern of a Float in a type, 'F# f#.
closedFloatLitTy :: Type -> Maybe Word32
closedFloatLitTy ty = do
  (tc, [LitTy (FloatPrimTyLit w)]) <- splitTyConApp_maybe ty
  con <- isPromotedDataCon_maybe tc
  w <$ guard (con == floatDataCon)

-- | The type of a Float value, 'F# f#.
closedFloatTy :: Float -> Type
closedFloatTy f = mkPromotedDataConApp floatDataCon [LitTy (FloatPrimTyLit (castFloatToWord32 f))]

{- Note [Int values in closed calls]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A closed call can take and return an Int. In a type, an Int value n is
'I# n#, the promoted I# applied to an Int# literal (Note [Int literals in
types] in GHC.Tc.Gen.HsType). ClosedInt is the scalar for it:

  * An operand 'I# n# becomes the Core expression of the Int n
    ('mkIntExpr').
  * A result runs through the Show Int instance, as the other scalars do.
    GHC reads the text as an Integer and builds 'I# n#. The value comes from
    the target, so it is already in the range of its Int.

So with addOne :: Int -> Int, the type addOne 2 reduces to 3, and
length [True, False, True] reduces to 3 at kind Int.
-}

-- | Build the kind used for a case binder or a promoted constructor.
closedShapeKind :: ClosedCallShape -> Kind
closedShapeKind (ClosedScalar scalar) = closedScalarKind scalar
closedShapeKind (ClosedScalarList scalar) = mkListTy (closedScalarKind scalar)
closedShapeKind (ClosedData tc kinds _) = mkTyConApp tc kinds
closedShapeKind (ClosedRef kind) = kind

-- | A shape can be unsupported, inaccessible, or recursively expanding.
data ClosedShapeError
  = UnsupportedClosedShape
  | InaccessibleClosedData TyCon Bool
  | InaccessibleClosedOperand TyCon
  | NonDecreasingClosedShape Kind Kind
  | UnrecoverableClosedIndex
  | UnsupportedClosedPayload DataCon Int [TyVar]

-- | Classify a checked result and record the constructors inspected by its codec.
-- See Note [Constructor visibility in closed calls].
tcClosedCallValueShape :: Name -> Kind -> TcM (Maybe ClosedCodec)
tcClosedCallValueShape owner kind = do
  env <- getGblEnv
  case closedCallValueShape (tcg_rdr_env env) kind of
    Right codec@(ClosedCodec _ nodes) -> do
      let datatypes = concatMap dependencies (map snd nodes)
          dependencies (ClosedData tc _ alternatives)
            | not (closedBuiltinData tc) =
                (tc, [con | ClosedConstructor _ con _ <- alternatives]) :
                concatMap witness_dependencies alternatives
          dependencies _ = []
          witness_dependencies (ClosedConstructor _ _ (ClosedWitnessedFields _ fields)) =
            concatMap witness_field_dependencies fields
          witness_dependencies _ = []
          witness_field_dependencies (AtWitnessIndex field) = open_dependencies field
          witness_field_dependencies (AtGroundType _) = []
          open_dependencies (ClosedOpenShape _ tc _ alternatives) =
            (tc, [con | ClosedOpenAlternative con _ _ <- alternatives]) :
            [(dataConTyCon con, [con]) | ClosedOpenAlternative _ index _ <- alternatives
                                     , let con = closedIndexCon index] ++
            concatMap witness_field_dependencies
              [field | ClosedOpenAlternative _ _ fields <- alternatives, Just field <- fields]
          this_mod = tcg_semantic_mod env
          used = [name | (tc, constructors) <- datatypes
                       , name <- tyConName tc : map dataConName constructors
                       , not (nameIsLocalOrFrom this_mod name)]
      addUsedGREs NoDeprecationWarnings
        [gre | (_, constructors) <- datatypes, con <- constructors
             , Just gre <- [closedImportedGRE (tcg_rdr_env env) con]
             , isImportedGRE gre]
      updTcRef (tcg_source_check env) (\s -> s { scs_evaluated_uses = extendNameSetList (scs_evaluated_uses s) used })
      return (Just codec)
    Left err -> reportClosedShapeError owner err

-- | Check whether a ground type has a supported closed value representation.
tcHasClosedValueShape :: Name -> Kind -> TcM Bool
tcHasClosedValueShape owner kind = isJust <$> tcClosedCallValueShape owner kind

-- | Report inaccessible constructors without naming them.
reportClosedShapeError :: Name -> ClosedShapeError -> TcM (Maybe a)
reportClosedShapeError owner err = case err of
  UnsupportedClosedShape -> return Nothing
  InaccessibleClosedData tc indexed -> do
      flags <- getDynFlags
      ctx <- getNamePprCtx
      units <- hsc_units <$> getTopEnv
      let shape = if isEnumerationTyCon tc then "an enumeration" else "an algebraic datatype"
          constructors | indexed = "constructor that can produce the result index"
                       | otherwise = "constructor"
      failWithTc (TcRnClosedTypeEval owner
        ("Cannot inspect the constructors of " ++ showSDocForUser flags units ctx (ppr tc) ++
         ". To evaluate " ++ shape ++ " in a type, bring every " ++ constructors ++
         " into scope from a non-SOURCE import."))
  InaccessibleClosedOperand tc -> do
      flags <- getDynFlags
      ctx <- getNamePprCtx
      units <- hsc_units <$> getTopEnv
      failWithTc (TcRnClosedTypeEval owner
        ("A selected constructor of " ++ showSDocForUser flags units ctx (ppr tc) ++
         " is not in scope from a non-SOURCE import."))
  UnrecoverableClosedIndex ->
    failWithTc (TcRnClosedTypeEval owner
      "Cannot recover a constructor-local type argument from the checked result type.")
  UnsupportedClosedPayload con position indices -> do
      flags <- getDynFlags
      ctx <- getNamePprCtx
      units <- hsc_units <$> getTopEnv
      let render = showSDocForUser flags units ctx
          constructor = render (quotes (ppr con))
          explanation = case indices of
            _:_:_ -> ". The field type depends on multiple hidden indices " ++
                     render (parens (pprWithCommas ppr indices)) ++
                     ". Its constructors must determine one index. " ++
                     "A field of the enclosing constructor must determine each remaining index."
            _ -> " at the hidden index. The field's constructors must determine that index."
      failWithTc (TcRnClosedTypeEval owner
        ("Cannot reify field " ++ show position ++ " of " ++ constructor ++ explanation))
  NonDecreasingClosedShape previous current -> do
      flags <- getDynFlags
      ctx <- getNamePprCtx
      units <- hsc_units <$> getTopEnv
      let show_type ty = showSDocForUser flags units ctx (ppr ty)
      failWithTc (TcRnClosedTypeEval owner
        ("Cannot plan the recursive constructor fields of " ++ show_type current ++
         ". The recursive type must repeat an earlier type or be a proper subterm of " ++
         show_type previous ++ ", or differ only in one index that is a proper subterm of its earlier value."))

-- | Classify a checked value and intern recursive constructor shapes.
closedCallValueShape :: GlobalRdrEnv -> Kind -> Either ClosedShapeError ClosedCodec
closedCallValueShape rdr_env kind = do
  (root, nodes) <- State.runStateT (shape [] kind) []
  return (ClosedCodec root nodes)
  where
    shape active current = case splitTyConApp_maybe current of
      Just (tc, [arg]) | tc == listTyCon -> case closedScalar arg of
        Just atom -> return (ClosedScalarList atom)
        Nothing -> do
          let here = mkTyConApp tc [arg]
          nodes <- State.get
          if isJust (lookupCodecNode here nodes)
            then return (ClosedRef here)
            else do
              elem_shape <- shape active arg
              node <- Trans.lift $ boxed tc [arg]
                [ (Just "0;", nilDataCon, [])
                , (Just "1;", consDataCon, [elem_shape, ClosedRef here]) ]
              State.modify' ((here, node) :)
              return (ClosedRef here)
      Just (tc, kinds)
        | Just specs <- builtin_constructors tc kinds -> do
            alts <- forM specs $ \(tag, con, field_tys) -> do
              fields <- traverse (shape active) field_tys
              return (tag, con, fields)
            Trans.lift (boxed tc kinds alts)
      _ | Just atom <- closedScalar current -> return (ClosedScalar atom)
      Just (tc, args)
        | ordinaryClosedTyCon tc args
        , let constructors = tyConDataCons tc
        , not (null constructors)
        -> do
          let here = mkTyConApp tc args
          nodes <- State.get
          if any (tcEqType here . snd) active || isJust (lookupCodecNode here nodes)
            then return (ClosedRef here)
            else do
              forM_ (find (\(head_tc, old) -> head_tc == tc && not (proper_subterm here old || smaller_index tc args old)) active) $
                \(_, old) -> Trans.lift (Left (NonDecreasingClosedShape old here))
              let possible = filter (not . dataConCannotMatch args) constructors
                  visible = all (isJust . closedImportedGRE rdr_env) possible
                  inaccessible = InaccessibleClosedData tc (not (equalLength possible constructors))
                  next = (tc, here) : active
                  plan con
                    | Just fields <- closedWitnessedFields here args con = Right (Right fields)
                    | otherwise = Left <$> closedConstructorPlan Nothing here args con
              when (null possible) $ Trans.lift (Left UnsupportedClosedShape)
              plans <- Trans.lift $ case traverse plan possible of
                Left UnrecoverableClosedIndex | not visible -> Left inaccessible
                checked -> checked
              unless visible $ Trans.lift (Left inaccessible)
              alternatives <- forM (zip possible plans) $ \(con, fields) -> do
                codecs <- case fields of
                  Left (static, ground) -> ClosedStaticFields static <$> traverse (shape next) ground
                  Right (indices, arguments) -> do
                    let numbered = zip [1..] arguments
                        used ty = field_indices indices ty
                        unsupported pos ty = UnsupportedClosedPayload con pos (used ty)
                    witness_fields <- forM numbered $ \(pos, ty) ->
                      witness_shape (unsupported pos ty) next indices ty
                    let recovered = mkVarSet [v | AtWitnessIndex (ClosedOpenShape v _ _ _) <- witness_fields]
                    forM_ numbered $ \(pos, ty) ->
                      unless (all (`elemVarSet` recovered) (used ty)) $
                        Trans.lift (Left (unsupported pos ty))
                    return (ClosedWitnessedFields indices witness_fields)
                return (ClosedConstructor (Just (closedConstructorTag con)) con codecs)
              State.modify' ((here, ClosedData tc args alternatives) :)
              return (ClosedRef here)
      Just (tc, _)
        | isVanillaAlgTyCon tc, isLiftedAlgTyCon tc, isAbstractTyCon tc
        -> Trans.lift (Left (InaccessibleClosedData tc False))
      _ -> Trans.lift (Left UnsupportedClosedShape)

    builtin_constructors tc [arg]
      | tc == maybeTyCon =
          Just [(Just "0;", nothingDataCon, []), (Just "1;", justDataCon, [arg])]
    builtin_constructors tc [a, b]
      | closedEitherTyCon tc, [left_con, right_con] <- tyConDataCons tc =
          Just [(Just "0;", left_con, [a]), (Just "1;", right_con, [b])]
    builtin_constructors tc args
      | isBoxedTupleTyCon tc, length args == tyConArity tc, length args /= 1 =
          Just [(Nothing, tupleDataCon Boxed (length args), args)]
    builtin_constructors _ _ = Nothing

    field_indices indices ty = filter (`elemVarSet` tyCoVarsOfType ty) indices

    witness_shape unsupported active indices ty
      | closedGroundField ty = AtGroundType <$> shape active ty
      | [(index, plan)] <- [(v, plan) | v <- field_indices indices ty,
                                        Just plan <- [closedOpenAlternatives (mkVarSet indices) v ty]] =
          AtWitnessIndex <$> open_shape unsupported active indices index ty plan
      | otherwise = Trans.lift (Left unsupported)

    open_shape unsupported active indices index field (tc, args, alternatives) = do
      let constructors = [con | (con, _, _) <- alternatives]
      unless (all (isJust . closedImportedGRE rdr_env) constructors) $
        Trans.lift (Left (InaccessibleClosedData tc False))
      plans <- forM alternatives $ \(con, result_index, fields) -> do
        let index_con = closedIndexCon result_index
        unless (isJust (closedImportedGRE rdr_env index_con)) $
          Trans.lift (Left (InaccessibleClosedData (dataConTyCon index_con) False))
        let payload ty = do
              unless (closedGroundField ty || proper_subterm ty field) $
                Trans.lift (Left unsupported)
              witness_shape unsupported active indices ty
        codecs <- traverse (traverse payload) fields
        return (ClosedOpenAlternative con result_index codecs)
      return (ClosedOpenShape index tc args plans)

    proper_subterm child parent
      | Just (_, args) <- splitTyConApp_maybe parent =
          any (\arg -> tcEqType child arg || proper_subterm child arg) args
      | otherwise = False

    smaller_index tc current old
      | Just (old_tc, previous) <- splitTyConApp_maybe old
      , tc == old_tc
      , let changed = [(tv, new, orig) | (tv, (new, orig)) <- zip (tyConTyVars tc) (zip current previous)
                                       , not (new `tcEqType` orig)]
      , [(tv, new, orig)] <- changed
      = not (tcIsLiftedTypeKind (tyVarKind tv)) && proper_subterm new orig
      | otherwise = False

    boxed tc kinds alternatives
      | all (constructor_ok tc kinds) alternatives
      = Right (ClosedData tc kinds
          [ClosedConstructor tag con (ClosedStaticFields (ClosedConstructorPlan kinds []) fields)
          | (tag, con, fields) <- alternatives])
      | otherwise
      = Left UnsupportedClosedShape

    constructor_ok tc kinds (_, con, fields)
      | dataConTyCon con == tc, isVanillaDataCon con
      , null (dataConRepArgBinders con), null (dataConTheta con)
      , equalLength (dataConUnivTyVars con) kinds
      , dataConRepArity con == length fields
      , let args = dataConInstArgTys con kinds
      = equalLength args fields &&
        and (zipWith (\arg field -> scaledThing arg `tcEqType` closedShapeKind field)
                     args fields)
      | otherwise = False

-- | Check the field representation before planning a runtime witness.
closedWitnessedFields :: Kind -> [Type] -> DataCon -> Maybe ([TyVar], [Type])
closedWitnessedFields here args con = do
  (universals, indices, [], [], fields, result) <- pure (dataConFullSig con)
  guard (not (null indices) && all (\v -> isTyVar v && closedGroundField (tyVarKind v)) indices)
  let variables = universals ++ indices
  guard (closedOpenRepresentation con && equalLength universals args &&
         equalLength variables (dataConUserTyVars con) &&
         all (`elem` variables) (dataConUserTyVars con))
  let instantiate = substTyWith universals args
      rep = map (instantiate . scaledThing) (dataConRepArgTys con)
      source = map (instantiate . scaledThing) fields
  guard (instantiate result `tcEqType` here &&
         equalLength rep source && and (zipWith tcEqType rep source))
  guard (mkVarSet indices `subVarSet` tyCoVarsOfTypes source)
  return (indices, source)

-- | Check that worker values have the source fields' boxed representation.
closedOpenRepresentation :: DataCon -> Bool
closedOpenRepresentation con =
  null (dataConRepArgBinders con) && not (any isUnpacked (dataConImplBangs con))

-- | Validate the open datatype before generating its polymorphic encoder.
-- See Note [Closed results with an existential witness].
closedOpenAlternatives :: TyVarSet -> TyVar -> Type
                       -> Maybe (TyCon, [Type], [(DataCon, ClosedOpenIndex, [Maybe Type])])
closedOpenAlternatives indices index field = do
  (tc, args) <- splitTyConApp_maybe field
  guard (isVanillaAlgTyCon tc && isBoxedDataTyCon tc && isLiftedAlgTyCon tc &&
         null (tyConStupidTheta tc) && lengthIs args (tyConArity tc))
  let positions = [i | (i, arg) <- zip [0 :: Int ..] args, arg `tcEqType` mkTyVarTy index]
  [position] <- pure positions
  guard (all fixed_argument [arg | (i, arg) <- zip [0 ..] args, i /= position])
  guard (not (null (tyConDataCons tc)))
  alternatives <- traverse (check position args) (tyConDataCons tc)
  return (tc, args, alternatives)
  where
    fixed_argument arg =
      tyCoVarsOfType arg `subVarSet` indices && isTyFamFree arg && isTauTy arg

    check position args con = do
      (universals, locals, [equation], [], fields, result) <- pure (dataConFullSig con)
      let (refined, rhs) = eqSpecPair equation
          source_vars = filter (/= refined) universals ++ locals
      guard (closedOpenRepresentation con && equalLength universals args &&
             listToMaybe (drop position universals) == Just refined &&
             equalLength source_vars (dataConUserTyVars con) &&
             all (`elem` source_vars) (dataConUserTyVars con))
      (tc, _) <- splitTyConApp_maybe field
      let instantiate = substTyWith universals args
          here_index = instantiate (mkTyVarTy refined)
          constructor_index = instantiate rhs
          at_index value = mkTyConApp tc (atStructuralIndex index value id args)
          result_type = instantiate result
          field_types = map (instantiate . scaledThing) fields
          rep = map (instantiate . scaledThing) (dataConRepArgTys con)
          expected_evidence = map instantiate (eqSpecPreds [equation])
      (result_index, recursive_type) <- case locals of
        [] | Just (base, []) <- splitTyConApp_maybe constructor_index
           , Just base_con <- isPromotedDataCon_maybe base, tyConArity base == 0 ->
          return (ClosedFixedIndex base_con, Nothing)
        [local] | isTyVar local, tyVarKind local `tcEqType` tyVarKind index -> do
          (successor, [arg]) <- splitTyConApp_maybe constructor_index
          successor_con <- isPromotedDataCon_maybe successor
          guard (nominalClosedIndexTyCon successor &&
                 tyConArity successor == 1 && arg `tcEqType` mkTyVarTy local)
          return (ClosedSuccessor successor_con,
                  Just (at_index (mkTyVarTy local)))
        _ -> Nothing
      let typed_fields = [if maybe False (tcEqType arg) recursive_type then Nothing else Just arg
                         | arg <- field_types]
      guard (maybe True (const (lengthIs (filter isNothing typed_fields) 1)) recursive_type &&
             result_type `tcEqType` at_index constructor_index &&
             here_index `tcEqType` mkTyVarTy index &&
             dataConRepArity con == length rep &&
             equalLength rep (expected_evidence ++ field_types) &&
             and (zipWith tcEqType rep (expected_evidence ++ field_types)))
      return (con, result_index, typed_fields)

-- | Substitute the structural index and the fixed arguments from the enclosing constructor.
closedOpenArgs :: Subst -> ClosedOpenShape -> Type -> [Type]
closedOpenArgs actuals (ClosedOpenShape index _ args _) val =
  atStructuralIndex index val (substTy actuals) args

-- | Replace the structural argument and keep its enclosing binder in other arguments.
atStructuralIndex :: TyVar -> Type -> (Type -> Type) -> [Type] -> [Type]
atStructuralIndex index val instantiate = map argument
  where
    argument arg
      | arg `tcEqType` mkTyVarTy index = val
      | otherwise = instantiate arg

-- | Get the type consumed by a polymorphic renderer at this index.
closedOpenType :: Subst -> ClosedOpenShape -> Type -> Type
closedOpenType actuals shape@(ClosedOpenShape _ tc _ _) val =
  mkTyConApp tc (closedOpenArgs actuals shape val)

-- | A terminated tag distinguishes each constructor on the wire.
closedConstructorTag :: DataCon -> String
closedConstructorTag con = show (dataConTagZ con) ++ ";"

-- | Canonical fixed datatypes do not require client constructor imports.
closedBuiltinData :: TyCon -> Bool
closedBuiltinData tc =
  tc == listTyCon || tc == maybeTyCon || (isBoxedTupleTyCon tc && tyConArity tc /= 1) || closedEitherTyCon tc

closedEitherTyCon :: TyCon -> Bool
closedEitherTyCon tc =
  let name = tyConName tc
  in nameOccName name == eitherTyConOcc &&
     nameModule_maybe name == Just (mkGhcInternalModule (fsLit "GHC.Internal.Data.Either"))

closedScalar :: Type -> Maybe ClosedCallScalar
closedScalar ty
  | ty `tcEqType` naturalTy = Just ClosedNatural
  | ty `tcEqType` charTy = Just ClosedChar
  | ty `tcEqType` boolTy = Just ClosedBool
  | ty `tcEqType` intTy = Just ClosedInt
  | ty `tcEqType` wordTy = Just ClosedWord
  | ty `tcEqType` integerTy = Just ClosedInteger
  | ty `tcEqType` doubleTy = Just ClosedDouble
  | ty `tcEqType` floatTy = Just ClosedFloat
  | otherwise = Nothing

ordinaryClosedTyCon :: TyCon -> [Type] -> Bool
ordinaryClosedTyCon tc args =
  isVanillaAlgTyCon tc && isLiftedDataOrNewTyCon tc &&
  lengthIs args (tyConArity tc) && null (tyConStupidTheta tc) &&
  all closedGroundType args &&
  all (closedGroundField . instantiate . tyVarKind) tvs
  where
    tvs = tyConTyVars tc
    instantiate = substTyWith tvs args

-- | Check that a kind or type has no unresolved information.
closedGroundType :: Type -> Bool
closedGroundType ty = noFreeVarsOfType ty && isTyFamFree ty && isTauTy ty

closedGroundField :: Type -> Bool
closedGroundField ty = tcIsLiftedTypeKind (typeKind ty) && closedGroundType ty

-- | A ground existential and the path to its nominal equality in a case arm.
data ClosedIndex = ClosedIndex Type Int [Int]

-- | Solve erased indices only through a constructor's nominal EqSpec.
-- See Note [Recovering constructor-local indices in closed calls].
closedConstructorIndices :: [TyVar] -> [(Type, Type)] -> Maybe [ClosedIndex]
closedConstructorIndices locals equations = do
  matches <- traverse (\(i, (ground, template)) -> match i [] ground template)
                      (zip [0 ..] equations)
  traverse (find_solution (concat matches)) locals
  where
    match evidence path ground template
      | Just tv <- getTyVar_maybe template
      , tv `elem` locals
      , closedGroundType ground
      , typeKind ground `tcEqType` tyVarKind tv
      = Just [(tv, ClosedIndex ground evidence (reverse path))]
      | ground `tcEqType` template = Just []
      | Just (head_ground, args_ground) <- splitTyConApp_maybe ground
      , Just (head_template, args_template) <- splitTyConApp_maybe template
      , head_ground == head_template, nominalClosedIndexTyCon head_ground
      , lengthIs args_ground (tyConArity head_ground)
      , equalLength args_ground args_template
      = concat <$> traverse (\(n, (g, t)) -> match evidence (n : path) g t)
                            (zip [0 ..] (zip args_ground args_template))
      | otherwise = Nothing

    find_solution matches tv = case [solution | (v, solution) <- matches, tv == v] of
      first@(ClosedIndex ground _ _) : rest
        | all (\(ClosedIndex other _ _) -> ground `tcEqType` other) rest -> Just first
      _ -> Nothing

-- | Check the constructor class used for both matching and projection.
nominalClosedIndexTyCon :: TyCon -> Bool
nominalClosedIndexTyCon tc =
  (isPromotedDataCon tc || isVanillaAlgTyCon tc) && isInjectiveTyCon tc Nominal

-- | Instantiate the source fields, erased arguments, and worker evidence.
-- See Note [Recovering constructor-local indices in closed calls].
closedConstructorPlan :: Maybe [Type] -> Kind -> [Type] -> DataCon
                      -> Either ClosedShapeError (ClosedConstructorPlan, [Type])
closedConstructorPlan checked_args here args con
  | (universals, existentials, specs, [], _, _) <- dataConFullSig con
  , null (dataConRepArgBinders con)
  , equalLength universals args
  , all isTyVar existentials, all (closedGroundType . tyVarKind) existentials
  , let bangs = dataConImplBangs con
  , not (any isUnpacked bangs)
  , not (null specs) || not (null existentials) || isVanillaDataCon con
  , not (null specs) || not (null existentials) || isNothing (dataConWrapId_maybe con) ||
      any isBanged bangs || dataConUserTyVars con /= universals || isNewTyCon (dataConTyCon con)
  , let user_vars = dataConUserTyVars con
        refined = map (fst . eqSpecPair) specs
        allowed = filter (`notElem` refined) universals ++ existentials
  , equalLength user_vars allowed, all (`elem` allowed) user_vars
  = do
      let instantiate_universals = substTyWith universals args
          equations = [(instantiate_universals (mkTyVarTy tv), instantiate_universals rhs)
                      | spec <- specs, let (tv, rhs) = eqSpecPair spec]
          recovery_error | null existentials = UnsupportedClosedShape
                         | otherwise = UnrecoverableClosedIndex
      (local_args, indices) <- case checked_args of
        Just provided
          | equalLength provided user_vars, all closedGroundType provided -> do
            locals <- maybe (Left UnsupportedClosedShape) Right $
              traverse (`lookup` zip user_vars provided) existentials
            return (locals, [])
          | otherwise -> Left UnsupportedClosedShape
        Nothing -> do
          inferred <- maybe (Left recovery_error) Right
                        (closedConstructorIndices existentials equations)
          return ([ty | ClosedIndex ty _ _ <- inferred], inferred)
      let variables = universals ++ existentials
          arguments = args ++ local_args
          instantiate = substTyWith variables arguments
          fields = map (instantiate . scaledThing) (dataConOrigArgTys con)
          rep = map (instantiate . scaledThing) (dataConRepArgTys con)
          (scope_binders, proof_preds) =
            fromMaybe ([], eqSpecPreds specs) (dataConGadtProof_maybe con)
          (evidence, rep_fields) = splitAt (length proof_preds) rep
          expected_evidence = map instantiate proof_preds
      unless (instantiate (dataConOrigResTy con) `tcEqType` here &&
              all (\(lhs, rhs) -> instantiate lhs `tcEqType` instantiate rhs) equations &&
              all closedGroundField fields &&
              dataConRepArity con == length scope_binders + length rep &&
              equalLength evidence expected_evidence && and (zipWith tcEqType evidence expected_evidence) &&
              equalLength fields rep_fields && and (zipWith tcEqType fields rep_fields)) $
        Left UnsupportedClosedShape
      source_args <- maybe (Left UnsupportedClosedShape) Right
                       (traverse (`lookup` zip variables arguments) user_vars)
      unless (and (zipWith (\tv arg -> instantiate (tyVarKind tv) `tcEqType` typeKind arg)
                          user_vars source_args) &&
              maybe True (and . zipWith tcEqType source_args) checked_args) $
        Left UnsupportedClosedShape
      return (ClosedConstructorPlan source_args indices, fields)
  | otherwise = Left UnsupportedClosedShape

-- | Instantiate a promotable retained constructor for decoding a ground operand.
-- See Note [Promoting one retained witness] in GHC.Core.DataCon.
closedRetainedOperandPlan :: [Type] -> Kind -> DataCon -> [Type]
                          -> Either ClosedShapeError ([Type], [(Int, Type, Type)])
closedRetainedOperandPlan type_args kind con values
  | Just telescope <- promotedRetainedFields con
  , let univs = dataConUnivTyVars con
  , equalLength type_args univs
  , all closedGroundType type_args
  , equalLength values telescope
  , let subst = substTyWith univs type_args
  , Just (fields, witnesses) <- check_tele subst [] 0 telescope values
  = if subst (dataConOrigResTy con) `tcEqType` kind
       && and (zipWith (\tv arg -> subst (tyVarKind tv) `tcEqType` typeKind arg)
                       univs type_args)
       && all closedGroundField fields
       && closedConstructorArgumentsMatch fields values
    then Right (type_args, witnesses)
    else Left UnsupportedClosedShape
  | otherwise = Left UnsupportedClosedShape
  where
    check_tele _ _ _ [] [] = Just ([], [])
    check_tele subst pairs !idx ((mb_w, raw_ty) : rest_t) (val : rest_v) = do
      let fk = instRetainedFieldType pairs (subst raw_ty)
      case mb_w of
        Just w -> do
          guard (closedGroundType val)
          (fks, ws) <- check_tele subst ((w, val) : pairs) (idx + 1) rest_t rest_v
          pure (fk : fks, (idx, val, fk) : ws)
        Nothing -> do
          (fks, ws) <- check_tele subst pairs (idx + 1) rest_t rest_v
          pure (fk : fks, ws)
    check_tele _ _ _ _ _ = Nothing

-- | Project the actual case evidence and orient it from the local index to ground.
closedIndexCoercion :: [Coercion] -> TyVar -> ClosedIndex -> Maybe Coercion
closedIndexCoercion evidence tv (ClosedIndex ground evidence_pos path) = do
  co <- listToMaybe (drop evidence_pos evidence)
  guard (coercionRole co == Nominal)
  projected <- foldM project co path
  guard (coercionLKind projected `tcEqType` ground &&
         coercionRKind projected `tcEqType` mkTyVarTy tv)
  return (mkSymCo projected)
  where
    project co i = do
      (left, ls) <- splitTyConApp_maybe (coercionLKind co)
      (right, rs) <- splitTyConApp_maybe (coercionRKind co)
      guard (left == right && nominalClosedIndexTyCon left &&
             lengthIs ls (tyConArity left) && equalLength ls rs &&
             i < length ls)
      return (mkSelCo (SelTyCon i Nominal) co)

-- | Find a local or non-SOURCE imported GRE for this exact constructor.
closedImportedGRE :: GlobalRdrEnv -> DataCon -> Maybe GlobalRdrElt
closedImportedGRE rdr_env con = do
  gre <- lookupGRE_Name rdr_env (dataConName con)
  guard (isLocalGRE gre || any ((== NotBoot) . is_isboot . is_decl) (gre_imp gre))
  return gre

-- | Execute a checked closed call through the target interpreter.
-- See Note [Closed literal type evaluation].
tcRunClosedCall :: Id -> Core.CoreExpr -> Type -> TcM Type
tcRunClosedCall fun argument result_kind = do
  apply <- tcPrepareClosedApplication fun [exprType argument] result_kind []
  reify <- tcPrepareClosedResult (idName fun) result_kind
  apply [argument] >>= reify

-- | Typecheck the ordinary runtime application without observing its value.
tcPrepareClosedApplication :: Id -> [Type] -> Kind -> [Bool] -> TcM ([Core.CoreExpr] -> TcM Core.CoreExpr)
tcPrepareClosedApplication fun domains result_kind rigid_args = do
  let name = idName fun
      bad = failWithTc . TcRnClosedTypeEval name
      rigidOperand True arg = Just arg
      rigidOperand False _ = Nothing
      expected = foldr mkVisFunTyManyU result_kind domains
  (function, method) <- prepareClosedFunction fun expected
  loc <- getSrcSpanM
  return $ \arguments -> setSrcSpan loc $ do
    unless (length arguments == length domains &&
            and (zipWith tcEqType (map exprType arguments) domains)) $
      bad "The runtime operands do not have the expected types."
    forM_ method $ \(dfun, worker) -> do
      let (dictionary, body) = case function of
            Core.Let (Core.NonRec binder (Core.Var selected)) body
              | selected == dfun -> (binder, body)
            _ -> (dfun, function)
          checked = case Core.collectArgs body of
            (Core.Var selector, args)
              | fun == selector
              , [Core.Var actual_dict] <- filter (not . Core.isTypeArg) args
              , actual_dict == dictionary ->
                  closedSourceProofArgs (zipWith rigidOperand rigid_args arguments)
            _ -> []
      refined <- if null checked then pure ([], []) else do
        let leaves = concatMap (exprSomeFreeVarsList nonConstructorTerm) arguments
        stable <- and <$> traverse closedRuleLeaf (worker : leaves)
        if stable then do
          env <- getGblEnv
          updTcRef (tcg_source_check env) (\s -> s { scs_evaluated_uses = extendNameSetList (scs_evaluated_uses s) (map idName (worker : leaves)) })
          pure (checked, leaves)
        else pure ([], [])
      captureSourceMethodProof dfun fun worker refined
    return (mkCoreApps function arguments)

{- Note [Closed rule argument shapes]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A constructor argument supplies a rule mismatch only when the provider
wrote that constructor. Evaluation can turn an opaque call into a
constructor, while a rewrite rule can change the result of that opaque call.

Inlining the selected worker or a callback can expose another call to the
selector. Check the imported worker and each non-constructor free term
of the arguments. Accept only available unfoldings with no free term
references other than data constructor workers. Retain the coarse rule
dependency of each such argument term so a new rule cannot replace it.
-}

-- | Check the imported definition used by an argument or method worker.
closedRuleLeaf :: Id -> TcM Bool
closedRuleLeaf var = do
  body <- readOpenDefinition var
  pure (either (const False) (null . exprSomeFreeVarsList nonConstructorTerm) body)

-- | Find term references that a constructor cannot account for.
nonConstructorTerm :: Var -> Bool
nonConstructorTerm var = isId var && not (isDataConWorkId var)

-- | Prepare an imported function at its checked ordinary runtime type.
tcPrepareClosedFunctionValue :: Id -> Type -> TcM Core.CoreExpr
tcPrepareClosedFunctionValue fun expected = do
  (function, method) <- prepareClosedFunction fun expected
  forM_ method $ \(dfun, worker) -> captureSourceMethodProof dfun fun worker ([], [])
  pure function

-- | Check a specialization and identify its selected method, if known.
prepareClosedFunction :: Id -> Type -> TcM (Core.CoreExpr, Maybe (Id, Id))
prepareClosedFunction fun expected = do
  let name = idName fun
  tcPreflightClosedCall name
  failIfErrsM
  (function, method) <- if idType fun `tcEqType` expected
                          then pure (Core.Var fun, Nothing)
                          else specializeClosedFunction fun expected
  unless (exprType function `tcEqType` expected) $
    failWithTc (TcRnClosedTypeEval name
      "The closed call does not have the expected ordinary function type.")
  env <- getGblEnv
  unless (nameIsLocalOrFrom (tcg_semantic_mod env) name) $
    updTcRef (tcg_source_check env) (\s -> s { scs_evaluated_uses = extendNameSet (scs_evaluated_uses s) name })
  return (function, method)

-- | Render and interpret a complete runtime expression at a type boundary.
tcPrepareClosedResult :: Name -> Kind -> TcM (Core.CoreExpr -> TcM Type)
tcPrepareClosedResult name result_kind = do
  hsc_env <- getTopEnv
  checked_shape <- tcClosedCallValueShape name result_kind
  shape <- case checked_shape of
    Just shape -> return shape
    Nothing -> bad ("The function returns " ++ showPpr (hsc_dflags hsc_env) result_kind ++
                    ". Closed calls in types currently support results of type Natural, Int, Char, Bool, " ++
                    "lists, boxed pairs, Maybe, and Either of supported results, " ++
                    "or ordinary boxed datatypes with supported fields and imported constructors.")
  interp <- checkClosedTypeEvalStage hsc_env name
  failIfErrsM
  loc <- getSrcSpanM
  return $ \call -> setSrcSpan loc $ do
    failIfErrsM
    unless (exprType call `tcEqType` result_kind) $
      bad "The runtime expression does not have the checked result type."
    gbl_env <- getGblEnv
    let cache_key = (length (nonDetNameEnvElts (tcg_local_open_defs gbl_env)), length (tcg_rules gbl_env))
    -- See Note [ClosedEval ground-call memoization].
    cached <- lookupClosedEvalCache gbl_env cache_key call
    case cached of
      Just (cached_ty, proof_deps, reach_names, local_bco_names, eval_uids) -> do
        rewriting <- goptM Opt_EnableRewriteRules
        unless (null local_bco_names) $
          updTcRef (tcg_source_check gbl_env) $ \s ->
            s { scs_evaluated_uses = extendNameSetList (scs_evaluated_uses s) local_bco_names }
        unless (null eval_uids) $
          updTcRef (tcg_source_check gbl_env) $ \s ->
            s { scs_closed_eval_units = Set.union (scs_closed_eval_units s) (Set.fromList eval_uids) }
        _ <- recordClosedCallProof name loc proof_deps
        when (rewriting && not (null reach_names)) $
          updTcRef (tcg_source_check gbl_env) $ \s ->
            s { scs_closed_reach = (loc, mkNameSet reach_names) : scs_closed_reach s }
        return cached_ty
      Nothing -> do
        (proof_deps, reach_names) <- checkClosedCallRules name loc call
        render <- closedCallRenderer name shape
        ret_id <- lookupOrig gHC_INTERNAL_BASE returnIOIdOcc >>= tcLookupId
        io_tc <- lookupOrig gHC_TYPES (mkTcOcc "IO") >>= tcLookupTyCon
        let ret = mkCoreApp (Core.Var ret_id) (Core.Type stringTy)
            io_string = mkTyConApp io_tc [stringTy]
        unless (exprType ret `tcEqType` mkVisFunTyManyU stringTy io_string) $
          bad "Unexpected type for the interpreter response."
        let response = render call
        unless (exprType response `tcEqType` stringTy) $
          bad "Unexpected type for the interpreter response."
        let full_expr0 = mkCoreApp ret response
            (local_bco_names, local_bco_binds, full_expr) =
              rewriteSameModuleClosedExpr (tcg_local_open_defs gbl_env) full_expr0
        unless (null local_bco_names) $
          updTcRef (tcg_source_check gbl_env) (\s -> s { scs_evaluated_uses = extendNameSetList (scs_evaluated_uses s) local_bco_names })
        let local_alg_tcs = [tc | tc <- tcg_tcs gbl_env, isAlgTyCon tc]
            needs_local_itbls =
              not (null local_bco_binds) ||
              any (\v -> (isDataConWorkId v || isDataConWrapId v)
                         && nameIsLocalOrFrom (tcg_semantic_mod gbl_env) (idName v))
                  (exprSomeFreeVarsList (const True) full_expr)
            -- Load the byte code of home dependencies, not their objects.
            -- See Note [Code for closed calls in types] in GHC.Driver.Downsweep.
            hsc_env_load = hscUpdateFlags (`gopt_set` Opt_UseBytecodeRatherThanObjects) hsc_env
            hsc_env_bco =
              if null local_bco_binds
                then hsc_env_load
                else hsc_env_load { hsc_IC = extendInteractiveContextWithIds (hsc_IC hsc_env) (map fst local_bco_binds) }
        compiled <- tryMostM $ liftIO $ do
          (local_links, local_pkgs) <-
            if needs_local_itbls
              then hscLoadSameModuleClosedBcos hsc_env_bco loc local_alg_tcs local_bco_binds
              else pure ([], emptyUDFM)
          (value, links, packages) <- hscCompileCoreExpr hsc_env_bco loc full_expr
          pure (value, local_links ++ links, plusUDFM local_pkgs packages)
        (value, links, packages) <- either (bad . displayException) pure compiled
        recordThNeededRuntimeDeps links packages
        eval_uids <- liftIO $
          closedEvalExternalUnits hsc_env (tcg_semantic_mod gbl_env)
            (full_expr : map snd local_bco_binds) packages
        unless (Set.null eval_uids) $
          updTcRef (tcg_source_check gbl_env) $ \s ->
            s { scs_closed_eval_units = Set.union (scs_closed_eval_units s) eval_uids }
        -- See Note [No time limit for closed calls].
        logger <- getLogger
        rendered <- either bad pure =<<
          liftIO (withSlowClosedCallNotice logger loc name (evalStringInterruptible interp value))
        platform <- targetPlatform <$> getDynFlags
        case decodeClosedCallResult platform shape rendered of
          Just ty | typeKind ty `tcEqType` result_kind -> do
            insertClosedEvalCache gbl_env cache_key call
              (ty, proof_deps, reach_names, local_bco_names, Set.toList eval_uids)
            return ty
          _ -> bad "The value returned by the interpreter does not match the checked result type."
  where
    bad :: String -> TcM a
    bad = failWithTc . TcRnClosedTypeEval name

    lookupClosedEvalCache gbl_env key call_expr = do
      scs <- readTcRef (tcg_source_check gbl_env)
      pure (Map.lookup key (scs_closed_eval_cache scs) >>= (`lookupCoreMap` call_expr))

    insertClosedEvalCache gbl_env key call_expr entry =
      updTcRef (tcg_source_check gbl_env) $ \s ->
        let inner  = Map.findWithDefault emptyCoreMap key (scs_closed_eval_cache s)
            inner' = extendCoreMap inner call_expr entry
        in s { scs_closed_eval_cache = Map.insert key inner' (scs_closed_eval_cache s) }

-- | Collect the external non-boot installed units that a closed evaluation
-- can execute: every unit linked into the interpreter, every external unit
-- reachable from the evaluated expression and its same-module BCO bindings
-- (including through home-unit dependency interfaces), and the transitive
-- 'unitDepends' closure of those units.
-- See Note [Installed proof dependencies] in GHC.Iface.Make.
closedEvalExternalUnits :: HscEnv -> Module -> [Core.CoreExpr] -> PkgsLoaded -> IO (Set.Set UnitId)
closedEvalExternalUnits hsc_env this_mod exprs packages = do
    home_pkg_uids <- walk_home Set.empty [] home_mods
    pure (go_units Set.empty (home_pkg_uids ++ ext_unit_roots))
  where
    units     = hsc_units hsc_env
    home_uids = hsc_all_home_unit_ids hsc_env
    expr_mods =
      [ m
      | expr <- exprs
      , v <- exprSomeFreeVarsList isId expr
      , Just m <- [nameModule_maybe (idName v)]
      , not (isInteractiveModule m) ]
    home_mods = [ m | m <- expr_mods, m /= this_mod, moduleUnitId m `Set.member` home_uids ]
    ext_unit_roots =
      [ loaded_pkg_uid pkg | pkg <- eltsUDFM packages ] ++
      [ moduleUnitId m | m <- expr_mods, moduleUnitId m `Set.notMember` home_uids ]

    load_home_iface m = do
      cached <- lookupIfaceByModuleHsc hsc_env m
      case cached of
        Just iface -> pure (Just iface)
        Nothing -> case getModuleInstantiation m of
          (installed, Nothing) -> do
            res <- findAndReadIface hsc_env (text "closed evaluation home dependency") installed m NotBoot
            pure $ case res of
              Succeeded (iface, _) -> Just iface
              Failed _             -> Nothing
          _ -> pure Nothing

    walk_home _ acc [] = pure acc
    walk_home seen acc (m : ms)
      | m == this_mod || m `Set.member` seen = walk_home seen acc ms
      | otherwise = do
          let seen' = Set.insert m seen
          mb_iface <- load_home_iface m
          case mb_iface of
            Nothing -> walk_home seen' acc ms
            Just iface ->
              let deps     = mi_deps iface
                  pkg_uids = [ uid | (_, uid) <- Set.toList (dep_direct_pkgs deps) ]
                  sub_mods = [ mkModule (RealUnit (Definite uid)) (gwib_mod gwib)
                             | (_, uid, gwib) <- Set.toList (dep_direct_mods deps)
                             , uid `Set.member` home_uids ]
              in walk_home seen' (pkg_uids ++ acc) (sub_mods ++ ms)

    is_tracked uid =
      uid `Set.notMember` home_uids
      && not (bootRuleUnit units uid)

    go_units seen [] = seen
    go_units seen (u : us)
      | not (is_tracked u) || u `Set.member` seen = go_units seen us
      | otherwise =
          let deps = maybe [] unitDepends (lookupUnitId units u)
          in go_units (Set.insert u seen) (deps ++ us)

{- Note [ClosedEval ground-call memoization]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Repeated ground closed-call applications (for example, evaluating 'fib 15'
across multiple type signatures, constraints, or solver iterations within the
same module) previously re-ran 'checkClosedCallRules', 'closedCallRenderer',
'hscLoadSameModuleClosedBcos', 'hscCompileCoreExpr', 'evalStringInterruptible',
and 'decodeClosedCallResult' on every occurrence.

'scs_closed_eval_cache' in 'SourceCheckState' memoizes the decoded result
type together with its rule-proof dependencies, reached names, same-module
local BCO names, and linked external non-boot installed units per module, keyed
by @(sizeNameEnv local_open_defs, length tcg_rules)@ and the call 'CoreExpr'
via 'CoreMap'. Cache hits replay 'recordClosedCallProof', 'scs_closed_reach',
'scs_evaluated_uses', and 'scs_closed_eval_units' for the new call site without
re-running rule traversal, rendering, compilation, or bytecode execution.

Entries are inserted only after 'evalStringInterruptible' and
'decodeClosedCallResult' both succeed, so failing evaluations are never cached and in-flight
evaluations remain cycle-safe. The cache lives in the per-module 'TcGblEnv'
'TcRef', so it is freed when module typechecking finishes and never leaks
across GHCi reloads.
-}

{- Note [Rewrite rules and closed calls]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A closed call in a type runs the compiled code of its functions. The type
then contains the value of that run. With -fenable-rewrite-rules, the
simplifier can rewrite the same call in a term of this module. A user rule
can give a different value. For example, a rule
"polyId (rname x) = Zero" makes the term `polyId (rname One)` evaluate to
Zero, while the closed call gives One. The type and the run-time value
then disagree.

So when rewrite rules are enabled, GHC refuses a closed call (GHC-83605)
if a function that the call reaches has an active rule that GHC does not
trust. The call reaches the functions that occur in the call, the
functions that occur in the unfoldings and local definitions that it
reaches, and the functions in the right-hand side of an active rule for a
function that it reaches ('ruleReach' in GHC.Core.Rules.Trust). The
simplifier can inline only these unfoldings and apply only these rules, so
another rule can rewrite only a call to one of these functions. For
example, the boot rule "map" rewrites map to build, so a user rule
"build g = []" makes the term `map not [True, False]` evaluate to [], while
the closed call gives [False, True]. The source-proof path uses the same
reach (Note [Rewrite rules and final-Core tables] in GHC.Tc.Gen.SourceTable).

The check sees only the rules that are visible in this module. An
importer can see an orphan rule that this module does not see, and can
then compute a different value for the same term. So each closed call
also records the reached functions as source-proof dependencies
(recordClosedCallProof): on the signature that GHC checks, or as an
occurrence. checkAndInstallSourceProofs in GHC.Tc.Gen.SourceTable puts
them in the IdInfo of an exported function, and an importer that uses
the function checks them against its own rules. The dependencies leave
out the functions of the boot libraries and the data constructors. So an
importer's orphan rule on a boot-library function is not checked.

GHC trusts these rules:
  * built-in rules;
  * rules that GHC makes, for example from SPECIALISE pragmas;
  * rules that are never active;
  * rules from the GHC boot libraries loaded from GHC's global package
    database ('bootRulePackages' and 'bootRuleUnit' in GHC.Core.Rules.Trust,
    matching stagedPackages in hadrian/src/Settings/Default.hs), for example
    base, containers and text. User package databases and -package-name
    spoofing are not trusted.
A rule head from an interface without its rules is not trusted.

The rules of the current module are not known when GHC checks a type
signature, because GHC checks RULES after the value bindings. So each
closed call records the functions that it reaches in 'scs_closed_reach'.
checkClosedCallLocalRules compares them with the checked rules of the
module before the interface is written.

The source-proof path (recordSourceProofUse and checkAndInstallSourceProofs
in GHC.Tc.Gen.SourceTable) defers a similar check, with its own state. It
trusts the same rules. See Note [Rewrite rules and final-Core tables] in
GHC.Tc.Gen.SourceTable.

Cost: each closed call under -fenable-rewrite-rules computes the visible
rule base and reads the rule heads of every loaded interface
(unloadedSourceRuleHeads). The reached set follows every exposed
unfolding, including those of the boot packages.
-}

-- | Refuse a closed call when an untrusted rewrite rule can change its result.
-- See Note [Rewrite rules and closed calls].
checkClosedCallRules :: Name -> SrcSpan -> Core.CoreExpr -> TcM ([SourceProofRule], [Name])
checkClosedCallRules name loc call = do
  rewriting <- goptM Opt_EnableRewriteRules
  env <- getGblEnv
  hsc_env <- getTopEnv
  -- Without rewrite rules, no rule can rewrite the call.
  visible <- if rewriting then visibleSourceMethodRules env else pure emptyRuleEnv
  let units = hsc_units hsc_env
      reached = closedCallReach visible (tcg_local_open_defs env) call
      from_boot v = maybe False (bootRuleUnit units . moduleUnitId) (nameModule_maybe (idName v))
      deps = [ (idName v, Nothing, False, [])
             | v <- reached, isExternalName (idName v), not (isDataConWorkId v), not (from_boot v) ]
  when rewriting $ do
    unloaded <- unloadedSourceRuleHeads env
    local <- unverifiedLocalRuleOwners env Nothing (tcg_rules env)
    local_defs_ref <- newTcRef Nothing
    let get_local_defs = do
          cached <- readTcRef local_defs_ref
          case cached of
            Just defs -> pure defs
            Nothing   -> do
              defs <- desugarLocalDefsForRuleCheck env
              updTcRef local_defs_ref (const (Just defs))
              pure defs
        untrusted = not . trustedClosedRule units
        find_bad [] = pure Nothing
        find_bad (v : vs)
          | idName v `elemNameSet` local || idName v `elemNameSet` unloaded = pure (Just v)
          | otherwise = case filter untrusted (getRules visible (globaliseId v)) of
              [] -> find_bad vs
              bad_rs -> do
                local_defs <- get_local_defs
                all_ok <- go_all (map (coreRuleTrustedOrVerified units visible unloaded local_defs local) bad_rs)
                if all_ok then find_bad vs else pure (Just v)
        go_all []       = pure True
        go_all (m : ms) = do { ok <- m; if ok then go_all ms else pure False }
    mb_bad <- find_bad reached
    forM_ mb_bad $ \v ->
      failWithTc (TcRnRetainedQuantificationError (RetainedSourceRule (idName v)))
  -- Record the reached functions as source-proof dependencies.
  in_signature <- recordClosedCallProof name loc deps
  -- The source-proof check covers the other functions of an occurrence.
  let own_check | in_signature = reached
                | otherwise = filter from_boot reached
      own_names = map idName own_check
  when rewriting $ updTcRef (tcg_source_check env) $ \s ->
    s { scs_closed_reach = (loc, mkNameSet own_names) : scs_closed_reach s }
  pure (deps, own_names)

-- | Record the functions that a closed call reaches as source-proof
-- dependencies: on the signature that GHC checks, or as an occurrence.
-- An exported function then carries them, so that each importer checks
-- them against its own rules. Return whether a signature took them.
-- See Note [Rewrite rules and closed calls].
recordClosedCallProof :: Name -> SrcSpan -> [SourceProofRule] -> TcM Bool
recordClosedCallProof name loc deps = do
  env <- getGblEnv
  state <- scs_rule_uses <$> readTcRef (tcg_source_check env)
  case sourceProofSignature state of
    Just owner -> do
      updTcRef (tcg_source_check env) $ \s ->
        let r = scs_rule_uses s
            !defs' = extendNameEnv_C (++) (sourceProofDefinitions r) owner deps
        in s { scs_rule_uses = r { sourceProofDefinitions = defs' } }
      pure True
    Nothing -> do
      unless (null deps) (recordSourceProofUse loc name deps)
      pure False

-- | Check the closed calls and published logical-result calls of the module
-- against its own rewrite rules.
-- See Note [Rewrite rules and closed calls] and
-- Note [Published logical constructor functions] in GHC.Core.Termination.
checkClosedCallLocalRules :: TcGblEnv -> TcM ()
checkClosedCallLocalRules env = do
  rewriting <- goptM Opt_EnableRewriteRules
  scs <- readTcRef (tcg_source_check env)
  let calls = scs_closed_reach scs
      logical_calls = scs_logical_rule_uses scs
      rule_owners = sourceRuleOwners (tcg_rules env)
  when (rewriting && not (isEmptyNameSet rule_owners)) $ do
    unless (null calls) $ do
      local <- unverifiedLocalRuleOwners env Nothing (tcg_rules env)
      when (not (isEmptyNameSet local)) $
        forM_ (reverse calls) $ \(loc, reached) ->
          forM_ (nameSetElemsStable (reached `intersectNameSet` local)) $ \name ->
            setSrcSpan loc (addErr (TcRnRetainedQuantificationError (RetainedSourceRule name)))
    forM_ (reverse logical_calls) $ \(loc, name) ->
      when (name `elemNameSet` rule_owners) $
        setSrcSpan loc (addErr (TcRnRetainedQuantificationError (RetainedSourceRule name)))

-- | The functions that the code of a closed call can reach, in a stable order:
-- through the local definitions, the exposed unfoldings and the right-hand
-- sides of the active rules ('ruleReach').
-- See Note [Rewrite rules and closed calls].
closedCallReach :: RuleEnv -> NameEnv (Id, Core.CoreExpr) -> Core.CoreExpr -> [Id]
closedCallReach rules local_defs call =
    ruleReach rules definition isId (exprSomeFreeVarsList isId call)
  where
    definition v
      | Just (_, rhs) <- lookupNameEnv local_defs (idName v) = Just rhs
      | otherwise = unfoldingTemplateOrDFun (realIdUnfolding v)

-- | Build the renderer before any nested operand executes.
closedCallRenderer :: Name -> ClosedCodec -> TcM (Core.CoreExpr -> Core.CoreExpr)
closedCallRenderer name (ClosedCodec shape nodes) = do
  show_class <- lookupOrig (mkGhcInternalModule (fsLit "GHC.Internal.Show"))
                           (mkTcOcc "Show") >>= tcLookupClass
  let float_mod = mkGhcInternalModule (fsLit "GHC.Internal.Float")
      is_float_scalar ClosedDouble = True
      is_float_scalar ClosedFloat  = True
      is_float_scalar _            = False
      expectedShowMod scalar
        | is_float_scalar scalar = Just float_mod
        | otherwise              = nameModule_maybe (className show_class)
      empty_string = mkListExpr charTy []
      show_s = mkVisFunTyManyU stringTy stringTy
      builtinShow scalar is_list = do
        when (is_float_scalar scalar) $
          void (loadModuleInterface (text "closed call in a type") float_mod)
        inst_env <- tcGetInstEnvs
        let dictionary_kind = closedScalarKind scalar
            method = if is_list then "showList" else "show"
            domain = if is_list then mkListTy dictionary_kind else dictionary_kind
            range = if is_list then show_s else stringTy
        case (find ((== method) . getOccString) (classMethods show_class),
              lookupUniqueInstEnv inst_env show_class [dictionary_kind]) of
          (Just show_id, Right (inst, []))
            | let dfun = instanceDFunId inst
            , nameModule_maybe (idName dfun) == expectedShowMod scalar
            , idType dfun `tcEqType` mkClassPred show_class [dictionary_kind] -> do
                let render = mkCoreApps (Core.Var show_id)
                               [Core.Type dictionary_kind, Core.Var dfun]
                unless (exprType render `tcEqType` mkVisFunTyManyU domain range) $
                  failWithTc (TcRnClosedTypeEval name "Unexpected type for the interpreter response.")
                return render
          _ -> failWithTc (TcRnClosedTypeEval name
                 "Cannot resolve the built-in Show dictionary for the result type.")
      renderScalar scalar = mkCoreApp <$> builtinShow scalar False
      renderList scalar = do
        render <- builtinShow scalar True
        return $ \value -> mkCoreApps render [value, empty_string]
      renderToken quote render value suffix = mkCoreApps quote [render value, suffix]
      cast_field existentials cos field var
        | varType var `tcEqType` closedShapeKind field = Just (Core.Var var)
        | otherwise = do
            let lifted = liftCoSubstWith Nominal existentials cos (varType var)
            guard (coercionLKind lifted `tcEqType` varType var &&
                   coercionRKind lifted `tcEqType` closedShapeKind field)
            return (mkCast (Core.Var var) (mkSubCo lifted))
      prependTag Nothing body = body
      prependTag (Just s) body = foldr (\c r -> mkConsExpr charTy (mkCharExpr c) r) body s
      unexpected_rep :: TcM a
      unexpected_rep = failWithTc (TcRnClosedTypeEval name "Unexpected indexed constructor representation.")
      renderWitnessField refs quote actuals field value = case field of
        AtWitnessIndex indexed@(ClosedOpenShape template _ _ _)
          | let idx = substTy actuals (mkTyVarTy template)
          , varType value `tcEqType` closedOpenType actuals indexed idx -> do
              render <- renderOpen refs quote actuals indexed
              return (render idx (Core.Var value))
        AtGroundType ground
          | varType value `tcEqType` closedShapeKind ground -> do
              render <- renderFields refs quote ground
              return (render (Core.Var value))
        _ -> unexpected_rep
      renderOpen refs quote actuals open_shape@(ClosedOpenShape template _ _ alternatives) = do
        unique <- newUnique
        let index = mkTyVar (mkSysTvName unique (fsLit "closed_index")) (tyVarKind template)
            index_ty = mkTyVarTy index
            kind = closedOpenType actuals open_shape index_ty
        loop <- mkSysLocalM (fsLit "closed_indexed") ManyTy
                  (mkLamType index (mkVisFunTyManyU kind show_s))
        current <- mkSysLocalM (fsLit "closed_indexed_value") ManyTy kind
        suffix <- mkSysLocalM (fsLit "closed_indexed_suffix") ManyTy stringTy
        binder <- mkSysLocalM (fsLit "closed_indexed_arm") ManyTy kind
        alts <- forM alternatives $ \(ClosedOpenAlternative con result_index fields) -> do
          uniques <- getUniquesM
          let (locals, binders) = dataConRepInstPat uniques ManyTy con (closedOpenArgs actuals open_shape index_ty)
          case binders of
            evidence : values | isCoVar evidence, equalLength fields values -> do
              (target, previous) <- case (result_index, locals) of
                (ClosedFixedIndex base, []) -> return (mkTyConTy (promoteDataCon base), Nothing)
                (ClosedSuccessor successor, [local])
                  | isTyVar local, tyVarKind local `tcEqType` tyVarKind index ->
                  let previous = mkTyVarTy local
                  in return (mkTyConApp (promoteDataCon successor) [previous], Just previous)
                _ -> unexpected_rep
              let proof = mkCoVarCo evidence
              unless (coercionRole proof == Nominal &&
                      coercionLKind proof `tcEqType` index_ty &&
                      coercionRKind proof `tcEqType` target) unexpected_rep
              renderers <- forM (zip fields values) $ \(field, var) -> case field of
                Just field_shape -> renderWitnessField refs quote actuals field_shape var
                Nothing | Just child <- previous, varType var `tcEqType` closedOpenType actuals open_shape child ->
                  return (\rest -> mkCoreApps (Core.Var loop) [Core.Type child, Core.Var var, rest])
                _ -> unexpected_rep
              let encoded = foldr ($) (Core.Var suffix) renderers
              return (Core.Alt (Core.DataAlt con) (locals ++ binders)
                        (prependTag (Just (closedConstructorTag con)) encoded))
            _ -> unexpected_rep
        let body = Core.Case (Core.Var current) binder stringTy alts
            binding = Core.Rec [(loop, Core.Lam index (Core.Lam current (Core.Lam suffix body)))]
        return $ \idx value rest ->
          Core.Let binding (mkCoreApps (Core.Var loop) [Core.Type idx, value, rest])
      renderFields refs quote current = case current of
        ClosedRef kind
          | Just renderer <- lookupCodecNode kind refs ->
              return $ \value suffix -> mkCoreApps (Core.Var renderer) [value, suffix]
          | otherwise -> failWithTc (TcRnClosedTypeEval name "Missing recursive constructor renderer.")
        ClosedScalar scalar -> renderToken quote <$> renderScalar scalar
        ClosedScalarList scalar -> renderToken quote <$> renderList scalar
        ClosedData tc kinds [ClosedConstructor tag _ (ClosedStaticFields _ [codec])]
          | isNewTyCon tc
          , Just nt_ax <- newTyConCo_maybe tc -> do
              let co = mkUnbranchedAxInstCo Representational nt_ax kinds []
              if coercionLKind co `tcEqType` closedShapeKind current
                 && coercionRKind co `tcEqType` closedShapeKind codec
                then do
                  render_inner <- renderFields refs quote codec
                  return $ \value suffix ->
                    prependTag tag (render_inner (mkCast value co) suffix)
                else failWithTc (TcRnClosedTypeEval name "Unexpected newtype representation.")
        ClosedData _ kinds alternatives -> do
          binder <- mkSysLocalM (fsLit "closed_data") ManyTy (closedShapeKind current)
          render_alts <- forM alternatives $ \(ClosedConstructor tag con fields) -> do
            uniques <- getUniquesM
            let (worker_binders, binders) = dataConRepInstPat uniques ManyTy con kinds
                (existentials, scope_evidence) = span isTyVar worker_binders
            render_body <- case fields of
              ClosedStaticFields (ClosedConstructorPlan _ indices) codecs -> do
                let proof_fields = length (dataConTheta con) - length scope_evidence
                    (evidence, value_binders) = splitAt proof_fields binders
                    checked = do
                      guard (equalLength indices existentials && all isCoVar scope_evidence &&
                             all isCoVar evidence && equalLength codecs value_binders)
                      source_evidence <- if null scope_evidence
                        then return (map mkCoVarCo evidence)
                        else dataConGadtSourceCoercions_maybe con (kinds ++ mkTyVarTys existentials)
                               (scope_evidence ++ evidence)
                      cos <- zipWithM (closedIndexCoercion source_evidence) existentials indices
                      zipWithM (cast_field existentials cos) codecs value_binders
                values <- maybe (failWithTc (TcRnClosedTypeEval name "Unexpected constructor representation."))
                                return checked
                renderers <- mapM (renderFields refs quote) codecs
                return (foldr (.) id (zipWith ($) renderers values))
              ClosedWitnessedFields templates codecs
                | null scope_evidence, equalLength templates existentials, all isTyVar existentials
                , and (zipWith (\t v -> tyVarKind t `tcEqType` tyVarKind v) templates existentials)
                , equalLength codecs binders -> do
                    let actuals = zipTvSubst templates (map mkTyVarTy existentials)
                    renderers <- zipWithM (renderWitnessField refs quote actuals) codecs binders
                    return (foldr (.) id renderers)
                | otherwise -> unexpected_rep
            return $ \suffix ->
              Core.Alt (Core.DataAlt con) (worker_binders ++ binders)
                (prependTag tag (render_body suffix))
          let select value suffix = Core.Case value binder stringTy (map ($ suffix) render_alts)
          case render_alts of
            [_] -> return select
            _ -> do
              rest <- mkSysLocalM (fsLit "closed_suffix") ManyTy stringTy
              return $ \value suffix -> Core.Let (Core.NonRec rest suffix)
                                           (select value (Core.Var rest))
  case shape of
    ClosedScalar scalar -> renderScalar scalar
    ClosedScalarList scalar -> renderList scalar
    _ -> do
      quote <- builtinShow ClosedChar True
      refs <- forM nodes $ \(kind, _) -> do
        f <- mkSysLocalM (fsLit "closed_constructor") ManyTy (mkVisFunTyManyU kind show_s)
        return (kind, f)
      bindings <- forM (zip nodes refs) $ \((kind, node), (_, f)) -> do
        value <- mkSysLocalM (fsLit "closed_value") ManyTy kind
        suffix <- mkSysLocalM (fsLit "closed_suffix") ManyTy stringTy
        render <- renderFields refs quote node
        return (f, Core.Lam value (Core.Lam suffix (render (Core.Var value) (Core.Var suffix))))
      render <- renderFields refs quote shape
      let with_bindings = if null bindings then id else Core.Let (Core.Rec bindings)
      return $ \value -> with_bindings (render value empty_string)

-- | Use ordinary term checking to supply type and dictionary arguments.
specializeClosedFunction :: Id -> Type -> TcM (Core.CoreExpr, Maybe (Id, Id))
specializeClosedFunction fun expected = do
  loc <- getSrcSpanM
  let name = idName fun
      occurrence = L (noAnnSrcSpan loc) (mkHsVar (L (noAnnSrcSpan loc) name))
  typed <- unsetGOptM Opt_DeferTypeErrors $
           unsetGOptM Opt_DeferTypedHoles $
           unsetGOptM Opt_DeferOutOfScopeVariables $
           tcTopSpliceExprWith simplifyTopNoDefaulting Untyped $
           tcCheckMonoExpr occurrence expected
  zonked <- zonkTopLExpr typed
  core <- desugarStagedExpr zonked
  env <- getGblEnv
  let this_mod = tcg_semantic_mod env
      local_defs = tcg_local_open_defs env
      free = exprSomeFreeVarsList (const True) core
      local_ok v = idName v `elemNameEnv` local_defs
                   || isDataConWorkId v || isDataConWrapId v
      unavailable v = (isLocalVar v && not (idName v `elemNameEnv` local_defs))
                      || (nameIsLocalOrFrom this_mod (getName v) && not (local_ok v))
  when (any unavailable free) $
    failWithTc (TcRnClosedTypeEval name
      "The specialization uses an unfinished local binding or dictionary.")
  let external_free =
        [ getName v
        | v <- free, isGlobalId v
        , not (nameIsLocalOrFrom this_mod (getName v)) ]
  hsc_env <- getTopEnv
  mapM_ (checkClosedTypeEvalStage hsc_env) external_free
  updTcRef (tcg_source_check env) $ \s ->
    s { scs_evaluated_uses = extendNameSetList (scs_evaluated_uses s) external_free }
  method <- closedMethodProof env fun free
  pure (core, method)

-- | Rewrite references to solved same-module bindings in @tcg_local_open_defs@
-- to deterministic interactive BCO GlobalIds.
-- See Note [Same-module closed term evaluation] in GHC.Tc.Gen.HsType.
rewriteSameModuleClosedExpr
  :: NameEnv (Id, Core.CoreExpr)
  -> Core.CoreExpr
  -> ([Name], [(Id, Core.CoreExpr)], Core.CoreExpr)
rewriteSameModuleClosedExpr locals expr
  | isEmptyNameEnv locals = ([], [], expr)
  | null roots            = ([], [], expr)
  | otherwise             = (local_bco_names, rewritten_binds, rewrite emptyVarSet expr)
  where
    free_local_names e =
      [ idName v
      | v <- exprSomeFreeVarsList (const True) e
      , idName v `elemNameEnv` locals ]

    roots = free_local_names expr

    closure :: NameSet -> [Name] -> [(Id, Core.CoreExpr)]
    closure _ [] = []
    closure seen (n : ns)
      | n `elemNameSet` seen = closure seen ns
      | Just entry@(_, rhs) <- lookupNameEnv locals n
      = entry : closure (extendNameSet seen n) (free_local_names rhs ++ ns)
      | otherwise = closure seen ns

    mk_bco_id :: Id -> Id
    mk_bco_id owner =
      let u = idUnique owner
          bco_mod = mkInteractiveModule ("SameModClosed_" ++ show u)
          bco_name = mkExternalName u bco_mod (nameOccName (idName owner)) (nameSrcSpan (idName owner))
      in mkVanillaGlobal bco_name (idType owner)

    needed_bcos =
      [ (owner, mk_bco_id owner, rhs)
      | (owner, rhs) <- closure emptyNameSet roots ]

    bco_env = mkNameEnv [ (idName owner, bco) | (owner, bco, _) <- needed_bcos ]

    local_bco_names = [ idName owner | (owner, _, _) <- needed_bcos ]

    rewritten_binds =
      [ (bco, rewrite emptyVarSet rhs)
      | (_, bco, rhs) <- needed_bcos ]

    rewrite :: VarSet -> Core.CoreExpr -> Core.CoreExpr
    rewrite bound (Core.Var v)
      | not (v `elemVarSet` bound)
      , Just bco <- lookupNameEnv bco_env (idName v)
      = Core.Var bco
      | otherwise = Core.Var v
    rewrite _ e@Core.Lit{} = e
    rewrite bound (Core.App f a) = Core.App (rewrite bound f) (rewrite bound a)
    rewrite bound (Core.Lam b body) = Core.Lam b (rewrite (extendVarSet bound b) body)
    rewrite bound (Core.Let (Core.NonRec b rhs) body) =
      Core.Let (Core.NonRec b (rewrite bound rhs)) (rewrite (extendVarSet bound b) body)
    rewrite bound (Core.Let (Core.Rec prs) body) =
      let bound' = extendVarSetList bound (map fst prs)
      in Core.Let (Core.Rec [(b, rewrite bound' r) | (b, r) <- prs]) (rewrite bound' body)
    rewrite bound (Core.Case scrut b ty alts) =
      let bound_scrut = extendVarSet bound b
          rewrite_alt (Core.Alt con bs rhs) =
            Core.Alt con bs (rewrite (extendVarSetList bound_scrut bs) rhs)
      in Core.Case (rewrite bound scrut) b ty (map rewrite_alt alts)
    rewrite bound (Core.Cast e co) = Core.Cast (rewrite bound e) co
    rewrite bound (Core.Tick t e)  = Core.Tick t (rewrite bound e)
    rewrite bound (Core.Pack ex_ty wit_ty e) =
      Core.Pack ex_ty wit_ty (rewrite bound e)
    rewrite bound (Core.Unpack tv pv scrut body) =
      Core.Unpack tv pv (rewrite bound scrut)
        (rewrite (extendVarSetList bound [tv, pv]) body)
    rewrite _ e@Core.Type{}        = e
    rewrite _ e@Core.Coercion{}    = e

-- | Find the concrete method selection made by ordinary specialization.
closedMethodProof :: TcGblEnv -> Id -> [Var] -> TcM (Maybe (Id, Id))
closedMethodProof env selector free
  | Just cls <- isClassOpId_maybe selector
  , [raw_dfun] <- [v | v <- free, isDFunId v
                     , Just (actual, [_]) <- [getClassPredTys_maybe (idType v)]
                     , cls == actual]
  = do
      state <- scs_rule_uses <$> readTcRef (tcg_source_check env)
      case sourceProofSignature state of
        Nothing -> pure Nothing
        Just _ -> do
          dfun <- currentImportedId env raw_dfun
          worker <- case sourceMethodTarget_maybe dfun selector of
            Just name -> tcLookupIdMaybe name >>= traverse (currentImportedId env)
            Nothing -> either (const Nothing) Just <$> readOpenMethodWorker dfun selector
          return ((dfun,) <$> worker)
  | otherwise = pure Nothing

-- | Decode the canonical response from the interpreter.
decodeClosedCallResult :: Platform -> ClosedCodec -> String -> Maybe Type
decodeClosedCallResult platform (ClosedCodec shape nodes) rendered = case shape of
  ClosedScalar scalar -> decodeScalar scalar False rendered
  ClosedScalarList scalar -> decodeScalar scalar True rendered
  _ -> do
    (value, rest) <- decodeFields shape rendered
    guard (null rest)
    return value
  where
    decodeFields current input = case current of
      ClosedRef kind -> lookupCodecNode kind nodes >>= \node -> decodeFields node input
      ClosedScalar scalar -> decodeToken scalar False input
      ClosedScalarList scalar -> decodeToken scalar True input
      ClosedData _ kinds alternatives -> do
        (ClosedConstructor _ con fields, encoded) <- selectConstructor alternatives input
        let kind = closedShapeKind current
        case fields of
          ClosedStaticFields (ClosedConstructorPlan source_args _) codecs -> do
            (values, rest) <- decodeArguments decodeFields codecs encoded
            let value = mkPromotedDataConApp con (source_args ++ values)
            guard (typeKind value `tcEqType` kind)
            return (value, rest)
          ClosedWitnessedFields templates codecs -> do
            let field (AtGroundType field_shape) inp = do
                  (value, rest) <- Trans.lift (decodeFields field_shape inp)
                  return (const (Just value), rest)
                field (AtWitnessIndex open_shape@(ClosedOpenShape template _ _ _)) inp = State.StateT $ \known -> do
                  (index, build, rest) <- decodeOpen known open_shape (lookupVarEnv known template) inp
                  return ((build, rest), extendVarEnv known template index)
            ((builders, rest), known) <- State.runStateT (decodeArguments field codecs encoded) emptyVarEnv
            indices <- traverse (lookupVarEnv known) templates
            values <- traverse ($ known) builders
            value <- packConstructor kind kinds con indices values
            return (value, rest)

    decodeOpen known open_shape@(ClosedOpenShape _ result_tc _ alternatives) expected input = do
      (ClosedOpenAlternative con result_index fields, payload) <-
        stripTaggedAlt (\(ClosedOpenAlternative ctor _ _) -> Just (closedConstructorTag ctor)) alternatives input
      expected_child <- case (expected, result_index) of
        (Nothing, _) -> return Nothing
        (Just index, ClosedFixedIndex fixed) -> do
          guard (index `tcEqType` mkTyConTy (promoteDataCon fixed))
          return Nothing
        (Just index, ClosedSuccessor successor) -> do
          (tc, [child]) <- splitTyConApp_maybe index
          guard (tc == promoteDataCon successor)
          return (Just child)
      (children, values, rest) <- decodeOpenFields known open_shape expected_child fields payload
      index <- case (result_index, children) of
        (ClosedFixedIndex fixed, []) -> return (mkTyConTy (promoteDataCon fixed))
        (ClosedSuccessor successor, [child]) -> return (mkTyConApp (promoteDataCon successor) [child])
        _ -> Nothing
      let build complete = do
            let actuals = mkTvSubst emptyInScopeSet complete
                args = closedOpenArgs actuals open_shape index
            packed <- traverse ($ complete) values
            packConstructor (mkTyConApp result_tc args) args con children packed
      return (index, build, rest)

    decodeOpenFields _ _ _ [] input = Just ([], [], input)
    decodeOpenFields known open_shape expected (field : fields) input = do
      (indices, value, after_field) <- case field of
        Just (AtGroundType field_shape) -> do
          (value, rest) <- decodeFields field_shape input
          return ([], const (Just value), rest)
        Just (AtWitnessIndex nested@(ClosedOpenShape template _ _ _)) -> do
          (index, build, rest) <- decodeOpen known nested (lookupVarEnv known template) input
          let checked complete = do
                wanted <- lookupVarEnv complete template
                guard (index `tcEqType` wanted)
                build complete
          return ([], checked, rest)
        Nothing -> do
          (index, build, rest) <- decodeOpen known open_shape expected input
          return ([index], build, rest)
      (other_indices, values, rest) <- decodeOpenFields known open_shape expected fields after_field
      return (indices ++ other_indices, value : values, rest)

    packConstructor kind kinds con indices values = do
      let variables = dataConUnivTyVars con ++ dataConExTyCoVars con
          arguments = kinds ++ indices
      guard (equalLength variables arguments)
      source_args <- traverse (`lookup` zip variables arguments) (dataConUserTyVars con)
      (ClosedConstructorPlan _ _, fields) <-
        either (const Nothing) Just (closedConstructorPlan (Just source_args) kind kinds con)
      guard (closedConstructorArgumentsMatch fields values)
      let promoted = mkPromotedDataConApp con (source_args ++ values)
      guard (typeKind promoted `tcEqType` kind)
      return promoted

    selectConstructor [constructor@(ClosedConstructor Nothing _ _)] input =
      Just (constructor, input)
    selectConstructor alternatives input =
      stripTaggedAlt (\(ClosedConstructor tag _ _) -> tag) alternatives input

    stripTaggedAlt tag_of alts input = listToMaybe
      [(alt, rest) | alt <- alts, Just tag <- [tag_of alt], Just rest <- [stripPrefix tag input]]

    decodeArguments _ [] input = return ([], input)
    decodeArguments decode (field : fields) input = do
      (value, rest) <- decode field input
      (values, residual) <- decodeArguments decode fields rest
      return (value : values, residual)

    decodeToken scalar is_list input = do
      [(token, _)] <- pure (reads @String input)
      rest <- stripPrefix (show token) input
      value <- decodeScalar scalar is_list token
      return (value, rest)

    decodeScalar scalar is_list = case scalar of
      ClosedNatural -> decodeLiteral scalar is_list (Just . mkNumLitTy . toInteger @Natural)
      ClosedChar -> decodeLiteral scalar is_list (Just . mkCharLitTy)
      ClosedBool -> decodeLiteral scalar is_list (Just . promoteBool)
      ClosedInt -> decodeLiteral scalar is_list (Just . closedIntTy)
      ClosedWord -> decodeLiteral scalar is_list (closedWordTy platform)
      ClosedInteger -> decodeLiteral scalar is_list (closedIntegerTy platform)
      ClosedDouble -> decodeLiteral scalar is_list (Just . closedDoubleTy)
      ClosedFloat -> decodeLiteral scalar is_list (Just . closedFloatTy)

    promoteBool b = mkTyConTy (if b then promotedTrueDataCon else promotedFalseDataCon)

    decodeLiteral :: (Read a, Show a) => ClosedCallScalar -> Bool -> (a -> Maybe Type)
                  -> String -> Maybe Type
    decodeLiteral scalar is_list promote
      | is_list = decodeCanonical (fmap (mkPromotedListTy (closedScalarKind scalar)) . traverse promote)
      | otherwise = decodeCanonical promote

    decodeCanonical :: (Read a, Show a) => (a -> Maybe Type) -> String -> Maybe Type
    decodeCanonical promote input = do
      value <- readMaybe input
      guard (show value == input)
      promote value

{- Note [Closed results with an existential witness]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A constructor can bind erased indices shared by several fields. Read its
fields in source order. Use each existential binder as the key for its
recovered index and check later uses at that index.

Preflight checks the recursive schema of each indexed field. A base
constructor fixes its index to a nullary promoted constructor. A recursive
constructor refines its index to an injective promoted application of its
case-bound predecessor and carries one recursive field at that predecessor.
Other fields use the ground codec. Non-recursive indexed fields must be
proper subterms of the surrounding type so that codec planning terminates.

Each indexed field uses a polymorphic Core worker that abstracts its
structural index and keeps other case-bound indices in scope. Each recursive
case checks its nominal equality against the planned index pattern. The host
decoder recovers each index on first use, verifies subsequent uses at that
assignment, and supplies the indices to 'packConstructor' in declaration order.
-}

{- Note [Recovering constructor-local indices in closed calls]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Plan against the checked ground result type. A GADT constructor binds erased
indices with nominal equalities in its 'EqSpec'. Match only saturated,
nominally injective constructors along the 'EqSpec' path. Never invert a type
family or recover an existential without such a path.

At rendering time, 'dataConRepInstPat' supplies local binders. Project the
nominal equality down the same path, check its endpoints, and reverse it to
cast each field from its local index to the planned codec type. Lift through
the field at 'Nominal' before downgrading the field coercion to
'Representational'. A checked promoted operand already carries its erased
source arguments, so operand decoding checks the index equations directly.
-}

{- Note [Constructor visibility in closed calls]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Use 'DataKinds' constructor identities in both directions. An interface can
contain constructors hidden from the client. To inspect an unknown result,
require and record non-SOURCE imports for every constructor that the renderer
may inspect, and record the parent datatype in 'scs_evaluated_uses'. For
a known operand, require and record only the selected constructors.

Plan the result as a finite graph of instantiated datatypes. Exact repeats
form 'ClosedRef' edges implemented by mutually recursive Core bindings. Any
distinct instantiation of the same datatype on the active path must be a
proper subterm or strictly decrease one ground index.
-}

{- Note [Closed literal type evaluation]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
When an application in a type has no certified open equation (see Eisenberg
and Stolarek, "Promoting Functions to Type Families in Haskell", Haskell
Symposium 2014) and all operands are closed, GHC compiles an ordinary Core
application at the checked function type and evaluates it in the configured
target interpreter.

Use the built-in 'Show' instance for scalar types and 'returnIO' to construct
an @IO String@ for 'evalStringInterruptible'. Resolve 'IO', 'returnIO', and 'Show' by their
defining modules so local rebinding cannot alter the wire format. Scalar lists
use 'showList' from the scalar dictionary, preserving the @String@ fast path.
Compound lists, 'Maybe', 'Either', pairs, and user algebraic datatypes share a
single constructor-tagged S-expression codec over 'ClosedData' and 'ClosedRef'.

For an overloaded producer, specialize the occurrence with the splice solver
with defaulting disabled and local dictionary references rejected. Record
evaluated global names in 'scs_evaluated_uses' before simplification and
record loaded linkables through 'recordThNeededRuntimeDeps' (see Note [Object
File Dependencies] in "GHC.HsToCore.Usage").
-}

{- Note [No time limit for closed calls]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A closed call in a type runs in the interpreter until it returns, as a
Template Haskell splice does. GHC sets no time limit. A time limit makes the
result depend on the machine load: a call that returns in 5 seconds on an
idle machine can take more than 10 seconds when many modules compile in
parallel. A failed evaluation of an imported source function keeps the
family application, and the solver then reduces it with the equations of the
family. For a large call, this reduction uses much more memory than the
interpreter.

GHC Proposal #378 does not require that a call in a type terminates. A call
that does not terminate makes the compilation run until the user interrupts
it, as a splice that does not terminate does.

When a call is still running after 'slowClosedCallSeconds' seconds,
'withSlowClosedCallNotice' prints a notice through the logger. The notice is
not a diagnostic, because a warning flag and -Werror would make the result of
a compilation depend on the machine load again. The flag -v0 removes the
notice. Under --make, GHC prints the messages of a module after the messages
of the modules before it, so the notice can come late.

An evaluation that raises a synchronous exception, for example in a call of a
partial function, fails, and the caller can use its fallback. An asynchronous
exception (an interrupt, heap exhaustion, or a killed thread) stops the
compilation: 'evalStringInterruptible' throws it again. So the fallback never
runs after an interrupt. A failure of the external interpreter process also
stops the compilation, as it does for a splice.
-}

-- | The run time of a closed call after which GHC prints a notice.
-- See Note [No time limit for closed calls].
slowClosedCallSeconds :: Int
slowClosedCallSeconds = 10

-- | Run a closed call in a type. Print a notice when the call is still running
-- after 'slowClosedCallSeconds' seconds.
-- See Note [No time limit for closed calls].
withSlowClosedCallNotice :: Logger -> SrcSpan -> Name -> IO a -> IO a
withSlowClosedCallNotice logger loc name run =
  bracket (forkIO notice) killThread (const run)
  where
    notice = do
      threadDelay (slowClosedCallSeconds * 1000000)
      when (logVerbAtLeast logger 1) $ putMsg logger $
        hang (ppr loc <> colon <+> text "GHC is still evaluating the call of"
                <+> quotes (ppr name) <+> text "in a type after"
                <+> int slowClosedCallSeconds <+> text "seconds.")
           4 (text "The evaluation has no time limit."
              <+> text "Interrupt GHC to stop a call that does not terminate.")

-- | Check the outer call before entering a nested operand.
tcPreflightClosedCall :: Name -> TcM ()
tcPreflightClosedCall name = do
  hsc_env <- getTopEnv
  _ <- checkClosedTypeEvalStage hsc_env name
  return ()

-- | True for an imported function whose body its defining module does not
-- export, or an imported dictionary function whose method workers include a
-- withheld body.
-- See Note [Exporting function bodies] in GHC.Tc.Gen.SourceTable.
withheldImportedBody :: Module -> ModIface -> Name -> TcM Bool
withheldImportedBody this_mod iface0 name0 = go emptyNameSet (Just iface0) name0
  where
    iface_withholds_any full_iface = any is_withheld_decl (mi_decls full_iface)
    is_withheld_decl (_, IfaceId { ifIdDetails = dets }) = case dets of
      IfWithheldBodyId          -> True
      IfUninterpTableId _ True  -> True
      _                         -> False
    is_withheld_decl _ = False

    -- Load a full interface (with mi_decls) safely without forcing the
    -- stripped mi_decls field of a PIT ModIface.
    load_full_iface nm = case nameModule_maybe nm of
      Just mod
        | mod /= this_mod, not (isHoleModule mod || isInteractiveModule mod)
        , (installed, Nothing) <- getModuleInstantiation mod -> do
            hsc_env <- getTopEnv
            mb_hmi <- liftIO (lookupHugByModule mod (hsc_HUG hsc_env))
            case mb_hmi of
              Just hmi -> pure (Just (hm_iface hmi))
              Nothing  -> do
                loaded <- liftIO (findAndReadIface hsc_env (text "closed call body export check") installed mod NotBoot)
                pure $ case loaded of
                  Succeeded (full_iface, _) -> Just full_iface
                  Failed _                  -> Nothing
      _ -> pure Nothing

    go seen mb_iface name
      | name `elemNameSet` seen = pure False
      | otherwise = do
          mb_fun <- tcLookupIdMaybe name
          case mb_fun of
            Just fun
              | isWithheldBodyId fun -> pure True
              | Just table <- sourceTableId_maybe fun
              , isImportedTableWithoutEquations this_mod table -> pure True
              | isDFunId fun -> do
                  let seen' = extendNameSet seen name
                  case unfoldingTemplateOrDFun (realIdUnfolding fun) of
                    Just tmpl ->
                      let workers = [ idName v
                                    | v <- exprSomeFreeVarsList isId tmpl
                                    , isExternalName (idName v)
                                    , not (isDataConWorkId v), not (isDataConWrapId v) ]
                      in anyM (go seen' Nothing) workers
                    Nothing -> do
                      mb_teb <- maybe (pure Nothing) readCachedTypeEvalBodies mb_iface
                      case mb_teb >>= lookup (getOccName name) . iteb_dfuns of
                        Just pairs -> anyM (go seen' Nothing . snd) pairs
                        Nothing -> case mb_teb >>= lookup (getOccName name) . iteb_bodies of
                          Just body -> anyM (go seen' Nothing) (nameSetElemsStable (freeNamesIfExpr body))
                          Nothing -> do
                            mb_full <- load_full_iface name
                            case mb_full of
                              Nothing -> pure False
                              Just full_iface ->
                                case [ ops
                                     | (_, IfaceId { ifName = nm, ifIdInfo = items }) <- mi_decls full_iface
                                     , nm == name
                                     , HsUnfold _ (IfDFunUnfold _ ops) <- items ] of
                                  ops : _ ->
                                    anyM (go seen' Nothing)
                                         [ n | op <- ops, n <- nameSetElemsStable (freeNamesIfExpr op) ]
                                  [] -> pure (iface_withholds_any full_iface)
            _ -> pure False

-- | Check the execution context before loading code for a type.
checkClosedTypeEvalStage :: HscEnv -> Name -> TcM Interp
checkClosedTypeEvalStage hsc_env name = do
  tcCheckClosedCallContext name
  let reject :: String -> TcM a
      reject = failWithTc . TcRnClosedTypeEval name
  dflags <- getDynFlags
  gbl_env <- getGblEnv
  if nameIsLocalOrFrom (tcg_semantic_mod gbl_env) name
     || maybe False isInteractiveModule (nameModule_maybe name)
    then do
      boot <- tcIsHsBootOrSig
      when boot $
        reject "The defining interface is a boot file or a module signature and provides no executable definition."
    else do
      iface <- loadInterfaceForName (text "closed call in a type") name
      when (isHsBootOrSig (mi_hsc_src iface)) $
        reject "The defining interface is a boot file or a module signature and provides no executable definition."
      -- See Note [Exporting function bodies] in GHC.Tc.Gen.SourceTable
      withheld <- withheldImportedBody (tcg_semantic_mod gbl_env) iface name
      when withheld $
        reject "The defining module exports this function without its body. Export it as an item f (..) to evaluate it in a type."
      case nameModule_maybe name of
        Just m
          | let user_imps = importedByUser (Map.findWithDefault [] m (imp_mods (tcg_imports gbl_env)))
          , any imv_is_safe user_imps
          , not (isTrustedSafeImport hsc_env dflags m iface) ->
              reject "Safe import disallows executing code from an untrusted module in types."
        _ -> pure ()
  when (safeInferOn dflags) $ do
    loc <- getSrcSpanM
    let !diag_opts = initDiagOpts dflags
    recordUnsafeInfer $ singleMessage $
      mkPlainMsgEnvelope diag_opts loc
        (TcRnClosedTypeEval name "Safe Haskell disallows executing functions in types.")
  case hsc_interp hsc_env of
    Just interp -> return interp
    Nothing -> reject "Compile-time evaluation requires a GHC interpreter for the target."

isTrustedSafeImport :: HscEnv -> DynFlags -> Module -> ModIface -> Bool
isTrustedSafeImport hsc_env dflags m iface =
  let trust = getSafeMode (mi_trust iface)
      trust_own_pkg = mi_trust_pkg iface
      unit_state = hsc_units hsc_env
      home_unit = hsc_home_unit hsc_env
      safe_mod = trust `elem` [Sf_Safe, Sf_SafeInferred, Sf_Trustworthy]
      safe_pkg = case trust of
        Sf_None   -> False
        Sf_Ignore -> False
        Sf_Unsafe -> False
        _ | not (packageTrustOn dflags) -> True
        Sf_Safe | not trust_own_pkg -> True
        Sf_SafeInferred | not trust_own_pkg -> True
        _ | isHomeModule home_unit m -> True
        _ -> isUnitTrusted unit_state (moduleUnit m)
      deps_ok = not (packageTrustOn dflags)
                || all (isUnitIdTrusted unit_state) (Set.toList (dep_trusted_pkgs (mi_deps iface)))
  in safe_mod && safe_pkg && deps_ok

-- | Test the execution route without preflighting, linking, or running code.
tcHasClosedCallExecutable :: Name -> TcM Bool
tcHasClosedCallExecutable name = do
  env <- getTopEnv
  gbl_env <- getGblEnv
  dflags <- getDynFlags
  level <- getThLevel
  boot <- tcIsHsBootOrSig
  explicit <- xoptM LangExt.ExplicitLevelImports
  case (nameModule_maybe name, hsc_interp env, level) of
    (Just mod, Just interp, Comp)
      | not boot, not explicit, not (safeLanguageOn dflags) ->
          if mod == tcg_semantic_mod gbl_env
            then pure (name `elemNameEnv` tcg_local_open_defs gbl_env)
            else if isInteractiveModule mod
              then pure True
              else do
                loc <- getSrcSpanM
                liftIO $ executableDependenciesAvailable interp env loc mod
    (Nothing, Just _, Comp)
      | not boot, not explicit, not (safeLanguageOn dflags)
      , isInteractiveModule (tcg_semantic_mod gbl_env)
      , name `elemNameEnv` tcg_type_env gbl_env
      -> pure True
    _ -> pure False

-- | Check policy at the location where the call occurs.
tcCheckClosedCallContext :: Name -> TcM ()
tcCheckClosedCallContext name = do
  dflags <- getDynFlags
  let reject = failWithTc . TcRnClosedTypeEval name
  unlessXOptM LangExt.DependentTypes $
    reject "Compile-time evaluation in types requires DependentTypes."
  when (safeLanguageOn dflags) $ do
    gbl_env <- getGblEnv
    if nameIsLocalOrFrom (tcg_semantic_mod gbl_env) name
      then reject "Safe Haskell disallows executing functions in types."
      else reject "Safe Haskell disallows executing imported functions in types."
  level <- getThLevel
  case level of
    Comp -> return ()
    _    -> reject "Closed calls in types are only supported outside quotations and splices."
  whenXOptM LangExt.ExplicitLevelImports $
    reject "Closed calls in types do not yet support ExplicitLevelImports."
  boot <- tcIsHsBootOrSig
  when boot $
    reject "Closed calls in types are not supported in boot files or module signatures."

{- Note [Running imported code in types]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A closed call loads and executes target code from a compiled module or an
earlier same-module binding group. Apply the same Safe Haskell boundary as
'GHC.Tc.Gen.Annotation.tcAnnotation'; an inferred-safe module loses safe status
when it executes a closed call. Require stage 'Comp' outside quotations,
splices, boot files, and explicit level imports (GHC Proposal #509, Pickering,
Peyton Jones, and Sutherland, 2022). Certified source equations reduce in the
type family solver and never enter this path.
-}
