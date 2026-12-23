-- | Certify and publish nominal closed type-family equations (`SourceTable`)
-- from desugared and post-Simplifier Core bindings, dictionary methods, and
-- fusion-guarded list functions.
--
-- See Note [Certifying source equations from Core].
module GHC.Tc.Gen.SourceTable
  ( recordSourceUses, recordUnfoldedSourceUses, recordReadBodies, sourceTableTyCons, certifyLocalSourceTable, sourceCaseTables, uninterpEquationTables
  , clearCheckedSourceUseCache, lookupLocalSourceCaptures
  , BindingCore, bindingCore, shareBindingCore, nominalBindPrecheck, readEmbSpec
  , CaseTableScope(..), caseTablesFromCore
  , sourceMapperType, sourceMapperTable, sourceCharacterTables, sourceRetainedWitnessTables
  , publishRetainedRecordWitness, publishPlainRecordFieldSelector, certifyImportedRecordSelector
  , ordinaryRecordSelectorMultiplicity
  , checkLocalRetainedWitnessExports, isMonomorphicRetainedWitness
  , finalCoreMapperOwner, finalCoreMappers, finalCoreRuleConflict, finalCoreRuleConflictM, verifyFinalCoreMapper, failedFinalListTables, finalCoreSourceFamilies
  , isFinalCoreIdentity, indexedProjectionSource, isFinalCoreReverseWrapper
  , sourcePairBuilderField, sourceRuleOwners, sourceTableOccurrence, tcLookupSourceTableId
  , sameTemplateType, sourceTableCoreTemplate
  , desugarLocalDefsForRuleCheck, initDsTcNoPmCheck, unverifiedLocalRuleOwners, unverifiedLocalRuleOwnersAtTc
  , hasUnverifiedSourceMethodRule, hasUnverifiedSourceMethodRuleAt, coreRuleTrustedOrVerified
  , withholdSourceBodies, withheldBodyUses, coreFamilyReductions, sourceEquationOwnerOcc, isImportedTableWithoutEquations
  , sourceTableCallees, sourceTableDependencies, sourceTableTypeUses, sourceTableFamilyUse
  , sourceTableCompanions, isMaybeResultCompanion, isWitnessCompanion, witnessCompanion_maybe, maybeResultSourceSccs
  , sourceTableFamilyAppUse, sourceTableReferenceUse, sourceCaseKindUse, sourceCaseVisibleArity
  , isSourceConstructorCase, sourceTableOwner, monomorphicEnumCaseArity, groundFirstHead
  , sourceLocalBooleanCases, isFinalStructuralSource, isStructuralSourceTable
  , isNominalStructuralSource, isSimpleNominalTable, isLargeElimTable, isLargeElimResultKind
  , pruneDeadNonRecLets, hasPendingTypedSplice, hasExprHole, toKindMatchableArrows, rebuildSourceFamilyWith, tidySourceAxBranch
  , visibleSourceMethodRules, unloadedSourceRuleHeads, recordCommittedHomeRules, hasSourceMethodRule, hasSourceMethodRuleAt
  , unfoldingTemplateOrDFun, readCachedTypeEvalBodies
  , sourceEquationDatatypes, publicCaseType, ordinaryImport, isReflexiveNominalProof
  , splitRequiredForeach, sourceTableKind
  , sourceBinarySelector, sourceMapSelector, lookupSourceUnaryMethod, lookupSourceBinaryMethod, lookupSourceContainerMethod
  , SourceMethodPlan(..), lookupSourceClassMethod, lookupSourceDFunTree
  , dictionarySlotsMulti
  , lookupSourceSubDFunTreeForSuper
  , lookupSourceGroundDFun, lookupSourceCheckedMapMethod, publishListFoldMethods, publishListFoldMethodsWith
  , keepCheckedMapWorkers, publishCheckedMapMethods, publishCheckedMapMethodsWith, addSourceMethods, certifyLocalInstanceMethods, sourceRuleOwnersAt
  , recordSourceMethodUse, recordSourceMethodPlan, recordSourceDFunUses, recordSourceLiteralUse, sourceLiteralWorkers
  , isBootModuleReady, lookupBootModuleIdMaybe, currentImportedId, canHaveImportedSourceTable, isEligibleSourceDFun, isSourceFilterGuard
  , OptionalSourceUses, optionalSourceUses, registerOptionalSourceUses
  , commitOptionalSourceUses, checkOptionalSourceUses, checkSourceMethodUses
  , withSourceProofSignature, recordSourceProofAliasUse
  , sourceProofRulesFor, takeSourceProofRulesFor
  , captureSourceMethodProof, closedSourceProofArgs, checkAndInstallSourceProofs
  , strictFieldsAcyclic, strictTableConFieldTypes
  ) where

import qualified Data.Map.Strict as M
import GHC.Prelude

import GHC.Builtin.KnownKeys (eqClassKey, patErrorIdKey)
import GHC.Builtin.KnownOccs (eqClassOpOcc, minusClassOpOcc)
import GHC.Builtin.Modules (gHC_CLASSES, gHC_INTERNAL_BASE, gHC_INTERNAL_NUM_INTEGER, gHC_TYPES, mkGhcInternalModule)
import GHC.Builtin.PrimOps (PrimOp(DataToTagLargeOp, DataToTagSmallOp))
import GHC.Builtin.WiredIn.Types
  ( nilDataCon, consDataCon, boolTy, falseDataCon, trueDataCon, charTy, intDataCon, integerTy, integerTyConName
  , justDataCon, listTyCon, manyDataConTy, matchableDataConTy, maybeTyCon, mkListTy, mkTupleTy, multiplicityTy
  , nothingDataCon, promotedTupleDataCon, tupleDataCon, tupleTyCon
  , unboxedUnitTy, unitDataConId, unmatchableDataConTy )
import GHC.Core (CoreRule(..), isAutoRule, maybeUnfoldingTemplate, ruleActivation)
import qualified GHC.Core as Core
import GHC.Core.CharCase
  (boxedCharResult, certDefault, certOwner, certResultType, certRows, certify, charCaseResultType)
import GHC.Core.Class (Class, classAllSelIds, classMethods, className, classSCSelIds, classSCTheta, classTyCon, classTyVars)
import GHC.Core.Coercion
  ( abstractNativeIndices, coercionLKind, coercionRKind, coercionRole, hasCoercionHole
  , coVarRole, coVarTypesRole, isReflCo, mkCoVarCo, mkNomReflCo, mkSymCo, mkTyConAppCo )
import GHC.Core.Coercion.Axiom
  ( ClosedTyFam(..), CoAxBranch, CoAxiomRule(UnbranchedAxiom), coAxiomBranches, coAxiomName, coAxiomRole, coAxiomRuleBranch_maybe
  , coAxBranchCoVars, coAxBranchLHS, coAxBranchRHS, coAxBranchRoles, coAxBranchSpan, coAxBranchTyVars, fromBranches )
import GHC.Core.ConLike (ConLike(..))
import GHC.Core.PatSyn (PatSyn, patSynBuilder, patSynMatcher, patSynSig)
import GHC.Core.DataCon
import GHC.Core.Dependent (hasExistentialExpr, hasNativeDepFunType, hasNativeDependentExpr, hasNativeDependentExprRhs)
import GHC.Core.Termination (logicalConstructorFnSig_maybe)
import GHC.Core.FVs (exprSomeFreeVarsList, exprsFreeVars)
import GHC.Core.FamInstEnv (FamInstEnvs, mkBranchedCoAxiom, mkCoAxBranch, reduceTyFamApp_maybe)
import GHC.Core.InstEnv
  ( ClsInst(is_tcs, is_tvs, is_tys), classInstances, instanceCantMatch, instanceDFunId
  , isIncoherent, lookupUniqueInstEnv, roughMatchTcs )
import GHC.Core.Multiplicity (scaledThing)
import GHC.Core.OpenWhnf (appliedKind, boxedFloatingLiteralType, dataConSourceTelescope, openDataConFieldTypes, openExprEqM)
import GHC.Core.Predicate
  (classMethodInstTy, classOpPredicateArgs, classOpSelectorArgs, getClassPredTys_maybe,
   isCTupleClass, isEqualityClass,
   getEqPredTys, isPredTy, isUnaryClass, mkClassPred, scopedSort)
import GHC.Core.Reduction (reductionCoercion, reductionReducedType)
import GHC.Core.RoughMap (RoughMatchTc(RM_KnownTc))
import GHC.Core.Rules (RuleEnv(..), emptyRuleBase, emptyRuleEnv, extendRuleBaseList, getRules)
import GHC.Core.Rules.Trust (bootRuleUnit, ruleReach, trustedClosedRule)
import GHC.Unit.State (UnitState)
import GHC.Core.SimpleOpt (SimpleOpts(so_eta_red), defaultSimpleOpts, simpleOptExpr)
import qualified GHC.Core.Subst as CoreSubst
import GHC.Core.Tidy (tidyCbvInfoTop)
import GHC.Core.TyCo.Compare (eqType, eqTypeIgnoringMultiplicity, eqTypes)
import GHC.Core.TyCo.FVs (tyCoVarsOfType, tyCoVarsOfTypeList, tyConsOfTypes)
import GHC.Core.TyCo.Rep (Coercion(..), MCoercion(..), TyLit(IntPrimTyLit), Type(LitTy, TyConApp, AppTy, FunTy, TyVarTy, TermVarTy, TermAppTy, DepFunTy, DepDictTy, ForAllTy, ExistsTy, CastTy, CoercionTy, ClassAppTy))
import GHC.Core.TyCon
import GHC.Core.Type
import GHC.Core.TyCo.Subst (lookupCoVar)
import GHC.Core.Unify (BindFlag(..), UnifyResultM(..), alwaysBindTv, tcMatchTy, tcMatchTys, tcUnifyTys, tcUnifyTysFG, typesAreApart)
import GHC.Core.Utils (exprIsTrivial, exprType, exprWeightExceeds, findAlt, mergeAlts, stripTicksE, stripTicksTopE)
import GHC.Data.Bag (emptyBag, isEmptyBag)
import GHC.Data.FastString (fsLit)
import GHC.Data.Graph.Directed (Node(..), SCC(..), stronglyConnCompFromEdgedVerticesUniq)
import GHC.Data.Maybe (MaybeErr(..))
import GHC.Data.OrdList (fromOL)
import GHC.Driver.Backend (backendGeneratesCode)
import GHC.Driver.Config (initSimpleOpts)
import GHC.Driver.DynFlags (DynFlags(ghcMode, homeUnitId_), isOneShot, reductionDepth, unitSettings)
import GHC.Driver.Env (hsc_HUG, hsc_NC, hsc_all_home_unit_ids, hsc_home_unit, hsc_hooks, hsc_units, hugRuleInterfacesBelow, hugRulesBelow, lookupIfaceByModuleHsc, visibleUnloadedSourceRuleHeads)
import GHC.Driver.Hooks (importedSourceTablesHook)
import GHC.Driver.Session
  ( GeneralFlag(Opt_EnableRewriteRules, Opt_Hpc, Opt_WriteIfSimplifiedCore, Opt_WriteInterface, Opt_WriteSourceEquations)
  , HasDynFlags(getDynFlags), backend, gopt, wopt_unset )
import GHC.Hs
import {-# SOURCE #-} GHC.HsToCore.Binds (dsHsWrapper, dsTopLHsBinds)
import {-# SOURCE #-} GHC.HsToCore.Expr (dsLExpr)
import GHC.HsToCore.Errors.Ppr ()
import GHC.HsToCore.Errors.Types (DsMessage)
import GHC.HsToCore.Monad (DsM, initDsTc, updPmNablas)
import GHC.HsToCore.Pmc.Utils (allPmCheckWarnings)
import GHC.HsToCore.Types (LdiNablas(NoPmc))
import GHC.Iface.Binary (getWithUserData)
import GHC.Iface.Env (lookupOrig)
import GHC.Iface.Ext.Fields (readFieldWith, typeEvalBodiesField)
import GHC.Iface.Load (findAndReadIface, loadInterfaceForName)
import GHC.Iface.RuleScope (countedRules, countsForModule, loadRuleScope)
import GHC.Iface.Syntax
  ( IfaceBindingX(IfaceNonRec), IfaceDecl(IfaceId, ifIdInfo, ifName), IfaceInfoItem(HsUnfold)
  , IfaceMaybeRhs(IfRhs), IfaceTopBndrInfo(IfGblTopBndr), IfaceTypeEvalBodies(iteb_bodies)
  , IfaceUnfolding(IfCoreUnfold) )
import GHC.IfaceToCore (tcIfaceExpr)
import qualified GHC.LanguageExtensions as LangExt
import GHC.Settings (UnitSettings(unitSettings_ghcInternalUnitId))
import GHC.Tc.Errors.Types (RetainedQuantificationError(..), TcRnMessage(..))
import GHC.Tc.Gen.SizeChange (SctGraph, SizeArg (..), SizePat (..), basicSct, callGraph, checkSctGraphs)
import GHC.Tc.Instance.Family (tcGetFamInstEnvs, tcLookupDataFamInst_maybe)
import GHC.Tc.TyCl.Build (newImplicitBinder)
import GHC.Tc.Reuse.State (recordLocalBodies)
import GHC.Tc.Types (SourceCheckState(..), SourceRuleUses(..), TcGblEnv(..), plusRuleTypes, bootExports, tcVisibleOrphanMods)
import GHC.Tc.Types.BasicTypes (IdBindingInfo(NotLetBound), TcBinder(TcIdBndr, TcIdBndr_ExpType), TcTyThing(ATcId, ATcTyCon, tct_id, tct_info))
import GHC.Tc.Types.Constraint (ExpectedSourceDFun(..))
import GHC.Tc.Types.ErrCtxt (FunAppCtxtFunArg(..), HsCtxt(..))
import GHC.Tc.Types.Evidence ((<.>), EvBind(..), EvBindsState(..), EvTerm(..), HsWrapper(..), TcEvBinds(..), collectHsWrapBinders, evBindMapBinds, mkWpEvApps, mkWpEvLams, mkWpTyApps, mkWpTyLams)
import GHC.Tc.Types.LclEnv (getLclEnvBinderStack, getLclEnvErrCtxt, getLclEnvTypeEnv)
import GHC.Tc.Types.TH (ThLevel(Comp))
import GHC.Tc.Utils.Env (tcGetInstEnvs, tcLookupGlobal, tcLookupId, tcLookupIdMaybe, tcLookupLcl_maybe)
import GHC.Tc.Utils.Instantiate (freshenTyVarBndrs)
import GHC.Tc.Utils.Monad
  ( TcM, addErr, attemptM, checkNoErrs, failM, failWithTc, getEps, getGblEnv, getGlobalRdrEnv, getLclEnv
  , getTcEvBindsMap, getTcEvBindsState, getThLevel, getTopEnv, goptM, initIfaceLcl, initIfaceTcRn, keepAlive, liftZonkM, newSysName
  , newTcRef, newUnique, readTcRef, recordHomeRuleDependencies, setSrcSpan, setSrcSpanA, tryTcDiscardingErrs, updGblEnv, updTcRef
  , updTopFlags, xoptM )
import GHC.Tc.Utils.TcType (isMetaTyVar, isTyFamFree, tcEqType)
import GHC.Tc.Zonk.TcType (zonkId, zonkTcType, zonkTcTypes, zonkTyCoVarKind)
import GHC.Tc.Zonk.Type (withReadOnlyFinalZonk, zonkTopDecls)
import GHC.Types.Literal (Literal(LitNumber), LitNumType(LitNumInt))
import GHC.Types.Avail (availsToNameSet)
import GHC.Types.Basic (ConSourceOrder(LegacyConOrder), DoPmc(SkipPmc), GenReason(OtherExpansion), LeftOrRight(..), Origin(..), SourceTableOrigin(..), UnfoldingSource(VanillaSrc), isMarkedCbv, mkIntWithInf, pickLR)
import GHC.Types.Error (Messages, errorsFound)
import GHC.Types.Id
  ( globaliseId, idArity, idCbvMarks_maybe, idCoreRules, idInfo, idInlineActivation, idInlinePragma, idJoinArity, idMult, idName
  , idType, idUnfolding, isClassOpId_maybe, isDataConId_maybe, isDataConWorkId_maybe, isFCallId, isJoinId, isPrimOpId_maybe
  , mkLocalId, mkSysLocal, mkSysLocalM, mkVanillaGlobal, realIdUnfolding, setIdExported, setIdInfo, setIdType, setSourceMethodIds
  , sourceLiteralCons_maybe, sourceMethodAliases, sourceMethodDFunClass, sourceMethodTarget_maybe, sourceTableId_maybe
  , ordinaryRecordSelectorFields, recordSelectorTypeAtMany, splitSourceDFunTy, uninterpTableId_maybe )
import GHC.Types.Id.Info (IdDetails(CheckedClosureSourceTableId, DFunId, InstMethId, RecSelId, SourceTableId, UninterpTableId, VanillaId, WithheldBodyId, sel_sourceTable), SourceDFun(..), hasDeclaredLogicalResult, logicalResultInfo, setLogicalResultInfo, setSourceProofRuleInfo)
import GHC.Types.Id.Make (mkDictSelRhs)
import GHC.Types.InlinePragma (ActivationX(ActiveAfter, ActiveBefore), PhaseNum, isDefaultInlinePragma, isNeverActive, isOpaquePragma)
import GHC.Types.Name
  ( Name, OccName, SourceProofArg(..), SourceProofArgs, SourceProofRule, isExternalName, isFieldOcc, isVarOcc
  , isDerivedOccName, mkDataOcc, mkInstTyCoOcc, nameIsLocalOrFrom, mkSourceFstOcc, mkSourceSndOcc, mkSourceTableOcc, mkTcOcc, mkTyVarOcc, mkVarOcc, nameModule, nameModule_maybe
  , nameOccName, nameSrcSpan, nameStableString, occNameString, setOccNameSpace, sourceTableTermOcc, stableNameCmp, tidyNameOcc, tvName )
import GHC.Types.Name.Env (NameEnv, delFromNameEnv, elemNameEnv, emptyNameEnv, extendNameEnv, extendNameEnv_C, isEmptyNameEnv, lookupNameEnv, mkNameEnv, nonDetNameEnvElts, plusNameEnv, plusNameEnv_C)
import GHC.Types.Name.Reader (GlobalRdrElt, GlobalRdrEnv, gre_imp, isLocalGRE, is_decl, is_isboot, lookupGRE_Name)
import GHC.Types.Name.Set
  ( NameSet, elemNameSet, emptyNameSet, extendNameSet, extendNameSetList, filterNameSet
  , intersectNameSet, intersectsNameSet, isEmptyNameSet, minusNameSet, mkNameSet, nameSetElemsStable
  , unionNameSet, unionNameSets, unitNameSet )
import GHC.Types.SourceFile (hscSourceToIsBoot, isHsBootOrSig)
import GHC.Types.SrcLoc
import GHC.Types.Tickish (CoreTickish, GenTickish(Breakpoint, ProfNote, SourceNote))
import GHC.Types.TyThing (TyThing(..))
import GHC.Types.TypeEnv (TypeEnv, extendTypeEnvList, extendTypeEnvWithIds, lookupTypeEnv, typeEnvElts, typeEnvIds)
import GHC.Types.Unique (hasKey, minLocalUnique)
import GHC.Types.Unique.FM (plusUFM_C)
import GHC.Types.Unique.Set (addOneToUniqSet, elementOfUniqSet, emptyUniqSet, mkUniqSet, nonDetEltsUniqSet, sizeUniqSet)
import GHC.Types.Unique.Supply (UniqSupply)
import GHC.Types.Var (CoVar, ForAllTyFlag(Inferred,Invisible,Specified), Id, TerminationMode(LogicalMode), VarBndr(..), forAllTermMode, funTyShape, idDetails, isCoVar, isFUNArg, isGlobalId, isId, isNonCoVarId, mkCoVar, mkTyVar, setIdDetails, setVarType, varName, varTermMode)
import GHC.Types.Var.Env (InScopeSet, VarEnv, elemVarEnv, emptyVarEnv, extendInScopeSet, extendInScopeSetList, extendVarEnv, extendVarEnvList, lookupVarEnv, mkInScopeSet, unionInScope, uniqAway)
import GHC.Types.Var.Set (TyCoVarSet, VarSet, allVarSet, delVarSet, elemVarSet, emptyVarSet, extendVarSet, extendVarSetList, intersectVarSet, isEmptyVarSet, mkVarSet, subVarSet, unionVarSet, unionVarSets)
import GHC.Unit.External (eps_PIT, eps_PTE, eps_rule_base)
import GHC.Unit.Home (homeUnitId)
import GHC.Unit.Home.Graph (lookupHugByModule)
import GHC.Unit.Home.ModInfo (hm_details, hm_iface)
import GHC.Unit.Module (Module, getModuleInstantiation, isHoleModule, moduleUnit, toUnitId)
import GHC.Unit.Module.Deps (imp_boot_mods)
import GHC.Unit.Module.Env (lookupInstalledModuleEnv, moduleSetElts, sizeModuleEnv)
import GHC.Unit.Module.ModDetails (md_rules)
import GHC.Unit.Module.ModIface (ModIface, mi_boot, mi_decls, mi_ext_fields, mi_hash_fn, mi_hsc_src, mi_sc_extra_decls, mi_semantic_module, mi_simplified_core)
import GHC.Unit.Types (GenWithIsBoot(..), IsBootInterface(IsBoot, NotBoot), ghcInternalUnitId, isInteractiveModule, moduleName, moduleUnitId)
import GHC.Utils.Misc (equalLength, lengthAtLeast, lengthIs)
import GHC.Utils.Monad (allM, anyM)
import GHC.Utils.Outputable (ppr, text)
import GHC.Utils.Panic (panic, pprPanic)

import Control.Applicative ((<|>))
import Control.Monad (filterM, foldM, forM, forM_, guard, unless, when, zipWithM, zipWithM_)
import Control.Monad.IO.Class (liftIO)
import Data.Char (isUpper)
import Data.Data (Data, cast, gmapQ)
import Data.Functor.Const (Const(..))
import Data.Functor.Identity (Identity(..))
import Data.Foldable (asum)
import Data.List (elemIndex, find, findIndex, isPrefixOf, nubBy, partition, sortBy, stripPrefix, transpose, unsnoc)
import Data.List.NonEmpty (NonEmpty(..))
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, listToMaybe, mapMaybe, maybeToList)
import Data.Semigroup ((<>))

{- Note [Certifying source equations from Core]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A term-level function `f` promoted into a dependent type (GHC Proposal #378,
§4.6 and §4.11; GHC Proposal #509) reduces on open type arguments via a private
nominal closed type family `T:f` attached to `f`'s `IdDetails` (`SourceTableId`).
Following Eisenberg and Stolarek (Haskell Symposium 2014) and Weirich et al.
(ICFP 2017; ICFP 2019), `compileCoreEquations` compiles desugared Core decision
trees (Maranget, ML 2008) into `[CoAxBranch]` equations over unmatchable (`%U`,
GHC Proposal #242; Kiss et al., ICFP 2019) function arrows:
  1. Exhaustive lazy `Case (Var v)` splits (expanding `DEFAULT` branches over
     finite ADTs and refuting uninhabited types via `case v of {}` or `absurd`)
     produce nominal constructor patterns without forcing unused arguments.
  2. Non-variable Boolean guard cases (`filter`, `dropWhile`, `span`, and
     checked structural predicates) lift to a private `#guard:` companion
     closed family (Danvy and Nielsen, PPDP 2001 / BRICS RS-01-23) so open
     predicate calls stay stuck until a concrete `Bool` constructor appears.
  3. Under `-O` / `Opt_EnableRewriteRules`, `FinalCoreSourceTable` entries are
     re-compiled after the Core Simplifier (`verifyFinalCoreMapper` and
     `checkedFinalCaseTable`) and retained only when post-Simplifier Core yields
     alpha-identical `CoAxBranch` equations (`matchesCompiledTable`) and every
     active `RULES` pragma preserves call-by-need definedness in the presence of
     `seq` (Gill, Launchbury, and Peyton Jones, FPCA 1993; Johann and
     Voigtländer, Fundam. Inform. 2006; Schmidt-Schauß et al., LMCS 2015).
     Closed calls in types have their own rule check.
     See Note [Rewrite rules and closed calls] in GHC.Tc.Gen.ClosedEval.
     A table that a type already uses is never removed silently. See
     Note [Withdrawing source tables after the Simplifier] in
     GHC.Driver.Main.Passes.
-}

{- Note [Cold ghc-internal interface lookups]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
During a cold build of `ghc-internal`, early modules compile before
`GHC.Internal.Base` and `GHC.Internal.Bignum.Integer` write their `.hi` files.
`isBootModuleReady` verifies that a non-boot `ModIface` is already loaded in
`lookupIfaceByModuleHsc` before `lookupBootModuleIdMaybe` queries `lookupOrig`.
-}

sourceTableOccurrence :: TcGblEnv -> Id -> Maybe Id
sourceTableOccurrence env actual
  | nameModule_maybe name == Just (tcg_semantic_mod env) =
      case lookupTypeEnv (tcg_type_env env) name of
        Just (AnId fun) | fun == actual -> Just fun
        _ -> Nothing
  | otherwise = Just actual
  where
    name = varName actual

tcLookupSourceTableId :: Id -> TcM (Maybe Id)
tcLookupSourceTableId = tcLookupSourceTableIdAt Nothing

isBootModuleReady :: Module -> TcM Bool
isBootModuleReady mod = do
  dflags <- getDynFlags
  env <- getGblEnv
  let in_ghc_internal = homeUnitId_ dflags == ghcInternalUnitId ||
                        homeUnitId_ dflags == unitSettings_ghcInternalUnitId (unitSettings dflags)
  if not in_ghc_internal || tcg_semantic_mod env == mod then pure True else do
    hsc_env <- getTopEnv
    mb_iface <- liftIO (lookupIfaceByModuleHsc hsc_env mod)
    pure (maybe False ((== NotBoot) . mi_boot) mb_iface)

lookupBootModuleIdMaybe :: Module -> OccName -> TcM (Maybe Id)
lookupBootModuleIdMaybe mod occ = do
  ready <- isBootModuleReady mod
  if not ready then pure Nothing else do
    certifyModuleTables mod
    lookupOrig mod occ >>= tcLookupIdMaybe

{- Note [Certifying imported callees during source-table construction]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A module with -XDependentTypes can define a function whose body calls an
imported function `g` from a module `M` that publishes no source tables
(for example, `(++)` from `GHC.Internal.Base`). If no type in the defining
module calls `g`, GHC has not certified `M` yet when `sourceTableTyCons`,
`sourceCaseTables`, or `GHC.Tc.Gen.SourceClosure` inspects the body. The
desugared expression then carries `g` as a `VanillaId`, without its table.

`lookupCallee` in `sourceTableTyCons`, `sourceCaseTables`, and the closure
entry points therefore refresh imported callees through `currentImportedId`,
which certifies `M` (when `isBootModuleReady`) and reads the updated `Id`
from the external package state. Returning the updated `Id` ensures that
`calleeClean` sees `FinalCoreSourceTable` on trusted boot-library callees
when rewrite rules are enabled. Modules that withhold bodies are skipped by
`certifyImportedModule`, so withheld bodies remain opaque.
-}

-- | Whether an imported Id already carries a certified source table or
-- checked instance-method aliases.
hasImportedSourceCert :: Id -> Bool
hasImportedSourceCert v = isJust (sourceTableId_maybe v) || not (null (sourceMethodAliases v))

-- | Whether a dictionary function can acquire checked method aliases from
-- 'publishListFoldMethodsWith' or 'publishCheckedMapMethodsWith'.
isEligibleSourceDFun :: Id -> Bool
isEligibleSourceDFun dfun
  | DFunId{} <- idDetails dfun
  , Just (tvs, [], cls, pred_args) <- splitSourceDFunTy (varType dfun) =
      any (eligible_method cls tvs pred_args) (classMethods cls)
  | otherwise = False
  where
    list_ty = mkTyConTy listTyCon
    eligible_method cls tvs pred_args sel
      | sourceMapSelector sel = True
      | null tvs, [dom] <- pred_args, dom `eqType` list_ty, listFoldSelector cls sel = True
      | null tvs, all (\t -> noFreeVarsOfType t && isTyFamFree t) pred_args
      , isJust (sourceBinarySelector sel) =
          any (isJust . ordinaryDataType) pred_args
      | otherwise = False

-- | Whether an imported function or dictionary function has a type shape that
-- on-demand certification ('GHC.Tc.Gen.ImportedTable.certifyImportedModule')
-- can certify. Used to avoid loading and certifying modules for unrelated
-- functions such as constrained operations, equality combinators, or I/O.
canHaveImportedSourceTable :: Id -> Bool
canHaveImportedSourceTable v
  | isJust (isDataConId_maybe v)
  || isJust (isPrimOpId_maybe v)
  || isJust (isClassOpId_maybe v)
  || isFCallId v
  || v `hasKey` patErrorIdKey = False
  | DFunId{} <- idDetails v = isEligibleSourceDFun v
  | otherwise =
      let (ty, _) = recordSelectorTypeAtMany v
      in isJust (constructorCaseType ty)
      || isJust (monomorphicEnumCaseKinds ty)
      || isJust (monomorphicGuardedListCaseType ty)
      || isJust (monomorphicRetainedWitnessType ty)
      || isJust (partialConstructorCaseType ty)
      || isJust (pairCaseType ty)
      || isJust (pairBuilderType ty)
      || isJust (listFoldType ty)
      || isJust (listZipWithType ty)
      || isJust (listReverseWrapperType ty)
      || isIdentitySourceType ty
      || isJust (compositionSourceType ty)
      || isJust (indexedProjectionType ty)
      || isJust (charCaseResultType ty)

-- | The current Id of an imported function or DFun without source-table
-- metadata. The caller can hold the Id from before GHC certified the tables
-- of its module.
-- See Note [Source tables of imported functions] in GHC.Tc.Gen.ImportedTable
-- and Note [Certifying imported callees during source-table construction].
currentImportedId :: TcGblEnv -> Id -> TcM Id
currentImportedId env actual
  | not (hasImportedSourceCert actual)
  , canHaveImportedSourceTable actual
  , Just mod <- nameModule_maybe (idName actual), mod /= tcg_semantic_mod env
  , not (isInteractiveModule mod) = do
      ready <- isBootModuleReady mod
      if not ready then pure actual else do
        certifyModuleTables mod
        fromMaybe actual <$> lookupImportedOwner (idName actual)
  | otherwise = pure actual

-- | Look up an imported function or DFun. Prefer the Id with the table or
-- method aliases that GHC certified for it: the home package table keeps the
-- Id of a module of a home unit without that metadata.
-- See Note [Source tables of imported functions] in GHC.Tc.Gen.ImportedTable.
lookupImportedOwner :: Name -> TcM (Maybe Id)
lookupImportedOwner name = do
  eps <- getEps
  case lookupTypeEnv (eps_PTE eps) name of
    Just (AnId v) | hasImportedSourceCert v -> pure (Just v)
    _ -> tcLookupIdMaybe name

-- | Certify the source tables of a module of another unit that publishes no
-- tables, so that a lookup of one of its functions sees its table.
-- See Note [Source tables of imported functions] in GHC.Tc.Gen.ImportedTable.
certifyModuleTables :: Module -> TcM ()
certifyModuleTables mod = do
  hsc_env <- getTopEnv
  forM_ (importedSourceTablesHook (hsc_hooks hsc_env)) $ \certify -> liftIO (certify hsc_env mod)

recordSourceTableUse :: TcGblEnv -> Name -> TcM ()
recordSourceTableUse env name =
    updTcRef (tcg_source_check env) (\s -> s { scs_table_uses = extendNameSet (scs_table_uses s) name })

-- | Record imported functions whose bodies this module read, so that it depends
-- on the bodies. See Note [Functions whose bodies GHC reads].
recordReadBodies :: [Name] -> TcM ()
recordReadBodies names = do
    env <- getGblEnv
    let (local, imported) = partition (nameIsLocalOrFrom (tcg_semantic_mod env)) names
    liftIO (recordLocalBodies (tcg_reuse env) local)
    unless (null imported) $
      updTcRef (tcg_source_check env) (\s -> s { scs_read_bodies = extendNameSetList (scs_read_bodies s) imported })

recordSourceTableUses :: TcGblEnv -> [Name] -> TcM ()
recordSourceTableUses env names =
    updTcRef (tcg_source_check env) (\s -> s { scs_table_uses = extendNameSetList (scs_table_uses s) names })

freshSysTyVar :: String -> Kind -> TcM TyVar
freshSysTyVar occ kind = flip mkTyVar kind <$> newSysName (mkTyVarOcc occ)

coreTypeArgs :: [Core.CoreExpr] -> Maybe [Type]
coreTypeArgs = traverse (\case Core.Type ty -> Just ty; _ -> Nothing)

{- Note [Functions whose bodies GHC reads]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A module that reads the body of an imported function depends on it. Two sets hold
the functions that evaluation in types used: 'scs_table_uses' and
'scs_evaluated_uses'. Some code reads a body for another reason:

* 'rewriteCertifiedDictCalls' copies the body of an instance method into the
  equations of the function that calls the method.
* The check of a user rule evaluates both sides of the rule and follows the
  functions that they reach ('mkRuleDefinitionProvider'). A proof about the head
  of the rule depends on all these bodies.
* Open evaluation can fail after it read some bodies ('readOpenIdInfo' in
  GHC.Tc.Gen.OpenTypeEval). GHC then keeps the call, or runs compiled code. With
  other bodies, the evaluation could succeed.
* The check that the final Core of an indexed function agrees with its desugared
  rows can reduce tables ('sameAfterTables' in GHC.Tc.Gen.SourceClosure). The
  module publishes a table only if the two agree.

This code records the function in 'scs_read_bodies' with 'recordReadBodies'.

The type checker can discard an attempt and restore the old state. It keeps the
names of the functions whose bodies the attempt read ('restoreSourceCheck' in
GHC.Tc.Utils.Monad).
-}

{- Note [Constructors with an equality specification in tables]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A GADT constructor can fix an index of its result type:

  data Tm (s :: Sort) where
    TVar :: Nat -> Tm STy

The worker of TVar has a universal type variable `s`, the equality
specification `s ~ STy`, and a proof argument. The promoted constructor
takes the user type variables of TVar (here none), not the universal
ones. For `mkVar y = TVar y` at the type `Nat -> Tm STy`, desugared Core
applies the wrapper, and the Simplifier can change it to the worker:

  mkVar = \y -> $WTVar y
  mkVar = \y -> TVar @STy @~<STy>_N y

Both give the equation `T:mkVar y = 'TVar y`. 'conAppFields' accepts such
an application at the expected type only when:

  1. The constructor has no context, no retained field, no post-field
     telescope binder, no existential coercion binder, no strict field,
     uses the default source binder order, and is not a data instance
     constructor.
  2. A match of the original result type (`Tm STy`) against the expected
     type binds each user type variable to its type argument in the
     application. 'appliedKind' checks that the promoted constructor at
     those user type arguments takes the expected non-dependent field
     kinds and gives the expected result type.
  3. For the worker, the universal type arguments give the expected type,
     and each proof argument is a nominal, reflexive coercion
     ('isReflexiveNominalProof'). 'indexedConstructor' in
     GHC.Tc.Gen.SourceClosure uses the same proof test.

The proof test in item 3 is defensive. In well-typed Core, the two type
checks in items 2 and 3 already make the two kinds of each proof equal.
When the expected index differs from the index that the constructor fixes,
Core casts the constructor application to the expected type, so the
application does not have the expected type. For example
`mkAt :: Nat -> Tm (sortOfB True)` gives
`($WTVar y) |> Sub (Tm (Sym D:T:sortOfB[1]))`.

'RhsCon' then holds the user type arguments, and the equation applies the
promoted constructor to them.

The wrapper is not a callee that needs its own table. Thus the callee list
in 'sourceTableTyCons' leaves out the wrapper as well as the worker.
-}

-- | A proof argument that is a nominal, reflexive coercion after the given
-- substitution.
-- See Note [Constructors with an equality specification in tables].
isReflexiveNominalProof :: (Type -> Type) -> Core.CoreExpr -> Bool
isReflexiveNominalProof specialize (Core.Coercion co) =
    coercionRole co == Nominal && specialize (coercionLKind co) `eqType` specialize (coercionRKind co)
isReflexiveNominalProof _ _ = False

-- | A constructor that a table can use through its source signature. It has
-- no class context, no retained field, no unpacked field, and only type
-- variables as existentials. It is not a type-data constructor, and its type is not a
-- data family instance. It can have an equality specification.
-- See Note [Constructors with an equality specification in tables] and
-- Note [Large eliminations over indexed constructors].
indexedSourceDataCon :: DataCon -> Bool
indexedSourceDataCon = indexedDataCon False

-- | 'indexedSourceDataCon', or a constructor with retained fields and a
-- promoted telescope. Only a large elimination matches the second kind.
-- See Note [Large eliminations over indexed constructors].
indexedEmbDataCon :: DataCon -> Bool
indexedEmbDataCon = indexedDataCon True

indexedDataCon :: Bool -> DataCon -> Bool
indexedDataCon retained dc
  | LegacyConOrder 0 <- dataConSourceOrder dc
  , (_, exs, _, theta, _, _) <- dataConFullSig dc
  = null theta && null (dataConStupidTheta dc) &&
    (null (dataConRepArgBinders dc) || (retained && dataConHasPromotedRetainedCon dc)) &&
    null (dataConTeleBndrs dc) &&
    not (any isUnpacked (dataConImplBangs dc)) &&
    all isTyVar exs && not (isTypeDataCon dc) &&
    isNothing (tyConDataFamInst_maybe (dataConTyCon dc))
  | otherwise = False

-- | Check an application of the worker or the wrapper of a constructor at the
-- expected type. Return the type arguments of the promoted constructor, and
-- each field argument with its type.
-- See Note [Constructors with an equality specification in tables].
conAppFields :: Id -> DataCon -> Type -> [Core.CoreExpr] -> Maybe ([Type], [(Type, Core.CoreExpr)])
conAppFields fun dc expected arguments
  | is_worker, user == universals = do
      let (type_args, fields) = splitAt (length universals) arguments
      args <- coreTypeArgs type_args
      guard (mkTyConApp tc args `eqType` expected && all (not . Core.isTyCoArg) fields)
      kinds <- openDataConFieldTypes dc args
      guard (lengthIs fields (length kinds))
      pure (args, zip kinds fields)
  | otherwise = do
      let (_, exs, specs, _, _, _) = dataConFullSig dc
          variables = universals ++ exs
      guard (not (null specs) && indexedSourceDataCon dc && not (any isBanged (dataConImplBangs dc)))
      (user_args, fields) <- if is_worker
        then do
          let (type_args, rest) = splitAt (length variables) arguments
              (proofs, fields) = splitAt (length specs) rest
          tys <- coreTypeArgs type_args
          guard (lengthIs tys (length variables) && lengthIs proofs (length specs) &&
                 mkTyConApp tc (take (length universals) tys) `eqType` expected &&
                 all (isReflexiveNominalProof id) proofs)
          pure (map (substTyWith variables tys . mkTyVarTy) user, fields)
        else do
          let (type_args, fields) = splitAt (length user) arguments
          (, fields) <$> coreTypeArgs type_args
      match <- tcMatchTy (dataConOrigResTy dc) expected
      let kinds = map (substTyWith user user_args . scaledThing) (dataConOrigArgTys dc)
      rest_kind <- appliedKind (tyConKind (promoteDataCon dc)) (promotedDataConMatchabilityArgs dc ++ user_args)
      (promoted_kinds, promoted_res) <- peelAnonKinds (length kinds) rest_kind
      guard (maybe False (eqTypes user_args) (traverse (lookupTyVar match) user) &&
             all (not . Core.isTyCoArg) fields &&
             lengthIs fields (length kinds) && all (isLiftedTypeKind . typeKind) kinds &&
             eqTypes promoted_kinds kinds && promoted_res `eqType` expected)
      pure (user_args, zip kinds fields)
  where
    tc = dataConTyCon dc
    universals = dataConUnivTyVars dc
    user = dataConUserTyVars dc
    is_worker = isJust (isDataConWorkId_maybe fun)
    peelAnonKinds 0 ty = Just ([], ty)
    peelAnonKinds n ty = do
      (FTF_T_T, _, _, dom, rest) <- splitFunTy_maybe ty
      (more, res) <- peelAnonKinds (n - 1) rest
      pure (dom : more, res)

{- Note [Caching verified source table uses]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Each mention of a source family in a type ('tcTyVar'), each solver reduction
('sourceTableFamilyAppUse'), and each retained argument call in 'GHC.Tc.Gen.App'
calls 'sourceTableFamilyUseAt' or 'tcLookupSourceTableIdAt'. For a function
with many transitive callees, walking 'sourceTableDependencies' and checking
every callee in 'changedSourceUse' allocates several megabytes on every call.

When a lookup succeeds outside an interactive module and its transitive callees
do not contain the @GHC.Internal.Base.(++)@ final-Core mapper (whose recording
depends on 'enclosingSpineStrictAppendProof'), its side effects on
'scs_table_uses', 'sourceRuleTypes', and 'tcg_keep' are idempotent under a
fixed set of loaded external interfaces ('eps_PIT'), local rewrite rules
('tcg_rules'), and local installed source tables. 'scs_checked_source_uses'
and 'scs_checked_family_uses' memoize positive results by
@(sizeModuleEnv (eps_PIT eps), length (tcg_rules env))@ and @(name, first)@.
'installSourceTables' clears both caches via 'clearCheckedSourceUseCache'
whenever it updates local source tables, and 'withSourceProofSignature'
restores both caches when it rolls back 'scs_rule_uses'.
-}

-- | Clear per-module caches of verified source-table uses after local tables change.
-- See Note [Caching verified source table uses].
clearCheckedSourceUseCache :: TcGblEnv -> TcM ()
clearCheckedSourceUseCache env =
    updTcRef (tcg_source_check env) $ \s ->
      s { scs_checked_source_uses = ((0, 0), emptyNameEnv)
        , scs_checked_family_uses = ((0, 0), emptyNameEnv) }

-- | True for the @GHC.Internal.Base.(++)@ final-Core mapper, whose use
-- recording depends on whether the call sits inside a spine-strict append proof.
-- See Note [Spine-strict accumulator proofs over list append].
isSpineStrictAppendMapper :: Id -> Bool
isSpineStrictAppendMapper v =
    finalCoreMapperOwner v
    && nameModule_maybe (idName v) == Just gHC_INTERNAL_BASE
    && nameOccName (idName v) == mkVarOcc "++"

tcLookupSourceTableIdAt :: Maybe Name -> Id -> TcM (Maybe Id)
tcLookupSourceTableIdAt first actual0 = fmap fst <$> tcLookupSourceTableIdAt' first actual0

tcLookupSourceTableIdAt' :: Maybe Name -> Id -> TcM (Maybe (Id, Bool))
tcLookupSourceTableIdAt' first actual0 = do
    env <- getGblEnv
    loaded <- sizeModuleEnv . eps_PIT <$> getEps
    sc <- readTcRef (tcg_source_check env)
    let gen = (loaded, length (tcg_rules env))
        can_cache = not (isInteractiveModule (tcg_mod env))
        cached
          | can_cache
          , let (cgen, cmap) = scs_checked_source_uses sc
          , cgen == gen
          , Just (mb_any, by_first) <- lookupNameEnv cmap (idName actual0)
          = case first of
              Nothing -> mb_any
              Just fn -> lookupNameEnv by_first fn
          | otherwise = Nothing
    case cached of
      Just fun -> pure (Just (fun, True))
      Nothing  -> do
        actual <- currentImportedId env actual0
        case sourceTableOccurrence env actual of
          Just fun | Just table <- sourceTableId_maybe fun -> do
            dependencies <- sourceTableDependencies table
            case dependencies of
              Nothing -> pure Nothing
              Just callees -> do
                build_use <- if finalCoreMapperOwner fun && isFinalSourceListTable table
                  then fmap (\b -> [(b, Nothing)]) <$> lookupBootModuleIdMaybe gHC_INTERNAL_BASE (mkVarOcc "build")
                  else pure Nothing
                let is_early_closure = maybe False (isJust . stripPrefix "D:early:" . occNameString . nameOccName . coAxiomName)
                                             (closedFamilyTyConCoAxiom_maybe table)
                    direct_aliases = case idDetails fun of
                      CheckedClosureSourceTableId _ _ hs | not is_early_closure ->
                        mkNameSet (filter (not . isPatSynHelperOcc . nameOccName) hs)
                      _ -> emptyNameSet
                    callee_first v
                      | idName v `elemNameSet` direct_aliases
                      , varType v `eqType` varType fun = first
                      | otherwise = Nothing
                    cacheable = can_cache && not (any isSpineStrictAppendMapper (fun : callees))
                recordSourceUses ((fun, first) : [(v, callee_first v) | v <- callees] ++ fromMaybe [] build_use)
                forM_ (fun : callees) $ \owner ->
                  when (nameModule_maybe (idName owner) == Just (tcg_semantic_mod env)) (keepAlive (idName owner))
                recordSourceTableUse env (tyConName table)
                when cacheable $ do
                  loaded' <- sizeModuleEnv . eps_PIT <$> getEps
                  let gen' = (loaded', length (tcg_rules env))
                      insert_entry m =
                        let (mb_any, by_first) = fromMaybe (Nothing, emptyNameEnv) (lookupNameEnv m (idName actual0))
                            entry' = case first of
                              Nothing -> (Just fun, by_first)
                              Just fn -> (mb_any, extendNameEnv by_first fn fun)
                        in extendNameEnv m (idName actual0) entry'
                  updTcRef (tcg_source_check env) $ \s ->
                    let (old_gen, old_map) = scs_checked_source_uses s
                        base = if old_gen == gen' then old_map else emptyNameEnv
                        !new_map = insert_entry base
                    in s { scs_checked_source_uses = (gen', new_map) }
                pure (Just (fun, cacheable))
          _ -> pure Nothing

sourceTableOwner :: TyCon -> TcM (Maybe Id)
sourceTableOwner table
  | Just occ <- sourceEquationOwnerOcc (nameOccName (tyConName table))
  , Just mod <- nameModule_maybe (tyConName table) = do
      name <- lookupOrig mod occ
      env <- getGblEnv
      owner <- if mod == tcg_semantic_mod env
        then pure $ case lookupTypeEnv (tcg_type_env env) name of { Just (AnId fun) -> Just fun; _ -> Nothing }
        else if isInteractiveModule mod
        then tcLookupIdMaybe name
        else do
          absent <- importedSourceOwnerAbsent table
          if absent then pure Nothing else lookupImportedOwner name
      pure $ do
        fun <- owner
        actual <- sourceTableId_maybe fun
        guard (not (finalCoreMapperOwner fun && isJust (indexedProjectionType (varType fun))) ||
               isJust (indexedProjectionSource fun))
        if isWitnessCompanion table
          then guard (isNominalSourceOwner fun && isWitnessCompanionFor actual table)
          else guard (tyConName actual == tyConName table ||
                      ((finalCoreMapperOwner fun || isNominalSourceOwner fun) && isFilterGuardFor actual table &&
                       maybe False (any ((== tyConName table) . tyConName)) (sourceTableCallees actual)) ||
                      (isNominalSourceOwner fun && isMaybeResultCompanionFor actual table &&
                       maybe False (any ((== tyConName table) . tyConName)) (sourceTableCallees actual)) ||
                      (isNominalStructuralSource fun && booleanSelector actual == Just table))
        pure fun
  | otherwise = pure Nothing
  where
    isNominalSourceOwner v = case idDetails v of
      SourceTableId _ _ NominalSourceTable -> True
      CheckedClosureSourceTableId {}       -> True
      _                                    -> False

sourceEquationOwnerOcc :: OccName -> Maybe OccName
sourceEquationOwnerOcc occ = do
    term <- sourceTableTermOcc occ
    let spelling = occNameString term
    pure (maybe term mkVarOcc (stripPrefix "#guard:" spelling <|> stripPrefix "#maybe-result:" spelling <|>
                               stripPrefix "#witness:" spelling))

importedSourceOwnerAbsent :: TyCon -> TcM Bool
importedSourceOwnerAbsent table = do
    env <- getGblEnv
    case (sourceEquationOwnerOcc (nameOccName (tyConName table)), nameModule_maybe (tyConName table)) of
      (Just occ, Just mod)
        | mod /= tcg_semantic_mod env, not (isInteractiveModule mod) -> do
            iface <- loadInterfaceForName (text "source table owner") (tyConName table)
            pure (isNothing (mi_hash_fn iface occ))
      _ -> pure False

sourceFamilyTyCons :: [Type] -> [TyCon]
sourceFamilyTyCons tys =
    case [tc | tc <- nonDetEltsUniqSet (tyConsOfTypes tys), isJust (sourceTableTermOcc (nameOccName (tyConName tc)))] of
      []   -> []
      [tc] -> [tc]
      tcs  -> sortBy (\a b -> stableNameCmp (tyConName a) (tyConName b)) tcs

sourceTableCallees :: TyCon -> Maybe [TyCon]
sourceTableCallees table = case famTyConFlav_maybe table of
    Just (ClosedTypeFamilyTyCon (CTF Nothing)) -> Just []
    Just (ClosedTypeFamilyTyCon (CTF (Just axiom))) ->
      Just [tc | tc <- sourceFamilyTyCons (map coAxBranchRHS (fromBranches (coAxiomBranches axiom)))
               , tyConName tc /= tyConName table]
    _ -> Nothing

{- Note [Exporting function bodies]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Eisenberg's thesis (Dependent Types in Haskell, 2016), section 4.4.6
"Import and export lists", gives this rule:

  "If a user includes pred in an import/export list, only the name pred and
  its type are involved. On the other hand, writing pred(..) (with a literal
  (..) in the source code) in the import/export list also includes pred's
  implementation. This echoes the current syntax of using, say, Bool to
  export only the Bool symbol while Bool(..) exports Bool with all of its
  constructors."

The thesis motivates the rule as follows: "it is conceivable that the author
of pred wishes to keep the precise implementation of pred private—after all,
it might change in future versions of the module." Proposals #378 and #281
do not mention this syntax.

GHC implements the rule as follows.

* Syntax. The parser accepts `f (..)` for a variable `f` in an import or
  export list only under -XDependentTypes. Other modules get the usual
  error (GHC-18208).

* The body of a function is its source table `T:f`.
  See Note [Certifying source equations from Core].

* The defining module decides. In a module with -XDependentTypes and an
  explicit export list, `withheldBodies` in GHC.Tc.Gen.Export finds the
  local functions that the list exports only as a plain `f`. An item
  `f (..)`, or `module M` for the current module M, exports the body. A
  module without an export list exports all bodies.
  `withholdSourceBodies` then gives the table of each such function an empty
  equation list in the interface. It runs in `mkIface_`, after all
  certification, so the defining module itself still reduces `f`.

* The table keeps its name, kind and owner. So `f n` in a type of the
  defining module and `f n` in a type of an importer are the same type
  `T:f n`. In the importer, this type does not reduce: it is equal only to
  itself, as #378 requires for a call that is not certified. An importer
  never runs the owner of an imported table without equations; see
  `tcClosedCaseExecutableOwner` in GHC.Tc.Gen.HsType.

* The axiom `D:T:f` stays in the interface. An exposed unfolding can cast by
  it. The typechecker reduces a closed family only through the equations of
  its TyCon, so the axiom does not give the body back to an importer.

* Import lists and re-exports accept `f (..)`, but they cannot remove a body
  that the defining module publishes. All importers share one interface for
  the defining module, and the solver reduces `T:f` wherever it occurs, also
  in the types of other imported functions. This differs from the import
  side of the thesis rule. For constructors the same holds: an import list
  controls names, not reduction.

* The import side of the thesis rule is a warning instead. In a module with
  -XDependentTypes, -Wmissing-body-imports reports an import item `f`
  without `(..)` when a type of the module uses the body of `f`: the
  desugared coercions reduce a call of `f` by its equations
  (`coreFamilyReductions`), or a closed call runs `f`
  (`scs_evaluated_uses`). Only a call that the module writes counts. The
  renamer records the imported functions that types call
  (`scs_type_heads`), so a reduction of `f` inside the reduction of another
  function does not count. `missingBodyImports` in GHC.Driver.Main.Passes
  reports each name once, at the import item. An import without a list,
  or with `hiding`, imports all bodies. -Werror=missing-body-imports gives
  the thesis rule. -ddump-minimal-imports prints `f (..)` for each
  imported function that a type calls.

* A function that the module does not export keeps its table. A table that
  the module publishes can call it. Agda's `private` also only controls
  names. Record selectors, class methods and instance methods have no item
  that can carry `(..)`, so this rule does not apply to them.

* A published table can call a function whose body is withheld: a local
  function that the export list exports only as `g`, or an imported
  function whose defining module withholds its body. An importer cannot
  reduce the published body past this call. In a module with an export
  list, `mkIface_` reports each such call with -Wexported-body-uses-withheld
  (`withheldBodyUses` finds them), at the definition that makes the call: an
  `f (..)` body, the table of an unexported function, or the table of an
  instance method. The check runs on the final type environment, where
  `withholdSourceBodies` runs, because GHC publishes some tables, such as
  the tables of instance methods, only after the simplifier. The warning follows the reading of the thesis that
  `f (..)` "also includes pred's implementation", with the functions that
  the implementation calls. Idris 2 rejects such a definition ("public
  export definitions cannot use private or export names");
  -Werror=exported-body-uses-withheld gives that rule. A module without
  -XDependentTypes withholds no body, so the warning does not apply to it.

* A module without -XDependentTypes cannot write `f (..)`, and it writes no
  source tables into its interface, unless -fwrite-source-equations is
  given. The gate is Opt_WriteSourceEquations, which makeDynFlagsConsistent
  sets for a module with -XDependentTypes. The gate covers the tables of
  `sourceTableTyCons` and `sourceCaseTables`, the map-selector aliases of
  `installSourceMethods` in GHC.Tc.Module, and the method tables that the
  driver publishes after the simplifier (`finalizeSimplifiedSourceTables`).
  This follows the Opt-In Principle of #378: "Users who do not opt into
  dependent types will not be affected by them." So a change to a function
  body of such a module at -O0 does not change its ABI hash, and its
  importers do not recompile. A module with -XDependentTypes builds the
  tables and instance-method tables of such functions itself; see
  Note [Source tables of imported functions] in GHC.Tc.Gen.ImportedTable.

* A function without a source table can still reduce in a type: a closed
  call runs its compiled code (GHC.Tc.Gen.ClosedEval), and an open call can
  read its unfolding (GHC.Tc.Gen.OpenTypeEval). Both reveal the body. So
  `withholdSourceBodies` gives such a function `WithheldBodyId` in the
  interface. An importer keeps a call of it opaque (`dispatch_term_head` in
  GHC.Tc.Gen.HsType), and `checkClosedTypeEvalStage` refuses to run its code,
  also inside a larger closed call. A function with a withheld table gets
  the same refusal.
-}

-- | Give an empty equation list to the source table of each function in
-- the set. The table keeps its name, binders, kind and owner. A function
-- in the set without a source table gets 'WithheldBodyId'.
-- See Note [Exporting function bodies].
withholdSourceBodies :: NameSet -> TypeEnv -> TypeEnv
withholdSourceBodies withheld type_env
  | isEmptyNameSet withheld = type_env
  | otherwise = extendTypeEnvList type_env $
      [ATyCon (without_equations t) | t <- tables] ++
      [ AnId (clear_logical_result $ case idDetails v of
                UninterpTableId nm tbl False -> setIdDetails v (UninterpTableId nm tbl True)
                VanillaId                    -> setIdDetails v WithheldBodyId
                _                            -> v)
      | AnId v <- typeEnvElts type_env
      , idName v `elemNameSet` withheld
      , case idDetails v of
          VanillaId                 -> True
          UninterpTableId _ _ False -> True
          _                         -> logicalResultInfo (idInfo v) ]
  where
    clear_logical_result v
      -- GHC checks a logical declaration before optimisation. The
      -- certificate states finiteness and does not expose a source equation.
      | hasDeclaredLogicalResult (idInfo v) = v
      | logicalResultInfo (idInfo v) = setIdInfo v (setLogicalResultInfo (idInfo v) False)
      | otherwise                    = v
    (has_maybe_continuation, requested_rev) = foldl' collect (False, []) (typeEnvElts type_env)
    collect (found, pending) (ATyCon tc) =
      let !present = found || isMaybeResultCompanion tc in (present, pending)
    collect (found, pending) (AnId v)
      | idName v `elemNameSet` withheld, function_table v
      , Just table <- sourceTableId_maybe v <|> uninterpTableId_maybe v = (found, table : pending)
    collect acc _ = acc
    requested = reverse requested_rev
    requested_names = mkNameSet (map tyConName requested)
    -- A requested member reaches its whole SCC through its tied equations.
    tables = requested ++ mapMaybe witnessCompanion_maybe requested ++
      [ table | has_maybe_continuation, not (null requested)
              , group <- maybeResultSourceSccs requested
              , any ((`elemNameSet` requested_names) . tyConName) group
              , table <- group, not (tyConName table `elemNameSet` requested_names) ]
    function_table v = case idDetails v of
      SourceTableId {}                      -> True
      CheckedClosureSourceTableId {}        -> True
      UninterpTableId {}                    -> True
      RecSelId { sel_sourceTable = Just _ } -> True
      _                                     -> False
    without_equations t =
      mkFamilyTyCon (tyConName t) (tyConKind t) (tyConBinders t) 0 (tyConResKind t)
        (tyConFamilyResVar_maybe t) (ClosedTypeFamilyTyCon (CTF Nothing)) Nothing
        (tyConInjectivityInfo t)

-- | The calls of published tables to functions whose bodies are withheld.
-- Each element is the owner of a published table and the table of a
-- function that it calls: a local function in the set, which the export list
-- exports only by name, or an imported function whose defining module
-- withholds its body. Importers cannot reduce the published body past such a
-- call. See Note [Exporting function bodies].
withheldBodyUses :: Module -> NameSet -> TypeEnv -> [(Name, TyCon)]
withheldBodyUses this_mod withheld type_env =
    [ (idName v, c) | (v, t) <- sortBy (\a b -> stableNameCmp (idName (fst a)) (idName (fst b))) published
                    , c <- dedup (filter hidden (calls t)) ]
  where
    owners = [ (v, t) | AnId v <- typeEnvElts type_env
                      , owns_table v
                      , Just t <- [sourceTableId_maybe v] ]
    withheld_tables = mkNameSet [ tyConName t | (v, t) <- owners, idName v `elemNameSet` withheld ]
    published = [ (v, t) | (v, t) <- owners, not (idName v `elemNameSet` withheld) ]
    hidden c = tyConName c `elemNameSet` withheld_tables || isImportedTableWithoutEquations this_mod c
    dedup cs = [ c | (k, c) <- zip [0 :: Int ..] cs
                   , tyConName c `notElem` map tyConName (take k cs) ]
    owns_table v = case idDetails v of
      SourceTableId {}                      -> True
      CheckedClosureSourceTableId {}        -> True
      RecSelId { sel_sourceTable = Just _ } -> True
      _                                     -> False
    -- The source tables that the equations of a table call, also through
    -- local families that are not source tables, such as case families.
    calls t = go (unitNameSet (tyConName t)) (rhs_tycons t)
      where
        go _ [] = []
        go seen (c : cs)
          | tyConName c `elemNameSet` seen = go seen cs
          | isJust (sourceTableTermOcc (nameOccName (tyConName c))) = c : go seen' cs
          | nameIsLocalOrFrom this_mod (tyConName c) = go seen' (rhs_tycons c ++ cs)
          | otherwise = go seen' cs
          where seen' = extendNameSet seen (tyConName c)
    rhs_tycons c = case closedFamilyTyConCoAxiom_maybe c of
      Just ax -> sortBy (\a b -> stableNameCmp (tyConName a) (tyConName b)) $
                 nonDetEltsUniqSet (tyConsOfTypes (map coAxBranchRHS (fromBranches (coAxiomBranches ax))))
      Nothing -> []

-- | The families that the coercions of a Core program reduce by their
-- axioms, each with the type that one such reduction rewrites, for
-- -Wmissing-body-imports. See Note [Exporting function bodies].
coreFamilyReductions :: Core.CoreProgram -> [(TyCon, Type)]
coreFamilyReductions binds = concatMap expr (Core.rhssOfBinds binds)
  where
    expr e = case e of
      Core.App f a -> expr f ++ expr a
      Core.Lam _ b -> expr b
      Core.Let bnd b -> concatMap expr (Core.rhssOfBind bnd) ++ expr b
      Core.Case s _ _ alts -> expr s ++ concat [ expr rhs | Core.Alt _ _ rhs <- alts ]
      Core.Cast b co -> expr b ++ coercion co
      Core.Tick _ b -> expr b
      Core.Coercion co -> coercion co
      _ -> []
    coercion co = case co of
      AxiomCo rule cos
        | Just (tc, _, _) <- coAxiomRuleBranch_maybe rule -> (tc, coercionLKind co) : concatMap coercion cos
        | otherwise -> concatMap coercion cos
      TyConAppCo _ _ cos -> concatMap coercion cos
      AppCo a b -> coercion a ++ coercion b
      TermAppCo _ c -> coercion c
      DepFunCo _ _ _ m c -> mcoercion m ++ coercion c
      ForAllCo { fco_ma = ma, fco_kind = h, fco_body = b } -> coercion ma ++ mcoercion h ++ coercion b
      FunCo _ _ _ ma w a b -> coercion ma ++ coercion w ++ coercion a ++ coercion b
      GRefl _ _ m -> mcoercion m
      SymCo c -> coercion c
      TransCo a b -> coercion a ++ coercion b
      SelCo _ c -> coercion c
      LRCo _ c -> coercion c
      InstCo a b -> coercion a ++ coercion b
      KindCo c -> coercion c
      SubCo c -> coercion c
      _ -> []
    mcoercion MRefl = []
    mcoercion (MCo c) = coercion c

-- | True for an imported source table without equations. An importer never
-- runs the owner of such a table. See Note [Exporting function bodies].
isImportedTableWithoutEquations :: Module -> TyCon -> Bool
isImportedTableWithoutEquations this_mod table
  | Just (ClosedTypeFamilyTyCon (CTF Nothing)) <- famTyConFlav_maybe table
  = isJust (sourceTableTermOcc (nameOccName (tyConName table)))
    && not (nameIsLocalOrFrom this_mod (tyConName table))
  | otherwise = False

sourceTableDependencies :: TyCon -> TcM (Maybe [Id])
sourceTableDependencies root = do
    env <- getGblEnv
    let lookup_helper h
          | nameModule_maybe h == Just (tcg_semantic_mod env) =
              case lookupTypeEnv (tcg_type_env env) h of
                Just (AnId v) -> pure (Just v)
                _ -> pure $ find (\i -> idName i == h)
                              [ bndr | b <- tcg_binds env
                                     , bndr <- collectHsBindBinders CollNoDictBinders (unLoc b) ]
          | otherwise = tryTcDiscardingErrs (pure Nothing) (tcLookupIdMaybe h)
    owner <- sourceTableOwner root
    case idDetails <$> owner of
      Just (CheckedClosureSourceTableId _ _ helpers)
        | not (null helpers) -> do
            ids <- traverse lookup_helper helpers
            maybe (pure Nothing) (\checked -> walk lookup_helper (unitNameSet (tyConName root)) (reverse checked) [root]) (sequence ids)
        | otherwise -> pure Nothing
      _ -> walk lookup_helper (unitNameSet (tyConName root)) [] [root]
  where
    walk _ _ owners [] = pure (Just (nubBy (\a b -> idName a == idName b) (reverse owners)))
    walk lookup_helper seen owners (table : rest)
      | Just referenced <- sourceTableCallees table = do
          let wanted = [tc | tc <- referenced, not (tyConName tc `elemNameSet` seen)]
          found <- traverse sourceTableOwner wanted
          case sequence found of
            Nothing -> pure Nothing
            Just callees -> do
              let separate called fun = not (maybe False (ownsCompanion called) (sourceTableId_maybe fun))
                  ownsCompanion called root = isFilterGuardFor root called || isMaybeResultCompanionFor root called ||
                                              isWitnessCompanionFor root called
                  new_owners = [fun | (called, fun) <- zip wanted callees, separate called fun]
                  closure_hs = [h | fun <- new_owners, CheckedClosureSourceTableId _ _ hs <- [idDetails fun], h <- hs]
              mb_chs <- traverse lookup_helper closure_hs
              case sequence mb_chs of
                Nothing -> pure Nothing
                Just chs -> walk lookup_helper (extendNameSetList seen (map tyConName wanted))
                                 (reverse chs ++ reverse new_owners ++ owners) (wanted ++ rest)
      | otherwise = pure Nothing

sourceTableTypeUses :: Type -> TcM ()
sourceTableTypeUses ty
  | TyConApp tc args <- coreFullView ty = do
      when (isJust (sourceTableTermOcc (nameOccName (tyConName tc)))) (record_or_use tc (Just args))
      mapM_ sourceTableTypeUses args
  | otherwise = mapM_ (\tc -> record_or_use tc Nothing) (sourceFamilyTyCons [ty])

sourceTableReferenceUse :: TyCon -> TcM ()
sourceTableReferenceUse table = record_or_use table Nothing

record_or_use :: TyCon -> Maybe [Type] -> TcM ()
record_or_use table args
  | isTcTyCon table = pure ()
  | otherwise = do
      lcl <- getLclEnvTypeEnv <$> getLclEnv
      case lookupNameEnv lcl (tyConName table) of
        Just (ATcTyCon _) -> pure ()
        _ -> do
          owner <- sourceTableOwner table
          case owner of
            Just fun | finalCoreMapperOwner fun -> getGblEnv >>= (`recordSourceTableUse` tyConName table)
            _ -> maybe (sourceTableFamilyUse table) (sourceTableFamilyAppUse table) args

{- Note [Source family evidence uses]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Unsaturated references to a source family record only its interface identity.
When the solver reduces a saturated family application, `sourceTableFamilyAppUse`
checks the owner and transitive callees, specializing rule-conflict checks to a
generative first kind argument (`groundFirstHead`) when available.
-}

sourceTableFamilyUse :: TyCon -> TcM ()
sourceTableFamilyUse table = sourceTableFamilyUseAt table Nothing

-- | Record the use of a source family application that the solver reduces.
-- See Note [Source uses in discarded solver runs].
sourceTableFamilyAppUse :: TyCon -> [Type] -> TcM ()
sourceTableFamilyAppUse table args = do
    discarded <- discardedSourceUses
    unless discarded (sourceTableFamilyAppUse' table args)

{- Note [Source uses in discarded solver runs]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
When the solver reduces a source family application or a source literal
method, it records the use in 'tcg_source_check' ('sourceTableFamilyAppUse',
'recordSourceLiteralUse'). The recorded uses feed the usages and fingerprints
of the module interface and the rule checks of the module.

The pattern-match checker runs the solver for its oracle through
'initTcDsForSolver' in GHC.HsToCore.Monad. That function starts a new 'initTc'
with a new 'tcg_source_check', and drops the whole 'TcGblEnv' when the run
ends. Thus nothing reads the uses that these runs record, and the oracle
produces no evidence that reaches Core. 'initTcDsForSolver' sets
'scs_discarded', and the two functions return at once. The recording repeated
the dependency walk and the rule checks for each speculative rewrite: on a
test module with many proof matches it took 7% of the compiler allocation.

The recorded uses, fingerprints and diagnostics of the module do not change,
because the dropped state was never read. A recording error in such a run made
'initTcDsForSolver' panic; that panic can no longer occur.
-}

sourceTableFamilyAppUse' :: TyCon -> [Type] -> TcM ()
sourceTableFamilyAppUse' table args
  | not (args `lengthAtLeast` tyConArity table)
  , isJust (sourceTableTermOcc (nameOccName (tyConName table))) =
      getGblEnv >>= (`recordSourceTableUse` tyConName table)
  | isNothing (indexedSourceTableVisibleArity table)
  , Just visible <- sourceCaseVisibleArity table <|>
                    (length (dropWhile isInvisibleTyConBinder (tyConBinders table)) <$ sourcePairBuilderField table)
  , lengthIs args (tyConArity table) = do
      kinds <- liftZonkM (zonkTcTypes (take (tyConArity table - visible) args))
      sourceTableFamilyUseAt table (groundFirstHead kinds)
  | otherwise = sourceTableFamilyUse table

sourceCaseKindUse :: TyCon -> [Kind] -> TcM ()
sourceCaseKindUse table kinds
  | isNothing (indexedSourceTableVisibleArity table)
  , Just visible <- sourceCaseVisibleArity table
  , lengthIs kinds (tyConArity table - visible) = sourceTableFamilyUseAt table (groundFirstHead kinds)
  | otherwise = sourceTableFamilyUse table

groundFirstHead :: [Type] -> Maybe Name
groundFirstHead args@(first : _)
  | all noFreeVarsOfType args, all isTyFamFree args
  , Just (tc, _) <- tcSplitTyConApp_maybe first, isGenerativeTyCon tc Nominal = Just (tyConName tc)
groundFirstHead _ = Nothing

sourceTableFamilyUseAt :: TyCon -> Maybe Name -> TcM ()
sourceTableFamilyUseAt table first
  | isTcTyCon table || isNothing (sourceTableTermOcc (nameOccName (tyConName table))) = pure ()
  | Just (ClosedTypeFamilyTyCon CTF_Abstract) <- famTyConFlav_maybe table = pure ()
  | otherwise = do
      lcl <- getLclEnvTypeEnv <$> getLclEnv
      case lookupNameEnv lcl (tyConName table) of
        Just (ATcTyCon _) -> pure ()
        _ -> do
          env <- getGblEnv
          loaded <- sizeModuleEnv . eps_PIT <$> getEps
          sc <- readTcRef (tcg_source_check env)
          let gen = (loaded, length (tcg_rules env))
              can_cache = not (isInteractiveModule (tcg_mod env))
              already_checked
                | can_cache
                , let (cgen, cmap) = scs_checked_family_uses sc
                , cgen == gen
                , Just (has_any, by_first) <- lookupNameEnv cmap (tyConName table)
                = case first of
                    Nothing -> has_any
                    Just fn -> fn `elemNameSet` by_first
                | otherwise = False
          unless already_checked $ do
            owner <- sourceTableOwner table
            checked <- maybe (pure Nothing) (tcLookupSourceTableIdAt' first) owner
            case checked of
              Just (_, True) -> when can_cache $ do
                loaded' <- sizeModuleEnv . eps_PIT <$> getEps
                let gen' = (loaded', length (tcg_rules env))
                    insert_entry m =
                      let (has_any, by_first) = fromMaybe (False, emptyNameSet) (lookupNameEnv m (tyConName table))
                          entry' = case first of
                            Nothing -> (True, by_first)
                            Just fn -> (has_any, extendNameSet by_first fn)
                      in extendNameEnv m (tyConName table) entry'
                updTcRef (tcg_source_check env) $ \s ->
                  let (old_gen, old_map) = scs_checked_family_uses s
                      base = if old_gen == gen' then old_map else emptyNameEnv
                      !new_map = insert_entry base
                  in s { scs_checked_family_uses = (gen', new_map) }
              Just (_, False) -> pure ()
              Nothing -> do
                absent <- importedSourceOwnerAbsent table
                let local_synth = nameModule_maybe (tyConName table) == Just (tcg_semantic_mod env)
                case sourceTableCallees table of
                  Just [] | absent, not (isSourceFilterGuard table || isMaybeResultCompanion table || isWitnessCompanion table) ->
                    recordSourceTableUse env (tyConName table)
                  Just callees
                    | absent || local_synth
                    , Just _ <- stripPrefix "T:$depfun$" (occNameString (nameOccName (tyConName table))) -> do
                        mapM_ (`sourceTableFamilyUseAt` Nothing) callees
                        recordSourceTableUse env (tyConName table)
                  _ | local_synth, not (isMaybeResultCompanion table || isWitnessCompanion table)
                    , isJust (closedFamilyTyConCoAxiom_maybe table) ->
                        recordSourceTableUse env (tyConName table)
                  _ -> failWithTc (TcRnRetainedQuantificationError
                                   (RetainedUncheckedSourceCall (maybe (tyConName table) idName owner)))

visibleSourceMethodRules :: TcGblEnv -> TcM RuleEnv
visibleSourceMethodRules env = do
    hsc <- getTopEnv
    scope <- loadRuleScope env
    eps <- getEps
    let mod = tcg_mod env
        loaded = sizeModuleEnv (eps_PIT eps)
    cached <- scs_visible_rules <$> readTcRef (tcg_source_check env)
    case cached of
      Just (n, rules) | n == loaded, not (isInteractiveModule mod) -> pure rules
      _ -> do
        let visible = tcVisibleOrphanMods env
            from_import rules m = do
              info <- lookupHugByModule m (hsc_HUG hsc)
              case info of
                Nothing -> pure rules
                Just hmi -> do
                  below <- hugRulesBelow hsc (moduleUnitId m) (GWIB (moduleName m) NotBoot)
                  pure (extendRuleBaseList (plusUFM_C (++) rules below) (md_rules (hm_details hmi)))
        home_rules <- liftIO $ if isInteractiveModule mod
          then foldM from_import emptyRuleBase (moduleSetElts visible)
          else hugRulesBelow hsc (homeUnitId (hsc_home_unit hsc)) (GWIB (moduleName mod) (hscSourceToIsBoot (tcg_src env)))
        let result = emptyRuleEnv { re_home_rules = home_rules, re_eps_rules = countedRules scope (eps_rule_base eps), re_visible_orphs = visible }
        unless (isInteractiveModule mod) $
          updTcRef (tcg_source_check env) (\s -> s { scs_visible_rules = Just (loaded, result) })
        pure result

-- | Read and memoize the optional @ghc.type-eval-bodies.v1@ interface field
-- per semantic module in 'SourceCheckState'.
readCachedTypeEvalBodies :: ModIface -> TcM (Maybe IfaceTypeEvalBodies)
readCachedTypeEvalBodies iface = do
    env <- getGblEnv
    let mod = mi_semantic_module iface
    cached <- M.lookup mod . scs_type_eval_bodies <$> readTcRef (tcg_source_check env)
    case cached of
      Just mb_teb -> pure mb_teb
      Nothing -> do
        hsc_env <- getTopEnv
        mb_teb <- liftIO $ readFieldWith typeEvalBodiesField
                             (getWithUserData (hsc_NC hsc_env)) (mi_ext_fields iface)
        updTcRef (tcg_source_check env) $ \s ->
          s { scs_type_eval_bodies = M.insert mod mb_teb (scs_type_eval_bodies s) }
        pure mb_teb

-- | See Note [Caching unloaded rule heads].
unloadedSourceRuleHeads :: TcGblEnv -> TcM NameSet
unloadedSourceRuleHeads env = do
    hsc <- getTopEnv
    scope <- loadRuleScope env
    loaded <- sizeModuleEnv . eps_PIT <$> getEps
    cached <- scs_unloaded_heads <$> readTcRef (tcg_source_check env)
    case cached of
      -- Valid by the invariant in Note [Caching unloaded rule heads]
      Just (n, heads) | n == loaded, not (isInteractiveModule (tcg_mod env)) -> pure heads
      _ -> do
        heads <- liftIO $ visibleUnloadedSourceRuleHeads hsc (countsForModule scope) False (tcg_mod env) (tcg_src env)
                                                         (tcVisibleOrphanMods env)
        updTcRef (tcg_source_check env) (\s -> s { scs_unloaded_heads = Just (loaded, heads) })
        pure heads

{- Note [Caching unloaded rule heads]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
'unloadedSourceRuleHeads' decodes the rule-head field of every loaded
external interface and of every home interface below the module. The
recording of each source table use calls it, and the solver records uses
again each time it rewrites a source family application. On a test module
with many proof matches, the repeated decoding took 22% of the compile time.

The result depends only on the set of interfaces and on the module, see
Note [Rules that count for a module] in GHC.Iface.RuleScope. The cache in
'scs_unloaded_heads' relies on this invariant:

* While one module is type checked, the home interfaces below it do not
  change.
* The external package table only grows; GHC never removes or replaces a
  loaded interface.

Thus the number of loaded external interfaces identifies the set, and the
cached result is valid while that number is the same. In GHCi the home
package table changes between inputs, so an interactive module does not use
the cache.
-}

hasSourceMethodRule :: RuleEnv -> Id -> Bool
hasSourceMethodRule rules = hasSourceMethodRuleAt rules Nothing

hasSourceMethodRuleAt :: RuleEnv -> Maybe Name -> Id -> Bool
hasSourceMethodRuleAt rules first = hasSourceMethodRuleAtArgs rules first []

hasSourceMethodRuleAtArgs :: RuleEnv -> Maybe Name -> SourceProofArgs -> Id -> Bool
hasSourceMethodRuleAtArgs rules first checked fun = any user_rule (getRules rules (globaliseId fun))
  where
    user_rule BuiltinRule{} = False
    user_rule Rule{ru_rough = Just other : _, ru_args = Core.Type ty : _}
      | Just actual <- first, actual /= other
      , Just (tc, _) <- tcSplitTyConApp_maybe ty
      , tyConName tc == other, isGenerativeTyCon tc Nominal = False
    user_rule Rule{ru_args = args}
      | not (null checked)
      , dictionary : values <- filter (not . Core.isTypeArg) args
      , not (Core.isTyCoArg dictionary), isPredTy (exprType dictionary), not (any Core.isTyCoArg values)
      , sourceProofArgsApart checked (closedSourceProofArgs (map Just values)) = False
    user_rule rule = not (isAutoRule rule || isNeverActive (ruleActivation rule))

closedSourceProofArgs :: [Maybe Core.CoreExpr] -> SourceProofArgs
closedSourceProofArgs args =
    case map (maybe SourceProofUnknown (constructorArg view)) args of
      shapes | all (== SourceProofUnknown) shapes -> []
             | otherwise -> shapes
  where
    view e | (Core.Var fun, as) <- Core.collectArgs e, Just con <- isDataConWorkId_maybe fun
           , let fields = dropWhile Core.isTypeArg as, not (any Core.isTyCoArg fields) = Just (con, fields)
           | otherwise = Nothing

constructorArg :: (e -> Maybe (DataCon, [e])) -> e -> SourceProofArg Name
constructorArg view = go
  where
    go expr
      | Just (con, fields) <- view expr, let tc = dataConTyCon con
      , isVanillaDataCon con, isVanillaAlgTyCon tc, isBoxedDataTyCon tc
      , isNothing (dataConWrapId_maybe con), lengthIs fields (dataConSourceArity con)
      = SourceProofCon (dataConName con) (map go fields)
      | otherwise = SourceProofUnknown

sourceProofArgsApart :: SourceProofArgs -> SourceProofArgs -> Bool
sourceProofArgsApart checked rule = lengthIs rule (length checked) && or (zipWith apart checked rule)
  where
    apart (SourceProofCon a as) (SourceProofCon b bs)
      | a /= b = True
      | lengthIs bs (length as) = or (zipWith apart as bs)
    apart _ _ = False

localSourceRuleApart :: Name -> SourceProofArgs -> LRuleDecl GhcTc -> Bool
localSourceRuleApart owner checked (L _ HsRule{rd_lhs = lhs})
  | not (null checked), (HsVar _ (L _ v), args) <- applications True (unLoc lhs) [], idName v == owner
  = sourceProofArgsApart checked (map (constructorArg view) args)
  | otherwise = False
  where
    view expr | (XExpr (ConLikeTc (RealDataCon con)), fs) <- applications False expr [] = Just (con, fs)
              | otherwise = Nothing
    applications allow expr args = case expr of
      HsApp _ fun arg -> applications allow (unLoc fun) (unLoc arg : args)
      HsAppType _ fun _ -> applications allow (unLoc fun) args
      HsPar _ e -> applications allow (unLoc e) args
      XExpr (WrapExpr w e) | transparent allow w -> applications allow e args
      _ -> (expr, args)
    transparent _ WpHole = True
    transparent _ WpTyApp{} = True
    transparent allow WpEvApp{} = allow
    transparent allow WpLet{} = allow
    transparent allow (WpCompose a b) = transparent allow a && transparent allow b
    transparent allow (WpSubType w) = transparent allow w
    transparent _ (WpExistsPack {}) = False
    transparent _ _ = False

{- Note [Rewrite rules and final-Core tables]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A final-Core table (a FinalCoreSourceTable, for example the table of Prelude
map or (++)) gives the equations of a function in a type. With
-fenable-rewrite-rules, the simplifier can rewrite a call of the function in a
term. If a rule changes the value of the call, the type and the run-time value
disagree. So 'finalCoreRuleConflict' refuses the equations when a rule that
GHC does not trust can change a call of the owner.

GHC trusts the same rules as for a closed call ('trustedClosedRule', Note
[Rewrite rules and closed calls] in GHC.Tc.Gen.ClosedEval): built-in rules,
rules that GHC makes, rules that are never active, and the rules of the GHC
boot libraries. For example, base has the rules "map" and "map/coerce" for
map, and "++" and "++/literal" for (++). These rules are trusted, so a proof
over map or (++) also compiles with rewrite rules on. Without this trust,
-O1 refused every proof over these functions.

Why this is sound. The equations in a type give the value of a call. A rule
breaks the agreement only if it gives a different value for the same
arguments. The boot libraries state their rules as equations of their own
functions, for example `map f xs = build (\c n -> foldr (mapFB c f) n xs)`.
GHC applies these rules to all optimised code, so a boot rule that changed
a value would be a bug in GHC for every program, not only for Dependent
Haskell. The closed path relies on the same fact.

With `seq`, these equations hold only up to divergence: foldr/build fusion
can make a call diverge or raise an exception where the unfused call gives
a value (Johann and Voigtländer, "Free theorems in the presence of seq",
POPL 2004). For example, with produce c n = seq n (c True n),

  foldr (\_ _ -> True) (error "empty seed") (map not (build produce))

gives True at -O0, but at -O2 the "map" rule fuses it and the call raises
"empty seed" (docs/dependent-haskell/examples/open-evaluation/MapFusionDemand.hs).
So a trusted rule can make a call diverge (or raise) where its equations
give a value. It never makes a call return a different value. A divergent
call gives no value, so it cannot contradict a type. The guarantees of
Dependent Haskell hold up to divergence, as the guarantees of Haskell do:
"Dependent Haskell, on the other hand, does not care about totality"
(Eisenberg, Dependent Types in Haskell: Theory and Practice, 2016, Section
3.3.3).

The importer-side tables of a module without tables trust the same rules
('bootRuleUnit'), so that the two paths agree. A user rule has no such
guarantee, so GHC keeps refusing it.

A rule that GHC does not trust can change a call of the owner if it is a rule
for the owner, or for a function that the call reaches ('finalCoreReach').
The call reaches the functions in the exposed unfoldings, because the
simplifier can inline these unfoldings and then apply a rule to a call in
them. The call also reaches the functions in the right-hand side of an
active rule for a function that it reaches, because the simplifier can apply
the rule and then apply another rule to the result. For example, the boot
rule "map" rewrites map to build, so a user rule for build can change a call
of map. 'finalCoreRuleConflict' refuses an owner from a boot library when
another function in this set has such a rule. A rule for the owner itself
must have one of the shapes below. The unfoldings and the rules of a boot
library are in its interface, so this set is complete.
For another owner, GHC keeps the earlier, stricter test: the unfolding of a
function of the current module is not known when GHC checks a type. A rule of
the current module for the owner, and a rule head that a loaded interface
records without its rule ('unloadedSourceRuleHeads'), are never trusted.

A user rule for the owner is accepted only in the shapes that keep the lazy
list equations ('checkedMapperRules'): the identity traversal
`map (\x -> x) xs = xs`, the cons traversal, and the composition
`map f (map g xs) = map (\x -> f (g x)) xs`. A user zip fusion rule must have
the foldr/build shape of 'zipFusionRuleHelpers' (Gill, Launchbury, and Peyton
Jones, FPCA 1993), with the head-normal-form conditions of Johann and
Voigtländer (Fundam. Inform. 2006, Theorem 8.2). Any other user rule is
refused, and the diagnostic names the rules that GHC does not trust.

Note [Rule-free final-Core identities]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
An owner with type forall a. a -> a, such as Prelude id, keeps a
FinalCoreSourceTable only when its final Core is \x -> x
(verifyFinalCoreMapper). Similarly, an indexed structural projection
(indexedProjectionSource, such as appendVec) keeps a FinalCoreSourceTable
only when its final Core contains only constructors, pattern variables,
coercions, and self-recursion. Neither Core body calls any other function.
So only a rule for the owner itself can change a call of the owner. Accept
the owner when it has no active rule that GHC does not trust, as for a
composition table. finalCoreRuleConflict already rejects a rule in the
current module and a rule head that a loaded interface records without
its rule (unloadedSourceRuleHeads). GHC loads the orphan modules of the
import closure before type checking, so their rules are in the visible
RuleEnv. For an owner from a boot library, the unfoldings that a call
reaches are checked as well. See Note [Rewrite rules and final-Core tables].
-}

exactRuleVars :: [Var] -> [Var] -> Bool
exactRuleVars binders vars =
    lengthIs binders (length vars) && sizeUniqSet (mkUniqSet vars) == length vars &&
    mkUniqSet binders == mkUniqSet vars

-- | Check that no visible rule that GHC does not trust can change a call of a
-- final-Core owner.
-- See Note [Rewrite rules and final-Core tables].
checkedMapperRules :: UnitState -> RuleEnv -> Id -> Bool
checkedMapperRules units env owner = case untrustedMapperRules units env owner of
    [rule] | Just table <- sourceTableId_maybe owner, isTwoListCaseTable table ->
      isJust (checkedImportedSpecConstr env owner table rule)
    rules | Just table <- sourceTableId_maybe owner
          , isFinalCoreCaseTable table || isCompositionSourceTable table
            || isIdentitySourceType (varType owner)
            || isJust (indexedProjectionSource owner) ->
      null rules
    [] -> False
    rules -> all (\r -> identityTraversal r || consTraversal r || composeTraversals r) rules
  where
    identityTraversal Rule{ru_fn = fn, ru_bndrs = [a, xs],
                           ru_args = [Core.Type i, Core.Type o, Core.Lam x (Core.Var y), Core.Var arg],
                           ru_rhs = Core.Var res} =
      fn == idName owner && getTyVar_maybe i == Just a && eqType i o &&
      isId x && x == y && eqType (varType x) i &&
      isId xs && xs == arg && arg == res && eqType (varType xs) (mkListTy i)
    identityTraversal _ = False

    consTraversal Rule{ru_fn = fn, ru_bndrs = bs, ru_args = [Core.Type i, Core.Type o, Core.Var f, spine], ru_rhs = rhs}
      | fn == idName owner, Just a <- getTyVar_maybe i, Just b <- getTyVar_maybe o
      , (Core.Var in_c, [Core.Type in_t, Core.Var x, Core.Var xs]) <- Core.collectArgs spine
      , in_c == dataConWorkId consDataCon, eqType in_t i, exactRuleVars bs [a, b, f, x, xs]
      , all isId [f, x, xs], Just (dom, rng) <- caseArrow (varType f), eqTypes [i, o] [dom, rng]
      , eqTypes [varType x, varType xs] [i, mkListTy i]
      , (Core.Var out_c, [Core.Type out_t, hd, tl]) <- Core.collectArgs rhs
      , out_c == dataConWorkId consDataCon, eqType out_t o
      , (Core.Var cb, [Core.Var h']) <- Core.collectArgs hd, cb == f, h' == x
      , Just (a', b', Core.Var f', Core.Var t') <- mapperCall tl =
          eqTypes [a', b'] [i, o] && f' == f && t' == xs
    consTraversal _ = False

    composeTraversals Rule{ru_fn = fn, ru_bndrs = bs, ru_args = [Core.Type mid, Core.Type o, Core.Var f, inner], ru_rhs = rhs}
      | fn == idName owner, Just (i, mid', Core.Var g, Core.Var xs) <- mapperCall inner, eqType mid' mid
      , Just [a, b, c] <- traverse getTyVar_maybe [i, mid, o], exactRuleVars bs [a, b, c, f, g, xs]
      , all isId [f, g, xs], Just (f_in, f_out) <- caseArrow (varType f), Just (g_in, g_out) <- caseArrow (varType g)
      , eqTypes [f_in, f_out, g_in, g_out, varType xs] [mid, o, i, mid, mkListTy i]
      , Just (i', o', Core.Lam x body, Core.Var xs') <- mapperCall rhs
      , eqTypes [i', o'] [i, o], xs' == xs, isId x, x `notElem` bs, eqType (varType x) i
      , (Core.Var f', [g_app]) <- Core.collectArgs body, (Core.Var g', [Core.Var x']) <- Core.collectArgs g_app =
          f' == f && g' == g && x' == x
    composeTraversals _ = False

    mapperCall expr = case Core.collectArgs expr of
      (Core.Var m, [Core.Type i, Core.Type o, cb, s]) | m == owner -> Just (i, o, cb, s)
      _ -> Nothing

activeMapperRules :: RuleEnv -> Id -> [CoreRule]
activeMapperRules env = filter (not . isNeverActive . ruleActivation) . getRules env . globaliseId

-- | The active rules for a function that GHC does not trust.
-- See Note [Rewrite rules and final-Core tables].
untrustedMapperRules :: UnitState -> RuleEnv -> Id -> [CoreRule]
untrustedMapperRules units env = filter (not . trustedClosedRule units) . activeMapperRules env

-- | Extract a Core template from an 'Unfolding', including a 'DFunUnfolding'
-- whose dictionary arguments reference class method workers.
unfoldingTemplateOrDFun :: Core.Unfolding -> Maybe Core.CoreExpr
unfoldingTemplateOrDFun (Core.DFunUnfolding { Core.df_bndrs = bndrs, Core.df_con = con, Core.df_args = args }) =
  Just (Core.mkLams bndrs (Core.mkConApp con args))
unfoldingTemplateOrDFun uf = maybeUnfoldingTemplate uf

-- | The global functions that a call of an owner can reach through the
-- exposed unfoldings and the right-hand sides of the active rules, the owner
-- included ('ruleReach').
-- See Note [Rewrite rules and final-Core tables].
finalCoreReach :: RuleEnv -> Id -> [Id]
finalCoreReach env owner =
    ruleReach env (unfoldingTemplateOrDFun . realIdUnfolding) global [owner]
  where
    global u = isId u && isExternalName (idName u) && isNothing (isDataConId_maybe u)

zipFusionRuleHelpers :: Id -> TyCon -> CoreRule -> Maybe (PhaseNum, Id, Id, Id)
zipFusionRuleHelpers owner table Rule{ru_fn = fn, ru_bndrs = binders, ru_act = ActiveBefore phase, ru_args = lhs, ru_rhs = rhs} = do
    Core.Var ys : Core.Var xs : rev_args <- pure (reverse lhs)
    (a, b, output, callback, parameters) <- zipRuleOperands (reverse rev_args)
    let variables = parameters ++ maybeToList callback ++ [xs, ys]
        list = mkListTy output
    guard (fn == idName owner && all isId [xs, ys] && exactRuleVars binders variables &&
           eqTypes (map varType [xs, ys]) (map mkListTy [a, b]))
    (Core.Var build, [Core.Type element, generator]) <- pure (Core.collectArgs rhs)
    guard (element `eqType` output && exprType rhs `eqType` list)
    ([accumulator, cons, nil], fold_call) <- pure (Core.collectBinders generator)
    guard (isTyVar accumulator && all isId [cons, nil])
    let r = mkTyVarTy accumulator
    (Core.Var fold, [Core.Type x, Core.Type y, Core.Type state, step_call, Core.Var seed, Core.Var l, Core.Var rgt]) <-
      pure (Core.collectArgs fold_call)
    guard (eqTypes [a, b, r] [x, y, state] && [seed, l, rgt] == [nil, xs, ys])
    (step, Core.Var actual) <- zipStepOperands a b r output callback step_call
    ActiveAfter build_phase <- pure (idInlineActivation build)
    guard (actual == cons && phase == build_phase)
    [build_body, fold_body, step_body] <- traverse (\v -> case realIdUnfolding v of
      Core.CoreUnfolding{Core.uf_tmpl = body} -> Just body; _ -> Nothing) [build, fold, step]
    guard (checkedZipFoldAlgebra fold fold_body && checkedZipStep (isJust callback) step step_body)
    ([element_var, builder], algebra) <- pure (Core.collectBinders build_body)
    guard (isTyVar element_var && isId builder)
    let e = mkTyVarTy element_var
    (Core.Var apply, [Core.Type result, cons_arg, nil_arg]) <- pure (Core.collectArgs algebra)
    guard (apply == builder && result `eqType` mkListTy e &&
           listRuleConstructor consDataCon e cons_arg && listRuleConstructor nilDataCon e nil_arg)
    let cons_value = Core.mkConApp consDataCon [Core.Type output]
    list_step <- instantiate step_body $ case callback of
      Nothing -> map Core.Type [a, b, list, list] ++ [cons_value]
      Just f  -> map Core.Type [output, list, list, a, b] ++ [cons_value, Core.Var f]
    list_result <- instantiate fold_body
      [Core.Type a, Core.Type b, Core.Type list, list_step, Core.mkConApp nilDataCon [Core.Type output], Core.Var xs, Core.Var ys]
    cct <- compileZipCore (const True) owner (safeSimpleOptExpr defaultSimpleOpts (Core.mkLams variables list_result))
    (phase, build, fold, step) <$ guard (matchesCompiledTable table Nothing cct)
  where
    instantiate expression args = do
      let (parameters, body) = Core.collectBinders expression
          (applied, remaining) = splitAt (length args) parameters
          rest = Core.mkLams remaining body
      guard (equalLength applied args &&
             and (zipWith (\v arg -> not (isCoVar v || Core.isCoArg arg) && isTyVar v == Core.isTypeArg arg) applied args))
      pure (CoreSubst.substExpr (CoreSubst.mkOpenSubst (mkInScopeSet (exprsFreeVars (rest : args))) (zip applied args)) rest)
zipFusionRuleHelpers _ _ _ = Nothing

checkedZipInverse :: Id -> Id -> Id -> PhaseNum -> CoreRule -> Bool
checkedZipInverse owner fold step phase
    Rule{ru_fn = fn, ru_act = ActiveAfter inv_phase, ru_bndrs = binders, ru_args = [Core.Type a, Core.Type b, Core.Type r, step_call, nil], ru_rhs = rhs}
  = isJust $ do
    let (raw_fn, args) = Core.collectArgs rhs
    Core.Var zipper <- pure raw_fn
    (a', b', output, callback, parameters) <- zipRuleOperands args
    guard (inv_phase == phase && fn == idName fold && zipper == owner &&
           eqTypes [a, b, r] [a', b', mkListTy output] && exactRuleVars binders (parameters ++ maybeToList callback))
    (step', cons) <- zipStepOperands a b r output callback step_call
    guard (step == step' && listRuleConstructor consDataCon output cons && listRuleConstructor nilDataCon output nil)
checkedZipInverse _ _ _ _ _ = False

zipRuleOperands :: [Core.CoreExpr] -> Maybe (Type, Type, Type, Maybe Id, [TyVar])
zipRuleOperands (Core.Type a : Core.Type b : rest) = do
    parameters <- traverse getTyVar_maybe [a, b]
    case rest of
      [] -> pure (a, b, mkTupleTy Boxed [a, b], Nothing, parameters)
      [Core.Type output, Core.Var cb] | isId cb ->
        (\res -> (a, b, output, Just cb, parameters ++ [res])) <$> getTyVar_maybe output
      _ -> Nothing
zipRuleOperands _ = Nothing

zipStepOperands :: Type -> Type -> Type -> Type -> Maybe Id -> Core.CoreExpr -> Maybe (Id, Core.CoreExpr)
zipStepOperands a b r output callback expr = case (callback, Core.collectArgs expr) of
    (Nothing, (Core.Var step, [Core.Type x, Core.Type y, Core.Type c, Core.Type d, k]))
      | eqTypes [a, b, r, r] [x, y, c, d] -> Just (step, k)
    (Just f, (Core.Var step, [Core.Type e, Core.Type c, Core.Type d, Core.Type x, Core.Type y, k, Core.Var f']))
      | eqTypes [output, r, r, a, b] [e, c, d, x, y], f' == f -> Just (step, k)
    _ -> Nothing

listRuleConstructor :: DataCon -> Type -> Core.CoreExpr -> Bool
listRuleConstructor con element value = case Core.collectArgs value of
  (Core.Var worker, [Core.Type ty]) -> worker == dataConWorkId con && ty `eqType` element
  _ -> False

checkedZipFoldAlgebra :: Id -> Core.CoreExpr -> Bool
checkedZipFoldAlgebra folder expression = isJust $ do
    ([a, b, r, k, seed, left, right], Core.Let (Core.Rec [(go, loop)]) start) <- pure (Core.collectBinders expression)
    let exact_call f vs e = case Core.collectArgs e of
          (Core.Var fun, as) -> fun == f && traverse (\case Core.Var v -> Just v; _ -> Nothing) as == Just vs
          _ -> False
        split_list scrut e = do
          Core.Case (Core.Var act) _ _
            [Core.Alt (Core.DataAlt nil) [] (Core.Var s), Core.Alt (Core.DataAlt cons) [hv, tv] rest] <- pure e
          (s, hv, tv, rest) <$ guard (act == scrut && nil == nilDataCon && cons == consDataCon)
        marks = fromMaybe [] (idCbvMarks_maybe folder)
    guard (all isTyVar [a, b, r] && all isId [k, seed, left, right] && exact_call go [left, right] start &&
           not (any isMarkedCbv (take 2 marks ++ drop 3 marks ++ drop 1 (fromMaybe [] (idCbvMarks_maybe go)))))
    ([xs, ys], outer) <- pure (Core.collectBinders loop)
    (e_l, x, xt, inner) <- split_list xs outer
    (e_r, y, yt, both) <- split_list ys inner
    (Core.Var step, [Core.Var hl, Core.Var hr, tail_call]) <- pure (Core.collectArgs both)
    guard (e_l == seed && e_r == seed && step == k && [hl, hr] == [x, y] && exact_call go [xt, yt] tail_call)

checkedZipStep :: Bool -> Id -> Core.CoreExpr -> Bool
checkedZipStep has_cb step expression = isJust $ do
    let (bndrs, body) = Core.collectBinders expression
    guard (not (any isMarkedCbv (fromMaybe [] (idCbvMarks_maybe step))))
    (Core.Var cont, [head_res, Core.Var tail_res]) <- pure (Core.collectArgs body)
    if has_cb
      then do
        [a, b, c, d, e, k, f, x, y, r] <- pure bndrs
        (Core.Var cb, [Core.Var hl, Core.Var hr]) <- pure (Core.collectArgs head_res)
        guard (all isTyVar [a, b, c, d, e] && all isId [k, f, x, y, r] &&
               cont == k && cb == f && tail_res == r && [hl, hr] == [x, y])
      else do
        [a, b, c, d, k, x, y, r] <- pure bndrs
        (Core.Var ctor, [Core.Type l, Core.Type rgt, Core.Var hl, Core.Var hr]) <- pure (Core.collectArgs head_res)
        guard (all isTyVar [a, b, c, d] && all isId [k, x, y, r] && cont == k && tail_res == r &&
               ctor == dataConWorkId (tupleDataCon Boxed 2) && eqTypes [l, rgt] (mkTyVarTys [a, b]) && [hl, hr] == [x, y])

checkedZipLeftFusion :: Id -> Id -> CoreRule -> Maybe Id
checkedZipLeftFusion fold build
    Rule{ru_fn = fn, ru_bndrs = binders, ru_args = [Core.Type a, Core.Type b, Core.Type r, Core.Var step, Core.Var seed, producer, Core.Var right], ru_rhs = rhs} = do
    type_vars <- traverse getTyVar_maybe [a, b, r]
    (Core.Var builder, [Core.Type element, Core.Var generator]) <- pure (Core.collectArgs producer)
    guard (fn == idName fold && builder == build && eqType element a && all isId [step, seed, generator, right] &&
           exactRuleVars binders (type_vars ++ [step, seed, generator, right]))
    (Core.Var g, [Core.Type result, on_cons, Core.Lam ignored (Core.Var on_nil), Core.Var ys]) <- pure (Core.collectArgs rhs)
    (FTF_T_T, _, mult, domain, range) <- splitFunTy_maybe result
    guard (g == generator && isId ignored && eqType (varType ignored) (mkListTy b) && on_nil == seed && ys == right &&
           isManyTy mult && eqTypes [domain, range] [mkListTy b, r])
    (Core.Var adapt, [Core.Type a', Core.Type b', Core.Type c', Core.Type r', Core.Var k, Core.Var z]) <- pure (Core.collectArgs on_cons)
    Core.CoreUnfolding{Core.uf_tmpl = body} <- pure (realIdUnfolding adapt)
    adapt <$ guard (eqTypes [a, b, r, r] [a', b', c', r'] && k == step && z == seed && checkedZipLeftAdapter adapt body)
checkedZipLeftFusion _ _ _ = Nothing

checkedZipLeftAdapter :: Id -> Core.CoreExpr -> Bool
checkedZipLeftAdapter adapt expression = isJust $ do
    ([a, b, c, d, k, z, x, recur, right], body) <- pure (Core.collectBinders expression)
    guard (all isTyVar [a, b, c, d] && all isId [k, z, x, recur, right] && idArity adapt == 5 &&
           not (any isMarkedCbv (take 4 (fromMaybe [] (idCbvMarks_maybe adapt)))))
    Core.Case (Core.Var input) _ _
      [Core.Alt (Core.DataAlt nil) [] (Core.Var seed), Core.Alt (Core.DataAlt cons) [y, ys] next] <- pure body
    (Core.Var cont, [Core.Var hl, Core.Var hr, rest]) <- pure (Core.collectArgs next)
    (Core.Var f, [Core.Var tr]) <- pure (Core.collectArgs rest)
    guard (input == right && nil == nilDataCon && cons == consDataCon && seed == z &&
           cont == k && hl == x && hr == y && f == recur && tr == ys)

-- | Why a rule can change a call of a final-Core owner, if it can.
-- See Note [Rewrite rules and final-Core tables].
finalCoreRuleConflict :: UnitState -> RuleEnv -> NameSet -> NameSet -> Id -> Maybe RetainedQuantificationError
finalCoreRuleConflict units visible unloaded local owner
  | idName owner `elemNameSet` local || idName owner `elemNameSet` unloaded = Just fallback
  | boot_owner, any changed (filter (/= owner) reached) = Just fallback
  | checkedMapperRules units visible owner, not (any changed (filter (/= owner) reached)) = Nothing
  | boot_owner, clean owner = Nothing
  | Just table <- sourceTableId_maybe owner
  , isTwoListCaseTable table || isListZipWithTable table
  , [rule] <- untrusted owner
  , Just (phase, build, fold, step) <- zipFusionRuleHelpers owner table rule =
      let fold_rules = untrusted fold
          inverse = checkedZipInverse owner fold step phase
          dependencies = map (foldRuleDependencies inverse phase build fold) fold_rules
          helper_conflict = find changed (build : step : concat (catMaybes dependencies))
          fold_conflict = Just (RetainedSourceRule (idName fold))
      in if idName fold `elemNameSet` local || idName fold `elemNameSet` unloaded ||
            any (\r -> usesStep step r && not (inverse r)) fold_rules
         then fold_conflict
         else case helper_conflict of
           Just helper -> Just (RetainedSourceRule (idName helper))
           Nothing | any isNothing dependencies -> fold_conflict
                   | any inverse fold_rules     -> Nothing
                   | otherwise                  -> Just fallback
  | otherwise = Just fallback
  where
    usesStep step Rule{ru_args = _ : _ : _ : arg : _} | (Core.Var fun, _) <- Core.collectArgs arg = fun == step
    usesStep _ _ = False
    foldRuleDependencies inverse phase build fold rule
      | inverse rule = Just []
      | Just adapter <- checkedZipLeftFusion fold build rule = Just [adapter]
      | Rule{ru_rhs = rhs} <- rule, (Core.Var peer, _) <- Core.collectArgs rhs
      , peer /= owner, not (idName peer `elemNameSet` local), not (idName peer `elemNameSet` unloaded)
      , Just table <- sourceTableId_maybe peer, isTwoListCaseTable table || isListZipWithTable table
      , [forward] <- untrusted peer
      , Just (p_phase, p_build, p_fold, p_step) <- zipFusionRuleHelpers peer table forward
      , phase == p_phase, build == p_build, fold == p_fold, checkedZipInverse peer fold p_step phase rule
      = Just [p_step]
      | otherwise = Nothing
    changed v = idName v `elemNameSet` local || idName v `elemNameSet` unloaded || not (null (untrusted v))
    untrusted = untrustedMapperRules units visible
    reached = finalCoreReach visible owner
    boot_owner = maybe False (bootRuleUnit units . moduleUnitId) (nameModule_maybe (idName owner))
    clean v = not (changed v)
    fallback = RetainedFinalCoreRulesEnabled (idName owner)
                 [ru_name r | v <- reached, r <- untrusted v]

{- Note [Equational verification of user rewrite rules]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Rewrite rules outside the boot libraries do not carry GHC's boot-library
trust guarantee. Instead of rejecting every user rule on an open-evaluated
or certified function, GHC verifies equational soundness directly:

1. Desugar the rule's LHS and RHS to typed Core (for local `HsRule`s, after
   read-only zonking) and check that all rule binders are type variables or
   unrestricted lifted term variables (no coercion variables).
2. Normalize both LHS and RHS with `GHC.Core.OpenWhnf.openExprEqM` using only
   checked source definitions (local bindings, exposed unfoldings, interface
   unfoldings, and `sourceTableCoreTemplate`) and NEVER applying rewrite rules
   during verification. Rigid rule binders stay symbolic; a blocked case on a
   rigid binder of a small finite nullary-constructor datatype (such as Bool)
   splits exhaustively over all constructors.
3. Verify the transitive closure of functions reachable through definitions
   and active rule right-hand sides (`ruleReach`), so a verified rule cannot
   redirect evaluation to another function with an unverified rule.

If every active untrusted rule in the reachable closure verifies equationally
(or matches the existing mapper/zip fusion checks), the function stays valid
under `-fenable-rewrite-rules`. Any rule that fails verification is rejected
with `RetainedSourceRule` / `RetainedFinalCoreRulesEnabled` as before.
-}

-- | Compare a Core template's type against its declared 'Id' type, ignoring
-- 'Inferred' versus 'Specified' binder specificity introduced by Core 'Lam'
-- and arrow multiplicities that eta-reduction may change.
sameTemplateType :: Type -> Type -> Bool
sameTemplateType t1 t2
  | eqTypeIgnoringMultiplicity t1 t2 = True
  | (b1, r1) <- splitForAllForAllTyBinders t1
  , (b2, r2) <- splitForAllForAllTyBinders t2
  , not (null b1), equalLength b1 b2
  , and (zipWith same_mode b1 b2)
  , let vs1 = [v | (_, Bndr v _) <- b1]
        vs2 = [v | (_, Bndr v _) <- b2]
  , and (zipWith (\v1 v2 -> eqTypeIgnoringMultiplicity (tyVarKind v1) (tyVarKind v2)) vs1 vs2)
  = sameTemplateType (substTyWith vs1 (map mkTyVarTy vs2) r1) r2
  | otherwise = False
  where
    same_mode (_, Bndr _ f1) (_, Bndr _ f2) = forAllTermMode f1 == forAllTermMode f2

-- | Reconstruct a pure Core template from a single-column certified 'SourceTable'
-- when an imported function omits its 'IfCoreUnfold' due to phase pragmas (e.g. 'map', '++').
sourceTableCoreTemplate :: Id -> TyCon -> TcM (Maybe Core.CoreExpr)
sourceTableCoreTemplate owner table
  | Just axiom <- closedFamilyTyConCoAxiom_maybe table
  , let branches = fromBranches (coAxiomBranches axiom)
        (bndrs, rho) = splitForAllForAllTyBinders (idType owner)
        tvs = [tv | (_, Bndr tv (Invisible _)) <- bndrs]
  , not (null branches), equalLength tvs bndrs
  , Just (doms, res_ty) <- peelValArrows rho
  , not (null doms) = do
      arg_ids <- mapM (freshLocal "st_arg") doms
      case branches of
        [br]
          | let (q_tys, lhs_pats) = splitAt (length tvs) (coAxBranchLHS br)
          , equalLength lhs_pats arg_ids
          , Just q_tvs <- traverse getTyVar_maybe q_tys
          , Just lhs_tvs <- traverse getTyVar_maybe lhs_pats
          , distinct_tvs lhs_tvs
          , let ty_subst = zipTvSubst q_tvs (map mkTyVarTy tvs)
                term_env = zip lhs_tvs (map Core.Var arg_ids)
          , Just rhs <- trans_rhs ty_subst term_env (coAxBranchRHS br)
          , let tmpl = Core.mkLams (tvs ++ arg_ids) rhs
          , sameTemplateType (exprType tmpl) (idType owner)
          -> pure (Just tmpl)
        _ -> do
          wild_ids <- mapM (freshLocal "st_wild") doms
          let try_col col_idx
                | Just (tc, tc_args) <- splitTyConApp_maybe (doms !! col_idx)
                , isBoxedDataTyCon tc = do
                    mb_alts <- traverse (build_alt col_idx tc tc_args arg_ids) branches
                    pure $ do
                      alts <- sequence mb_alts
                      let sorted = sortBy (\(Core.Alt c1 _ _) (Core.Alt c2 _ _) -> compare c1 c2) alts
                          scrut  = arg_ids !! col_idx
                          wild   = wild_ids !! col_idx
                          tmpl   = Core.mkLams (tvs ++ arg_ids) (Core.Case (Core.Var scrut) wild res_ty sorted)
                      tmpl <$ guard (sameTemplateType (exprType tmpl) (idType owner))
                | otherwise = pure Nothing
          candidates <- mapM try_col [0 .. length doms - 1]
          pure (foldr (\a b -> case a of { Just{} -> a; Nothing -> b }) Nothing candidates)
  | otherwise = pure Nothing
  where
    distinct_tvs [] = True
    distinct_tvs (v : vs) = v `notElem` vs && distinct_tvs vs
    freshLocal :: String -> Type -> TcM Id
    freshLocal lbl ty = do
      u <- newUnique
      pure (mkSysLocal (fsLit lbl) u manyDataConTy ty)

    peelValArrows :: Type -> Maybe ([Type], Type)
    peelValArrows ty
      | Just (af, ma, mult, d, r) <- splitFunTy_maybe ty
      , isFUNArg af, ma `tcEqType` unmatchableDataConTy, isManyTy mult =
          case peelValArrows r of
            Just (ds, out) -> Just (d : ds, out)
            Nothing        -> Just ([d], r)
      | otherwise = Just ([], ty)

    build_alt col_idx tc tc_args arg_ids br
      | let (q_tys, lhs_pats) = splitAt (length tvs) (coAxBranchLHS br)
      , equalLength lhs_pats arg_ids
      , Just q_tvs <- traverse getTyVar_maybe q_tys
      , Just (dc, dc_rest) <- splitPromotedDataConApp (lhs_pats !! col_idx)
      , dataConTyCon dc == tc
      , let (dc_univ, dc_field_pats) = splitAt (length tc_args) dc_rest
      , equalLength dc_univ tc_args
      , Just field_tvs <- traverse getTyVar_maybe dc_field_pats
      , Just other_tvs <- sequence [ getTyVar_maybe p | (i, p) <- zip [0 ..] lhs_pats, i /= col_idx ]
      = do
          let ty_subst = zipTvSubst q_tvs (map mkTyVarTy tvs)
          case openDataConFieldTypes dc tc_args of
            Just field_tys | equalLength field_tys field_tvs -> do
              field_ids <- mapM (freshLocal "st_f") field_tys
              let other_ids = [ a | (i, a) <- zip [0 ..] arg_ids, i /= col_idx ]
                  term_env  = zip other_tvs (map Core.Var other_ids) ++ zip field_tvs (map Core.Var field_ids)
              pure $ Core.Alt (Core.DataAlt dc) field_ids <$> trans_rhs ty_subst term_env (coAxBranchRHS br)
            _ -> pure Nothing
      | otherwise = pure Nothing
      where
        (bndrs, _) = splitForAllForAllTyBinders (idType owner)
        tvs        = [tv | (_, Bndr tv (Invisible _)) <- bndrs]

    trans_rhs ty_subst term_env rhs_ty
      | Just tv <- getTyVar_maybe rhs_ty = lookup tv term_env
      | Just (c, c_rest) <- splitPromotedDataConApp rhs_ty = do
          let (c_univ, c_fields) = splitAt (length (dataConUnivTyVars c)) c_rest
          val_args <- traverse (trans_rhs ty_subst term_env) c_fields
          pure (Core.mkApps (Core.Var (dataConWorkId c)) (map (Core.Type . substTy ty_subst) c_univ ++ val_args))
      | Just (fam, f_args) <- splitTyConApp_maybe rhs_ty
      , fam == table = do
          let n_tvs = length [tv | (_, Bndr tv (Invisible _)) <- fst (splitForAllForAllTyBinders (idType owner))]
              (f_tys, f_vals) = splitAt n_tvs f_args
          val_args <- traverse (trans_rhs ty_subst term_env) f_vals
          pure (Core.mkApps (Core.Var owner) (map (Core.Type . substTy ty_subst) f_tys ++ val_args))
      | AppTy fn arg <- rhs_ty =
          Core.App <$> trans_rhs ty_subst term_env fn <*> trans_rhs ty_subst term_env arg
      | otherwise = Nothing

-- | Desugar the current module's safe top-level bindings so equational rule
-- verification can inspect local definitions after final zonking.
desugarLocalDefsForRuleCheck :: TcGblEnv -> TcM (NameEnv (Id, Core.CoreExpr))
desugarLocalDefsForRuleCheck env = do
  let existing = tcg_local_open_defs env
      safe_binds = [ b | b <- tcg_binds env, not (hasPendingTypedSplice b), not (hasExprHole b) ]
  if null safe_binds
    then pure existing
    else tryTcDiscardingErrs (pure existing) $ do
      (_, zonked_ev, zonked_binds, _, _, _, _) <-
        withReadOnlyFinalZonk $ zonkTopDecls (tcg_ev_binds env) safe_binds [] [] [] []
      let collect_lets (Core.Let b e) = let (bs, body) = collect_lets e in (b : bs, body)
          collect_lets e              = ([], e)
          single_export (L loc (XHsBindsLR (ab@AbsBinds{abs_exports = exports@(_ : _ : _)}))) =
            [L loc (XHsBindsLR (ab { abs_exports = [owner] })) | owner <- exports]
          single_export bind = [bind]
      -- See Note [No pattern-match checks in certification]
      (msgs, mb_pairs) <- initDsTcNoPmCheck $
        dsHsWrapper (WpLet (EvBinds zonked_ev)) $ \wrap_ev -> do
          core_prs <- dsTopLHsBinds (concatMap single_export zonked_binds)
          let (ev_core_binds, _) = collect_lets (wrap_ev (Core.Var unitDataConId))
          return (Core.flattenBinds ev_core_binds ++ fromOL core_prs)
      let desugared = mkNameEnv
            [ (idName owner, (owner, rhs))
            | pairs <- maybeToList mb_pairs, not (errorsFound msgs)
            , (owner, rhs) <- pairs
            , sameTemplateType (exprType rhs) (idType owner) ]
      pure (desugared `plusNameEnv` existing)

readRuleIfaceUnfolding :: Id -> TcM (Maybe Core.CoreExpr)
readRuleIfaceUnfolding v
  | not (isGlobalId v) = pure Nothing
  | WithheldBodyId <- idDetails v = pure Nothing
  | Just mod <- nameModule_maybe (idName v) = do
      recordReadBodies [idName v]
      hsc_env <- getTopEnv
      tcg_env <- getGblEnv
      dflags <- getDynFlags
      case getModuleInstantiation mod of
        (installed, Nothing)
          | mod /= tcg_semantic_mod tcg_env
          , not (isHoleModule mod)
          , not (isInteractiveModule mod)
          , not (is_boot_import tcg_env installed) -> do
              mb_hmi <- liftIO (lookupHugByModule mod (hsc_HUG hsc_env))
              mb_iface <- case mb_hmi of
                Just hmi -> pure (Just (hm_iface hmi))
                Nothing
                  | not (isOneShot (ghcMode dflags))
                  , toUnitId (moduleUnit mod) `elem` hsc_all_home_unit_ids hsc_env ->
                      pure Nothing
                  | otherwise -> do
                      r <- liftIO $ findAndReadIface hsc_env (text "verify equational rewrite rule")
                                      installed mod NotBoot
                      pure $ case r of { Succeeded (iface, _) -> Just iface; Failed _ -> Nothing }
              case mb_iface of
                Just iface | not (isHsBootOrSig (mi_hsc_src iface)) -> do
                  mb_tmpl <- case [ tmpl
                                  | (_, IfaceId { ifName = nm, ifIdInfo = items }) <- mi_decls iface
                                  , nm == idName v
                                  , HsUnfold _ (IfCoreUnfold _ _ _ tmpl) <- items ] of
                    [tmpl] -> pure (Just tmpl)
                    _ -> do
                      mb_teb <- readCachedTypeEvalBodies iface
                      pure (mb_teb >>= lookup (nameOccName (idName v)) . iteb_bodies)
                  case mb_tmpl of
                    Just tmpl -> do
                      body <- initIfaceTcRn $ initIfaceLcl (mi_semantic_module iface)
                                (text "verify equational rewrite rule") NotBoot (tcIfaceExpr tmpl)
                      pure $ if sameTemplateType (exprType body) (idType v) then Just body else Nothing
                    Nothing -> pure Nothing
                _ -> pure Nothing
        _ -> pure Nothing
  | otherwise = pure Nothing
  where
    is_boot_import env installed =
      case lookupInstalledModuleEnv (imp_boot_mods (tcg_imports env)) installed of
        Just dep -> gwib_isBoot dep == IsBoot
        Nothing  -> False

mkRuleDefinitionProvider :: NameEnv (Id, Core.CoreExpr) -> TcM (Id -> Maybe Type -> TcM (Maybe Core.CoreExpr))
mkRuleDefinitionProvider local_defs = do
  cache_ref <- newTcRef emptyVarEnv
  pure $ \v _ -> do
    cache <- readTcRef cache_ref
    when (isExternalName (idName v) && not (v `elemVarEnv` cache)) (recordReadBodies [idName v])
    case lookupVarEnv cache v of
      Just rhs -> pure (Just rhs)
      Nothing
        | WithheldBodyId <- idDetails v -> pure Nothing
        | Just (_, rhs) <- lookupNameEnv local_defs (idName v)
        , sameTemplateType (exprType rhs) (idType v) -> remember cache_ref v rhs
        | Just cls <- isClassOpId_maybe v
        , not (isUnaryClass cls)
        , Just tmpl <- maybeUnfoldingTemplate (realIdUnfolding v)
        , sameTemplateType (exprType tmpl) (idType v) -> remember cache_ref v tmpl
        | Just cls <- isClassOpId_maybe v
        , not (isUnaryClass cls)
        , Just idx <- elemIndex v (classAllSelIds cls)
        , let tmpl = mkDictSelRhs cls idx
        , sameTemplateType (exprType tmpl) (idType v) -> remember cache_ref v tmpl
        | Just tmpl <- unfoldingTemplateOrDFun (realIdUnfolding v)
        , sameTemplateType (exprType tmpl) (idType v) -> remember cache_ref v tmpl
        | otherwise -> do
            mb_st <- case sourceTableId_maybe v of
              Just table -> sourceTableCoreTemplate v table
              Nothing    -> pure Nothing
            case mb_st of
              Just tmpl -> remember cache_ref v tmpl
              Nothing -> do
                mb_hi <- readRuleIfaceUnfolding v
                case mb_hi of
                  Just tmpl -> remember cache_ref v tmpl
                  Nothing   -> pure Nothing
  where
    remember cache_ref v rhs = do
      updTcRef cache_ref (\m -> extendVarEnv m v rhs)
      pure (Just rhs)

validEquationalRuleBinder :: Var -> Bool
validEquationalRuleBinder v
  | isTyVar v = True
  | isId v, not (isCoVar v) = isManyTy (idMult v) && isLiftedTypeKind (typeKind (varType v))
  | otherwise = False

lookupRuleFn :: NameEnv (Id, Core.CoreExpr) -> Name -> TcM (Maybe Id)
lookupRuleFn local_defs fn_name =
  case lookupNameEnv local_defs fn_name of
    Just (v, _) -> pure (Just v)
    Nothing -> do
      env <- getGblEnv
      case lookupTypeEnv (tcg_type_env env) fn_name of
        Just (AnId v) -> pure (Just v)
        _             -> tcLookupIdMaybe fn_name

-- | Reject trivially self-looping rewrite rules (for example @f x = f x@ or
-- @f x = f (f x)@) while admitting rules that eliminate the head, strictly
-- reduce occurrences of the head, or call the head on a strict subterm of a
-- constructor-matched argument (for example @double (S n) = S (S (double n))@).
isNonLoopingRule :: Core.CoreExpr -> Core.CoreExpr -> Bool
isNonLoopingRule lhs rhs = case Core.collectArgs (stripTicksTopE isSourceBreakpoint lhs) of
    (Core.Var fn, lhs_args) ->
      let lhs_cnt = countId fn lhs
          rhs_cnt = countId fn rhs
          strict_subvars = ruleStrictSubvars lhs_args
      in rhs_cnt == 0
         || rhs_cnt < lhs_cnt
         || (rhs_cnt == lhs_cnt
             && not (isEmptyVarSet strict_subvars)
             && allCallsStrictSubterm fn strict_subvars rhs)
    _ -> False
  where
    countId :: Id -> Core.CoreExpr -> Int
    countId fn = go
      where
        go (Core.Var v)        = if v == fn then 1 else 0
        go (Core.App f a)      = go f + go a
        go (Core.Lam b e)      = if b == fn then 0 else go e
        go (Core.Let bind e)   = case bind of
          Core.NonRec b r -> go r + (if b == fn then 0 else go e)
          Core.Rec ps     -> if any ((== fn) . fst) ps then 0 else sum (map (go . snd) ps) + go e
        go (Core.Case s b _ as) =
          go s + if b == fn then 0 else sum [if fn `elem` bs then 0 else go r | Core.Alt _ bs r <- as]
        go (Core.Cast e _)     = go e
        go (Core.Tick _ e)     = go e
        go _                   = 0

-- | Pattern variables bound strictly inside a constructor-matched value
-- argument on a rule LHS.
ruleStrictSubvars :: [Core.CoreExpr] -> VarSet
ruleStrictSubvars = unionVarSets . map arg_subvars
  where
    arg_subvars e = case Core.collectArgs (stripTicksTopE isSourceBreakpoint e) of
      (Core.Var con, args) | isJust (isDataConId_maybe con) ->
        exprsFreeVars [a | a <- args, not (Core.isTypeArg a)]
      _ -> emptyVarSet

-- | True when every call to @target@ in @expr@ passes at least one bare term
-- variable from @strict_subvars@ as a value argument.
allCallsStrictSubterm :: Id -> VarSet -> Core.CoreExpr -> Bool
allCallsStrictSubterm target strict_subvars = go
  where
    is_strict_var e = case stripTicksTopE isSourceBreakpoint e of
      Core.Var v -> v `elemVarSet` strict_subvars
      _          -> False
    go e@(Core.App _ _)
      | (Core.Var hd, args) <- Core.collectArgs e
      , hd == target
      = any is_strict_var [a | a <- args, not (Core.isTypeArg a)]
        && all go args
    go (Core.Var v)        = v /= target
    go (Core.App f a)      = go f && go a
    go (Core.Lam b e)      = b == target || go e
    go (Core.Let bind e)   = case bind of
      Core.NonRec b r -> go r && (b == target || go e)
      Core.Rec ps     -> any ((== target) . fst) ps || (all (go . snd) ps && go e)
    go (Core.Case s b _ as) =
      go s && (b == target || all (\(Core.Alt _ bs r) -> target `elem` bs || go r) as)
    go (Core.Cast e _)     = go e
    go (Core.Tick _ e)     = go e
    go _                   = True

-- | Non-constructor callees in a rule RHS that are not called strictly on a
-- constructor-matched subterm of the LHS. Used to reject mutually cycling
-- rewrite rules (for example @f x = g x@ together with @g x = f x@).
ruleNonDecreasingTargets :: VarSet -> Core.CoreExpr -> Core.CoreExpr -> [Name]
ruleNonDecreasingTargets rigid lhs rhs =
    [ idName v
    | v <- exprSomeFreeVarsList keep rhs
    , isEmptyVarSet strict_subvars || not (allCallsStrictSubterm v strict_subvars rhs) ]
  where
    keep u = isId u && not (u `elemVarSet` rigid) && isNothing (isDataConId_maybe u)
    strict_subvars = case Core.collectArgs (stripTicksTopE isSourceBreakpoint lhs) of
      (_, lhs_args) -> ruleStrictSubvars lhs_args

-- | Names participating in a cycle of non-decreasing active rewrite rules.
nonDecreasingRuleCycleNodes :: [(Name, [Name])] -> NameSet
nonDecreasingRuleCycleNodes edges =
    mkNameSet
      [ n
      | CyclicSCC ns <- stronglyConnCompFromEdgedVerticesUniq
          [ DigraphNode n n (nonDetEltsUniqSet dsts)
          | (n, dsts) <- nonDetNameEnvElts grouped ]
      , n <- ns ]
  where
    grouped = foldl' (\acc (src, dsts) ->
                        extendNameEnv_C (\(_, a) (_, b) -> (src, unionNameSets [a, b]))
                                        acc src (src, mkNameSet dsts))
                     emptyNameEnv edges

-- | Verify a single 'CoreRule' equationally under checked source definitions.
-- See Note [Equational verification of user rewrite rules].
verifyCoreRuleEquationalWith
  :: (Id -> Maybe Type -> TcM (Maybe Core.CoreExpr))
  -> NameEnv (Id, Core.CoreExpr) -> CoreRule -> TcM Bool
verifyCoreRuleEquationalWith _ _ BuiltinRule{} = pure False
verifyCoreRuleEquationalWith obtain local_defs Rule{ ru_fn = fn_name, ru_bndrs = bndrs, ru_args = args, ru_rhs = rhs }
  | not (all validEquationalRuleBinder bndrs) = pure False
  | otherwise = do
      mb_fn <- lookupRuleFn local_defs fn_name
      case mb_fn of
        Just fn_id
          | case idDetails fn_id of { WithheldBodyId -> False; _ -> True } -> do
              let lhs = Core.mkApps (Core.Var fn_id) args
              if exprType lhs `eqType` exprType rhs
                 && isLiftedTypeKind (typeKind (exprType lhs))
                 && isNonLoopingRule lhs rhs
                then do
                  depth <- reductionDepth <$> getDynFlags
                  let limit = min depth (mkIntWithInf 1024)
                      rigid = mkVarSet (filter isId bndrs)
                      fresh ty = (\u -> mkSysLocal (fsLit "rv") u manyDataConTy ty) <$> newUnique
                  openExprEqM limit obtain fresh rigid lhs rhs
                else pure False
        _ -> pure False

-- | Verify a single local 'LRuleDecl' equationally and return the non-constructor
-- identifiers referenced in its left-hand and right-hand sides, together with
-- non-decreasing rule-dependency edges for cycle detection.
-- See Note [Equational verification of user rewrite rules].
verifyLocalHsRuleEquational :: NameEnv (Id, Core.CoreExpr) -> LRuleDecl GhcTc -> TcM (Bool, [Id], Maybe (Name, [Name]))
verifyLocalHsRuleEquational _ (L _ HsRule{ rd_act = act })
  | isNeverActive act = pure (True, [], Nothing)
verifyLocalHsRuleEquational local_defs rule
  | hasPendingTypedSplice rule || hasExprHole rule = pure (False, [], Nothing)
  | otherwise = tryTcDiscardingErrs (pure (False, [], Nothing)) $ do
      (_, _, _, _, _, zonked_rules, _) <- withReadOnlyFinalZonk $ zonkTopDecls emptyBag [] [rule] [] [] []
      case zonked_rules of
        [L _ HsRule{ rd_bndrs = RuleBndrs{ rb_ext = bndrs }, rd_lhs = lhs_hs, rd_rhs = rhs_hs }]
          | all validEquationalRuleBinder bndrs -> do
              -- See Note [No pattern-match checks in certification]
              (msgs, mb_pair) <- initDsTcNoPmCheck $ (,) <$> dsLExpr lhs_hs <*> dsLExpr rhs_hs
              case mb_pair of
                Just (lhs_core, rhs_core)
                  | not (errorsFound msgs)
                  , exprType lhs_core `eqType` exprType rhs_core
                  , isLiftedTypeKind (typeKind (exprType lhs_core))
                  , isNonLoopingRule lhs_core rhs_core -> do
                      obtain <- mkRuleDefinitionProvider local_defs
                      depth <- reductionDepth <$> getDynFlags
                      let limit = min depth (mkIntWithInf 1024)
                          rigid = mkVarSet (filter isId bndrs)
                          fresh ty = (\u -> mkSysLocal (fsLit "rv") u manyDataConTy ty) <$> newUnique
                          callees = [ v | e <- [lhs_core, rhs_core]
                                        , v <- exprSomeFreeVarsList isId e
                                        , not (v `elemVarSet` rigid)
                                        , isNothing (isDataConId_maybe v) ]
                          mb_edge = case Core.collectArgs (stripTicksTopE isSourceBreakpoint lhs_core) of
                            (Core.Var hd, _) -> Just (idName hd, ruleNonDecreasingTargets rigid lhs_core rhs_core)
                            _                -> Nothing
                      ok <- openExprEqM limit obtain fresh rigid lhs_core rhs_core
                      pure (ok, callees, if ok then mb_edge else Nothing)
                _ -> pure (False, [], Nothing)
        _ -> pure (False, [], Nothing)

-- | Check that every active rule reachable from @roots@ through checked
-- definitions (including interface type-eval bodies and source-table Core
-- templates) and active rules is either trusted or equationally verified.
-- See Note [Equational verification of user rewrite rules].
verifyRuleClosure :: UnitState -> RuleEnv -> NameSet -> NameEnv (Id, Core.CoreExpr) -> NameSet -> [Id] -> TcM Bool
verifyRuleClosure units visible unloaded local_defs unverified_local roots
  | null roots = pure True
  | otherwise = do
      obtain <- mkRuleDefinitionProvider local_defs
      verifyRuleClosureWith obtain units visible unloaded local_defs unverified_local roots

verifyRuleClosureWith
  :: (Id -> Maybe Type -> TcM (Maybe Core.CoreExpr))
  -> UnitState -> RuleEnv -> NameSet -> NameEnv (Id, Core.CoreExpr) -> NameSet -> [Id] -> TcM Bool
verifyRuleClosureWith obtain units visible unloaded local_defs unverified_local roots
  | null roots = pure True
  | otherwise = do
      reached <- reachM emptyVarSet roots
      ok_rules <- allM check_id reached
      if not ok_rules
        then pure False
        else do
          let edges =
                [ (fn_name, ruleNonDecreasingTargets (mkVarSet (filter isId bndrs)) (Core.mkApps (Core.Var v) args) rhs)
                | v <- reached
                , r@Rule{ ru_fn = fn_name, ru_bndrs = bndrs, ru_args = args, ru_rhs = rhs } <- activeMapperRules visible v
                , not (trustedClosedRule units r) ]
          pure (isEmptyNameSet (nonDecreasingRuleCycleNodes edges))
  where
    keep u = isId u && isNothing (isDataConId_maybe u)
    reachM _ [] = pure []
    reachM seen (v : vs)
      | v `elemVarSet` seen = reachM seen vs
      | otherwise = do
          mb_def <- obtain v Nothing
          let def_callees = maybe [] (exprSomeFreeVarsList keep) mb_def
              rule_callees =
                [ u | Rule{ ru_bndrs = bndrs, ru_args = args, ru_rhs = rhs, ru_act = act }
                        <- getRules visible (globaliseId v)
                    , not (isNeverActive act)
                    , let bound = mkVarSet bndrs
                    , e <- rhs : args
                    , u <- exprSomeFreeVarsList keep e
                    , not (u `elemVarSet` bound) ]
          rest <- reachM (extendVarSet seen v) (def_callees ++ rule_callees ++ vs)
          pure (v : rest)
    check_id v
      | idName v `elemNameSet` unloaded || idName v `elemNameSet` unverified_local = pure False
      | otherwise = allM check_rule (activeMapperRules visible v)
    check_rule r
      | trustedClosedRule units r = pure True
      | otherwise = verifyCoreRuleEquationalWith obtain local_defs r

-- | Check whether a single 'CoreRule' is trusted or equationally verified
-- together with the transitive closure of functions reachable from its
-- left-hand side, right-hand side, and head definition.
coreRuleTrustedOrVerified :: UnitState -> RuleEnv -> NameSet -> NameEnv (Id, Core.CoreExpr) -> NameSet -> CoreRule -> TcM Bool
coreRuleTrustedOrVerified units visible unloaded local_defs unverified_local rule
  | trustedClosedRule units rule = pure True
  | Rule{ ru_fn = fn_name, ru_bndrs = bndrs, ru_args = args, ru_rhs = rhs } <- rule = do
      obtain <- mkRuleDefinitionProvider local_defs
      ok <- verifyCoreRuleEquationalWith obtain local_defs rule
      if not ok
        then pure False
        else do
          let bset = mkVarSet bndrs
              keep u = isId u && isNothing (isDataConId_maybe u)
              callees = [ v | e <- rhs : args
                            , v <- exprSomeFreeVarsList keep e
                            , not (v `elemVarSet` bset) ]
          mb_fn <- lookupRuleFn local_defs fn_name
          fn_callees <- case mb_fn of
            Just fn_id -> maybe [] (exprSomeFreeVarsList keep) <$> obtain fn_id Nothing
            Nothing    -> pure []
          verifyRuleClosureWith obtain units visible unloaded local_defs unverified_local
            (fn_callees ++ callees)
  | otherwise = pure False

-- | Return the subset of active local rules that fail equational verification
-- (directly or via an unverified callee in their right-hand side).
unverifiedLocalRules :: UnitState -> RuleEnv -> NameSet -> NameEnv (Id, Core.CoreExpr) -> [LRuleDecl GhcTc] -> TcM [LRuleDecl GhcTc]
unverifiedLocalRules _ _ _ _ [] = pure []
unverifiedLocalRules units visible unloaded local_defs rules = do
  checked <- forM rules $ \r -> do
    (ok, callees, mb_edge) <- verifyLocalHsRuleEquational local_defs r
    pure (r, ok, callees, mb_edge)
  let local_edges = [ e | (_, True, _, Just e) <- checked ]
      visible_edges =
        [ (fn_name, ruleNonDecreasingTargets (mkVarSet (filter isId bndrs)) (Core.mkApps (Core.Var v) args) rhs)
        | (_, True, callees, _) <- checked
        , v <- callees
        , r@Rule{ ru_fn = fn_name, ru_bndrs = bndrs, ru_args = args, ru_rhs = rhs } <- activeMapperRules visible v
        , not (trustedClosedRule units r) ]
      cyclic_heads = nonDecreasingRuleCycleNodes (local_edges ++ visible_edges)
      checked' =
        [ (r, ok && maybe True (\(h, _) -> not (h `elemNameSet` cyclic_heads)) mb_edge, callees)
        | (r, ok, callees, mb_edge) <- checked ]
      go bad_owners = do
        bad_next <- fmap catMaybes $ forM checked' $ \(r, ok, callees) ->
          if not ok
            then pure (Just r)
            else do
              callees_ok <- verifyRuleClosure units visible unloaded local_defs bad_owners callees
              pure (if callees_ok then Nothing else Just r)
        let bad_next_owners = sourceRuleOwners bad_next
        if bad_next_owners == bad_owners
          then pure bad_next
          else go bad_next_owners
      init_bad = sourceRuleOwners [r | (r, ok, _) <- checked', not ok]
  go init_bad

-- | Return the owners of active local rules that fail equational verification.
unverifiedLocalRuleOwners :: TcGblEnv -> Maybe Name -> [LRuleDecl GhcTc] -> TcM NameSet
unverifiedLocalRuleOwners env arg rules
  | isEmptyNameSet (sourceRuleOwnersAt arg rules) = pure emptyNameSet
  | otherwise = do
      units <- hsc_units <$> getTopEnv
      visible <- visibleSourceMethodRules env
      unloaded <- unloadedSourceRuleHeads env
      local_defs <- desugarLocalDefsForRuleCheck env
      bad <- unverifiedLocalRules units visible unloaded local_defs rules
      pure (sourceRuleOwnersAt arg bad)

-- | Like 'unverifiedLocalRuleOwners', zonking type arguments for first-arg matching.
unverifiedLocalRuleOwnersAtTc :: UnitState -> RuleEnv -> NameSet -> NameEnv (Id, Core.CoreExpr) -> Maybe Name -> [LRuleDecl GhcTc] -> TcM NameSet
unverifiedLocalRuleOwnersAtTc units visible unloaded local_defs arg rules = do
  raw <- sourceRuleOwnersAtTc arg rules
  if isEmptyNameSet raw
    then pure emptyNameSet
    else do
      bad <- unverifiedLocalRules units visible unloaded local_defs rules
      sourceRuleOwnersAtTc arg bad

-- | Check whether an imported/visible function has an active rule at @first@ / @checked@
-- that is neither trusted nor equationally verified.
hasUnverifiedSourceMethodRuleAtArgs
  :: UnitState -> RuleEnv -> NameSet -> NameEnv (Id, Core.CoreExpr) -> NameSet
  -> Maybe Name -> SourceProofArgs -> Id -> TcM Bool
hasUnverifiedSourceMethodRuleAtArgs units visible unloaded local_defs unverified_local first checked fun
  | not (hasSourceMethodRuleAtArgs visible first checked fun) = pure False
  | otherwise = anyM unverified_rule (getRules visible (globaliseId fun))
  where
    applies BuiltinRule{} = False
    applies Rule{ru_rough = Just other : _, ru_args = Core.Type ty : _}
      | Just actual <- first, actual /= other
      , Just (tc, _) <- tcSplitTyConApp_maybe ty
      , tyConName tc == other, isGenerativeTyCon tc Nominal = False
    applies Rule{ru_args = args}
      | not (null checked)
      , dictionary : values <- filter (not . Core.isTypeArg) args
      , not (Core.isTyCoArg dictionary), isPredTy (exprType dictionary), not (any Core.isTyCoArg values)
      , sourceProofArgsApart checked (closedSourceProofArgs (map Just values)) = False
    applies rule = not (isAutoRule rule || isNeverActive (ruleActivation rule))

    unverified_rule rule
      | not (applies rule) = pure False
      | otherwise = not <$> coreRuleTrustedOrVerified units visible unloaded local_defs unverified_local rule

hasUnverifiedSourceMethodRule :: UnitState -> RuleEnv -> NameSet -> NameEnv (Id, Core.CoreExpr) -> NameSet -> Id -> TcM Bool
hasUnverifiedSourceMethodRule units visible unloaded local_defs unverified_local =
  hasUnverifiedSourceMethodRuleAtArgs units visible unloaded local_defs unverified_local Nothing []

hasUnverifiedSourceMethodRuleAt :: UnitState -> RuleEnv -> NameSet -> NameEnv (Id, Core.CoreExpr) -> NameSet -> Maybe Name -> Id -> TcM Bool
hasUnverifiedSourceMethodRuleAt units visible unloaded local_defs unverified_local first =
  hasUnverifiedSourceMethodRuleAtArgs units visible unloaded local_defs unverified_local first []

-- | Monadic extension of 'finalCoreRuleConflict' that accepts untrusted user
-- rules verified equationally across the reachable closure.
-- See Note [Equational verification of user rewrite rules].
finalCoreRuleConflictM
  :: UnitState -> RuleEnv -> NameSet -> NameEnv (Id, Core.CoreExpr) -> NameSet -> Id
  -> TcM (Maybe RetainedQuantificationError)
finalCoreRuleConflictM units visible unloaded local_defs unverified_local owner =
  case finalCoreRuleConflict units visible unloaded unverified_local owner of
    Nothing -> pure Nothing
    Just conflict@(RetainedFinalCoreRulesEnabled _ []) -> pure (Just conflict)
    Just conflict
      | idName owner `elemNameSet` unloaded || idName owner `elemNameSet` unverified_local ->
          pure (Just conflict)
      | otherwise -> do
          ok <- verifyRuleClosure units visible unloaded local_defs unverified_local [owner]
          pure (if ok then Nothing else Just conflict)

recordSourceMethodUse :: Id -> Id -> Id -> TcM ()
recordSourceMethodUse dfun selector target = do
    extra_helpers <- case idDetails target of
      CheckedClosureSourceTableId _ _ hs -> catMaybes <$> traverse tcLookupIdMaybe hs
      _ -> pure []
    recordSourceUses (sourceMethodOps dfun selector target ++ [(h, Nothing) | h <- extra_helpers])
    captureSourceMethodProof dfun selector target ([], extra_helpers)

-- | Record active-RULE dependencies for subclass 'DFunId's and superclass
-- selectors traversed when 'ClassAppMethod' reduces through a subclass
-- dictionary. See Note [Verifying subclass superclass slots for ClassAppMethod].
recordSourceDFunUses :: [Id] -> TcM ()
recordSourceDFunUses []  = pure ()
recordSourceDFunUses ids = do
    recordSourceUses [(v, Nothing) | v <- ids]
    env <- getGblEnv
    updTcRef (tcg_source_check env) $ \s ->
      let state = scs_rule_uses s
      in case sourceProofSignature state of
           Just owner ->
             let new_deps = [(idName v, Nothing, False, []) | v <- ids]
                 !defs' = extendNameEnv_C (++) (sourceProofDefinitions state) owner new_deps
             in s { scs_rule_uses = state { sourceProofDefinitions = defs' } }
           Nothing -> s

captureSourceMethodProof :: Id -> Id -> Id -> (SourceProofArgs, [Id]) -> TcM ()
captureSourceMethodProof dfun selector target (checked, leaves) = do
    env <- getGblEnv
    let ops = sourceMethodOps dfun selector target
        closure_hs = case idDetails target of
          CheckedClosureSourceTableId _ _ hs -> hs
          _ -> []
    updTcRef (tcg_source_check env) $ \s ->
      let state = scs_rule_uses s
      in case sourceProofSignature state of
           Just owner ->
             let new_deps = [(idName v, first, finalCoreMapperOwner v, if v == selector then checked else []) | (v, first) <- ops]
                            ++ [(idName v, Nothing, False, []) | v <- leaves]
                            ++ [(h, Nothing, False, []) | h <- closure_hs]
                 !defs' = extendNameEnv_C (++) (sourceProofDefinitions state) owner new_deps
             in s { scs_rule_uses = state { sourceProofDefinitions = defs' } }
           Nothing -> s

withSourceProofSignature :: Maybe Name -> TcM a -> TcM a
withSourceProofSignature (Just owner) action | isExternalName owner = do
    enabled <- xoptM LangExt.DependentTypes
    if not enabled then action else do
      env <- getGblEnv
      let check_ref = tcg_source_check env
      before_sc <- readTcRef check_ref
      let before = scs_rule_uses before_sc
      updTcRef check_ref $ \s ->
        s { scs_rule_uses = (scs_rule_uses s) { sourceProofSignature = Just owner } }
      mb_res <- attemptM action
      case mb_res of
        Just result -> do
          updTcRef check_ref $ \s ->
            s { scs_rule_uses = (scs_rule_uses s) { sourceProofSignature = sourceProofSignature before } }
          pure result
        Nothing -> do
          updTcRef check_ref $ \s ->
            s { scs_rule_uses = before
              , scs_checked_source_uses = scs_checked_source_uses before_sc
              , scs_checked_family_uses = scs_checked_family_uses before_sc }
          failM
withSourceProofSignature _ action = action

recordSourceProofAliasUse :: Maybe Name -> TyCon -> TcM ()
recordSourceProofAliasUse owner tc
  | deps@(_ : _) <- synTyConSourceProofRules tc = do
      env <- getGblEnv
      updTcRef (tcg_source_check env) $ \s ->
        let state = scs_rule_uses s
        in case owner <|> sourceProofSignature state of
             Just name | isExternalName name ->
               let !defs' = extendNameEnv_C (++) (sourceProofDefinitions state) name deps
               in s { scs_rule_uses = state { sourceProofDefinitions = defs' } }
             _ -> s
  | otherwise = pure ()

sourceProofRulesFor :: Name -> TcM [SourceProofRule]
sourceProofRulesFor name = do
    env <- getGblEnv
    defs <- sourceProofDefinitions . scs_rule_uses <$> readTcRef (tcg_source_check env)
    pure (stableSourceProofRules (fromMaybe [] (lookupNameEnv defs name)))

takeSourceProofRulesFor :: Name -> TcM [SourceProofRule]
takeSourceProofRulesFor name = do
    rules <- sourceProofRulesFor name
    unless (null rules) $ do
      env <- getGblEnv
      updTcRef (tcg_source_check env) $ \s ->
        let state = scs_rule_uses s
            !defs' = delFromNameEnv (sourceProofDefinitions state) name
        in s { scs_rule_uses = state { sourceProofDefinitions = defs' } }
    pure rules

checkAndInstallSourceProofs :: TcGblEnv -> TcM TcGblEnv
checkAndInstallSourceProofs env = do
    state <- scs_rule_uses <$> readTcRef (tcg_source_check env)
    let occurrences = sourceProofOccurrences state
        imported = mkNameEnv [(name, ops) | (name, _, ops) <- occurrences]
        rhs_proofs = mkNameEnv
          [ (idName owner, deps)
          | not (null occurrences)
          , bind@(L loc _) <- tcg_binds env, Just owner <- [signed_owner (unLoc bind)]
          , let deps = concat [ops | (_, site, ops) <- occurrences, site `isSubspanOf` locA loc]
          , not (null deps) ]
        definitions = plusNameEnv_C (++) rhs_proofs (plusNameEnv_C (++) (sourceProofDefinitions state) imported)
    rewriting <- goptM Opt_EnableRewriteRules
    when (rewriting && not (null occurrences)) $ do
      units <- hsc_units <$> getTopEnv
      visible <- visibleSourceMethodRules env
      unloaded <- unloadedSourceRuleHeads env
      local_defs_ref <- newTcRef Nothing
      let get_local_defs = do
            cached <- readTcRef local_defs_ref
            case cached of
              Just defs -> pure defs
              Nothing   -> do
                defs <- desugarLocalDefsForRuleCheck env
                updTcRef local_defs_ref (const (Just defs))
                pure defs
      conflicts <- forM (reverse occurrences) $ \(_, loc, ops) -> do
        conflict <- listToMaybe . catMaybes <$> traverse (changed units visible unloaded get_local_defs) ops
        forM_ conflict (\reason -> setSrcSpan loc (addErr (TcRnRetainedQuantificationError reason)))
        pure conflict
      when (all isNothing conflicts) (recordCommittedHomeRules env)
    if isEmptyNameEnv definitions then pure env else do
      let bindings = fromOL (tcg_dus env)
          exports = availsToNameSet (tcg_exports env)
          close_uses v = foldr add_uses (unitNameSet (idName v)) bindings
          add_uses (Just defs, uses) needed | defs `intersectsNameSet` needed = uses `unionNameSet` needed
          add_uses _ needed = needed
          proof_id v
            | not rewriting, isOpaquePragma (idInlinePragma v), idName v `elemNameSet` sourceProofClosedResults state = Nothing
            | idName v `elemNameSet` exports
            , let deps = concatMap (\nm -> fromMaybe [] (lookupNameEnv definitions nm)) (nameSetElemsStable (close_uses v))
            , not (null deps) = Just (setIdInfo v (setSourceProofRuleInfo (idInfo v) (stableSourceProofRules deps)))
            | otherwise = Nothing
          types = tcg_type_env env
      pure env { tcg_type_env = extendTypeEnvWithIds types (mapMaybe proof_id (typeEnvIds types)) }
  where
    -- The function of a binding with a signature, or of a stand-in for it.
    -- See Note [Stand-in for a reused definition] in GHC.Hs.Expr.
    signed_owner (XHsBindsLR (AbsBinds { abs_sig = True, abs_exports = [ABE { abe_poly = owner }] })) = Just owner
    signed_owner (VarBind { var_id = owner, var_rhs = L _ (XExpr ReusedDefinitionTc{}) }) = Just owner
    signed_owner _ = Nothing

    changed units visible unloaded get_local_defs (owner, arg, mapper, checked) = do
      let relevant = filter (not . localSourceRuleApart owner checked) (tcg_rules env)
      raw_local <- sourceRuleOwnersAtTc arg relevant
      unverified_local <- if isEmptyNameSet raw_local && isEmptyNameSet (sourceRuleOwners relevant)
        then pure emptyNameSet
        else do
          local_defs <- get_local_defs
          unverifiedLocalRuleOwnersAtTc units visible unloaded local_defs arg relevant
      let conflict = Just (RetainedFinalCoreRulesEnabled owner [])
      if owner `elemNameSet` unverified_local then pure conflict else
        if mapper then do
          worker <- tcLookupIdMaybe owner
          unverified_all <- if isEmptyNameSet (sourceRuleOwners relevant)
            then pure emptyNameSet
            else do
              local_defs <- get_local_defs
              sourceRuleOwners <$> unverifiedLocalRules units visible unloaded local_defs relevant
          let helper_rules = unverified_all `minusNameSet` unitNameSet owner
          case worker of
            Just v | finalCoreMapperOwner v, checked == [SourceProofUnknown] ->
                       either Just (const Nothing) <$> checkedAppendFusionRules visible unloaded helper_rules v
                   | finalCoreMapperOwner v -> do
                       case finalCoreRuleConflict units visible unloaded helper_rules v of
                         Nothing -> pure Nothing
                         Just _ -> do
                           local_defs <- get_local_defs
                           finalCoreRuleConflictM units visible unloaded local_defs helper_rules v
            _ -> pure conflict
        else if owner `elemNameSet` unloaded then pure conflict else do
          let dummy = mkVanillaGlobal owner liftedTypeKind
          if not (hasSourceMethodRuleAtArgs visible arg checked dummy)
            then pure Nothing
            else do
              local_defs <- get_local_defs
              unverified <- hasUnverifiedSourceMethodRuleAtArgs units visible unloaded local_defs unverified_local arg checked dummy
              pure (if unverified then conflict else Nothing)

stableSourceProofRules :: [SourceProofRule] -> [SourceProofRule]
stableSourceProofRules = nubBy (==) . sortBy (\(a, b, c, args) (d, e, f, other) ->
    stableNameCmp a d <> cmpArg b e <> compare c f <> compare (map (fmap nameStableString) args) (map (fmap nameStableString) other))
  where
    cmpArg Nothing Nothing   = EQ
    cmpArg Nothing _         = LT
    cmpArg _ Nothing         = GT
    cmpArg (Just a) (Just b) = stableNameCmp a b

{- Note [Select the dictionary for a promoted method]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Promoted class selectors (`fmap`, `foldr`, `(==)`, `compare`, and multi-parameter
or superclass-bearing methods) resolve their unique visible dictionary (`DFunId`)
from the receiver or operand domain, verify apartness of all competing instances,
and hand the instantiated predicate back to `GHC.Tc.Gen.HsType` so lexical Givens
and active `RULES` on the selector, `DFunId`, and worker are checked together.
-}

-- | Resolved plan for reducing a ground class-method application through
-- certified source-table closed type families (including polymorphic,
-- constrained, and multi-parameter instances).
data SourceMethodPlan = SourceMethodPlan
  { smp_expected   :: ExpectedSourceDFun
  , smp_predicate  :: PredType
  , smp_predicates :: [PredType]
  , smp_uses       :: [(Id, Id, Id)]
  , smp_table      :: TyCon
  , smp_prefix     :: [Type]
  }

-- | Record the methods and additional dictionary functions used by a plan.
recordSourceMethodPlan :: SourceMethodPlan -> TcM ()
recordSourceMethodPlan plan = do
  forM_ (smp_uses plan) $ \(dfun, selector, target) -> recordSourceMethodUse dfun selector target
  let recorded = mkNameSet [idName dfun | (dfun, _, _) <- smp_uses plan]
      ExpectedSourceDFun _ context = smp_expected plan
      additional (ExpectedSourceDFun dfun subs) =
        [dfun | not (idName dfun `elemNameSet` recorded)] ++ concatMap additional subs
  recordSourceDFunUses (concatMap additional context)

-- | Canonical method selector for a constraint in a certified constrained
-- instance: the same method for the same class, or the unique method of a
-- single-method class.
canonicalSubMethod :: Class -> Id -> Class -> Maybe Id
canonicalSubMethod parent_cls parent_sel sub_cls
  | sub_cls == parent_cls     = Just parent_sel
  | [m] <- classMethods sub_cls = Just m
  | otherwise                 = Nothing

-- | Recursively resolve a ground class-method application @sel \@pred_args@
-- through certified source-table instances (monomorphic, polymorphic,
-- constrained, or multi-parameter).
lookupSourceClassMethod :: Id -> [Type] -> TcM (Maybe SourceMethodPlan)
lookupSourceClassMethod = resolve_method 16
  where
    resolve_method :: Int -> Id -> [Type] -> TcM (Maybe SourceMethodPlan)
    resolve_method depth selector pred_args
      | depth <= 0 = pure Nothing
      | Just cls <- isClassOpId_maybe selector
      , equalLength pred_args (classTyVars cls)
      , all (\t -> noFreeVarsOfType t && isTyFamFree t) pred_args = do
          insts <- tcGetInstEnvs
          env   <- getGblEnv
          case lookupUniqueInstEnv insts cls pred_args of
            Right (inst, inst_ty_args)
              | not (isIncoherent inst) -> do
                  mb_dfun <- lookupInstalledOrGlobalId env (idName (instanceDFunId inst))
                  case mb_dfun of
                    Just dfun
                      | Just (dfun_tvs, dfun_theta, dfun_cls, dfun_head_args) <- splitSourceDFunTy (varType dfun)
                      , dfun_cls == cls
                      , equalLength dfun_tvs inst_ty_args
                      , let predicate = mkClassPred cls pred_args
                      , substTyWith dfun_tvs inst_ty_args (mkClassPred cls dfun_head_args) `eqType` predicate
                      , Just target_name <- sourceMethodTarget_maybe dfun selector -> do
                          mb_worker <- lookupInstalledOrGlobalId env target_name
                          case mb_worker of
                            Just worker
                              | Just table <- sourceTableId_maybe worker -> do
                                  let sub_preds = map (substTyWith dfun_tvs inst_ty_args) dfun_theta
                                      method_ty = classMethodInstTy selector pred_args
                                      matches prefix = tyConArity table > length prefix
                                        && piResultTys (tyConKind table) prefix `eqType` method_ty
                                      plan expected preds uses prefix = SourceMethodPlan
                                        { smp_expected   = ExpectedSourceDFun dfun expected
                                        , smp_predicate  = predicate
                                        , smp_predicates = predicate : preds
                                        , smp_uses       = (dfun, selector, worker) : uses
                                        , smp_table      = table
                                        , smp_prefix     = prefix }
                                      (_, _, result) = splitPiTys method_ty
                                  -- See Note [Type-valued instance methods].
                                  if not (null sub_preds) && matches inst_ty_args && tcIsLiftedTypeKind result
                                    then do
                                      subs <- sequence <$> forM sub_preds (\pred_ty ->
                                        case getClassPredTys_maybe pred_ty of
                                          Just (sub_cls, sub_args) -> resolveSourceDFun (depth - 1) sub_cls sub_args
                                          Nothing -> pure Nothing)
                                      pure $ do
                                        resolved <- subs
                                        preds <- concat <$> traverse resolvedSourcePredicates resolved
                                        pure (plan (map toExpectedSourceDFun resolved) preds [] inst_ty_args)
                                    else do
                                      mb_subs <- sequence <$> forM sub_preds (\sub_pred ->
                                        case getClassPredTys_maybe sub_pred of
                                          Just (sub_cls, sub_args)
                                            | Just sub_sel <- canonicalSubMethod cls selector sub_cls ->
                                                resolve_method (depth - 1) sub_sel sub_args
                                          _ -> pure Nothing)
                                      pure $ do
                                        sub_plans <- mb_subs
                                        let cb_tys = [ mkTyConApp (smp_table sp) (smp_prefix sp) | sp <- sub_plans ]
                                            prefix = inst_ty_args ++ cb_tys
                                        guard (matches prefix)
                                        pure (plan (map smp_expected sub_plans) (concatMap smp_predicates sub_plans)
                                                   (concatMap smp_uses sub_plans) prefix)
                            _ -> pure Nothing
                    _ -> pure Nothing
            _ -> pure Nothing
      | otherwise = pure Nothing

-- | Resolved ground 'DFunId' tree carrying instantiated type arguments so
-- superclass dictionary slots can be extracted from 'DFunUnfolding's.
data ResolvedSourceDFun = ResolvedSourceDFun
  { rsd_dfun    :: Id
  , rsd_ty_args :: [Type]
  , rsd_args    :: [ResolvedSourceDFun]
  }

toExpectedSourceDFun :: ResolvedSourceDFun -> ExpectedSourceDFun
toExpectedSourceDFun (ResolvedSourceDFun dfun _ args)
  = ExpectedSourceDFun dfun (map toExpectedSourceDFun args)

eqExpectedSourceDFun :: ExpectedSourceDFun -> ExpectedSourceDFun -> Bool
eqExpectedSourceDFun (ExpectedSourceDFun d1 as1) (ExpectedSourceDFun d2 as2)
  = d1 == d2 && equalLength as1 as2 && and (zipWith eqExpectedSourceDFun as1 as2)

collectResolvedDFuns :: ResolvedSourceDFun -> [Id]
collectResolvedDFuns (ResolvedSourceDFun dfun _ args)
  = dfun : concatMap collectResolvedDFuns args

-- | Collect the instantiated predicates of a resolved dictionary tree.
resolvedSourcePredicates :: ResolvedSourceDFun -> Maybe [PredType]
resolvedSourcePredicates (ResolvedSourceDFun dfun inst_args subs) = do
  (tvs, _, cls, args) <- splitSourceDFunTy (varType dfun)
  guard (equalLength tvs inst_args)
  rest <- concat <$> traverse resolvedSourcePredicates subs
  pure (mkClassPred cls (substTyWith tvs inst_args <$> args) : rest)

-- | Recursively resolve a ground class predicate to its 'ResolvedSourceDFun'.
resolveSourceDFun :: Int -> Class -> [Type] -> TcM (Maybe ResolvedSourceDFun)
resolveSourceDFun depth cls pred_args
  | depth <= 0 = pure Nothing
  | equalLength pred_args (classTyVars cls)
  , all (\t -> noFreeVarsOfType t && isTyFamFree t) pred_args = do
      insts <- tcGetInstEnvs
      env   <- getGblEnv
      case lookupUniqueInstEnv insts cls pred_args of
        Right (inst, inst_ty_args)
          | not (isIncoherent inst) -> do
              mb_dfun <- lookupInstalledOrGlobalId env (idName (instanceDFunId inst))
              case mb_dfun of
                Just dfun
                  | Just (dfun_tvs, dfun_theta, dfun_cls, dfun_head_args) <- splitSourceDFunTy (varType dfun)
                  , dfun_cls == cls
                  , equalLength dfun_tvs inst_ty_args
                  , substTyWith dfun_tvs inst_ty_args (mkClassPred cls dfun_head_args) `eqType` mkClassPred cls pred_args -> do
                      let sub_preds = map (substTyWith dfun_tvs inst_ty_args) dfun_theta
                      mb_subs <- sequence <$> forM sub_preds (\sub_pred ->
                        case getClassPredTys_maybe sub_pred of
                          Just (sub_cls, sub_args) -> resolveSourceDFun (depth - 1) sub_cls sub_args
                          Nothing                  -> pure Nothing)
                      pure (ResolvedSourceDFun dfun inst_ty_args <$> mb_subs)
                _ -> pure Nothing
        _ -> pure Nothing
  | otherwise = pure Nothing

-- | Recursively resolve a ground class predicate to its expected 'DFunId' tree
-- for 'DE_SourceMethod' verification.
lookupSourceDFunTree :: Class -> [Type] -> TcM (Maybe ExpectedSourceDFun)
lookupSourceDFunTree cls pred_args = fmap toExpectedSourceDFun <$> resolveSourceDFun 16 cls pred_args

{- Note [Verifying subclass superclass slots for ClassAppMethod]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
When 'ClassAppMethod' reduces @sel \@insts dict_l op@ where @dict_l@ has a
strict subclass type @SubCls sub_insts@, two distinct instance lookups occur:

1. @plan <- lookupSourceClassMethod sel insts@ resolves @SuperCls insts@ in
   the current module's 'InstEnv' to @smp_expected plan@.
2. @dict_l@ solves to the subclass instance @SubCls sub_insts@, which carries
   the superclass dictionary compiled into its 'DFunUnfolding' or its
   @ghc.type-eval-bodies.v1@ body at @-O0@.

With orphan or overlapping instances across modules, the superclass dictionary
carried by the subclass 'DFunId' can differ from @smp_expected plan@. If
'ClassAppMethod' checked only that @dict_l@ solved to the subclass 'DFunId',
it would reduce @sel@ using one instance while runtime code extracted the
method from another instance.

'lookupSourceSubDFunTreeForSuper' closes this hole:
- It extracts the innermost-first superclass selector chain from the Core
  projection expression returned by 'Core.projectUniqueClassDict'.
- For each selector step, it projects the corresponding superclass slot from
  the current 'DFunId'\'s 'DFunUnfolding' (or, for an imported 'DFunId'
  compiled at @-O0@ without a 'DFunUnfolding', its @ghc.type-eval-bodies.v1@
  Core body), instantiating its type and context dictionary binders with the
  resolved arguments, and evaluates the slot expression.
- When the Simplifier inlines a superclass 'DFunId' into a dictionary
  constructor application or newtype cast (for example,
  @C:Size \@Bool $fSizeBool_$csize@), it projects intermediate superclass
  slots directly from the constructor fields and checks that the final @sel@
  slot matches the certified method worker of @expected_super@ and its
  sub-dictionary tree.
- For a local 'DFunId' in the current module that does not yet have a
  'DFunUnfolding', it admits only (a) a unique context-predicate passthrough
  in @dfun_theta@ or (b) a monomorphic local instance resolved in the same
  'InstEnv'. Any other case fails closed with 'Nothing'.
- Finally, it checks that the extracted superclass matches @expected_super@,
  and returns all traversed subclass 'DFunId's and superclass selectors so the
  caller records their active-RULE dependencies.
-}

data ExtractedSuperDict
  = ExtractedDFun ResolvedSourceDFun
  | ExtractedInlinedDict
      Class
      [Type]
      [(Id, Core.CoreExpr)]
      [TyVar]
      [Type]
      [(Id, ResolvedSourceDFun)]
      (VarEnv Core.CoreExpr)

-- | Resolve a ground subclass predicate @sub_cls sub_insts@, verify that
-- projecting @sc_expr@ from its 'DFunId' yields @expected_super@ for method
-- selector @sel@, and return the expected subclass 'DFunId' tree together with
-- all traversed 'DFunId's and superclass selectors for active-RULE checking.
-- See Note [Verifying subclass superclass slots for ClassAppMethod].
lookupSourceSubDFunTreeForSuper
  :: Class -> [Type] -> Id -> Core.CoreExpr -> Id -> ExpectedSourceDFun
  -> TcM (Maybe (ExpectedSourceDFun, [Id]))
lookupSourceSubDFunTreeForSuper sub_cls sub_insts dict_root sc_expr sel expected_super =
  case extract_sc_chain dict_root sc_expr of
    Nothing -> pure Nothing
    Just sc_sels@(_ : _) -> do
      mb_sub <- resolveSourceDFun 16 sub_cls sub_insts
      case mb_sub of
        Nothing -> pure Nothing
        Just sub_rdf -> do
          mb_res <- foldM_maybe (step_super 16) (ExtractedDFun sub_rdf, []) sc_sels
          case mb_res of
            Nothing -> pure Nothing
            Just (extracted, used_sels) -> do
              ok <- case extracted of
                ExtractedDFun extracted_super ->
                  pure (eqExpectedSourceDFun (toExpectedSourceDFun extracted_super) expected_super)
                ExtractedInlinedDict dict_cls dict_inst_args slots ty_bndrs ty_args dict_env let_env ->
                  matches_inlined_expected expected_super dict_cls dict_inst_args slots
                    ty_bndrs ty_args dict_env let_env
              pure $ if ok
                then Just (toExpectedSourceDFun sub_rdf, collectResolvedDFuns sub_rdf ++ used_sels)
                else Nothing
    Just [] -> pure Nothing
  where
    extract_sc_chain :: Id -> Core.CoreExpr -> Maybe [Id]
    extract_sc_chain root = go []
      where
        go acc (Core.Var d) | d == root = Just acc
        go acc e
          | (Core.Var sc_sel, args) <- Core.collectArgs e
          , isGlobalId sc_sel
          , (_, [inner]) <- span Core.isTypeArg args
          = go (sc_sel : acc) inner
        go _ _ = Nothing

    foldM_maybe :: (a -> b -> TcM (Maybe a)) -> a -> [b] -> TcM (Maybe a)
    foldM_maybe _ acc [] = pure (Just acc)
    foldM_maybe f acc (x : xs) = do
      mb <- f acc x
      case mb of
        Nothing   -> pure Nothing
        Just acc' -> foldM_maybe f acc' xs

    is_dfun_id :: Id -> Bool
    is_dfun_id v = case idDetails v of
      DFunId {} -> True
      _         -> False

    peel_lets :: VarEnv Core.CoreExpr -> Core.CoreExpr -> (VarEnv Core.CoreExpr, Core.CoreExpr)
    peel_lets env e = case stripTicksTopE isSourceBreakpoint e of
      Core.Let (Core.NonRec b r) rest -> peel_lets (extendVarEnv env b r) rest
      Core.Let (Core.Rec prs) rest    -> peel_lets (extendVarEnvList env prs) rest
      e'                              -> (env, e')

    extract_dfun_body_slot
      :: Class -> [TyVar] -> [Type] -> Id -> [Type] -> [ResolvedSourceDFun] -> Core.CoreExpr
      -> Maybe ([TyVar], [Id], VarEnv Core.CoreExpr, Core.CoreExpr)
    extract_dfun_body_slot cur_cls dfun_tvs dfun_head_args sc_sel ty_args dict_args body0 = do
      let (env1, after_lets1) = peel_lets emptyVarEnv body0
          (bndrs, after_lams) = Core.collectBinders after_lets1
          (ty_bndrs, dict_bndrs) = splitAt (length ty_args) bndrs
          (env2, core_body)   = peel_lets env1 after_lams
      guard (all isTyVar ty_bndrs && equalLength ty_bndrs dfun_tvs)
      guard (all isId dict_bndrs && equalLength dict_bndrs dict_args)
      let inst_head = map (substTyWith dfun_tvs (mkTyVarTys ty_bndrs)) dfun_head_args
      slots <- dictionarySlotsMulti cur_cls inst_head core_body
      slot_expr <- lookup sc_sel slots
      pure (ty_bndrs, dict_bndrs, env2, slot_expr)

    step_super :: Int -> (ExtractedSuperDict, [Id]) -> Id -> TcM (Maybe (ExtractedSuperDict, [Id]))
    step_super depth _ _ | depth <= 0 = pure Nothing
    step_super depth (ExtractedInlinedDict cur_cls _ slots ty_bndrs ty_args dict_env let_env, seen_sels) sc_sel
      | sc_sel `elem` classSCSelIds cur_cls
      , Just slot_expr <- lookup sc_sel slots
      = eval_dfun_expr (depth - 1) ty_bndrs ty_args dict_env let_env (sc_sel : seen_sels) slot_expr
      | otherwise = pure Nothing
    step_super depth (ExtractedDFun cur_rdf, seen_sels) sc_sel = do
      env <- getGblEnv
      mb_dfun <- lookupInstalledOrGlobalId env (idName (rsd_dfun cur_rdf))
      case mb_dfun of
        Just dfun
          | Just (dfun_tvs, dfun_theta, cur_cls, dfun_head_args) <- splitSourceDFunTy (varType dfun)
          , sc_sel `elem` classSCSelIds cur_cls
          , Just slot_idx <- elemIndex sc_sel (classAllSelIds cur_cls) ->
              case realIdUnfolding dfun of
                Core.DFunUnfolding { Core.df_bndrs = bndrs, Core.df_args = raw_args }
                  | let (con_ty_args, fields) = span Core.isTypeArg raw_args
                  , lengthIs con_ty_args (length (classTyVars cur_cls))
                  , lengthIs fields (length (classAllSelIds cur_cls))
                  , let (ty_bndrs, dict_bndrs) = splitAt (length (rsd_ty_args cur_rdf)) bndrs
                  , all isTyVar ty_bndrs
                  , all isId dict_bndrs
                  , equalLength dict_bndrs (rsd_args cur_rdf) -> do
                      let slot_expr = fields !! slot_idx
                          dict_env  = zip dict_bndrs (rsd_args cur_rdf)
                      eval_dfun_expr (depth - 1) ty_bndrs (rsd_ty_args cur_rdf) dict_env emptyVarEnv (sc_sel : seen_sels) slot_expr
                Core.CoreUnfolding { Core.uf_tmpl = body0 }
                  | Just (ty_bndrs, dict_bndrs, let_env, slot_expr) <-
                      extract_dfun_body_slot cur_cls dfun_tvs dfun_head_args sc_sel
                        (rsd_ty_args cur_rdf) (rsd_args cur_rdf) body0 -> do
                      let dict_env = zip dict_bndrs (rsd_args cur_rdf)
                      eval_dfun_expr (depth - 1) ty_bndrs (rsd_ty_args cur_rdf) dict_env let_env (sc_sel : seen_sels) slot_expr
                _ | nameIsLocalOrFrom (tcg_semantic_mod env) (idName dfun)
                  , slot_idx < length (classSCTheta cur_cls) -> do
                      let sc_pred_uninst = substTyWith (classTyVars cur_cls) dfun_head_args
                                             (classSCTheta cur_cls !! slot_idx)
                          theta_matches  = [ j | (j, p) <- zip [0 :: Int ..] dfun_theta
                                               , p `eqType` sc_pred_uninst ]
                      case theta_matches of
                        [j] | j < length (rsd_args cur_rdf) ->
                          pure (Just (ExtractedDFun (rsd_args cur_rdf !! j), sc_sel : seen_sels))
                        _ | null dfun_tvs
                          , Just (sc_cls, sc_args) <- getClassPredTys_maybe sc_pred_uninst -> do
                              mb_sc <- resolveSourceDFun (depth - 1) sc_cls sc_args
                              pure (fmap (\r -> (ExtractedDFun r, sc_sel : seen_sels)) mb_sc)
                          | otherwise -> pure Nothing
                  | otherwise -> do
                      mb_body <- readRuleIfaceUnfolding dfun
                      case mb_body of
                        Just body0
                          | Just (ty_bndrs, dict_bndrs, let_env, slot_expr) <-
                              extract_dfun_body_slot cur_cls dfun_tvs dfun_head_args sc_sel
                                (rsd_ty_args cur_rdf) (rsd_args cur_rdf) body0 -> do
                              let dict_env = zip dict_bndrs (rsd_args cur_rdf)
                              eval_dfun_expr (depth - 1) ty_bndrs (rsd_ty_args cur_rdf) dict_env let_env (sc_sel : seen_sels) slot_expr
                        _ -> pure Nothing
        _ -> pure Nothing

    eval_dfun_expr
      :: Int -> [TyVar] -> [Type] -> [(Id, ResolvedSourceDFun)] -> VarEnv Core.CoreExpr
      -> [Id] -> Core.CoreExpr
      -> TcM (Maybe (ExtractedSuperDict, [Id]))
    eval_dfun_expr depth _ _ _ _ _ _ | depth <= 0 = pure Nothing
    eval_dfun_expr depth ty_bndrs ty_args dict_env let_env seen_sels raw_expr =
      case stripTicksTopE isSourceBreakpoint raw_expr of
        Core.Let (Core.NonRec b r) body ->
          eval_dfun_expr (depth - 1) ty_bndrs ty_args dict_env (extendVarEnv let_env b r) seen_sels body
        Core.Let (Core.Rec prs) body ->
          eval_dfun_expr (depth - 1) ty_bndrs ty_args dict_env (extendVarEnvList let_env prs) seen_sels body
        e -> case Core.collectArgs e of
          (Core.Var v, [])
            | Just bound <- lookup v dict_env -> pure (Just (ExtractedDFun bound, seen_sels))
            | Just rhs <- lookupVarEnv let_env v ->
                eval_dfun_expr (depth - 1) ty_bndrs ty_args dict_env let_env seen_sels rhs
            | is_dfun_id v -> pure (Just (ExtractedDFun (ResolvedSourceDFun v [] []), seen_sels))
            | otherwise -> try_inlined_dict e
          (Core.Var hd, args@(_ : _))
            | Just rhs <- lookupVarEnv let_env hd ->
                apply_let_fn (depth - 1) ty_bndrs ty_args dict_env let_env seen_sels rhs args
            | is_dfun_id hd -> do
                let (ty_exprs, val_exprs) = span Core.isTypeArg args
                case coreTypeArgs ty_exprs of
                  Nothing -> pure Nothing
                  Just raw_tys -> do
                    let inst_tys = map (substTyWith ty_bndrs ty_args) raw_tys
                    mb_vals <- foldM_maybe
                      (\(acc_args, acc_sels) arg_e -> do
                        mb_r <- eval_dfun_expr (depth - 1) ty_bndrs ty_args dict_env let_env acc_sels arg_e
                        pure $ case mb_r of
                          Just (ExtractedDFun r, s') -> Just (acc_args ++ [r], s')
                          _                          -> Nothing)
                      ([], seen_sels) val_exprs
                    pure (fmap (\(val_rdfs, sels') -> (ExtractedDFun (ResolvedSourceDFun hd inst_tys val_rdfs), sels')) mb_vals)
            | isGlobalId hd
            , Just sc_cls <- isClassOpId_maybe hd
            , hd `elem` classSCSelIds sc_cls
            , (_, [inner]) <- span Core.isTypeArg args -> do
                mb_inner <- eval_dfun_expr (depth - 1) ty_bndrs ty_args dict_env let_env seen_sels inner
                case mb_inner of
                  Nothing -> pure Nothing
                  Just (inner_dict, sels') -> step_super (depth - 1) (inner_dict, sels') hd
            | otherwise -> try_inlined_dict e
          _ -> try_inlined_dict e
      where
        try_inlined_dict expr =
          case getClassPredTys_maybe (exprType expr) of
            Just (dict_cls, raw_dict_args)
              | Just slots <- dictionarySlotsMulti dict_cls raw_dict_args expr -> do
                  let inst_dict_args = map (substTyWith ty_bndrs ty_args) raw_dict_args
                  pure (Just (ExtractedInlinedDict dict_cls inst_dict_args slots ty_bndrs ty_args dict_env let_env, seen_sels))
            _ -> pure Nothing

    apply_let_fn
      :: Int -> [TyVar] -> [Type] -> [(Id, ResolvedSourceDFun)] -> VarEnv Core.CoreExpr
      -> [Id] -> Core.CoreExpr -> [Core.CoreExpr]
      -> TcM (Maybe (ExtractedSuperDict, [Id]))
    apply_let_fn depth _ _ _ _ _ _ _ | depth <= 0 = pure Nothing
    apply_let_fn depth ty_bndrs ty_args dict_env let_env seen_sels rhs args =
      let (lam_bndrs, lam_body) = Core.collectBinders (stripTicksTopE isSourceBreakpoint rhs)
          (lam_ty_bndrs, lam_val_bndrs) = span isTyVar lam_bndrs
          (arg_tys_raw, arg_vals) = span Core.isTypeArg args
      in case coreTypeArgs arg_tys_raw of
           Just raw_tys
             | equalLength lam_ty_bndrs raw_tys
             , equalLength lam_val_bndrs arg_vals
             , all isId lam_val_bndrs -> do
                 let inst_tys = map (substTyWith ty_bndrs ty_args) raw_tys
                 mb_val_dicts <- foldM_maybe
                   (\(acc_d, acc_s) (b, val_e) -> do
                     mb_r <- eval_dfun_expr depth ty_bndrs ty_args dict_env let_env acc_s val_e
                     pure $ case mb_r of
                       Just (ExtractedDFun rdf, s') -> Just ((b, rdf) : acc_d, s')
                       _                            -> Nothing)
                   ([], seen_sels) (zip lam_val_bndrs arg_vals)
                 case mb_val_dicts of
                   Nothing -> pure Nothing
                   Just (new_dicts, sels') ->
                     eval_dfun_expr depth (ty_bndrs ++ lam_ty_bndrs) (ty_args ++ inst_tys)
                       (new_dicts ++ dict_env) let_env sels' lam_body
           _ -> pure Nothing

    matches_inlined_expected
      :: ExpectedSourceDFun -> Class -> [Type] -> [(Id, Core.CoreExpr)]
      -> [TyVar] -> [Type] -> [(Id, ResolvedSourceDFun)] -> VarEnv Core.CoreExpr
      -> TcM Bool
    matches_inlined_expected (ExpectedSourceDFun exp_dfun exp_subs) dict_cls dict_inst_args slots
                             ty_bndrs ty_args dict_env let_env =
      case (lookup sel slots, sourceMethodTarget_maybe exp_dfun sel, splitSourceDFunTy (varType exp_dfun)) of
        (Just raw_meth, Just expected_worker_name, Just (exp_tvs, _, exp_cls, exp_head_args))
          | exp_cls == dict_cls -> do
              let (let_env', meth_e) = peel_lets let_env raw_meth
                  follow :: Int -> Core.CoreExpr -> Core.CoreExpr
                  follow 0 x = x
                  follow n (Core.Var v)
                    | Just r <- lookupVarEnv let_env' v =
                        let (_, r') = peel_lets let_env' r in follow (n - 1) r'
                  follow _ x = x
                  (hd_expr, m_args) = Core.collectArgs (follow 16 meth_e)
              case hd_expr of
                Core.Var worker
                  | idName worker == expected_worker_name
                  , let (m_ty_exprs, m_val_exprs) = span Core.isTypeArg m_args
                  , Just raw_m_tys <- coreTypeArgs m_ty_exprs
                  , equalLength raw_m_tys exp_tvs
                  , let inst_m_tys = map (substTyWith ty_bndrs ty_args) raw_m_tys
                  , eqTypes (map (substTyWith exp_tvs inst_m_tys) exp_head_args) dict_inst_args
                  , equalLength m_val_exprs exp_subs -> do
                      ok <- foldM_maybe
                        (\() (arg_e, exp_sub) -> do
                          mb_r <- eval_dfun_expr 16 ty_bndrs ty_args dict_env let_env' [] arg_e
                          pure $ case mb_r of
                            Just (ExtractedDFun rdf, _)
                              | eqExpectedSourceDFun (toExpectedSourceDFun rdf) exp_sub -> Just ()
                            _ -> Nothing)
                        () (zip m_val_exprs exp_subs)
                      pure (isJust ok)
                _ -> pure False
        _ -> pure False

sourceUnarySelectorWithTarget :: Id -> Maybe (Class, TyVar)
sourceUnarySelectorWithTarget selector = do
    cls <- isClassOpId_maybe selector
    let params = classTyVars cls
    (dom, result) <- caseArrow (classMethodInstTy selector (mkTyVarTys params))
    target <- getTyVar_maybe dom
    guard (target `elem` params && (result `eqType` dom || isJust (ordinaryDataType result)))
    pure (cls, target)

lookupSourceUnaryMethod :: Id -> Type -> TcM (Maybe (Id, Id, TyCon))
lookupSourceUnaryMethod = lookupSourceSingleMethod sourceUnarySelectorWithTarget

sourceBinarySelectorWithTarget :: Id -> Maybe (Class, TyVar)
sourceBinarySelectorWithTarget selector = do
    cls <- isClassOpId_maybe selector
    let params = classTyVars cls
    (left, rest) <- caseArrow (classMethodInstTy selector (mkTyVarTys params))
    (right, result) <- caseArrow rest
    target <- getTyVar_maybe left
    guard (target `elem` params && left `eqType` right && (result `eqType` left || isJust (ordinaryDataType result)))
    pure (cls, target)

sourceBinarySelector :: Id -> Maybe Class
sourceBinarySelector = fmap fst . sourceBinarySelectorWithTarget

lookupSourceBinaryMethod :: Id -> Type -> TcM (Maybe (Id, Id, TyCon))
lookupSourceBinaryMethod = lookupSourceSingleMethod sourceBinarySelectorWithTarget

lookupSourceSingleMethod :: (Id -> Maybe (Class, TyVar)) -> Id -> Type -> TcM (Maybe (Id, Id, TyCon))
lookupSourceSingleMethod selector_cls selector domain
  | Just (cls, target_tv) <- selector_cls selector = do
      env <- getGblEnv
      selected <- if lengthIs (classTyVars cls) 1
        then fmap (, [domain]) <$> lookupSourceGroundDFun cls domain
        else lookupSourceMultiGroundDFun cls target_tv domain
      case selected of
        Just (dfun, pred_args) | Just name <- sourceMethodTarget_maybe dfun selector -> do
          worker <- lookupInstalledOrGlobalId env name
          pure $ do
            method <- worker
            guard (varType method `eqType` classMethodInstTy selector pred_args)
            (dfun, method,) <$> sourceTableId_maybe method
        _ -> pure Nothing
  | otherwise = pure Nothing

lookupSourceMultiGroundDFun :: Class -> TyVar -> Type -> TcM (Maybe (Id, [Type]))
lookupSourceMultiGroundDFun cls target_tv domain
  | noFreeVarsOfType domain, isTyFamFree domain
  , Just target_idx <- findIndex (== target_tv) (classTyVars cls) = do
      insts <- tcGetInstEnvs
      env <- getGblEnv
      matches <- fmap catMaybes $ forM (classInstances insts cls) $ \inst -> do
        (renaming, fresh_tvs) <- freshenTyVarBndrs (is_tvs inst)
        let fresh_tys = substTys renaming (is_tys inst)
        pure $ case drop target_idx fresh_tys of
          pat_ty : _
            | Just subst <- tcMatchTys [pat_ty] [domain]
            , Just inst_args <- traverse (lookupTyVar subst) fresh_tvs
            , let pred_args = map (substTy subst) fresh_tys
            , all (\t -> noFreeVarsOfType t && isTyFamFree t) pred_args -> Just (inst, inst_args, pred_args)
          _ -> Nothing
      case matches of
        [(inst, [], pred_args)]
          | not (isIncoherent inst), Right (chosen, []) <- lookupUniqueInstEnv insts cls pred_args
          , instanceDFunId chosen == instanceDFunId inst -> do
              let name = idName (instanceDFunId inst)
              candidate <- lookupInstalledOrGlobalId env name
              pure $ do
                dfun <- candidate
                (dfun, pred_args) <$ guard (varType dfun `eqType` mkClassPred cls pred_args)
        _ -> pure Nothing
  | otherwise = pure Nothing

lookupInstalledOrGlobalId :: TcGblEnv -> Name -> TcM (Maybe Id)
lookupInstalledOrGlobalId env name =
  case lookupTypeEnv (tcg_type_env env) name of
    Just (AnId v) -> pure (Just v)
    _ | nameModule_maybe name == Just (tcg_semantic_mod env) -> pure Nothing
      | otherwise -> lookupImportedOwner name >>= traverse (currentImportedId env)

lookupSourceContainerMethod :: Id -> Type -> TcM (Maybe (Id, Id, TyCon))
lookupSourceContainerMethod selector domain
  | Just cls <- isClassOpId_maybe selector
  , let fold_method = listFoldSelector cls selector
  , fold_method || sourceMapSelector selector = do
      env <- getGblEnv
      selected <- lookupSourceGroundDFun cls domain
      case selected of
        Just dfun -> do
          target <- case sourceMethodTarget_maybe dfun selector of
            Just term -> lookupInstalledOrGlobalId env term
            Nothing -> case do
              Core.DFunUnfolding [] con fields <- pure (idUnfolding dfun)
              slots <- dictionarySlotsMulti cls [domain] (Core.mkApps (Core.Var (dataConWorkId con)) fields)
              Core.Var method <- lookup selector slots
              pure method of
              Just method -> lookupInstalledOrGlobalId env (idName method)
              Nothing     -> pure Nothing
          pure $ do
            method <- target
            guard (varType method `eqType` classMethodInstTy selector [domain])
            table <- sourceTableId_maybe method
            (dfun, method, table) <$ guard (not fold_method || isListFoldTable table)
        _ -> pure Nothing
  | otherwise = pure Nothing

lookupSourceCheckedMapMethod :: Class -> Id -> Type -> TcM (Maybe (Id, Type, Id, TyCon))
lookupSourceCheckedMapMethod cls selector domain
  | isTyFamFree domain, Just (head_tc, _) <- tcSplitTyConApp_maybe domain
  , isGenerativeTyCon head_tc Nominal, Just (_, recv_pat) <- sourceMapSelectorWithTarget selector = do
      insts <- tcGetInstEnvs
      env <- getGblEnv
      let check_selected inst args pred_args allow_empty = do
            let name = idName (instanceDFunId inst)
            candidate <- lookupInstalledOrGlobalId env name
            case candidate of
              Just dfun
                | let predicate = mkClassPred cls pred_args
                , Just applied <- erasedMethodType (varType dfun) args, applied `eqType` predicate
                , Just target <- sourceMethodTarget_maybe dfun selector -> do
                    worker <- lookupInstalledOrGlobalId env target
                    pure $ do
                      method <- worker
                      method_ty <- erasedMethodType (varType method) args
                      guard (method_ty `eqType` classMethodInstTy selector pred_args)
                      table <- sourceTableId_maybe method
                      sig <- constructorCaseType (tyConKind table)
                      guard (isJust (checkedMapPrefixAllowEmpty allow_empty sig) && sourceCaseVisibleArity table == Just 2)
                      pure (dfun, predicate, method, table)
              _ -> pure Nothing
      if lengthIs (classTyVars cls) 1
        then case lookupUniqueInstEnv insts cls [domain] of
          Right (inst, args)
            | noFreeVarsOfType domain || (not (isIncoherent inst) && all (apart1 inst) (classInstances insts cls)) ->
                check_selected inst args [domain] False
          _ -> pure Nothing
        else do
          let cls_tvs = classTyVars cls
              all_insts = classInstances insts cls
              inst_recv_ty inst_tys = substTyWith cls_tvs inst_tys recv_pat
          matched <- fmap catMaybes $ forM all_insts $ \inst -> do
            (renaming, fresh_tvs) <- freshenTyVarBndrs (is_tvs inst)
            let fresh_tys = substTys renaming (is_tys inst)
            pure $ do
              subst <- tcMatchTys [inst_recv_ty fresh_tys] [domain]
              inst_args <- traverse (lookupTyVar subst) fresh_tvs
              let pred_args = map (substTy subst) fresh_tys
              (inst, inst_args, pred_args) <$ guard (all isTyFamFree pred_args)
          case matched of
            [(inst, args, pred_args)]
              | not (isIncoherent inst), Right (chosen, chosen_args) <- lookupUniqueInstEnv insts cls pred_args
              , instanceDFunId chosen == instanceDFunId inst, eqTypes chosen_args args -> do
                  others_apart <- allM (apartMulti inst pred_args inst_recv_ty) all_insts
                  if others_apart then check_selected inst args pred_args True else pure Nothing
            _ -> pure Nothing
  | otherwise = pure Nothing
  where
    rough = RM_KnownTc (className cls) : roughMatchTcs [domain]
    apart1 chosen other = instanceDFunId other == instanceDFunId chosen || instanceCantMatch (is_tcs other) rough
    apartMulti chosen pred_args inst_recv_ty other
      | instanceDFunId other == instanceDFunId chosen = pure True
      | otherwise = do
          (renaming, _) <- freshenTyVarBndrs (is_tvs other)
          let other_tys = substTys renaming (is_tys other)
          pure $ if all noFreeVarsOfType pred_args
            then isNothing (tcMatchTys other_tys pred_args)
            else isNothing (tcUnifyTys alwaysBindTv [inst_recv_ty other_tys] [domain]) &&
                 isNothing (tcUnifyTys alwaysBindTv other_tys pred_args)

erasedMethodType :: Type -> [Type] -> Maybe Type
erasedMethodType ty args = do
    let prefix = take (length args) (fst (splitForAllForAllTyBinders ty))
    guard (equalLength prefix args)
    _ <- traverse ordinaryCaseBinder prefix
    pure (piResultTys ty args)

lookupSourceGroundDFun :: Class -> Type -> TcM (Maybe Id)
lookupSourceGroundDFun cls domain
  | noFreeVarsOfType domain, isTyFamFree domain = do
      insts <- tcGetInstEnvs
      env <- getGblEnv
      case lookupUniqueInstEnv insts cls [domain] of
        Right (inst, []) -> do
          let name = idName (instanceDFunId inst)
          candidate <- lookupInstalledOrGlobalId env name
          pure (candidate >>= \dfun -> dfun <$ guard (varType dfun `eqType` mkClassPred cls [domain]))
        _ -> pure Nothing
  | otherwise = pure Nothing

listFoldSelector :: Class -> Id -> Bool
listFoldSelector cls selector = isJust $ do
    [parameter] <- pure (classTyVars cls)
    let (_, body) = splitForAllForAllTyBinders (classMethodInstTy selector [mkTyVarTy parameter])
    (_, s1) <- caseArrow body
    (_, s2) <- caseArrow s1
    (receiver, _) <- caseArrow s2
    (head_ty, _) <- splitAppTy_maybe receiver
    guard (getTyVar_maybe head_ty == Just parameter)

sourceMapSelectorWithTarget :: Id -> Maybe (Class, Type)
sourceMapSelectorWithTarget selector = do
    cls <- isClassOpId_maybe selector
    let cls_tvs = classTyVars cls
        (_, body) = splitForAllForAllTyBinders (classMethodInstTy selector (mkTyVarTys cls_tvs))
        head_ok h = do
          let (head_fn, head_args) = splitAppTys h
          head_tvs <- traverse getTyVar_maybe (head_fn : head_args)
          guard (not (null head_tvs) && all (`elem` cls_tvs) head_tvs &&
                 sizeUniqSet (mkUniqSet head_tvs) == length head_tvs)
    (cb1, rest1) <- caseArrow body
    (in1, out1) <- caseArrow cb1
    let unary = do
          (receiver, result) <- caseArrow rest1
          (recv_head, recv_arg) <- splitAppTy_maybe receiver
          (res_head, res_arg) <- splitAppTy_maybe result
          head_ok recv_head
          guard (recv_head `eqType` res_head && recv_arg `eqType` in1 && res_arg `eqType` out1)
          pure (cls, recv_head)
        binary = do
          (cb2, rest2) <- caseArrow rest1
          (in2, out2) <- caseArrow cb2
          (receiver, result) <- caseArrow rest2
          (recv_p1, recv_arg2) <- splitAppTy_maybe receiver
          (recv_head, recv_arg1) <- splitAppTy_maybe recv_p1
          (res_p1, res_arg2) <- splitAppTy_maybe result
          (res_head, res_arg1) <- splitAppTy_maybe res_p1
          head_ok recv_head
          guard (recv_head `eqType` res_head &&
                 recv_arg1 `eqType` in1 && recv_arg2 `eqType` in2 &&
                 res_arg1 `eqType` out1 && res_arg2 `eqType` out2)
          pure (cls, recv_head)
    unary <|> binary

sourceMapSelector :: Id -> Bool
sourceMapSelector = isJust . sourceMapSelectorWithTarget

-- | Read the fields of a checked dictionary at its class predicate.
dictionarySlotsMulti :: Class -> [Type] -> Core.CoreExpr -> Maybe [(Id, Core.CoreExpr)]
dictionarySlotsMulti cls pred_args expr
  | equalLength pred_args (classTyVars cls)
  , isNewTyCon (classTyCon cls), [selector] <- classAllSelIds cls
  , Core.Cast field co <- stripTicksTopE isSourceBreakpoint expr
  , coercionRKind co `eqType` mkClassPred cls pred_args, exprType field `eqType` coercionLKind co
  = Just [(selector, field)]
  | equalLength pred_args (classTyVars cls)
  , (Core.Var constructor, args) <- Core.collectArgs (stripTicksTopE isSourceBreakpoint expr)
  , Just con <- isDataConId_maybe constructor, con == tyConSingleDataCon (classTyCon cls)
  , let (ty_args, fields) = splitAt (length pred_args) args; selectors = classAllSelIds cls
  , Just applied <- coreTypeArgs ty_args, eqTypes applied pred_args, lengthIs fields (length selectors)
  = Just (zip selectors fields)
  | otherwise = Nothing

checkedMapPrefixAllowEmpty :: Bool -> ConstructorCaseType -> Maybe [Type]
checkedMapPrefixAllowEmpty allow_empty (ConstructorCaseType _ tc params [callback, _] 1 result)
  | Just (prefix, input) <- unsnoc params, allow_empty || not (null prefix)
  , Just (from, to) <- caseArrow callback, input `eqType` from, result `eqType` mkTyConApp tc (prefix ++ [to])
  = Just prefix
checkedMapPrefixAllowEmpty _ (ConstructorCaseType _ tc params [cb1, cb2, _] 2 result)
  | Just (prefix_in1, in2) <- unsnoc params
  , Just (prefix, in1) <- unsnoc prefix_in1
  , Just (from1, to1) <- caseArrow cb1, Just (from2, to2) <- caseArrow cb2
  , in1 `eqType` from1, in2 `eqType` from2
  , result `eqType` mkTyConApp tc (prefix ++ [to1, to2])
  = Just prefix
checkedMapPrefixAllowEmpty _ _ = Nothing

fixedMapTypes :: ConstructorCaseType -> [Type]
fixedMapTypes sig@(ConstructorCaseType binders _ _ [callback, _] 1 _)
  | Just prefix <- checkedMapPrefixAllowEmpty True sig
  , Just (from, _) <- caseArrow callback, Just mapped_tv <- getTyVar_maybe from
  , let qvars = mkTyVarTys (binderVars binders)
  = [ty | ty <- prefix, mapped_tv `notElem` tyCoVarsOfTypeList ty, caseKind qvars ty]
fixedMapTypes sig@(ConstructorCaseType binders _ _ [cb1, cb2, _] 2 _)
  | Just prefix <- checkedMapPrefixAllowEmpty True sig
  , Just (from1, _) <- caseArrow cb1, Just tv1 <- getTyVar_maybe from1
  , Just (from2, _) <- caseArrow cb2, Just tv2 <- getTyVar_maybe from2
  , let qvars = mkTyVarTys (binderVars binders)
  = [ty | ty <- prefix, tv1 `notElem` tyCoVarsOfTypeList ty, tv2 `notElem` tyCoVarsOfTypeList ty, caseKind qvars ty]
fixedMapTypes _ = []

data CheckedMethodTarget = FreshMethodWorker Id CompiledCoreTable | ExistingMethodWorker Id

keepCheckedMapWorkers :: UniqSupply -> TcGblEnv -> [Core.CoreBind] -> [Core.CoreBind]
keepCheckedMapWorkers _ env binds
  | isEmptyNameSet targets = binds
  | otherwise = map (\case Core.NonRec v r -> Core.NonRec (mark v) r
                           Core.Rec ps -> Core.Rec [(mark v, r) | (v, r) <- ps]) binds
  where
    targets = mkNameSet [idName o | (_, fs) <- checkedMapWorkers env binds, (_, FreshMethodWorker o _) <- fs]
    mark v | idName v `elemNameSet` targets = setIdExported v | otherwise = v

publishCheckedMapMethods :: UniqSupply -> TcGblEnv -> [Core.CoreBind] -> Maybe (TcM ([Id], [TyCon]))
publishCheckedMapMethods _ env binds =
    publishCheckedMapMethodsWith visible is_ruled id env binds
  where
    local_rules = sourceRuleOwners (tcg_rules env)
    is_ruled v = idName v `elemNameSet` local_rules
    visible tc = tc == listTyCon || isBoxedTupleTyCon tc ||
                 publicCaseType env (ordinaryImport (tcg_rdr_env env)) tc

-- | Certify map and binary instance-method workers from module Core using
-- caller-supplied visibility, rule-head, and external-Id resolution hooks.
-- See Note [Source tables of imported functions] in GHC.Tc.Gen.ImportedTable.
publishCheckedMapMethodsWith
  :: (TyCon -> Bool) -> (Id -> Bool) -> (Id -> Id) -> TcGblEnv -> [Core.CoreBind]
  -> Maybe (TcM ([Id], [TyCon]))
publishCheckedMapMethodsWith visible is_ruled resolve_ext env binds
  | null candidates = Nothing
  | otherwise = Just $ do
      let owners = nubBy (\(a, _) (b, _) -> a == b) [(o, cct) | (_, fs) <- candidates, (_, FreshMethodWorker o cct) <- fs]
      tables <- forM owners $ \(owner, cct) -> do
        table <- publishCompiledTable owner cct
        pure (setIdDetails owner (SourceTableId (idName owner) table NominalSourceTable), table)
      let checked = mkNameEnv [(idName o, o) | (o, _) <- tables]
          resolve (FreshMethodWorker o _)   = lookupNameEnv checked (idName o)
          resolve (ExistingMethodWorker t)  = Just t
          publish (dfun, fs) = addSourceMethods dfun [(sel, t) | (sel, e) <- fs, Just t <- [resolve e]]
      pure (map fst tables ++ map publish candidates, map snd tables)
  where
    isExt (_, FreshMethodWorker o _)  = isExternalName (idName o)
    isExt (_, ExistingMethodWorker o) = isExternalName (idName o)
    candidates = [(dfun, ext) | (dfun, fs) <- checkedMapWorkersWith visible is_ruled resolve_ext env binds
                              , let ext = filter isExt fs, not (null ext)]

checkedMapWorkers :: TcGblEnv -> [Core.CoreBind] -> [(Id, [(Id, CheckedMethodTarget)])]
checkedMapWorkers env binds = checkedMapWorkersWith visible is_ruled id env binds
  where
    local_rules = sourceRuleOwners (tcg_rules env)
    is_ruled v = idName v `elemNameSet` local_rules
    visible tc = tc == listTyCon || isBoxedTupleTyCon tc ||
                 publicCaseType env (ordinaryImport (tcg_rdr_env env)) tc

checkedMapWorkersWith
  :: (TyCon -> Bool) -> (Id -> Bool) -> (Id -> Id) -> TcGblEnv -> [Core.CoreBind]
  -> [(Id, [(Id, CheckedMethodTarget)])]
checkedMapWorkersWith visible is_ruled resolve_ext env binds
  | null dfuns = []
  | otherwise  = mapMaybe selected dfuns
  where
    pairs = Core.flattenBinds binds
    dfuns = [p | p@(v, _) <- pairs, DFunId{} <- [idDetails v]]
    owners = mkNameEnv [(idName v, p) | p@(v, _) <- pairs]
    exported = availsToNameSet (tcg_exports env)
    current_id v
      | nameModule_maybe (idName v) == Just (tcg_semantic_mod env) =
          case lookupTypeEnv (tcg_type_env env) (idName v) of
            Just (AnId installed) -> installed
            _ -> maybe v fst (lookupNameEnv owners (idName v))
      | otherwise = resolve_ext v
    selected (dfun, rhs) = do
      cls <- sourceMethodDFunClass (varType dfun)
      guard (not (is_ruled dfun))
      let (binders, body) = Core.collectBinders rhs
      guard (all isTyVar binders && exprType rhs `eqType` varType dfun)
      (_, pred_args) <- getClassPredTys_maybe (exprType body)
      slots <- dictionarySlotsMulti cls pred_args body
      let methods = mapMaybe (checkSlot cls pred_args binders) slots
      (dfun, methods) <$ guard (not (null methods))

    checkSlot cls pred_args binders slot@(selector, _)
      | selector `elem` classMethods cls, not (is_ruled selector) =
          checkMapSlot cls pred_args binders slot <|> checkBinarySlot pred_args binders slot
      | otherwise = Nothing

    checkMapSlot cls pred_args binders (selector, field) = do
      guard (sourceMapSelector selector)
      (Core.Var worker, args) <- pure (Core.collectArgs (stripTicksTopE isSourceBreakpoint field))
      types <- coreTypeArgs args
      guard (eqTypes types (mkTyVarTys binders) &&
             exprType field `eqType` classMethodInstTy selector pred_args)
      let cur = current_id worker
      case sourceTableId_maybe cur of
        Just _ | not (is_ruled cur) -> pure (selector, ExistingMethodWorker cur)
        _ -> do
          (owner, rhs) <- lookupNameEnv owners (idName worker)
          guard (not (idName owner `elemNameSet` exported) &&
                 not (is_ruled owner) && isNothing (sourceTableId_maybe (current_id owner)))
          sig <- constructorCaseType (varType owner)
          guard (isJust (checkedMapPrefixAllowEmpty (length pred_args > 1) sig) &&
                 (length (classTyVars cls) > 1 || lengthIs pred_args 1))
          (selector,) . FreshMethodWorker owner <$> compileOrdinaryCase visible (const Nothing) sig owner rhs

    checkBinarySlot pred_args binders (selector, field) = do
      guard (null binders && all (\t -> noFreeVarsOfType t && isTyFamFree t) pred_args && isJust (sourceBinarySelector selector))
      let stripped = stripTicksTopE isSourceBreakpoint field
      Core.Var worker <- pure stripped
      guard (exprType stripped `eqType` classMethodInstTy selector pred_args && not (is_ruled worker))
      let cur = current_id worker
      case sourceTableId_maybe cur of
        Just _ | not (is_ruled cur), varType cur `eqType` classMethodInstTy selector pred_args ->
          pure (selector, ExistingMethodWorker cur)
        _ -> do
          (owner, rhs) <- lookupNameEnv owners (idName worker)
          guard (not (idName owner `elemNameSet` exported) && not (is_ruled owner) &&
                 isNothing (sourceTableId_maybe (current_id owner)) &&
                 varType owner `eqType` classMethodInstTy selector pred_args)
          let clean_rhs = safeSimpleOptExpr defaultSimpleOpts (stripTicksE isSourceBreakpoint rhs)
          cct <- compileStructuralCore visible owner clean_rhs <|>
                 (constructorCaseType (varType owner) >>= \s -> compileOrdinaryCase visible (const Nothing) s owner clean_rhs)
          pure (selector, FreshMethodWorker owner cct)

addSourceMethods :: Id -> [(Id, Id)] -> Id
addSourceMethods dfun methods =
  case idDetails (setSourceMethodIds dfun methods) of
    DFunId terminating (Just checked) ->
      let selected = map fst (sdf_methods checked)
          aliases = sdf_methods checked ++ filter ((`notElem` selected) . fst) (sourceMethodAliases dfun)
      in setIdDetails dfun (DFunId terminating (Just checked { sdf_methods = aliases }))
    _ -> dfun

publishListFoldMethods :: Module -> [Core.CoreBind] -> [Core.CoreBind]
publishListFoldMethods = publishListFoldMethodsWith id

-- | Attach certified list-fold aliases to 'Foldable []' DFuns, using
-- @resolve_ext@ to look up external targets whose tables were certified on
-- demand.
publishListFoldMethodsWith :: (Id -> Id) -> Module -> [Core.CoreBind] -> [Core.CoreBind]
publishListFoldMethodsWith resolve_ext mod binds
  | not (any (any is_list_dfun . Core.bindersOf) binds) = binds
  | otherwise = map (\case Core.NonRec v r -> Core.NonRec (publish v r) r
                           Core.Rec ps -> Core.Rec [(publish v r, r) | (v, r) <- ps]) binds
  where
    list_ty = mkTyConTy listTyCon
    is_list_dfun v | DFunId{} <- idDetails v, Just (_, [dom]) <- getClassPredTys_maybe (varType v) = dom `eqType` list_ty
                   | otherwise = False
    locals = mkNameEnv [(idName v, v) | bind <- binds, v <- Core.bindersOf bind]
    current f | nameModule_maybe (idName f) == Just mod = lookupNameEnv locals (idName f)
              | otherwise = Just (resolve_ext f)
    publish v rhs = fromMaybe v $ do
      DFunId{} <- pure (idDetails v)
      (cls, [domain]) <- getClassPredTys_maybe (varType v)
      guard (domain `eqType` list_ty)
      slots <- dictionarySlotsMulti cls [domain] rhs
      let methods = [ (sel, target) | (sel, Core.Var f) <- slots, sel `elem` classMethods cls, listFoldSelector cls sel
                                    , Just target <- [current f], varType target `eqType` classMethodInstTy sel [domain]
                                    , Just table <- [sourceTableId_maybe target], isListFoldTable table ]
      addSourceMethods v methods <$ guard (not (null methods))

sourceMethodOps :: Id -> Id -> Id -> [(Id, Maybe Name)]
sourceMethodOps dfun selector target = [(selector, first), (dfun, Nothing), (target, Nothing)]
  where
    first = do
      (_, domain : _) <- getClassPredTys_maybe (snd (splitForAllForAllTyBinders (varType dfun)))
      (tc, _) <- tcSplitTyConApp_maybe domain
      tyConName tc <$ guard (isGenerativeTyCon tc Nominal)

sourceLiteralWorkers :: TcM (Maybe [Id])
sourceLiteralWorkers = fmap sequence $
    traverse (\(mod, occ) -> lookupBootModuleIdMaybe mod (mkVarOcc occ)) $
      (gHC_TYPES, "isTrue#") :
      [(gHC_INTERNAL_NUM_INTEGER, occ) | occ <- ["integerLt", "integerEq", "integerSub", "integerLt#", "integerEq#", "integerCompare"]]

-- | See Note [Source uses in discarded solver runs].
recordSourceLiteralUse :: Id -> Id -> TcM ()
recordSourceLiteralUse dfun selector = do
  discarded <- discardedSourceUses
  unless discarded $ do
    ops <- sourceLiteralUses dfun selector
    maybe (failWithTc (TcRnRetainedQuantificationError (RetainedUncheckedSourceCall (idName selector)))) recordSourceUses ops

-- | Is the current source-check state dropped after this run?
-- See Note [Source uses in discarded solver runs].
discardedSourceUses :: TcM Bool
discardedSourceUses = do
    env <- getGblEnv
    scs_discarded <$> readTcRef (tcg_source_check env)

sourceLiteralUses :: Id -> Id -> TcM (Maybe [(Id, Maybe Name)])
sourceLiteralUses dfun selector = case sourceLiteralCons_maybe dfun selector of
  Nothing -> pure Nothing
  Just (zero, _) -> do
    let num_mod = mkGhcInternalModule (fsLit "GHC.Internal.Num")
    mb_cmp <- lookupBootModuleIdMaybe gHC_CLASSES (mkVarOcc "<")
    mb_eq <- lookupBootModuleIdMaybe gHC_CLASSES eqClassOpOcc
    mb_sub <- lookupBootModuleIdMaybe num_mod minusClassOpOcc
    mb_oth <- lookupBootModuleIdMaybe gHC_INTERNAL_BASE (mkVarOcc "otherwise")
    mb_workers <- sourceLiteralWorkers
    insts <- tcGetInstEnvs
    let int_dict op mod = do
          cls <- isClassOpId_maybe op
          Right (inst, []) <- pure (lookupUniqueInstEnv insts cls [integerTy])
          let d = instanceDFunId inst
          d <$ guard (nameModule_maybe (idName d) == Just mod)
    pure $ do
      cmp <- mb_cmp; eq <- mb_eq; sub <- mb_sub; oth <- mb_oth; workers <- mb_workers
      ord_d <- int_dict cmp gHC_INTERNAL_NUM_INTEGER
      eq_d <- int_dict eq gHC_INTERNAL_NUM_INTEGER
      num_d <- int_dict sub num_mod
      pure $ (selector, Just (tyConName (dataConTyCon zero))) :
             [(op, Just integerTyConName) | op <- [cmp, eq, sub, selector]] ++
             [(v, Nothing) | v <- [dfun, ord_d, eq_d, num_d, oth] ++ workers]

{- Note [Optional source dependencies]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Lazy local aliases validate source certificates and visible `RULES` without
recording use immediately. Committed evidence variables mark `ebs_needs` so
`commitOptionalSourceUses` publishes only dependencies demanded by final proofs.
-}

data OptionalSourceUses = OptionalSourceUses [Id] [(Id, Maybe Name)] [Name]

optionalSourceUses :: [Id] -> [(Id, Id, Maybe Id)] -> TcM (Maybe OptionalSourceUses)
optionalSourceUses heads methods = do
    plan <- optionalSourceUsePlan heads methods
    case plan of
      Nothing -> pure Nothing
      Just (owners, ops, tables) -> do
        changed <- changedSourceUse ops
        pure (if isNothing changed then Just (OptionalSourceUses owners ops tables) else Nothing)

registerOptionalSourceUses :: TcEvBinds -> CoVar -> OptionalSourceUses -> TcM ()
registerOptionalSourceUses evidence proof (OptionalSourceUses owners ops tables) = do
    env <- getGblEnv
    updTcRef (tcg_source_check env) (\s -> let !e = (evidence, proof, owners, ops, tables) in s { scs_optional_uses = e : scs_optional_uses s })

optionalSourceUsePlan :: [Id] -> [(Id, Id, Maybe Id)] -> TcM (Maybe ([Id], [(Id, Maybe Name)], [Name]))
optionalSourceUsePlan heads methods = do
    env <- getGblEnv
    let roots = nubBy (\a b -> idName a == idName b) (heads ++ [t | (_, _, Just t) <- methods])
        source fun = case sourceTableOccurrence env fun of
          Just actual | Just table <- sourceTableId_maybe actual ->
            fmap (\cs -> (actual : cs, tyConName table)) <$> sourceTableDependencies table
          _ -> pure Nothing
        method (dfun, sel, Just target)
          | sourceMethodTarget_maybe dfun sel == Just (idName target) = pure (Just (sourceMethodOps dfun sel target))
          | otherwise = pure Nothing
        method (dfun, sel, Nothing) = sourceLiteralUses dfun sel
    sources <- traverse source roots
    method_ops <- traverse method methods
    pure $ do
      checked <- sequence sources
      checked_methods <- sequence method_ops
      let owners = nubBy (\a b -> idName a == idName b) (concatMap fst checked)
      pure (owners, [(v, Nothing) | v <- owners] ++ concat checked_methods, map snd checked)

{- Note [Spine-strict accumulator proofs over list append]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
List append `(++)` is not demand-equivalent under `-O2` `build`/`augment` fusion
for lazy consumers (`map f (xs ++ ys)`), so general `(++)` equations stay gated
under `Opt_EnableRewriteRules`. Inside a top-level nominal proof of
`shunt (xs ++ ys) zs :~: shunt ys (shunt xs zs)` where `shunt` is a spine-strict
tail-recursive list accumulator, both sides force the spine of `xs` and demand
`ys` identically by parametricity with `seq` (Johann and Voigtländer, Fundam.
Inform. 2006), provided `(++)` and its fusion helpers carry only stock
`ghc-internal` rules (`checkedAppendFusionRules`).
-}

enclosingSpineStrictAppendProof :: Id -> TcM (Maybe (Name, Id))
enclosingSpineStrictAppendProof append_owner
  | not (isSpineStrictAppendMapper append_owner) = pure Nothing
  | otherwise = case sourceTableId_maybe append_owner of
        Nothing -> pure Nothing
        Just append_tc -> do
          lcl_env <- getLclEnv
          env <- getGblEnv
          let bndrs = getLclEnvBinderStack lcl_env
              has_exp_bndr = any (\case TcIdBndr_ExpType{} -> True; _ -> False) bndrs
              not_top_ids = reverse [b | TcIdBndr b tl <- bndrs, not (isTopLevel tl)]
          case not_top_ids of
            outer_bndr : inner_bndrs
              | not has_exp_bndr
              , all (not . hasNativeDependentExpr . Core.Type . varType) inner_bndrs
              , Just consumer_tc <- spineStrictAppendSig append_tc (varType outer_bndr) -> do
                  proof_name <- lookupOrig (tcg_semantic_mod env) (nameOccName (idName outer_bndr))
                  let valid_top = case lookupNameEnv (getLclEnvTypeEnv lcl_env) proof_name of
                        Just (ATcId { tct_id = top_id }) ->
                          isExternalName (idName top_id) && isJust (spineStrictAppendSig append_tc (varType top_id))
                        _ -> False
                      bad_expr ExprWithTySig{} = True
                      bad_expr (HsPar _ e)     = bad_expr (unLoc e)
                      bad_expr (HsApp _ f a)   = bad_expr (unLoc f) || bad_expr (unLoc a)
                      bad_expr _               = False
                      bad_ctxt PatMonoBindsCtxt{} = True
                      bad_ctxt UserSigCtxt{}      = True
                      bad_ctxt TypeCtxt{}         = True
                      bad_ctxt KindCtxt{}         = True
                      bad_ctxt (FunAppCtxt (FunAppCtxtTy _ _) _)     = True
                      bad_ctxt (FunAppCtxt (FunAppCtxtExpr f a) _)   = bad_expr f || bad_expr a
                      bad_ctxt (ExprCtxt e)                          = bad_expr e
                      bad_ctxt (MatchCtxt (FunRhs { mc_fun = L _ nm })) = nm /= proof_name && nm /= idName outer_bndr
                      bad_ctxt _ = False
                  if valid_top && not (any bad_ctxt (getLclEnvErrCtxt lcl_env))
                    then fmap (proof_name,) <$> sourceTableOwner consumer_tc
                    else pure Nothing
            _ -> pure Nothing

spineStrictAppendSig :: TyCon -> Type -> Maybe TyCon
spineStrictAppendSig append_tc ty = do
    let peel_dep acc t = case coreFullView t of
          DepFunTy DepFunVisible b rest -> peel_dep (b : acc) rest
          other -> (reverse acc, other)
        (bndrs, eq_ty) = peel_dep [] (snd (splitForAllForAllTyBinders ty))
    guard (sizeUniqSet (mkUniqSet bndrs) == 3)
    TyConApp eq_tc [_, side1, side2] <- pure (coreFullView eq_ty)
    guard (occNameString (nameOccName (tyConName eq_tc)) == ":~:")
    match_sides bndrs side1 side2 <|> match_sides bndrs side2 side1
  where
    is_acc_consumer tc = isJust $ do
      guard (isReverseWorkerTable tc)
      [b0, _] <- fromBranches . coAxiomBranches <$> closedFamilyTyConCoAxiom_maybe tc
      [_, _, acc] <- pure (coAxBranchLHS b0)
      guard (isJust (getTyVar_maybe acc) && coAxBranchRHS b0 `eqType` acc)
    match_sides bndrs lhs rhs = do
      TyConApp f1 [_, app_node, TermVarTy zs] <- pure (coreFullView lhs)
      TyConApp app_tc [_, TermVarTy xs, TermVarTy ys] <- pure (coreFullView app_node)
      TyConApp f2 [_, TermVarTy ys', inner] <- pure (coreFullView rhs)
      TyConApp f3 [_, TermVarTy xs', TermVarTy zs'] <- pure (coreFullView inner)
      f1 <$ guard (is_acc_consumer f1 && f1 == f2 && f1 == f3 && tyConName app_tc == tyConName append_tc &&
                   xs == xs' && ys == ys' && zs == zs' && mkUniqSet [xs, ys, zs] == mkUniqSet bndrs)

checkedAppendFusionRules :: RuleEnv -> NameSet -> NameSet -> Id -> TcM (Either RetainedQuantificationError [Id])
checkedAppendFusionRules visible unloaded local_rules append_owner = do
    append_name <- lookupOrig gHC_INTERNAL_BASE (mkVarOcc "++")
    mb_build <- lookupBootModuleIdMaybe gHC_INTERNAL_BASE (mkVarOcc "build")
    let boot_mods = [gHC_INTERNAL_BASE, mkGhcInternalModule (fsLit "GHC.Internal.CString"), mkGhcInternalModule (fsLit "GHC.Internal.List")]
        is_boot_rule BuiltinRule{} = True
        is_boot_rule r@Rule{ru_origin = orig} = isAutoRule r || isNeverActive (ruleActivation r) || orig `elem` boot_mods
    if idName append_owner /= append_name || idName append_owner `elemNameSet` local_rules ||
       idName append_owner `elemNameSet` unloaded
      then pure (Left (RetainedFinalCoreRulesEnabled (idName append_owner) []))
      else do
        let app_rules = activeMapperRules visible append_owner
        if null app_rules || not (all is_boot_rule app_rules)
          then pure (Left (RetainedSourceRule (idName append_owner)))
          else do
            let rule_globals Rule{ru_bndrs = bs, ru_args = as, ru_rhs = r} =
                  let bset = mkVarSet bs
                      keep v = isId v && not (v `elemVarSet` bset) && isExternalName (idName v) && isNothing (isDataConId_maybe v)
                  in concatMap (exprSomeFreeVarsList keep) (r : as)
                rule_globals BuiltinRule{} = []
                helpers = nubBy (\a b -> idName a == idName b) (maybeToList mb_build ++ concatMap rule_globals app_rules)
                bad_h h = idName h `elemNameSet` local_rules || idName h `elemNameSet` unloaded ||
                          not (all is_boot_rule (getRules visible (globaliseId h)))
            pure (maybe (Right helpers) (Left . RetainedSourceRule . idName) (find bad_h helpers))

changedSourceUse :: [(Id, Maybe Name)] -> TcM (Maybe RetainedQuantificationError)
changedSourceUse ops = do
    env <- getGblEnv
    units <- hsc_units <$> getTopEnv
    visible <- visibleSourceMethodRules env
    unloaded <- unloadedSourceRuleHeads env
    rewriting <- goptM Opt_EnableRewriteRules
    local_defs_ref <- newTcRef Nothing
    let get_local_defs = do
          cached <- readTcRef local_defs_ref
          case cached of
            Just defs -> pure defs
            Nothing   -> do
              defs <- desugarLocalDefsForRuleCheck env
              updTcRef local_defs_ref (const (Just defs))
              pure defs
        raw_local_rules = sourceRuleOwners (tcg_rules env)
        get_unverified_local =
          if isEmptyNameSet raw_local_rules
            then pure emptyNameSet
            else do
              local_defs <- get_local_defs
              sourceRuleOwners <$> unverifiedLocalRules units visible unloaded local_defs (tcg_rules env)
        check [] = pure Nothing
        check ((v, arg) : rest)
          | not rewriting, isNominalStructuralSource v = check rest
          | finalCoreMapperOwner v =
              if not rewriting then check rest else do
                mb_shunt <- enclosingSpineStrictAppendProof v
                unverified_local <- get_unverified_local
                case mb_shunt of
                  Just _ -> checkedAppendFusionRules visible unloaded unverified_local v >>= \case
                    Left reason -> pure (Just reason)
                    Right _     -> check rest
                  Nothing -> case finalCoreRuleConflict units visible unloaded unverified_local v of
                    Nothing -> check rest
                    Just _  -> do
                      local_defs <- get_local_defs
                      conflict <- finalCoreRuleConflictM units visible unloaded local_defs unverified_local v
                      maybe (check rest) (pure . Just) conflict
          | otherwise = do
              raw_local <- sourceRuleOwnersAtTc arg (tcg_rules env)
              local <- if isEmptyNameSet raw_local
                then pure emptyNameSet
                else do
                  local_defs <- get_local_defs
                  unverifiedLocalRuleOwnersAtTc units visible unloaded local_defs arg (tcg_rules env)
              if idName v `elemNameSet` local || idName v `elemNameSet` unloaded
                then pure (Just (RetainedSourceRule (idName v)))
                else if not (hasSourceMethodRuleAt visible arg v)
                  then check rest
                  else do
                    local_defs <- get_local_defs
                    unverified_local <- get_unverified_local
                    unverified <- hasUnverifiedSourceMethodRuleAt units visible unloaded local_defs unverified_local arg v
                    if unverified
                      then pure (Just (RetainedSourceRule (idName v)))
                      else check rest
    check ops

commitOptionalSourceUses :: TcGblEnv -> TcM ()
commitOptionalSourceUses env = do
    pending <- scs_optional_uses <$> readTcRef (tcg_source_check env)
    remaining <- fmap catMaybes $ forM pending $ \entry@(evidence, proof, owners, ops, tables) -> do
      needed <- case evidence of
        TcEvBinds var -> (proof `elemVarSet`) . ebs_needs <$> getTcEvBindsState var
        EvBinds{}     -> pure False
      if not needed then pure (Just entry) else do
        publishSourceUses ops
        recordSourceTableUses env tables
        forM_ owners $ \o -> when (nameModule_maybe (idName o) == Just (tcg_semantic_mod env)) (keepAlive (idName o))
        pure Nothing
    updTcRef (tcg_source_check env) (\s -> s { scs_optional_uses = remaining })

recordSourceUses :: [(Id, Maybe Name)] -> TcM ()
recordSourceUses ops = do
    changed <- changedSourceUse ops
    case changed of
      Just reason -> failWithTc (TcRnRetainedQuantificationError reason)
      Nothing -> do
        env <- getGblEnv
        filtered <- fmap catMaybes $ forM ops $ \(v, arg) -> do
          mb_shunt <- enclosingSpineStrictAppendProof v
          case mb_shunt of
            Just (proof_owner, shunt_owner) -> do
              let deps = [(idName v, Nothing, True, [SourceProofUnknown]), (idName shunt_owner, Nothing, False, [])]
              updTcRef (tcg_source_check env) $ \s ->
                let state = scs_rule_uses s
                    !defs' = extendNameEnv_C (++) (sourceProofDefinitions state) proof_owner deps
                in s { scs_rule_uses = state { sourceProofDefinitions = defs' } }
              pure Nothing
            Nothing -> pure (Just (v, arg))
        unless (null filtered) (publishSourceUses filtered)

recordUnfoldedSourceUses :: [(Id, Maybe Name)] -> TcM ()
recordUnfoldedSourceUses = recordSourceUses . map (\(v, a) -> (if isFinalCoreIdentity v then setIdDetails v VanillaId else v, a))

publishSourceUses :: [(Id, Maybe Name)] -> TcM ()
publishSourceUses ops = do
    env <- getGblEnv
    let add !acc (v, arg) = extendNameEnv_C plusRuleTypes acc (idName v) (maybe emptyNameSet unitNameSet arg)
    recordSourceTableUses env (map (idName . fst) ops)
    updTcRef (tcg_source_check env) $ \sc ->
      let s = scs_rule_uses sc
          !t = foldl' add (sourceRuleTypes s) ops
      in sc { scs_rule_uses = s { sourceRuleTypes = t } }

checkSourceMethodUses :: TcGblEnv -> TcM ()
checkSourceMethodUses env =
    checkSourceMethodUsesWithPending env >> updTcRef (tcg_source_check env) (\s -> s { scs_optional_uses = [] })

checkOptionalSourceUses :: TcGblEnv -> TcM ()
checkOptionalSourceUses env = do
    pending <- scs_optional_uses <$> readTcRef (tcg_source_check env)
    unless (null pending) (checkNoErrs (checkSourceMethodUsesWithPending env))

checkSourceMethodUsesWithPending :: TcGblEnv -> TcM ()
checkSourceMethodUsesWithPending env = do
    commitOptionalSourceUses env
    scs <- readTcRef (tcg_source_check env)
    let uses = filterNameSet (\n -> let o = nameOccName n in isVarOcc o || isFieldOcc o) (scs_table_uses scs)
        unfolded = scs_evaluated_uses scs
    rewriting <- goptM Opt_EnableRewriteRules
    let uses_final_core v = finalCoreMapperOwner v && not (isFinalCoreIdentity v && idName v `elemNameSet` unfolded)
        needs_rules v = uses_final_core v || isNominalStructuralSource v
    checked_uses <- if rewriting then pure uses else
      mkNameSet <$> filterM (fmap (maybe True (not . needs_rules)) . tcLookupIdMaybe) (nameSetElemsStable uses)
    unless (isEmptyNameSet checked_uses) $ do
      types <- sourceRuleTypes . scs_rule_uses <$> readTcRef (tcg_source_check env)
      visible <- visibleSourceMethodRules env
      unloaded <- unloadedSourceRuleHeads env
      units <- hsc_units <$> getTopEnv
      local_defs_ref <- newTcRef Nothing
      let get_local_defs = do
            cached <- readTcRef local_defs_ref
            case cached of
              Just defs -> pure defs
              Nothing   -> do
                defs <- desugarLocalDefsForRuleCheck env
                updTcRef local_defs_ref (const (Just defs))
                pure defs
          arguments name | Just ts <- lookupNameEnv types name, not (isEmptyNameSet ts) = map Just (nameSetElemsStable ts)
                         | otherwise = [Nothing]
          affected rule name = anyM (\arg -> elemNameSet name <$> sourceRuleOwnersAtTc arg [rule]) (arguments name)
          report name = addErr (TcRnRetainedQuantificationError (RetainedSourceRule name))
      bad_local_rules <- if null (tcg_rules env)
        then pure []
        else do
          local_defs <- get_local_defs
          unverifiedLocalRules units visible unloaded local_defs (tcg_rules env)
      local <- forM bad_local_rules $ \rule -> do
        let cands = checked_uses `intersectNameSet` sourceRuleOwners [rule]
        (rule,) . mkNameSet <$> filterM (affected rule) (nameSetElemsStable cands)
      let imported = checked_uses `minusNameSet` unionNameSets (map snd local)
          bad_local_owners = sourceRuleOwners bad_local_rules
      forM_ local (\(rule, names) -> setSrcSpanA (getLoc rule) (mapM_ report (nameSetElemsStable names)))
      unless (isEmptyNameSet imported) $ do
        conflicts <- forM (nameSetElemsStable imported) $ \name -> do
          v <- tcLookupId name
          let local_rules = bad_local_owners `minusNameSet` unitNameSet name
          conflict <- if uses_final_core v
            then case finalCoreRuleConflict units visible unloaded local_rules v of
                   Nothing -> pure Nothing
                   Just _  -> do
                     local_defs <- get_local_defs
                     finalCoreRuleConflictM units visible unloaded local_defs local_rules v
            else if name `elemNameSet` unloaded
              then pure (Just (RetainedSourceRule name))
              else if not (any (\arg -> hasSourceMethodRuleAt visible arg v) (arguments name))
                then pure Nothing
                else do
                  local_defs <- get_local_defs
                  unverified <- anyM (\arg -> hasUnverifiedSourceMethodRuleAt units visible unloaded local_defs bad_local_owners arg v) (arguments name)
                  pure (if unverified then Just (RetainedSourceRule name) else Nothing)
          forM_ conflict $ \case
            RetainedFinalCoreRulesEnabled _ _ -> report name
            reason -> addErr (TcRnRetainedQuantificationError reason)
          pure conflict
        when (all isNothing conflicts) (recordCommittedHomeRules env)
    when rewriting $ do
      defs <- sourceProofDefinitions . scs_rule_uses <$> readTcRef (tcg_source_check env)
      append_name <- lookupOrig gHC_INTERNAL_BASE (mkVarOcc "++")
      when (any (any (\(n, _, m, c) -> n == append_name && m && c == [SourceProofUnknown])) (nonDetNameEnvElts defs)) $ do
        mb_append <- lookupBootModuleIdMaybe gHC_INTERNAL_BASE (mkVarOcc "++")
        forM_ mb_append $ \append_id -> do
          visible <- visibleSourceMethodRules env
          unloaded <- unloadedSourceRuleHeads env
          unverified_local <- unverifiedLocalRuleOwners env Nothing (tcg_rules env)
          res <- checkedAppendFusionRules visible unloaded unverified_local append_id
          case res of
            Left reason -> do
              let bad_name = case reason of { RetainedSourceRule n -> n; RetainedFinalCoreRulesEnabled n _ -> n; _ -> append_name }
              case [r | r <- tcg_rules env, bad_name `elemNameSet` sourceRuleOwners [r]] of
                r : _ -> setSrcSpanA (getLoc r) (addErr (TcRnRetainedQuantificationError (RetainedSourceRule bad_name)))
                []    -> addErr (TcRnRetainedQuantificationError reason)
            Right _ -> recordCommittedHomeRules env

recordCommittedHomeRules :: TcGblEnv -> TcM ()
recordCommittedHomeRules env = do
    let here = tcg_mod env
    unless (isInteractiveModule here || isHsBootOrSig (tcg_src env)) $ do
      hsc <- getTopEnv
      deps <- liftIO $ hugRuleInterfacesBelow hsc (homeUnitId (hsc_home_unit hsc)) (GWIB (moduleName here) NotBoot)
      recordHomeRuleDependencies deps

sourceRuleOwners :: [LRuleDecl GhcTc] -> NameSet
sourceRuleOwners = sourceRuleOwnersAt Nothing

sourceRuleOwnersAt :: Maybe Name -> [LRuleDecl GhcTc] -> NameSet
sourceRuleOwnersAt arg rules = runIdentity (sourceRuleOwnersWith Identity arg rules)

sourceRuleOwnersAtTc :: Maybe Name -> [LRuleDecl GhcTc] -> TcM NameSet
sourceRuleOwnersAtTc = sourceRuleOwnersWith (liftZonkM . zonkTcType)

sourceRuleOwnersWith :: Monad m => (Type -> m Type) -> Maybe Name -> [LRuleDecl GhcTc] -> m NameSet
sourceRuleOwnersWith zonk arg rules = unionNameSets <$> sequence
    [ case headOf (unLoc lhs) of
        Just (owner, Just ty) | Just expected <- arg -> do
          actual <- zonk ty
          pure $ case tcSplitTyConApp_maybe actual of
            Just (tc, _) | isGenerativeTyCon tc Nominal, tyConName tc /= expected -> emptyNameSet
            _ -> unitNameSet owner
        Just (owner, _) -> pure (unitNameSet owner)
        Nothing -> pure lhs_fvs
    | L _ HsRule{rd_ext = (HsRuleRn lhs_fvs _, _), rd_lhs = lhs, rd_act = act} <- rules
    , not (isNeverActive act) ]
  where
    headOf (HsVar _ (L _ f)) = Just (varName f, Nothing)
    headOf (XExpr (ConLikeTc (PatSynCon ps)))
      | Just (builder, _, _) <- patSynBuilder ps = Just (builder, Nothing)
    headOf (XExpr (HsRecSelTc (FieldOcc _ (L _ f)))) = Just (varName f, Nothing)
    headOf (HsApp _ f _) = headOf (unLoc f)
    headOf (HsAppType ty f _) = (\(fn, inner) -> (fn, inner <|> Just ty)) <$> headOf (unLoc f)
    headOf (HsPar _ f) = headOf (unLoc f)
    headOf (XExpr (WrapExpr _ f)) | isNothing arg = headOf f
    headOf (XExpr (WrapExpr w f)) = (\a (fn, inner) -> (fn, inner <|> a)) <$> first_arg w <*> headOf f
    headOf (XExpr (ExpandedThingTc (HSE _ expansion))) = headOf (unLoc expansion)
    headOf _ = Nothing

    first_arg (WpCompose outer inner) = (<|>) <$> first_arg inner <*> first_arg outer
    first_arg (WpTyApp ty) = Just (Just ty)
    first_arg WpHole       = Just Nothing
    first_arg WpLet{}      = Just Nothing
    first_arg WpEvApp{}    = Just Nothing
    first_arg (WpSubType w) = first_arg w
    first_arg (WpExistsPack {}) = Nothing
    first_arg _            = Nothing
-- ---------------------------------------------------------------------------
-- Core telescope, datatype, and source-table classification predicates
-- ---------------------------------------------------------------------------

helperInvisibleArity :: TyCon -> Int
helperInvisibleArity = length . takeWhile isInvisibleTyConBinder . tyConBinders

data ConstructorCaseType = ConstructorCaseType [ForAllTyBinder] TyCon [Type] [Type] Int Type

hasSourceTableAxiom :: Bool -> (Type -> Bool) -> TyCon -> Bool
hasSourceTableAxiom require_nom pred_fn table =
    isJust (sourceTableTermOcc (nameOccName (tyConName table))) &&
    (case famTyConFlav_maybe table of
       Just (ClosedTypeFamilyTyCon (CTF Nothing))   -> True
       Just (ClosedTypeFamilyTyCon (CTF (Just ax))) -> not require_nom || coAxiomRole ax == Nominal
       _                                            -> False) &&
    pred_fn (tyConKind table)

isBinaryListCase :: ConstructorCaseType -> Bool
isBinaryListCase (ConstructorCaseType _ root _ _ pos _) = root == listTyCon && pos == 0

isTwoListCase :: ConstructorCaseType -> Bool
isTwoListCase (ConstructorCaseType binders root _ domains pos result) =
    root == listTyCon && pos == 0 && twoListDomains domains &&
    not (lengthIs binders 1 && eqTypes domains [result, result])

isTwoListCaseTable :: TyCon -> Bool
isTwoListCaseTable = hasSourceTableAxiom False (maybe False isTwoListCase . constructorCaseType)

isTwoStructuralCase :: ConstructorCaseType -> Bool
isTwoStructuralCase (ConstructorCaseType [] root [] [left, right] pos result) =
    (pos == 0 || pos == 1) && left `eqType` right &&
    (left `eqType` result || result `eqType` boolTy ||
     maybe False (\(tc, args) -> null args && isEnumerationTyCon tc) (ordinaryDataType result)) &&
    isStructuralSize root left
isTwoStructuralCase _ = False

isSizeListCase :: ConstructorCaseType -> Bool
isSizeListCase (ConstructorCaseType _ root [] [bound, input] 0 result)
  | Just (tc, _) <- caseDatatype input = tc == listTyCon && input `eqType` result && isStructuralSize root bound
isSizeListCase _ = False

isStructuralSize :: TyCon -> Type -> Bool
isStructuralSize root ty
  | Just fields <- traverse (`openDataConFieldTypes` []) (tyConDataCons root)
  , lengthIs fields 2, [child] <- concat fields = child `eqType` ty
  | otherwise = False

isSizeListCaseTable :: TyCon -> Bool
isSizeListCaseTable = hasSourceTableAxiom False (maybe False isSizeListCase . constructorCaseType)

isTwoStructuralCaseTable :: TyCon -> Bool
isTwoStructuralCaseTable = hasSourceTableAxiom False (maybe False isTwoStructuralCase . constructorCaseType)

isStructuralSourceTable :: TyCon -> Bool
isStructuralSourceTable table
  | isReverseWorkerTable table || isJust (booleanSelector table) = True
  | isTwoStructuralCaseTable table, Just axiom <- closedFamilyTyConCoAxiom_maybe table =
      any (\br -> case coAxBranchLHS br of
                    [_, r] | Just (c, _) <- splitTyConApp_maybe r -> isJust (isPromotedDataCon_maybe c)
                    _ -> False) (fromBranches (coAxiomBranches axiom))
  | otherwise = False

isNominalStructuralSource :: Id -> Bool
isNominalStructuralSource owner
  | SourceTableId _ table NominalSourceTable <- idDetails owner = isStructuralSourceTable table
  | otherwise = False

isFinalStructuralSource :: Id -> Bool
isFinalStructuralSource owner =
    finalCoreMapperOwner owner && maybe False isTwoStructuralCaseTable (sourceTableId_maybe owner)

twoListDomains :: [Type] -> Bool
twoListDomains ds = lengthIs ds 2 && all (\ty -> fmap fst (caseDatatype ty) == Just listTyCon) ds

constructorCaseType :: Type -> Maybe ConstructorCaseType
constructorCaseType tau = do
    let (telescope, body) = splitForAllForAllTyBinders tau
    binders <- traverse ordinaryCaseBinder telescope
    let quantified = binderVars binders; kinds = mkTyVarTys quantified
    (first, rest) <- caseArrow body
    (domain, carried, domains, pos, result) <- case (caseArrow first, caseArrow rest) of
      (Just (i1, o1), Just (second, rest2))
        | all (caseKind kinds) [i1, o1]
        , Just (i2, o2) <- caseArrow second, all (caseKind kinds) [i2, o2]
        , Just (third, res) <- caseArrow rest2
        -> Just (third, [], [first, second, third], 2, res)
      (Just (i, o), Just (second, res)) | all (caseKind kinds) [i, o] -> Just (second, [], [first, second], 1, res)
      (Nothing, Just (second, res)) -> Just (first, [second], [first, second], 0, res)
      (Nothing, Nothing)            -> Just (first, [], [first], 0, rest)
      _                             -> Nothing
    (tc, args) <- caseDatatype domain
    let sig = ConstructorCaseType binders tc args domains pos result
    guard (all (isLiftedTypeKind . varType) quantified ||
           (isRetainedCaseRoot domain tc && noFreeVarsOfType (mkForAllTys telescope liftedTypeKind)))
    let two_lists = twoListDomains domains
    if isSizeListCase sig || (null binders && (two_lists || isTwoStructuralCase sig))
      then guard (all (caseKind kinds) args)
      else do
        let fixed = fixedMapTypes sig
            domParam ty | ty `eqType` liftedTypeKind || any (eqType ty) fixed = Just Nothing
                        | otherwise = Just <$> getTyVar_maybe ty
        params <- catMaybes <$> traverse domParam args
        guard ((isJust (monomorphicEnumCaseArity tau) || not (null params)) &&
               sizeUniqSet (mkUniqSet params) == length params)
    guard (tyCoVarsOfTypes domains == mkUniqSet quantified && caseKind kinds result && all (caseKind kinds) carried &&
           (tc /= listTyCon || pos == 1 || two_lists) && (tc /= tupleTyCon Boxed 2 || pos >= 1))
    pure sig

directRetainedWitnessType :: Type -> Maybe ([DataCon], ConstructorCaseType)
directRetainedWitnessType ty =
    monomorphicRetainedWitnessType ty <|> do
      sig@(ConstructorCaseType _ tc args [domain] 0 result) <- constructorCaseType ty
      cons@(_ : _) <- pure (tyConDataCons tc)
      guard (isJust (getTyVar_maybe result) && isRetainedCaseRoot domain tc
             && all (retainedWitnessFieldMatches cons args result) cons)
      pure (cons, sig)

-- See Note [Specialized retained witness projections].
specializedRetainedWitnessType :: Type -> Maybe (DataCon, [Type], Type, Type)
specializedRetainedWitnessType ty = do
    (domain, result) <- caseArrow ty
    (tc, args) <- caseDatatype domain
    [con] <- pure (tyConDataCons tc)
    (tvs, [], [], [], _, _) <- pure (dataConFullSig con)
    Just witness : _ <- pure (dataConRepArgBinders con)
    guard (any (not . isTyFamFree) args && noFreeVarsOfType ty &&
           dataConHasPromotedRetained con && isRetainedCaseRoot domain tc &&
           isLazyDataConRep con && dataConUserTyVars con == tvs &&
           lengthIs args (length tvs) &&
           substTyWith tvs args (varType witness) `eqType` result)
    pure (con, args, domain, result)

monomorphicRetainedWitnessType :: Type -> Maybe ([DataCon], ConstructorCaseType)
monomorphicRetainedWitnessType ty = do
    res@(_, ConstructorCaseType [] _ _ _ _ _) <- retainedWitnessType ty
    pure res

retainedWitnessType :: Type -> Maybe ([DataCon], ConstructorCaseType)
retainedWitnessType ty = do
    let (telescope, body) = splitForAllForAllTyBinders ty
    binders <- traverse ordinaryCaseBinder telescope
    (domain, result) <- caseArrow body
    (tc, args) <- caseDatatype domain
    cons@(_ : _) <- pure (tyConDataCons tc)
    guard (all (isValidRetainedRecordParamKind . varType) (binderVars binders) &&
           eqTypes args (mkTyVarTys (binderVars binders)) &&
           (null binders || all (not . null . dataConFieldLabels) cons) &&
           isRetainedCaseRoot domain tc &&
           all (retainedWitnessFieldMatches cons args result) cons)
    pure (cons, ConstructorCaseType binders tc args [domain] 0 result)

retainedWitnessFieldMatches :: [DataCon] -> [Type] -> Type -> DataCon -> Bool
retainedWitnessFieldMatches all_cons args result con
  | not (null (dataConFieldLabels con))
  = any (\(fl, st) ->
           flLabel fl `elem` witness_lbls
           && result `eqType` substTyWith (dataConUnivTyVars con) args (scaledThing st))
        (zip (dataConFieldLabels con) (dataConOrigArgTys con))
  | otherwise
  = any (\(mb, st) ->
           isJust mb
           && result `eqType` substTyWith (dataConUnivTyVars con) args (scaledThing st))
        (zip (dataConRepArgBinders con) (dataConOrigArgTys con))
  where
    witness_lbls =
      [ flLabel fl
      | dc <- all_cons
      , (fl, Just _) <- zip (dataConFieldLabels dc) (dataConRepArgBinders dc) ]

ordinaryCaseBinder :: (Type, ForAllTyBinder) -> Maybe ForAllTyBinder
ordinaryCaseBinder (ma, binder@(Bndr v (Invisible _))) | ma `eqType` unmatchableDataConTy, isTyVar v = Just binder
ordinaryCaseBinder _ = Nothing

monomorphicGuardedListCaseType :: Type -> Maybe ConstructorCaseType
monomorphicGuardedListCaseType ty = do
    (predicate, rest) <- caseArrow ty
    (input, result) <- caseArrow rest
    (root, [element]) <- caseDatatype input
    guard (root == listTyCon && noFreeVarsOfType element && caseKind [] element &&
           predicate `eqType` mkVisFunTyManyU element boolTy && result `eqType` input)
    pure (ConstructorCaseType [] root [element] [predicate, input] 1 result)

isRetainedCaseRoot :: Type -> TyCon -> Bool
isRetainedCaseRoot domain tc
  | cons@(con0 : _) <- tyConDataCons tc
  = (all dataConHasPromotedRetained cons || isMixedRetainedRecordTyCon tc)
        && all (isJust . nativeIndexDataConTyArgs domain) cons
    || (isStrictRetainedRecordTyCon tc
        && isJust (strictRetainedRecordDataConTyArgs domain con0))
  | otherwise = False

caseArrow :: Type -> Maybe (Type, Type)
caseArrow ty = do
    (af, ma, mult, arg, res) <- splitFunTy_maybe ty
    (arg, res) <$ guard (isFUNArg af && ma `eqType` unmatchableDataConTy && isManyTy mult && all (isLiftedTypeKind . typeKind) [arg, res])

splitCaseOperand :: Int -> [a] -> Maybe ([a], a, [a])
splitCaseOperand i xs = case splitAt i xs of { (before, x : after) -> Just (before, x, after); _ -> Nothing }

monomorphicEnumCaseArity :: Type -> Maybe Int
monomorphicEnumCaseArity = fmap (subtract 1 . length) . monomorphicEnumCaseKinds

monomorphicEnumCaseKinds :: Type -> Maybe [Type]
monomorphicEnumCaseKinds ty = do
    (domain, rest) <- caseArrow ty
    let kinds = maybe [domain, rest] (\(c, r) -> [domain, c, r]) (caseArrow rest)
        isEnum t = case caseDatatype t of
          Just (tc, []) -> all (maybe False null . (`openDataConFieldTypes` [])) (tyConDataCons tc)
          _ -> False
    kinds <$ guard (all isEnum kinds)

caseDatatype :: Type -> Maybe (TyCon, [Type])
caseDatatype ty = do
    (tc, args) <- splitTyConApp_maybe ty
    (tc, args) <$ guard (isVanillaAlgTyCon tc && isLiftedDataOrNewTyCon tc &&
                         lengthIs args (tyConArity tc) && not (null (tyConDataCons tc)))

emptyCaseDatatype :: Type -> Maybe (TyCon, [Type])
emptyCaseDatatype ty = do
    (tc, args) <- splitTyConApp_maybe ty
    (tc, args) <$ guard (isAlgTyCon tc && isBoxedDataTyCon tc && isLiftedAlgTyCon tc &&
                         not (isAbstractTyCon tc) && null (tyConStupidTheta tc) &&
                         lengthIs args (tyConArity tc) && null (tyConDataCons tc))

-- | 'caseDatatype', which also takes a saturated application of a data
-- family with a data instance. Then it gives the representation TyCon of
-- the instance and its arguments.
-- See Note [Data family instance domains in tables].
caseDatatypeFam :: FamInstEnvs -> Type -> Maybe (TyCon, [Type])
caseDatatypeFam envs ty = caseDatatype ty <|> dataFamInstApp envs ty

-- | The representation TyCon and its arguments for a saturated application
-- of a data family with a data instance.
dataFamInstApp :: FamInstEnvs -> Type -> Maybe (TyCon, [Type])
dataFamInstApp envs ty = do
    (fam, fam_args) <- splitTyConApp_maybe ty
    guard (isDataFamilyTyCon fam && lengthIs fam_args (tyConArity fam))
    (rep_tc, rep_args, _) <- tcLookupDataFamInst_maybe envs fam fam_args
    (rep_tc, rep_args) <$ guard (isBoxedDataTyCon rep_tc && not (isNewTyCon rep_tc) && isLiftedAlgTyCon rep_tc &&
                                 lengthIs rep_args (tyConArity rep_tc) && not (null (tyConDataCons rep_tc)))

-- | Does the coercion relate an application of a data family to the
-- representation type of its instance? A pattern of a data instance casts
-- the scrutinee by such a coercion.
-- See Note [Data family instance domains in tables].
dataFamInstCast :: Coercion -> Bool
dataFamInstCast co = rep a b || rep b a
  where
    a = coercionLKind co
    b = coercionRKind co
    rep fam_ty rep_ty
      | Just (rep_tc, rep_args) <- splitTyConApp_maybe rep_ty
      , Just (fam, fam_args) <- tyConDataFamInst_maybe rep_tc
      , lengthIs rep_args (tyConArity rep_tc)
      = mkTyConApp fam (substTysWith (tyConTyVars rep_tc) rep_args fam_args) `eqType` fam_ty
      | otherwise = False

{- Note [Data family instance domains in tables]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A large elimination can match the constructors of a data instance:

  data family DF a
  data instance DF Bool = DT | DU Bool

  g :: DF Bool -> Type
  g DT = Int
  g (DU b) = Proxy b

The constructors DT and DU belong to the representation TyCon of the
instance, R:DFBool, and not to DF. So 'caseDatatype' does not take DF Bool.
'caseDatatypeFam' looks up the instance ('tcLookupDataFamInst_maybe') and
gives R:DFBool. The domain check, the exhaustiveness check, the catch-all
expansion and the elaboration of a pattern ('elabEmbPat') use it.

The domain of the table stays DF Bool. The promoted constructor 'DT has
kind DF Bool, so the rows are T:g 'DT = Int and T:g ('DU b) = Proxy b.
A parameter that the function does not match can also have the type DF
Bool ('embCarried').

The type checker casts the scrutinee of a data instance pattern to the
representation type (a CoPat with a WpCast). 'readEmbPat' accepts only a
cast whose kind relates the family application to the representation type
of its instance ('dataFamInstCast').
-}

caseKind :: [Type] -> Type -> Bool
caseKind = casePublicKind (const True)

casePublicKind :: (TyCon -> Bool) -> [Type] -> Type -> Bool
casePublicKind public parameters kind
  | kind `eqType` liftedTypeKind || any (eqType kind) parameters = True
  | Just (tc, args) <- caseDatatype kind = public tc && all (casePublicKind public parameters) args
  | otherwise = False

ordinaryDataType :: Type -> Maybe (TyCon, [Type])
ordinaryDataType ty
  | Just (tc, args) <- caseDatatype ty, null (tyConStupidTheta tc)
  , all (tcIsLiftedTypeKind . tyVarKind) (tyConTyVars tc), all ordinaryField args
  , strictlyPositiveTyCon tc
  , strictlyPositiveSourceField emptyNameSet emptyVarSet ty
  , let cons = tyConDataCons tc
  , (null args && isEnumerationTyCon tc) || all (ordinaryCon args) cons = Just (tc, args)
  | otherwise = Nothing
  where
    ordinaryField f = tcIsLiftedTypeKind (typeKind f) && noFreeVarsOfType f && isTauTy f
    ordinaryCon args con =
      isVanillaDataCon con && dataConUserTyVars con == dataConUnivTyVars con &&
      maybe False (all ordinaryField) (openDataConFieldTypes con args)

{- Note [Large eliminations over retained constructors]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A large elimination can match a constructor with a retained field:

  data D where
    MkD :: foreach (n :: Nat) -> Vec n Bool -> D

  bigD :: D -> Type
  bigD (MkD n v) = Vec n Bool

gives the equation T:bigD ('MkD n v) = Vec n Bool, with the binders
(n :: Nat) and (v :: Vec n Bool). A large elimination has no runtime value,
so its table comes only from the source equations ('certifyEmbSpec').

The fields of such a constructor are a telescope: a later field type can
mention an earlier retained field (Eisenberg, 2016, §5). So the flat field
types of 'dataConInstOrigArgTys_maybe' do not exist for MkD.
'dataConSourceTelescope' gives the fields with the binder of each retained
field. The certifier uses it in these places:

  * 'checkDom' accepts a datatype that has a constructor with a promoted
    telescope ('retainedSourceDataType'). Each other constructor of the
    type must have open field types, as for 'ordinaryDataType'. So the
    datatype can mix ordinary and retained constructors. It can also have
    an index, in the branch for a polymorphic domain.
  * 'checkExhaustiveEmbMatrix' uses the telescope types as column types. A
    constructor pattern in a column whose type mentions a retained field
    has a type with GADT constructors or a type that the matrix check does
    not know. Then the certifier declines.
  * 'elabEmbPat' elaborates the fields from left to right. When a retained
    field elaborates to a type t, 'instRetainedFieldType' replaces the
    binder by t in the later field types. Then 'appliedKind' checks the
    promoted constructor application against the promoted telescope.

The source type of a pattern variable can mention the source Id of an
earlier retained field, as v :: Vec n Bool mentions n above. The table
binds a type variable for each of these Ids. Before the certifier compares
the kind of a pattern variable, or of a variable in the right-hand side,
it replaces each such source Id by its type variable ('scopedKind').

The type checker gives a wildcard on a retained field a fresh Id. The
certifier binds a table variable for it as for a named field. So
bigDW (MkD _ v) = Proxy v also gets a table.

The indexed builder uses the same telescope. See Note [Retained constructor
fields in indexed tables] in GHC.Tc.Gen.SourceClosure.
-}

{- Note [Large eliminations over indexed constructors]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A large elimination can match a constructor that fixes an index of its
result type:

  data KA (n :: Nat) where
    KZ :: KA Z
    KS :: KA (S Z)

  fixed :: forall (n :: Nat). KA n -> Type
  fixed KZ = Int
  fixed KS = Bool

gives the rows T:fixed Z 'KZ = Int and T:fixed (S Z) 'KS = Bool. The term
level gives the same rows for a function over KA. See Note [Indexed GADT
decision-tree and continuation compilation] in GHC.Tc.Gen.SourceClosure.

The pattern KZ at type KA n binds the given n ~# Z ('readEmbPat'). Each
row unifies the givens of its pattern ('refineEmbRow'). Only the skolems of
the row can be bound: the type variables of the function.

  * Unifiable: the row substitution maps each skolem to its type in the
    row, and each given to a reflexive coercion. A skolem that the givens
    do not fix gets a fresh row type variable. The row patterns, the
    elaborated constructor pattern and the right-hand side all go through
    this substitution. So a right-hand side that uses a given, such as
    Proxy (KZ :: KA n), becomes Proxy 'KZ.
  * SurelyApart: the givens never hold, so no value matches the row. The
    certifier drops the row.
  * MaybeApart: the unifier cannot decide the givens. The certifier
    declines the table.

Before the unifier runs, 'refineEmbRow' zonks the givens and the kinds of
the skolems. A pattern signature, as in fs (KZ :: KA m), gives the given
m ~# Z with a metavariable m that the type checker fills with n. The
unifier must not bind m, and it finds a variable that it must not bind
apart from a constructor. So without the zonk, the row is dropped as
inaccessible, and a later catch-all row answers fs KZ. For the same reason,
'refineEmbRow' declines when a given mentions a type family, or a variable
that is not a skolem of the row: the unifier finds a type family
application apart from a constructor too.

A given can mention an earlier given in a cast. A constructor that fixes
the kind of an index, as TI :: T Int with T :: forall k. k -> Type, gives
the givens ck :: k ~# Type and co :: a ~# (Int |> Sym ck). The coercion
variable ck is not a skolem of the row. Each given holds in the row, so
before the check, 'refineEmbRow' replaces each given in the other givens by
a reflexive coercion of its right-hand side. Then the cast goes away, and
the row gives T:f Type Int 'TI.

The type checker can also give a row evidence bindings. An inaccessible
row, as v (WP KZ KS) with WP :: KA n -> KA n -> W n, binds a coercion that
it derives from its givens. The certifier drops such a row, so it does not
check its evidence. For each other row, the evidence must be empty
('emptyEvidence').

A constructor with a strict field is 'indexedSourceDataCon' when the field
is not unpacked. 'expandEmbRows' then forces the field. See Note [Strict
fields in source tables].

A row is an instance of its source equation, and the closed family keeps
the source order. So the first-match rule of the source equations still
holds (Note [Catch-all rows of large eliminations]).

The domain check ('checkDom') tries this case after the other cases. It
accepts a domain T t1 .. tn when each constructor is vanilla or
'indexedSourceDataCon'. The arguments ti must be free of type families and
mention only type variables of the function. So a closed domain such as
KA Z, and a domain such as Box (Maybe a), are accepted. Each field must be
lifted, a tau type, free of type families, and strictly positive. Its kind
must be a case kind over the arguments and the existentials of the
constructor. A field can also fix an index to a promoted data constructor,
as E TI in Add :: E TI -> E TI -> E TI. A promoted data constructor is
rigid, so the unifier can match it.

At a closed domain, a row can be inaccessible: monoBoth KS at KA Z gives
the given Z ~# S Z, which is SurelyApart. A given with a type family, as
in KGF :: KG (F Z) at KG Z, makes the table decline.

The family binders and the row binders are allocated in scoped order, with
the kinds under the substitution so far. A binder kind can mention an
earlier binder, as a :: k in kp :: forall k (a :: k). P a -> Type.

'checkExhaustiveEmbMatrix' skips a constructor that cannot match the column
type ('embConCannotMatch'). For a constructor with an equality
specification, it takes the field types from the most general unifier of
the equalities, with all variables flexible. The equalities also hold in
the later columns. So it applies the unifier to them too: after KZ in
WP KZ x, the column of x has type KA Z, and KZ alone covers it. A column
without rows is covered when no constructor can match its type, as for
KB (S Z) with KBZ :: KB Z.

A catch-all row after a row with a fixed index must not reduce for a rigid
scrutinee (Note [Catch-all rows of large eliminations]). For example:

  catchAll KZ = Int
  catchAll _  = Bool

read directly, gives T:catchAll Z 'KZ = Int and T:catchAll n x = Bool.
The target T:catchAll (S Z) k, for a rigid k, is apart from the first row
because S Z is apart from Z. So the second row would fire. The term-level table does
not reduce such a call: it stays stuck until the scrutinee is a
constructor. 'expandEmbRows' replaces such catch-all positions first. As
a safety check, in a column where a row matches a constructor with an
equality specification, 'checkExhaustiveEmbMatrix' refuses a variable in a
later row. The certifier then declines the table.

A recursive call can be at other family arguments than its row:

  bigV VN       = Int
  bigV (VC _ v) = Maybe (bigV v)

gives T:bigV (S m) ('VC @m b v) = Maybe (T:bigV m v). The recursive call
is structural: its scrutinee is a field variable of the row, and the kind
of that variable is the domain at the arguments of the call
('check_self_args'). The same rule admits polymorphic recursion over a
nested datatype, such as Nest a with a field of type Nest (Maybe a).

A constructor with an equality specification can also have a retained
field ('indexedEmbDataCon'):

  data RK (n :: Nat) where
    RKZ :: RK Z
    RKS :: foreach (m :: Nat) -> RK (S m)

  g (RKS m) = Proxy m

The pattern RKS m binds the given n ~# S m, and m is the runtime Id of the
field. A pattern on the field, as in RKS Z, binds the given m ~# Z, and an
Id that it binds, as _ in RKS (S _), occurs in a given too. So
'refineEmbRow' replaces each Id that the pattern binds under a retained
field ('embPatRetained') by a fresh skolem, and gives its type in the row.
'elabEmbPat' uses that type for the field: a row type variable again, or a
fixed type as for an as-pattern. So g gets T:g @('S m) ('RKS m) = Proxy m,
with one variable m for the index and the field. A runtime Id must not
reach the axiom, so 'buildEmbClause' declines a row that has one.

'dataConInstSig' and 'dataConCannotMatch' do not take the field telescope
of such a constructor. 'embConInstSig' and 'embConCannotMatch' replace each
retained field binder by a type variable of the same name, so the unifier
can bind it. So fz :: RK Z -> Type needs no RKS row. 'conPatterns' gives a
retained field a fresh Id, as the type checker gives a wildcard.
-}

-- | The source fields of each constructor of a datatype that has a
-- constructor with a promoted retained telescope, at the given type
-- arguments. See Note [Large eliminations over retained constructors].
retainedSourceDataType :: TyCon -> [Type] -> Maybe [[(Maybe Id, Type)]]
retainedSourceDataType tc args = do
    guard (isAlgTyCon tc && isLiftedDataOrNewTyCon tc && not (isAbstractTyCon tc) &&
           null (tyConStupidTheta tc) && any (not . null . dataConRepArgBinders) cons)
    forM cons $ \con -> do
      guard (isVanillaDataCon con && dataConUserTyVars con == dataConUnivTyVars con)
      fields <- if null (dataConRepArgBinders con)
                  then map (Nothing,) <$> openDataConFieldTypes con args
                  else guard (dataConHasPromotedRetainedCon con) *> dataConSourceTelescope con args
      fields <$ guard (all (\(_, f) -> tcIsLiftedTypeKind (typeKind f) && isTauTy f &&
                                       strictlyPositiveRetainedField rec_tcs emptyVarSet f) fields)
  where
    cons = tyConDataCons tc
    rec_tcs = unitNameSet (tyConName tc)

-- | Hereditary strict positivity check for constructor fields of a datatype
-- with a promoted retained telescope. Unlike 'strictlyPositiveSourceField',
-- this descends into referenced algebraic datatypes (including GADTs and
-- retained constructors) so mutual negative recursion, nested negative
-- datatypes, and indirect contravariant wrappers are rejected.
-- See Note [Large eliminations over retained constructors] and
-- Note [Hereditary positivity in source tables].
strictlyPositiveRetainedField :: NameSet -> TyCoVarSet -> Type -> Bool
strictlyPositiveRetainedField ancestors0 pos_tvs0 ty0 =
    isJust (positive (emptyNameEnv, emptyNameEnv) ancestors0 pos_tvs0 ty0)
  where
    -- Nothing when the type is not strictly positive. Otherwise the state of
    -- the walk: for each datatype, the sets of active parameters for which
    -- its check succeeded with no other ancestor; and the result of
    -- 'reachFrom' for each datatype.
    positive :: (NameEnv [TyCoVarSet], NameEnv (Maybe NameSet)) -> NameSet -> TyCoVarSet -> Type
             -> Maybe (NameEnv [TyCoVarSet], NameEnv (Maybe NameSet))
    positive st ancestors pos_tvs ty
      | Just ty' <- coreView ty = positive st ancestors pos_tvs ty'
      | otherwise = case ty of
          TyVarTy _    -> Just st
          TermVarTy v  -> st <$ guard (not (tcIsLiftedTypeKind (varType v)))
          LitTy _      -> Just st
          CoercionTy _ -> Just st
          CastTy t _   -> positive st ancestors pos_tvs t
          FunTy _ _ _ a b ->
            negative a >>= \st' -> positive st' ancestors pos_tvs b
          DepFunTy _ b body -> do
            guard (not (reaches (idMult b)))
            st' <- negative (varType b)
            positive st' ancestors pos_tvs body
          DepDictTy dict body ->
            negative (varType dict) >>= \st' -> positive st' ancestors pos_tvs body
          ForAllTy _ b body ->
            negative (binderType b) >>= \st' ->
              positive st' ancestors (delVarSet pos_tvs (binderVar b)) body
          ExistsTy _ b body ->
            negative (varType b) >>= \st' -> positive st' ancestors (delVarSet pos_tvs b) body
          TyConApp tc args
            | isPrimTyCon tc || isPromotedDataCon tc -> positives args
            | isAlgTyCon tc, isLiftedDataOrNewTyCon tc, not (isAbstractTyCon tc)
            , null (tyConStupidTheta tc)
            , let tc_tvs = tyConTyVars tc
            , equalLength args tc_tvs ->
                if tyConName tc `elemNameSet` ancestors
                  then do
                    guard (all (\(tv, arg) -> not (reaches arg) || arg `eqType` mkTyVarTy tv)
                               (zip tc_tvs args))
                    positives args
                  else do
                    (done, reach) <- positives args
                    let formal     = mkTyVarTys tc_tvs
                        active_tvs = mkVarSet [ tv | (tv, arg) <- zip tc_tvs args, reaches arg ]
                        (tc_reach, reach') = case lookupNameEnv reach (tyConName tc) of
                          Just r  -> (r, reach)
                          Nothing -> let r = reachFrom tc
                                     in (r, extendNameEnv reach (tyConName tc) r)
                        -- See Note [Hereditary positivity in source tables].
                        in_group = maybe (not (isEmptyNameSet ancestors))
                                         (`intersectsNameSet` ancestors) tc_reach
                        ancestors' | in_group  = extendNameSet ancestors (tyConName tc)
                                   | otherwise = unitNameSet (tyConName tc)
                        succeeded = fromMaybe [] (lookupNameEnv done (tyConName tc))
                        check_con st_con con = do
                          let (univs, exs, specs, thetas, orig_scaled, _) = dataConFullSig con
                              orig_fields = map scaledThing orig_scaled
                              in_scope = mkInScopeSet $
                                mkVarSet tc_tvs `unionVarSet`
                                mkVarSet exs `unionVarSet`
                                tyCoVarsOfTypes orig_fields
                              sub = extendTvSubstList (mkEmptySubst in_scope) (zip univs formal)
                              inst = substTy sub
                              eq_active = unionVarSets
                                [ tyCoVarsOfType (inst rhs)
                                | spec <- specs
                                , let (tv, rhs) = eqSpecPair spec
                                , maybe False (`elemVarSet` active_tvs) (lookup tv (zip univs tc_tvs)) ]
                              con_pos = active_tvs `unionVarSet` eq_active
                          guard (equalLength univs tc_tvs && null thetas &&
                                 null (dataConTeleBndrs con))
                          foldM (\s f -> positive s ancestors' con_pos (inst f)) st_con orig_fields
                        checks = foldM check_con (done, reach') (tyConDataCons tc)
                        result
                          | in_group = checks
                          | active_tvs `elem` succeeded = Just (done, reach')
                          | otherwise = do
                              (done', reach'') <- checks
                              pure (extendNameEnv done' (tyConName tc) (active_tvs : succeeded), reach'')
                    result
          _ -> st <$ guard (not (tcIsLiftedTypeKind (typeKind ty)) && not (reaches ty))
      where
        reaches = reachesTarget ancestors pos_tvs
        positives = foldM (\s -> positive s ancestors pos_tvs) st
        -- A type in a negative position must not reach a target, and must be
        -- strictly positive on its own.
        negative a = do
          guard (not (reaches a))
          positive st emptyNameSet emptyVarSet a

    -- The type constructors that the constructors of the datatype mention,
    -- directly or through the constructors of other datatypes. A target is
    -- one of them exactly when 'reachesTarget' finds it from the datatype.
    -- Nothing when 'reachesTarget' answers True there for each target.
    reachFrom :: TyCon -> Maybe NameSet
    reachFrom tc = snd <$> enter (emptyNameSet, emptyNameSet) tc
      where
        enter (visited, heads) dt =
          foldM con (extendNameSet visited (tyConName dt), heads) (tyConDataCons dt)
        con acc dc = do
          let (_, _, specs, thetas, orig_scaled, _) = dataConFullSig dc
          guard (null thetas && null (dataConTeleBndrs dc))
          foldM go acc (map scaledThing orig_scaled ++ map (snd . eqSpecPair) specs)
        go acc t
          | Just t' <- coreView t = go acc t'
          | otherwise = case t of
              TyVarTy _         -> Just acc
              TermVarTy v       -> acc <$ guard (not (tcIsLiftedTypeKind (varType v)))
              LitTy _           -> Just acc
              CoercionTy _      -> Just acc
              CastTy t' _       -> go acc t'
              AppTy a b         -> foldM go acc [a, b]
              FunTy _ _ _ a b   -> foldM go acc [a, b]
              DepFunTy _ b body -> foldM go acc [varType b, idMult b, body]
              DepDictTy d body  -> foldM go acc [varType d, body]
              ForAllTy _ b body -> foldM go acc [binderType b, body]
              ExistsTy _ b body -> foldM go acc [varType b, body]
              TyConApp dt args  -> do
                (visited, heads) <- foldM go acc args
                let heads' = extendNameSet heads (tyConName dt)
                if isAlgTyCon dt && isLiftedDataOrNewTyCon dt && not (isAbstractTyCon dt)
                   && not (tyConName dt `elemNameSet` visited)
                  then enter (visited, heads') dt
                  else Just (visited, heads')
              _ -> Nothing

    -- Does the type mention a target, or a variable of the set, directly or
    -- through the constructors of a datatype?
    reachesTarget :: NameSet -> TyCoVarSet -> Type -> Bool
    reachesTarget targets init_tvs ty = isNothing (go emptyNameSet init_tvs ty)
      where
        -- Nothing when the type reaches a target. Otherwise the datatypes
        -- whose constructors the walk visited.
        go visited tvs t0
          | Just t' <- coreView t0 = go visited tvs t'
          | otherwise = case t0 of
              TyVarTy v         -> visited <$ guard (not (v `elemVarSet` tvs))
              TermVarTy v       -> visited <$ guard (not (tcIsLiftedTypeKind (varType v)))
              LitTy _           -> Just visited
              CoercionTy _      -> Just visited
              CastTy t _        -> go visited tvs t
              AppTy a b         -> walk tvs [a, b]
              FunTy _ _ _ a b   -> walk tvs [a, b]
              DepFunTy _ b body -> walk tvs [varType b, idMult b, body]
              DepDictTy d body  -> walk tvs [varType d, body]
              ForAllTy _ b body ->
                walk tvs [binderType b] >>= \vis -> go vis (delVarSet tvs (binderVar b)) body
              ExistsTy _ b body ->
                walk tvs [varType b] >>= \vis -> go vis (delVarSet tvs b) body
              TyConApp tc args
                | tyConName tc `elemNameSet` targets -> Nothing
                | otherwise -> do
                    visited' <- walk tvs args
                    if isAlgTyCon tc && isLiftedDataOrNewTyCon tc && not (isAbstractTyCon tc)
                       && not (tyConName tc `elemNameSet` visited')
                      then foldM walk_con (extendNameSet visited' (tyConName tc)) (tyConDataCons tc)
                      else Just visited'
              _ -> visited <$ guard (isEmptyNameSet targets && isEmptyVarSet tvs)
          where
            walk tvs' = foldM (\vis -> go vis tvs') visited

        -- The walk checks the constructors of a datatype with an empty set of
        -- variables. It thus visits each datatype once.
        walk_con visited con = do
          let (_, _, specs, thetas, orig_scaled, _) = dataConFullSig con
          guard (null thetas && null (dataConTeleBndrs con))
          foldM (\vis -> go vis emptyVarSet) visited
                (map scaledThing orig_scaled ++ map (snd . eqSpecPair) specs)

{- Note [Hereditary positivity in source tables]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
'strictlyPositiveRetainedField' goes into the constructors of each datatype
that a field mentions. It keeps a set of ancestors: the datatypes on the path
from the domain to the current type. An ancestor is a target. A field must not
mention it in a negative position, and a recursive occurrence of it must have
uniform arguments.

A walk that follows each path is exponential in a DAG of datatypes. When each
type has two fields of the types below it, there are 2^n paths but only 2n
types. Thus the walk does as follows when it goes into a datatype D:

  * The check of D reads an ancestor in two ways: as a target of
    'reachesTarget' on a part of a constructor of D, and as a type constructor
    that occurs in a constructor of D. In both, D reaches the ancestor
    ('reachFrom'). The check of a datatype E that D mentions reads only
    ancestors that E reaches, and D reaches each datatype that E reaches.
    Thus an ancestor that D does not reach does not change the result.

  * When D reaches none of its ancestors, the walk keeps D as the only
    ancestor. The result of the check of D is then a function of D and its
    active parameters. The walk keeps the checks that succeeded, and does not
    do them again. A check that fails makes the complete result False.

  * Otherwise the walk keeps all the ancestors, and checks D again on each
    path. An ancestor that occurs again on a path stops the walk there. This
    is the case when D and an ancestor are in a group of mutually recursive
    datatypes. It is also the case when 'reachFrom' cannot tell which
    datatypes D reaches (a constructor with a context or a telescope, or a
    field type that it cannot read), and 'reachesTarget' then answers True for
    each target.

In a DAG, D reaches none of its ancestors. Thus the walk checks each datatype
once for each set of active parameters. In a group of mutually recursive
datatypes, the walk follows each path in the group, and the cost is
exponential in the size of the group. One back edge is sufficient to make a
large group: when the bottom of a DAG has a field of the domain type, all the
DAG is in the group of the domain. The walk keeps the result of 'reachFrom'
for each datatype, so the decision costs little on each path.

'reachesTarget' also visits each datatype once. It checks the constructors of a
datatype with an empty set of type variables. Thus a second visit cannot find a
target that the first visit did not find.
-}

-- | A closed domain of a large elimination with a retained constructor.
-- The conditions on the type arguments are those of 'ordinaryDataType'.
-- See Note [Large eliminations over retained constructors].
retainedDataType :: Type -> Maybe (TyCon, [Type])
retainedDataType ty = do
    (tc, args) <- caseDatatype ty
    guard (all (tcIsLiftedTypeKind . tyVarKind) (tyConTyVars tc) &&
           all (\a -> tcIsLiftedTypeKind (typeKind a) && noFreeVarsOfType a && isTauTy a) args)
    (tc, args) <$ retainedSourceDataType tc args

ordinaryArrows :: Type -> Maybe ([Type], Type)
ordinaryArrows ty
  | Just (arg, rest) <- caseArrow ty = ordinaryDataType arg *> ((\(as, r) -> (arg : as, r)) <$> ordinaryArrows rest)
  | otherwise = ([], ty) <$ ordinaryDataType ty

{- Note [Short-circuiting polySourceArgTypeWith]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
'polySourceArgTypeWith' accepts a type when 'strictlyPositiveSourceField' holds
and either the type is a lifted, type-family-free tau type over @allowed_tvs@
or 'polySourceTypeWith' accepts it.

Evaluate 'strictlyPositiveSourceField' once and test the local tau-type check
before 'polySourceTypeWith'. Testing 'polySourceTypeWith' first walks every
path through mutually recursive datatype definitions on every argument type,
even when the local check already accepts the type in time proportional to the
type itself.
-}

polySourceType :: [TyVar] -> Type -> Bool
polySourceType = polySourceTypeWith emptyNameSet

polySourceTypeWith :: NameSet -> [TyVar] -> Type -> Bool
polySourceTypeWith seen allowed_tvs ty
  | Just tv <- getTyVar_maybe ty = tv `elem` allowed_tvs && tcIsLiftedTypeKind (tyVarKind tv)
  | isTyFamFree ty, Just (tc, args) <- caseDatatype ty, null (tyConStupidTheta tc)
  , let tc_tvs = tyConTyVars tc
  , equalLength args tc_tvs, all (tcIsLiftedTypeKind . tyVarKind) tc_tvs
  , all (polySourceArgTypeWith seen allowed_tvs) args =
      tyConName tc `elemNameSet` seen || (null args && isEnumerationTyCon tc) ||
      let seen' = extendNameSet seen (tyConName tc); formal = mkTyVarTys tc_tvs
      in strictlyPositiveTyCon tc &&
         all (\con -> isVanillaDataCon con && dataConUserTyVars con == dataConUnivTyVars con &&
                      maybe False (all (\f -> strictlyPositiveSourceField seen' emptyVarSet f &&
                                              polySourceArgShape seen' tc_tvs f))
                            (openDataConFieldTypes con formal))
             (tyConDataCons tc)
  | otherwise = False

polySourceArgType :: [TyVar] -> Type -> Bool
polySourceArgType = polySourceArgTypeWith emptyNameSet

-- | See Note [Short-circuiting polySourceArgTypeWith].
polySourceArgTypeWith :: NameSet -> [TyVar] -> Type -> Bool
polySourceArgTypeWith seen allowed_tvs ty =
    strictlyPositiveSourceField seen emptyVarSet ty
    && polySourceArgShape seen allowed_tvs ty

-- | Local shape check for 'polySourceArgTypeWith' after strict positivity holds.
-- See Note [Short-circuiting polySourceArgTypeWith].
polySourceArgShape :: NameSet -> [TyVar] -> Type -> Bool
polySourceArgShape seen allowed_tvs ty =
    (tcIsLiftedTypeKind (typeKind ty) && isTyFamFree ty && isTauTy ty &&
     all (\tv -> tv `elem` allowed_tvs && tcIsLiftedTypeKind (tyVarKind tv)) (tyCoVarsOfTypeList ty))
    || polySourceTypeWith seen allowed_tvs ty

strictlyPositiveTyCon :: TyCon -> Bool
strictlyPositiveTyCon tc
  | isAlgTyCon tc, isLiftedDataOrNewTyCon tc, not (isAbstractTyCon tc), null (tyConStupidTheta tc)
  , let tc_tvs  = tyConTyVars tc
        formal  = mkTyVarTys tc_tvs
        rec_tcs = unitNameSet (tyConName tc)
  , all (\con -> isVanillaDataCon con && dataConUserTyVars con == dataConUnivTyVars con &&
                 maybe False (all (strictlyPositiveSourceField rec_tcs emptyVarSet))
                       (openDataConFieldTypes con formal))
        (tyConDataCons tc)
  = True
  | otherwise = False

-- | Hereditary strict positivity check for datatypes scrutinized by certified
-- source equations. Rejects negative recursive occurrences such as
-- @data Loop = MkLoop (Loop -> Nat)@ or indirect contravariant containers
-- @data Contra a = MkContra (a -> Nat); data Ind = MkInd (Contra Ind)@.
strictlyPositiveSourceField :: NameSet -> TyCoVarSet -> Type -> Bool
strictlyPositiveSourceField rec_tcs pos_tvs ty0
  | Just ty' <- coreView ty0 = strictlyPositiveSourceField rec_tcs pos_tvs ty'
  | no_target ty0 = True
  | otherwise = case ty0 of
      TyVarTy _ -> True
      FunTy _ _ _ a b ->
        no_target a && strictlyPositiveSourceField rec_tcs pos_tvs b
      DepFunTy _ b body ->
        no_target (varType b) && no_target (idMult b) &&
        strictlyPositiveSourceField rec_tcs pos_tvs body
      DepDictTy d body ->
        no_target (varType d) &&
        strictlyPositiveSourceField rec_tcs pos_tvs body
      ForAllTy _ b body ->
        no_target (binderType b) &&
        strictlyPositiveSourceField rec_tcs (delVarSet pos_tvs (binderVar b)) body
      ExistsTy _ b body ->
        no_target (varType b) &&
        strictlyPositiveSourceField rec_tcs (delVarSet pos_tvs b) body
      CastTy t _ -> strictlyPositiveSourceField rec_tcs pos_tvs t
      TyConApp tc args
        | isAlgTyCon tc, isLiftedDataOrNewTyCon tc, not (isAbstractTyCon tc), null (tyConStupidTheta tc)
        , let tc_tvs = tyConTyVars tc
        , equalLength args tc_tvs
        , all (\con -> isVanillaDataCon con && dataConUserTyVars con == dataConUnivTyVars con)
              (tyConDataCons tc)
        -> if tyConName tc `elemNameSet` rec_tcs
             then all no_target args || eqTypes args (mkTyVarTys tc_tvs)
             else strictlyPositiveTyCon tc &&
                  all (strictlyPositiveSourceField rec_tcs pos_tvs) args &&
                  let active_tvs = mkVarSet [ tv | (tv, arg) <- zip tc_tvs args, not (no_target arg) ]
                      rec_tcs'   = extendNameSet rec_tcs (tyConName tc)
                      formal     = mkTyVarTys tc_tvs
                  in isEmptyVarSet active_tvs ||
                     all (\con -> maybe False
                                    (all (strictlyPositiveSourceField rec_tcs' active_tvs))
                                    (openDataConFieldTypes con formal))
                         (tyConDataCons tc)
      _ -> False
  where
    no_target t = isEmptyVarSet (tyCoVarsOfType t `intersectVarSet` pos_tvs)
               && not (any ((`elemNameSet` rec_tcs) . tyConName) (nonDetEltsUniqSet (tyConsOfType t)))

isPairPermutationType :: Type -> Bool
isPairPermutationType ty = isJust $ do
    (_, x, y, result) <- pairCaseType ty
    guard (x /= y && result `eqType` mkTyConApp (tupleTyCon Boxed 2) (mkTyVarTys [y, x]))

isPermutingConstructorCase :: ConstructorCaseType -> Bool
isPermutingConstructorCase (ConstructorCaseType _ root args [_] 0 result) = isJust $ do
    (target, new_args) <- caseDatatype result
    old <- traverse getTyVar_maybe args
    new <- traverse getTyVar_maybe new_args
    guard (root == target && old /= new && mkUniqSet old == mkUniqSet new && length old == length new)
isPermutingConstructorCase _ = False

pairCaseType :: Type -> Maybe ([ForAllTyBinder], TyVar, TyVar, Type)
pairCaseType tau = do
    let (telescope, body) = splitForAllForAllTyBinders tau
    binders <- traverse liftedSourceBinder telescope
    (domain, result) <- caseArrow body
    (tuple, [first, second]) <- splitTyConApp_maybe domain
    guard (tuple == tupleTyCon Boxed 2)
    x <- getTyVar_maybe first
    y <- getTyVar_maybe second
    let field ty = ty `eqType` first || ty `eqType` second
        params = binderVars binders
    guard ((field result || case splitTyConApp_maybe result of
              Just (tc, [a, b]) -> tc == tuple && field a && field b; _ -> False) &&
           x `elem` params && y `elem` params && all (\v -> v == x || v == y) params)
    pure (binders, x, y, result)

liftedSourceBinder :: (Matchability, ForAllTyBinder) -> Maybe ForAllTyBinder
liftedSourceBinder (ma, binder@(Bndr a (Invisible _)))
  | ma `eqType` unmatchableDataConTy, isTyVar a, varType a `eqType` liftedTypeKind = Just binder
liftedSourceBinder _ = Nothing

constructorHelperType :: Type -> Maybe ([ForAllTyBinder], [Type], Type)
constructorHelperType ty = do
    (binders@(_ : _), domains, result) <- splitCoreSignature ty
    guard (all (isLiftedTypeKind . varType) (binderVars binders) &&
           all (caseKind (mkTyVarTys (binderVars binders))) (result : domains))
    pure (binders, domains, result)

isIdentitySourceType :: Type -> Bool
isIdentitySourceType ty = case constructorHelperType ty of
    Just ([Bndr a _], [domain], result) -> getTyVar_maybe domain == Just a && domain `eqType` result
    _ -> False

isFinalCoreIdentity :: Id -> Bool
isFinalCoreIdentity v = finalCoreMapperOwner v && isIdentitySourceType (varType v)

compositionSourceType :: Type -> Maybe ([ForAllTyBinder], [Type], Type)
compositionSourceType ty = do
    let (parameters, body) = splitForAllForAllTyBinders ty
    guard (lengthIs parameters 3)
    telescope <- traverse liftedSourceBinder parameters
    (f, rest) <- caseArrow body; (g, arrow) <- caseArrow rest; (input, output) <- caseArrow arrow
    (middle, f_out) <- caseArrow f; (g_in, g_out) <- caseArrow g
    guard (eqTypes [input, middle, output] [g_in, g_out, f_out])
    variables <- traverse getTyVar_maybe [input, middle, output]
    (telescope, [f, g, input], output) <$ guard (mkUniqSet (binderVars telescope) == mkUniqSet variables)

isCompositionSourceTable :: TyCon -> Bool
isCompositionSourceTable table = isJust $ do
    _ <- sourceTableTermOcc (nameOccName (tyConName table))
    (telescope, domains, _) <- compositionSourceType (tyConKind table)
    axiom <- closedFamilyTyConCoAxiom_maybe table
    [branch] <- pure (fromBranches (coAxiomBranches axiom))
    let vars = coAxBranchTyVars branch
    (params, [f, g, x]) <- pure (splitAt (length telescope) vars)
    guard (coAxiomRole axiom == Nominal && lengthIs params 3 && lengthIs domains 3 && null (coAxBranchCoVars branch) &&
           eqTypes (coAxBranchLHS branch) (mkTyVarTys vars) &&
           coAxBranchRHS branch `eqType` mkAppTy (mkTyVarTy f) (mkAppTy (mkTyVarTy g) (mkTyVarTy x)))

listFoldType :: Type -> Maybe ConstructorCaseType
listFoldType ty = do
    let (telescope, body) = splitForAllForAllTyBinders ty
    binders <- traverse ordinaryCaseBinder telescope
    guard (all (isLiftedTypeKind . varType . binderVar) binders)
    (cb, r1) <- caseArrow body; (seed, r2) <- caseArrow r1; (list, result) <- caseArrow r2
    (el, cb_r) <- caseArrow cb; (st, out) <- caseArrow cb_r
    (tc, [param]) <- caseDatatype list
    guard (tc == listTyCon && el `eqType` param && all (eqType seed) [st, out, result])
    case mkTyVarTys (binderVars binders) of
      []     -> guard (noFreeVarsOfType el && noFreeVarsOfType seed)
      [a, b] -> guard (eqTypes [el, seed] [a, b] || eqTypes [el, seed] [b, a])
      _      -> Nothing
    pure (ConstructorCaseType binders tc [el] [cb, seed, list] 2 result)

isListFoldTable :: TyCon -> Bool
isListFoldTable = hasSourceTableAxiom True (isJust . listFoldType)

listZipWithType :: Type -> Maybe ConstructorCaseType
listZipWithType ty = do
    let (telescope, body) = splitForAllForAllTyBinders ty
    binders <- traverse ordinaryCaseBinder telescope
    [a, b, c] <- pure (mkTyVarTys (binderVars binders))
    (cb, r1) <- caseArrow body; (left, r2) <- caseArrow r1; (right, result) <- caseArrow r2
    guard (all (isLiftedTypeKind . varType . binderVar) binders &&
           cb `eqType` mkVisFunTyManyU a (mkVisFunTyManyU b c) && eqTypes [left, right, result] (map mkListTy [a, b, c]))
    pure (ConstructorCaseType binders listTyCon [a] [cb, left, right] 1 result)

isListZipWithTable :: TyCon -> Bool
isListZipWithTable = hasSourceTableAxiom True (isJust . listZipWithType)

listReverseWrapperType :: Type -> Maybe [ForAllTyBinder]
listReverseWrapperType ty = do
    (binders@[Bndr el _], [domain], output) <- constructorHelperType ty
    binders <$ guard (domain `eqType` mkListTy (mkTyVarTy el) && domain `eqType` output)

isReverseWorkerTable :: TyCon -> Bool
isReverseWorkerTable table
  | hasSourceTableAxiom True (maybe False isBinaryListCase . constructorCaseType) table
  , Just axiom <- closedFamilyTyConCoAxiom_maybe table =
      any (\br -> fmap fst (splitTyConApp_maybe (coAxBranchRHS br)) == Just table) (fromBranches (coAxiomBranches axiom))
  | otherwise = False

isFinalCoreReverseWrapper :: Id -> Bool
isFinalCoreReverseWrapper owner = finalCoreMapperOwner owner && isJust (sourceTableId_maybe owner >>= reverseWrapperWorker)

reverseWrapperWorker :: TyCon -> Maybe TyCon
reverseWrapperWorker table = do
    guard (hasSourceTableAxiom True (isJust . listReverseWrapperType) table)
    [branch] <- fromBranches . coAxiomBranches <$> closedFamilyTyConCoAxiom_maybe table
    [element, operand] <- pure (coAxBranchTyVars branch)
    let kind = mkTyVarTy element; left = mkTyVarTy operand
    (worker, [actual, input, nil]) <- splitTyConApp_maybe (coAxBranchRHS branch)
    worker <$ guard (null (coAxBranchCoVars branch) && eqTypes (coAxBranchLHS branch) [kind, left] &&
                     eqTypes [actual, input, nil] [kind, left, mkTyConApp (promoteDataCon nilDataCon) [kind]] &&
                     isReverseWorkerTable worker)

partialConstructorCaseType :: Type -> Maybe ConstructorCaseType
partialConstructorCaseType ty = do
    (domains@(first : _ : _), result) <- ordinaryArrows ty
    (root, args) <- ordinaryDataType first
    (_, []) <- ordinaryDataType result
    guard (root /= listTyCon && root /= tupleTyCon Boxed 2 && all (caseKind []) (result : domains))
    pure (ConstructorCaseType [] root args domains 0 result)

isPartialConstructorCaseTable :: TyCon -> Bool
isPartialConstructorCaseTable table = isJust $ do
    _ <- sourceTableTermOcc (nameOccName (tyConName table))
    ConstructorCaseType _ root _ domains _ _ <- partialConstructorCaseType (tyConKind table)
    axiom <- closedFamilyTyConCoAxiom_maybe table
    let branchRoot br = do
          lhs : carried <- pure (coAxBranchLHS br)
          (con, rest_args) <- splitPromotedDataConApp lhs
          let fields = drop (length (dataConUnivTyVars con)) rest_args
          con <$ guard (equalLength domains (lhs : carried) && dataConTyCon con == root &&
                        lengthIs fields (dataConSourceArity con) &&
                        eqTypes (fields ++ carried) (mkTyVarTys (coAxBranchTyVars br)))
    roots <- traverse branchRoot (fromBranches (coAxiomBranches axiom))
    guard (not (null roots) && length roots < length (tyConDataCons root) && sizeUniqSet (mkUniqSet roots) == length roots)

checkedBranchPredicate :: Id -> Maybe TyCon
checkedBranchPredicate callee = do
    table <- sourceTableId_maybe callee
    table <$ guard ((isFinalStructuralSource callee || (isNominalStructuralSource callee && isTwoStructuralCaseTable table)) &&
                    tyConResKind table `eqType` boolTy)

booleanSelector :: TyCon -> Maybe TyCon
booleanSelector table = do
    select <- sourceTableCallees table >>= find (isFilterGuardFor table)
    _ <- partialConstructorCaseType (tyConKind table)
    let result = tyConResKind table
    (domains, selected) <- ordinaryArrows (tyConKind select)
    select <$ guard (eqTypes domains [boolTy, result, result] && selected `eqType` result)

filterGuardOcc :: OccName -> OccName
filterGuardOcc = mkSourceTableOcc . mkVarOcc . ("#guard:" ++) . occNameString

isSourceFilterGuard :: TyCon -> Bool
isSourceFilterGuard tc = isJust (sourceTableTermOcc (nameOccName (tyConName tc)) >>= stripPrefix "#guard:" . occNameString)

isFilterGuardFor :: TyCon -> TyCon -> Bool
isFilterGuardFor primary candidate =
    nameModule_maybe root == nameModule_maybe guard_name &&
    maybe False ((== nameOccName guard_name) . filterGuardOcc) (sourceTableTermOcc (nameOccName root))
  where
    root = tyConName primary; guard_name = tyConName candidate

-- | Name the private continuation for one nominal Maybe result case.
maybeResultOcc :: OccName -> OccName
maybeResultOcc = mkVarOcc . ("#maybe-result:" ++) . occNameString

-- | Check the reserved family name. Use 'isMaybeResultCompanionFor' to
-- verify that a particular owner can use it.
isMaybeResultCompanion :: TyCon -> Bool
isMaybeResultCompanion tc = isJust (sourceTableTermOcc (nameOccName (tyConName tc)) >>=
                                  stripPrefix "#maybe-result:" . occNameString)

isMaybeResultCompanionFor :: TyCon -> TyCon -> Bool
isMaybeResultCompanionFor primary candidate =
    isMaybeResultCompanion candidate && nameModule_maybe root == nameModule_maybe target &&
    maybe False ((== nameOccName target) . mkSourceTableOcc . maybeResultOcc)
      (sourceTableTermOcc (nameOccName root)) &&
    case dropWhile isInvisibleTyConBinder (tyConBinders candidate) of
      b : _ | Just (tc, [_]) <- caseDatatype (varType (binderVar b)) -> tc == maybeTyCon
      _ -> False
  where
    root = tyConName primary
    target = tyConName candidate

witnessCompanionOcc :: OccName -> OccName
witnessCompanionOcc = mkSourceTableOcc . mkVarOcc . ("#witness:" ++) . occNameString

-- | Identify the reserved family name. The name alone grants no permission
-- to use its equations.
isWitnessCompanion :: TyCon -> Bool
isWitnessCompanion tc =
    isJust (sourceTableTermOcc (nameOccName (tyConName tc)) >>= stripPrefix "#witness:" . occNameString)

-- | Verify both nominal equations and their specialization, using the exact
-- owner table. See Note [Specialized retained witness projections].
isWitnessCompanionFor :: TyCon -> TyCon -> Bool
isWitnessCompanionFor primary candidate = isWitnessCompanion candidate && isJust (do
    term <- sourceTableTermOcc (nameOccName root)
    guard (nameModule_maybe root == nameModule_maybe target && witnessCompanionOcc term == nameOccName target)
    (con, args, domain, result) <- specializedRetainedWitnessType (tyConKind primary)
    forward <- nominalRow primary
    [arg] <- traverse getTyVar_maybe (coAxBranchLHS forward)
    guard (coAxBranchTyVars forward == [arg] && varType arg `eqType` domain &&
           coAxBranchRHS forward `eqType` mkTyConApp candidate (args ++ [mkTyVarTy arg]))
    row <- nominalRow candidate
    let arity = length args
        (param_pats, patterns) = splitAt arity (coAxBranchLHS row)
        (binders, body) = splitForAllForAllTyBinders (tyConKind candidate)
    [pat] <- pure patterns
    params <- traverse getTyVar_maybe param_pats
    tele <- traverse ordinaryCaseBinder binders
    guard (tyConArity primary == 1 && tyConArity candidate == arity + 1 &&
           lengthIs params arity && lengthIs tele arity)
    (actual, con_args) <- splitPromotedDataConApp pat
    witness : fields <- traverse getTyVar_maybe (drop arity con_args)
    let generic = mkTyVarTys params
        instantiate = substTyWith params args
    (generic_domain, generic_result) <- caseArrow (substTyWith (binderVars tele) generic body)
    guard (actual == con && coAxBranchTyVars row == params ++ (witness : fields) &&
           eqTypes (take arity con_args) generic &&
           Core.nativeIndexArgKinds con generic (mkTyVarTys (witness : fields)) &&
           typeKind pat `eqType` generic_domain && varType witness `eqType` generic_result &&
           instantiate generic_domain `eqType` domain && instantiate generic_result `eqType` result &&
           coAxBranchRHS row `eqType` mkTyVarTy witness))
  where
    root = tyConName primary
    target = tyConName candidate
    nominalRow table = do
      ax <- closedFamilyTyConCoAxiom_maybe table
      [row] <- pure (fromBranches (coAxiomBranches ax))
      row <$ guard (coAxiomRole ax == Nominal && null (coAxBranchCoVars row) &&
                    all (== Nominal) (coAxBranchRoles row) && all isTyFamFree (coAxBranchLHS row))

-- | Find the owned witness companion without traversing unrelated calls.
witnessCompanion_maybe :: TyCon -> Maybe TyCon
witnessCompanion_maybe root = do
    ax <- closedFamilyTyConCoAxiom_maybe root
    [row] <- pure (fromBranches (coAxiomBranches ax))
    TyConApp candidate _ <- pure (coAxBranchRHS row)
    candidate <$ guard (isWitnessCompanionFor root candidate)

-- | Private tables to register along with a nominal source table.
sourceTableCompanions :: TyCon -> [TyCon]
sourceTableCompanions root =
    filter (\tc -> isSourceFilterGuard tc || isMaybeResultCompanionFor root tc)
      (fromMaybe [] (sourceTableCallees root)) ++ maybeToList (witnessCompanion_maybe root)

-- | Recover the recursive groups that own a Maybe continuation. Call this
-- only when a local companion exists. Reuse each table's outgoing edges
-- for the graph and for the ownership check.
maybeResultSourceSccs :: [TyCon] -> [[TyCon]]
maybeResultSourceSccs tables =
    [ map fst group | CyclicSCC group <- stronglyConnCompFromEdgedVerticesUniq nodes
                    , let names = mkNameSet (map (tyConName . fst) group)
                    , any (hasCompanion names) group ]
  where
    hasCompanion names (owner, callees) = any (\tc -> tyConName tc `elemNameSet` names &&
                                                       isMaybeResultCompanionFor owner tc) callees
    nodes = collect emptyNameSet tables
    local_modules = nubBy (==) (map (nameModule_maybe . tyConName) tables)
    collect _ [] = []
    collect seen (tc : rest)
      | name `elemNameSet` seen || nameModule_maybe name `notElem` local_modules = collect seen rest
      | otherwise = DigraphNode (tc, callees) name (map tyConName callees) :
          collect (extendNameSet seen name) (callees ++ rest)
      where
        name = tyConName tc
        callees = fromMaybe [] (sourceTableCallees tc)

finalCoreSourceFamilies :: Id -> [TyCon]
finalCoreSourceFamilies owner = do
    primary <- maybeToList (sourceTableId_maybe owner)
    primary : filter (isFilterGuardFor primary) (fromMaybe [] (sourceTableCallees primary))

finalCoreMapperOwner :: Id -> Bool
finalCoreMapperOwner v = case idDetails v of { SourceTableId _ _ FinalCoreSourceTable -> True; _ -> False }

finalCoreMappers :: [Core.CoreBind] -> [Id]
finalCoreMappers = filter finalCoreMapperOwner . concatMap Core.bindersOf

isFinalCoreCaseTable :: TyCon -> Bool
isFinalCoreCaseTable table =
    not (isMaybeResultCompanion table || isWitnessCompanion table) &&
    (isFinalCoreListCaseTable table || isTwoStructuralCaseTable table ||
     isPartialConstructorCaseTable table || isJust (booleanSelector table))

isFinalCoreListCaseTableBase :: TyCon -> Bool
isFinalCoreListCaseTableBase table =
    isListFoldTable table || isListZipWithTable table || isReverseWorkerTable table ||
    isJust (reverseWrapperWorker table) || isTwoListCaseTable table || isSizeListCaseTable table

isFinalCoreListCaseTable :: TyCon -> Bool
isFinalCoreListCaseTable table = isFinalCoreListCaseTableBase table || isFinalSourceListTable table

isFinalSourceListTable :: TyCon -> Bool
isFinalSourceListTable table = isJust $ do
    guard (hasSourceTableAxiom True (not . hasArrowDomain) table &&
           not (isFinalCoreListCaseTableBase table || isTwoStructuralCaseTable table ||
                isPartialConstructorCaseTable table || isJust (booleanSelector table) ||
                isSourceFilterGuard table || isMaybeResultCompanion table || isWitnessCompanion table))
    branches <- fromBranches . coAxiomBranches <$> closedFamilyTyConCoAxiom_maybe table
    let tcs = tyConsOfTypes (map coAxBranchRHS branches)
    guard (lengthAtLeast branches 2 && not (isAppendBranches table branches) &&
           (promoteDataCon consDataCon `elementOfUniqSet` tcs || promoteDataCon nilDataCon `elementOfUniqSet` tcs))
  where
    hasArrowDomain ty = go (snd (splitForAllForAllTyBinders ty))
      where go t | Just (dom, rest) <- caseArrow t = isJust (caseArrow dom) || go rest | otherwise = False
    isAppendBranches fam [b1, b2]
      | Just (_, TyVarTy v1) <- unsnoc (coAxBranchLHS b1), coAxBranchRHS b1 `eqType` mkTyVarTy v1
      , lengthIs (coAxBranchLHS b2) (tyConArity fam)
      , Just (c, [_, _, tail_ty]) <- splitTyConApp_maybe (coAxBranchRHS b2), c == promoteDataCon consDataCon
      , Just (rec_fam, _) <- splitTyConApp_maybe tail_ty = rec_fam == fam
    isAppendBranches _ _ = False

-- | Ticks that do not change pure value semantics or strictness, so Core
-- source-equation validation can look through them. 'HpcTick' stays excluded
-- to preserve the HPC soundness guard in
-- Note [Fallback for uncertified local source functions].
isSourceBreakpoint :: CoreTickish -> Bool
isSourceBreakpoint Breakpoint{} = True
isSourceBreakpoint SourceNote{} = True
isSourceBreakpoint ProfNote{}   = True
isSourceBreakpoint _            = False

sourceMapperType :: Type -> Bool
sourceMapperType tau =
    maybe False isPermutingConstructorCase (constructorCaseType tau) || isPairPermutationType tau || isJust mapper
  where
    mapper = do
      ConstructorCaseType binders root params [callback, _] 1 result <- constructorCaseType tau
      guard (all (tcIsLiftedTypeKind . tyVarKind) (binderVars binders))
      (input, output) <- caseArrow callback
      a <- getTyVar_maybe input; b <- getTyVar_maybe output
      vars <- traverse getTyVar_maybe params
      guard (a `elem` vars && (a == b || b `notElem` vars) && mkUniqSet (binderVars binders) == mkUniqSet (b : vars) &&
             result `eqType` mkTyConApp root [if v == a then output else mkTyVarTy v | v <- vars])

isSourceConstructorCase :: TyCon -> Bool
isSourceConstructorCase = isJust . sourceCaseVisibleArity

sourceCaseVisibleArity :: TyCon -> Maybe Int
sourceCaseVisibleArity table
  | isMaybeResultCompanion table || isWitnessCompanion table = Nothing
  | isJust (reverseWrapperWorker table) = Just 1
  | isListFoldTable table = Just 3
  | not (hasSourceTableAxiom True (const True) table) = Nothing
  | isJust (witnessCompanion_maybe table) = Just 1
  | Just axiom <- closedFamilyTyConCoAxiom_maybe table =
      let branches = fromBranches (coAxiomBranches axiom)
          kind = tyConKind table
      in case pairCaseType kind of
          Just (tele, _, _, _) -> case traverse (fmap fst . caseBranch tele) branches of
            Just [con] | con == tupleDataCon Boxed 2 -> Just 1
            _ -> Nothing
          Nothing
            | Just (expected_cons, ConstructorCaseType tele _ _ _ _ _) <- retainedWitnessType kind -> do
                let arity = length tele
                    witness_lbls =
                      [ flLabel fl
                      | dc <- expected_cons
                      , (fl, Just _) <- zip (dataConFieldLabels dc) (dataConRepArgBinders dc) ]
                    is_witness_slot con idx
                      | not (null (dataConFieldLabels con))
                      = case drop idx (dataConFieldLabels con) of
                          fl : _ -> flLabel fl `elem` witness_lbls
                          []     -> False
                      | otherwise
                      = case drop idx (dataConRepArgBinders con) of
                          Just _ : _ -> True
                          _          -> False
                    check_branch branch = do
                      (con, field_vars) <- caseBranch tele branch
                      ([pattern_ty], _) <- branchPatterns tele branch
                      (_, rest_args) <- splitPromotedDataConApp pattern_ty
                      guard (eqTypes (take arity rest_args) (mkTyVarTys (take arity (coAxBranchTyVars branch))) &&
                             any (\(idx, fv) -> is_witness_slot con idx && coAxBranchRHS branch `eqType` fv)
                                 (zip [0..] field_vars))
                      pure con
                matched_cons <- traverse check_branch branches
                1 <$ guard (lengthIs branches (length expected_cons) &&
                            mkUniqSet matched_cons == mkUniqSet expected_cons)
            | otherwise -> case constructorCaseType kind <|> monomorphicGuardedListCaseType kind of
                Just (ConstructorCaseType tele tc _ domains pos _)
                  | isNothing (monomorphicEnumCaseArity kind), let vis = length domains
                  , Just roots <- traverse (projectionBranch tele tc vis pos) branches
                  , mkUniqSet roots == mkUniqSet (tyConDataCons tc) -> Just vis
                _ -> indexedSourceTableVisibleArity table
  | otherwise = Nothing
  where
    projectionBranch tele tc vis root branch = do
      (patterns, vars) <- branchPatterns tele branch
      guard (lengthIs patterns vis)
      (before, root_pat, after) <- splitCaseOperand root patterns
      (root_con, _) <- constructorPattern root_pat
      leaves <- concat <$> traverse patternLeaves patterns
      root_con <$ guard (dataConTyCon root_con == tc && eqTypes leaves vars &&
                         resultPattern (before ++ after) vars False (coAxBranchRHS branch))

    patternLeaves ty | isJust (getTyVar_maybe ty) = Just [ty]
                     | otherwise = constructorPattern ty >>= fmap concat . traverse patternLeaves . snd

    resultPattern carried vars under_con ty
      | any (eqType ty) vars = True
      | Just (helper, args) <- splitTyConApp_maybe ty, isFilterGuardFor table helper
      , lengthIs args (tyConArity helper), [pred_res, p, x, xs] <- drop (helperInvisibleArity helper) args
      , any (eqType p) carried, Just (dom, res) <- caseArrow (typeKind p) =
          dom `eqType` typeKind x && res `eqType` boolTy && pred_res `eqType` mkAppTy p x &&
          all (\v -> any (eqType v) vars) [p, x, xs]
      | Just (con, fields) <- constructorPattern ty =
          lengthIs fields (dataConRepArity con) && all (resultPattern carried vars True) fields
      | under_con, Just (fun, arg) <- splitAppTy_maybe ty, any (eqType fun) carried, any (eqType arg) vars
      , Just (dom, _) <- caseArrow (typeKind fun) = typeKind arg `eqType` dom
      | Just (helper, args) <- splitTyConApp_maybe ty, hasSourceTableAxiom False (const True) helper
      , lengthIs args (tyConArity helper) = all (resultPattern carried vars under_con) (drop (helperInvisibleArity helper) args)
      | otherwise = False

    caseBranch tele branch = do
      ([pattern_ty], vars) <- branchPatterns tele branch
      (con, fields) <- constructorPattern pattern_ty
      (con, fields) <$ guard (eqTypes fields vars)

    branchPatterns tele branch = do
      let (params, patterns) = splitAt (length tele) (coAxBranchLHS branch)
          (qvars, fields) = splitAt (length tele) (coAxBranchTyVars branch)
      (patterns, mkTyVarTys fields) <$ guard (null (coAxBranchCoVars branch) && eqTypes params (mkTyVarTys qvars))

    constructorPattern pattern_ty = do
      (con, rest_args) <- splitPromotedDataConApp pattern_ty
      let (params, fields) = splitAt (length (dataConUserTyVars con)) rest_args
      guard (lengthIs params (length (dataConUserTyVars con)))
      unless (null (dataConRepArgBinders con)) $
        guard (isRetainedCaseRoot (mkTyConApp (dataConTyCon con) params) (dataConTyCon con) &&
               Core.nativeIndexArgKinds con params fields)
      pure (con, fields)

indexedSourceTableVisibleArity :: TyCon -> Maybe Int
indexedSourceTableVisibleArity table
  | hasSourceTableAxiom True (const True) table
  , not (tcIsLiftedTypeKind (tyConResKind table))
  , Just (res_tc, _ : _) <- splitTyConApp_maybe (tyConResKind table), isAlgTyCon res_tc
  , let binders = tyConBinders table
        invis_tvs = [tv | b@(Bndr tv _) <- binders, isInvisibleTyConBinder b]
        visible = length [() | Bndr _ AnonTCB <- binders]
  , visible >= 1
  , any (\tv -> let k = tyVarKind tv in not (tcIsLiftedTypeKind k) && maybe False (isAlgTyCon . fst) (splitTyConApp_maybe k)) invis_tvs
  = Just visible
  | otherwise = Nothing

-- ---------------------------------------------------------------------------
-- Unified multi-arity Core decision-tree and #guard: continuation compiler
-- ---------------------------------------------------------------------------

data CorePat = PatVar Id | PatCon DataCon [Type] [CorePat]
data GuardSpec = CallbackGuard Id Id Id | PredicateGuard CoreRhs

data CoreRhs
  = RhsVar Id
  | RhsInt Integer
  | RhsCon DataCon [Type] [CoreRhs]
  | RhsCall TyCon [Type] [CoreRhs]
  | RhsSelf [Type] [CoreRhs]
  | RhsApply Id [CoreRhs]
  | RhsGuard GuardSpec CoreRhs CoreRhs
  | RhsTupleProj LeftOrRight Type CoreRhs

-- | Recognize the boxed machine integer that appears in desugared equations.
boxedIntRhs :: Core.CoreExpr -> Maybe CoreRhs
boxedIntRhs (Core.App (Core.Var worker) (Core.Lit (LitNumber LitNumInt n)))
  | worker == dataConWorkId intDataCon = Just (RhsInt n)
boxedIntRhs _ = Nothing

data CompiledCoreRow = CompiledCoreRow [CorePat] CoreRhs

data CompiledCoreTable = CompiledCoreTable
  { cct_binders    :: [ForAllTyBinder]
  , cct_domains    :: [Type]
  , cct_result     :: Type
  , cct_rows       :: [CompiledCoreRow]
  , cct_used_build :: Bool
  }

data CoreCompileSpec = CoreCompileSpec
  { ccs_public                :: TyCon -> Bool
  , ccs_helper                :: Id -> Maybe TyCon
  , ccs_inlined_helper        :: Id -> Core.CoreExpr -> Maybe TyCon
  , ccs_predicate             :: Id -> Maybe TyCon
  , ccs_bindings              :: [(Id, Core.CoreExpr)]
  , ccs_expand_closed_globals :: Bool
  , ccs_blocked_globals       :: NameSet
  , ccs_spec_worker           :: Maybe Id
  , ccs_partial_root          :: Bool
  , ccs_allow_build           :: Bool
  , ccs_allow_zero_cases      :: Bool
  , ccs_allow_empty_root      :: Bool
  , ccs_allow_tail_self       :: Bool
  , ccs_allow_accum_self      :: Bool
  , ccs_allow_sct_self        :: Bool
  , ccs_allow_call_self       :: Bool
  , ccs_allow_top_apply       :: Bool
  , ccs_allow_guard           :: Bool
  , ccs_check_kind_public     :: Bool
  , ccs_fixed_kinds           :: [Type]
  , ccs_witness_root          :: Maybe [DataCon]
  }

defaultCoreSpec :: (TyCon -> Bool) -> CoreCompileSpec
defaultCoreSpec public = CoreCompileSpec
  { ccs_public = public, ccs_helper = const Nothing, ccs_predicate = const Nothing
  , ccs_inlined_helper = \_ _ -> Nothing
  , ccs_bindings = [], ccs_expand_closed_globals = False, ccs_blocked_globals = emptyNameSet
  , ccs_spec_worker = Nothing, ccs_partial_root = False
  , ccs_allow_build = False, ccs_allow_zero_cases = False, ccs_allow_empty_root = False
  , ccs_allow_tail_self = False, ccs_allow_accum_self = False, ccs_allow_sct_self = False
  , ccs_allow_call_self = False, ccs_allow_top_apply = False
  , ccs_allow_guard = False, ccs_check_kind_public = True, ccs_fixed_kinds = [], ccs_witness_root = Nothing }

isPatVar :: CorePat -> Bool
isPatVar PatVar{} = True
isPatVar _        = False

isPatCon :: CorePat -> Bool
isPatCon PatCon{} = True
isPatCon _        = False

hasPatVar :: Id -> CorePat -> Bool
hasPatVar v (PatVar u)          = v == u
hasPatVar v (PatCon _ _ fields) = any (hasPatVar v) fields

patIds :: CorePat -> [Id]
patIds (PatVar u)          = [u]
patIds (PatCon _ _ fields) = concatMap patIds fields

anyRhs :: (CoreRhs -> Bool) -> CoreRhs -> Bool
anyRhs p r = p r || case r of
  RhsCon _ _ as      -> any (anyRhs p) as
  RhsCall _ _ as     -> any (anyRhs p) as
  RhsSelf _ as       -> any (anyRhs p) as
  RhsApply _ as      -> any (anyRhs p) as
  RhsGuard (PredicateGuard pr) n y -> anyRhs p pr || anyRhs p n || anyRhs p y
  RhsGuard _ n y     -> anyRhs p n || anyRhs p y
  RhsTupleProj _ _ i -> anyRhs p i
  _                  -> False

rhsHasSelf :: CoreRhs -> Bool
rhsHasSelf = anyRhs (\case RhsSelf{} -> True; _ -> False)

rhsHasTupleProj :: CoreRhs -> Bool
rhsHasTupleProj = anyRhs (\case RhsTupleProj{} -> True; _ -> False)

rhsHasCallbackGuard :: CoreRhs -> Bool
rhsHasCallbackGuard (RhsGuard CallbackGuard{} _ _) = True
rhsHasCallbackGuard _                              = False

rhsHasPredicateGuard :: CoreRhs -> Bool
rhsHasPredicateGuard (RhsGuard PredicateGuard{} _ _) = True
rhsHasPredicateGuard _                               = False

splitCoreSignature :: Type -> Maybe ([ForAllTyBinder], [Type], Type)
splitCoreSignature tau = do
    let (telescope, body) = splitForAllForAllTyBinders tau
        splitArrows t | Just (a, r) <- caseArrow t = let (as, o) = splitArrows r in (a : as, o) | otherwise = ([], t)
        (domains, result) = splitArrows body
    binders <- traverse ordinaryCaseBinder telescope
    (binders, domains, result) <$ guard (not (null domains))

resolveCaseAlias :: [(Id, Id)] -> Id -> Id
resolveCaseAlias aliases v = fromMaybe v (lookup v aliases)

completeCase :: TyCon -> [DataCon] -> Bool
completeCase tc actual =
    let expected = tyConDataCons tc in lengthIs actual (length expected) && mkUniqSet actual == mkUniqSet expected

data BranchState = BranchState
  { bs_scope   :: InScopeSet
  , bs_root    :: Bool
  , bs_pats    :: [CorePat]
  , bs_aliases :: [(Id, Id)]
  , bs_known   :: [(Id, (DataCon, [Type], [Id]))]
  , bs_lets    :: [(Id, Core.CoreExpr)]
  , bs_joins   :: [(Id, ([Core.CoreBndr], Core.CoreExpr))]
  , bs_susps   :: [(Id, (Type, CoreRhs))]
  , bs_projs   :: [(Id, CoreRhs)]
  }

compileCoreEquations :: CoreCompileSpec -> Id -> Core.CoreExpr -> Maybe CompiledCoreTable
compileCoreEquations spec owner original_rhs = do
    let rhs0 = etaExpandMultiplicityReduced owner (stripTicksE isSourceBreakpoint original_rhs)
    guard (exprType rhs0 `eqType` varType owner)
    (declared_tele, _, _) <- splitCoreSignature (varType owner)
    (telescope, domains, result) <- splitCoreSignature (exprType rhs0)
    let has_retained_root = isJust (ccs_witness_root spec) ||
                            any (\d -> maybe False (isRetainedCaseRoot d . fst) (caseDatatype d)) domains
        has_logical_sig = isJust (logicalConstructorFnSig_maybe (varType owner))
                          && not (hasNativeDepFunType (varType owner))
                          && not (hasExistentialExpr original_rhs)
    guard (has_retained_root || has_logical_sig || not (hasNativeDependentExprRhs original_rhs))
    let (all_lams, raw_body) = Core.collectBinders rhs0
        (parameters, prefix_terms) = splitAt (length telescope) all_lams
    guard (parameters == binderVars telescope && all isId prefix_terms &&
           length prefix_terms <= length domains && eqTypes (map varType prefix_terms) (take (length prefix_terms) domains))
    let q_tys = mkTyVarTys parameters
        allowed_kinds = q_tys ++ ccs_fixed_kinds spec
        public tc = ccs_public spec tc || tc == listTyCon || isBoxedTupleTyCon tc
        public_kind = if ccs_check_kind_public spec then casePublicKind public allowed_kinds else const True
        public_dom ty
          | not (ccs_check_kind_public spec) = True
          | Just (i, o) <- caseArrow ty =
              let ok t = maybe (public_kind t) (\(a, b) -> public_kind a && public_kind b) (caseArrow t) in ok i && ok o
          | otherwise = public_kind ty
    guard (isJust (ccs_witness_root spec) || (public_dom result && all public_dom domains))
    (terms, init_aliases, mb_local_worker, target_loop, unboxed_pair_mode, body0) <-
      unwrapWorkerWrapper parameters prefix_terms domains result raw_body
    let eff_result = maybe result (\l -> mkTupleTy Unboxed [l, l]) unboxed_pair_mode
        init_scope = mkInScopeSet (exprsFreeVars [rhs0] `unionVarSet` mkVarSet (parameters ++ terms))
        init_st = BranchState init_scope True (map PatVar terms) init_aliases [] [] [] [] []

        joinArgMatches p a
          | isTyVar p = Core.isTypeArg a
          | isCoVar p = Core.isCoArg a
          | isId p    = not (Core.isTyCoArg a) &&
                        (definitelyLiftedType (varType p) ||
                         (varType p `eqType` unboxedUnitTy && case a of { Core.Var _ -> True; _ -> False }))
          | otherwise = False

        descend st raw_e
          | Just (st_nt, nt_body) <- exposeNewtypeUnwrap public public_kind st (stripTicksE isSourceBreakpoint raw_e)
          = descend st_nt nt_body
        descend st raw_e =
          let body = stripTicksE isSourceBreakpoint raw_e
              scoped v = any (hasPatVar v) (bs_pats st)
              st_inner = st { bs_root = False }
          in case body of
            Core.Let (Core.NonRec b _) rest
              | isId b, not (isUnliftedType (varType b)), not (isJoinId b)
              , not (b `elemVarSet` exprsFreeVars [rest]) ->
                  descend (st { bs_scope = extendInScopeSet (bs_scope st) b }) rest
            Core.Let (Core.NonRec j j_rhs) rest | isJoinId j ->
              let clean_rhs = stripTicksE isSourceBreakpoint j_rhs
                  j_arity = idJoinArity j
                  (all_j_params, all_j_body) = Core.collectBinders clean_rhs
                  st_j = st { bs_scope = extendInScopeSet (bs_scope st) j }
                  st' | not (j `elemVarSet` exprsFreeVars [clean_rhs])
                      , lengthAtLeast all_j_params j_arity
                      , let (j_params, extra_params) = splitAt j_arity all_j_params
                      = st_j { bs_joins = (j, (j_params, Core.mkLams extra_params all_j_body)) : bs_joins st_j }
                      | otherwise = st_j
              in descend st' rest
            -- Desugaring a multi-branch pattern synonym can bind a non-join
            -- continuation of type @(# #) -> res@ for shared failure branches.
            -- Inline it through @bs_joins@ because @(# #)@ has one value.
            Core.Let (Core.NonRec j j_rhs) rest
              | isNonCoVarId j, not (isJoinId j)
              , Core.Lam v j_body <- stripTicksE isSourceBreakpoint j_rhs
              , isNonCoVarId v, varType v `eqType` unboxedUnitTy
              , not (j `elemVarSet` exprsFreeVars [j_body]) ->
                  descend (st { bs_scope = extendInScopeSet (bs_scope st) j
                              , bs_joins = (j, ([v], j_body)) : bs_joins st }) rest
            Core.Let (Core.NonRec b (Core.Var target)) rest
              | isId b, isId target, b /= target, not (isJoinId b), not (scoped b)
              , isNothing (lookup b (bs_aliases st)), varType b `eqType` varType target
              , let sel = resolveCaseAlias (bs_aliases st) target
              , scoped sel || isJust (lookup sel (bs_known st)) ->
                  descend (st { bs_scope = extendInScopeSet (bs_scope st) b
                              , bs_aliases = (b, sel) : bs_aliases st }) rest
            Core.Let (Core.NonRec susp call) rest
              | isId susp, not (isJoinId susp), not (bs_root st)
              , Just (tup_tc, [l1, l2]) <- splitTyConApp_maybe (varType susp)
              , tup_tc == tupleTyCon Boxed 2, l1 `eqType` l2
              , Just raw_call <- case unboxed_pair_mode of
                  Just list_ty | list_ty `eqType` l1 -> reboxedCall list_ty call
                  Nothing -> Just call
                  _ -> Nothing
              , Just (self_rhs, False) <- checkSelfCall st raw_call ->
                  descend (st_inner { bs_scope = extendInScopeSet (bs_scope st_inner) susp
                                    , bs_susps = (susp, (l1, self_rhs)) : bs_susps st }) rest
            Core.Let (Core.NonRec alias sel_expr) rest
              | isId alias, not (isJoinId alias), not (bs_root st)
              , Just (side, list_ty, self_rhs) <- matchSuspendedProj (bs_susps st) sel_expr ->
                  descend (st_inner { bs_scope = extendInScopeSet (bs_scope st_inner) alias
                                    , bs_projs = (alias, RhsTupleProj side list_ty self_rhs) : bs_projs st }) rest
            Core.Let (Core.NonRec b bound) rest
              | isId b, not (isUnliftedType (varType b)), not (isJoinId b)
              , not (b `elemVarSet` exprsFreeVars [bound]) ->
                  descend (st { bs_scope = extendInScopeSet (bs_scope st) b
                              , bs_lets = (b, bound) : bs_lets st }) rest

            Core.Case (Core.Var actual) _ case_res alts
              | not (bs_root st) || ccs_allow_empty_root spec, case_res `eqType` eff_result
              , let scrut = resolveCaseAlias (bs_aliases st) actual
              , scoped scrut, isJust (emptyCaseDatatype (varType scrut))
              , case alts of { [] -> True; [Core.Alt Core.DEFAULT [] _] -> True; _ -> False } ->
                  pure ([], False)
            Core.Case (Core.Var actual) binder case_res alts
              | not (bs_root st), let scrut = resolveCaseAlias (bs_aliases st) actual
              , Just (dc, _, fields) <- lookup scrut (bs_known st)
              , varType binder `eqType` varType actual, case_res `eqType` eff_result
              , Just (Core.Alt key actual_fs rhs_e) <- findAlt (Core.DataAlt dc) alts ->
                  case key of
                    Core.DEFAULT | null actual_fs ->
                      descend (st_inner { bs_scope = extendInScopeSet (bs_scope st_inner) binder
                                        , bs_aliases = (binder, scrut) : bs_aliases st }) rhs_e
                    Core.DataAlt chosen | chosen == dc, all isId actual_fs, eqTypes (map varType actual_fs) (map varType fields) ->
                      descend (st_inner { bs_scope = extendInScopeSetList (bs_scope st_inner) (binder : actual_fs)
                                        , bs_aliases = (binder, scrut) : zip actual_fs fields ++ bs_aliases st }) rhs_e
                    _ -> Nothing
            Core.Case (Core.Var actual) binder case_res raw_alts
              | let scrut = resolveCaseAlias (bs_aliases st) actual
              , scoped scrut, varType binder `eqType` varType actual, case_res `eqType` eff_result -> do
                  (tc, args) <- caseDatatype (varType scrut)
                  guard (public tc && all public_kind args)
                  (in_scope', alts) <- expandCaseDefaults (bs_scope st) (not (ccs_partial_root spec)) tc args raw_alts
                  let st_br = st_inner { bs_scope = extendInScopeSet in_scope' binder
                                       , bs_aliases = (binder, scrut) : bs_aliases st }
                  checked_alts <- traverse (checkAlt (ccs_partial_root spec && bs_root st) st_br scrut tc args) alts
                  let (dcs, row_lists, build_flags) = unzip3 checked_alts
                  guard (completeCase tc dcs)
                  pure (concat row_lists, or build_flags)

            Core.Case test g_binder case_res guard_alts
              | ccs_allow_guard spec, not (bs_root st) || ccs_allow_zero_cases spec
              , Just (no_e, yes_e) <- matchBoolGuardAlts guard_alts
              , case_res `eqType` eff_result, varType g_binder `eqType` boolTy
              , null (bs_susps st), null (bs_projs st) -> do
                  guard_spec <- matchGuardSpec st test
                  let st_arm = st_inner { bs_scope = extendInScopeSet (bs_scope st_inner) g_binder
                                        , bs_susps = [], bs_projs = [] }
                  ([CompiledCoreRow _ no_rhs], b1) <- descend st_arm no_e
                  ([CompiledCoreRow _ yes_rhs], b2) <- descend st_arm yes_e
                  guard (not (rhsHasCallbackGuard no_rhs || rhsHasCallbackGuard yes_rhs ||
                              rhsHasPredicateGuard no_rhs || rhsHasPredicateGuard yes_rhs))
                  pure ([CompiledCoreRow (bs_pats st) (RhsGuard guard_spec no_rhs yes_rhs)], b1 || b2)

            _ | (Core.Var j, args) <- Core.collectArgs body
              , Just (j_params, j_body) <- lookup j (bs_joins st)
              , equalLength j_params args
              , and (zipWith joinArgMatches j_params args) ->
                  -- Always run substExpr with bs_scope in scope so binders inside
                  -- j_body (such as duplicated pattern-synonym matcher binders)
                  -- clone away from any pattern variables already in bs_pats.
                  let in_scope = bs_scope st `unionInScope` mkInScopeSet (exprsFreeVars (j_body : args))
                      sub      = CoreSubst.mkOpenSubst in_scope (zip j_params args)
                      inlined  = CoreSubst.substExpr sub j_body
                      st_jump  = st { bs_joins = filter ((/= j) . fst) (bs_joins st) }
                  in descend st_jump inlined
              | not (bs_root st), isJust (matchAbsurdLeaf (bs_aliases st) scoped body) -> pure ([], False)
              | not (bs_root st) || ccs_allow_zero_cases spec -> do
                  (leaf, used_b) <- checkLeaf [] False True st eff_result body
                  guard ((null (bs_susps st) || rhsHasTupleProj leaf) &&
                         all (\(a, _) -> isNothing (lookup a (bs_lets st))) (bs_projs st))
                  let norm_leaf = case unboxed_pair_mode of
                        Just list_ty | RhsCon dc _ cs <- leaf, dc == tupleDataCon Unboxed 2 ->
                          RhsCon (tupleDataCon Boxed 2) [list_ty, list_ty] cs
                        _ -> leaf
                  pure ([CompiledCoreRow (bs_pats st) norm_leaf], used_b)
              | otherwise -> Nothing

        checkAlt partial_here st scrut tc args (Core.Alt (Core.DataAlt dc) fields alt_body) = do
          guard (dataConTyCon dc == tc && dataConUserTyVars dc == dataConUnivTyVars dc)
          let domain = mkTyConApp tc args; kinds = map varType fields
          if isRetainedCaseRoot domain tc
            then guard (all isNativeOpaqueValueId fields && Core.nativeIndexArgKinds dc args (map TermVarTy fields) &&
                        all (publicFieldKind dc allowed_kinds (map TermVarTy fields) public) kinds)
            else do
              expected <- openDataConFieldTypes dc args
              guard (all isId fields && eqTypes kinds expected && all public_kind kinds)
          guard (not (any (\f -> any (hasPatVar f) (bs_pats st)) fields) &&
                 sizeUniqSet (mkVarSet fields) == length fields)
          let replace (PatVar v) | v == scrut = (True, PatCon dc args (map PatVar fields))
              replace pat@PatVar{} = (False, pat)
              replace (PatCon con tys cs) = let (fs, cs') = unzip (map replace cs) in (or fs, PatCon con tys cs')
              (replaced, patterns') = unzip (map replace (bs_pats st))
          guard (or replaced)
          let sub_res = descend (st { bs_scope = extendInScopeSetList (bs_scope st) fields
                                    , bs_pats  = patterns'
                                    , bs_known = (scrut, (dc, args, fields)) : bs_known st }) alt_body
          if partial_here
            then case sub_res of
              Just ([row@(CompiledCoreRow lhs _)], b) | equalLength lhs patterns', and (zipWith samePat lhs patterns') ->
                pure (dc, [row], b)
              _ -> pure (dc, [], False)
            else (\(rows, b) -> (dc, rows, b)) <$> sub_res
        checkAlt _ _ _ _ _ _ = Nothing

        matchBoolGuardAlts [Core.Alt (Core.DataAlt no_dc) [] no_e, Core.Alt (Core.DataAlt yes_dc) [] yes_e]
          | no_dc == falseDataCon, yes_dc == trueDataCon = Just (no_e, yes_e)
        matchBoolGuardAlts [Core.Alt Core.DEFAULT [] no_e, Core.Alt (Core.DataAlt yes_dc) [] yes_e]
          | yes_dc == trueDataCon = Just (no_e, yes_e)
        matchBoolGuardAlts [Core.Alt Core.DEFAULT [] yes_e, Core.Alt (Core.DataAlt no_dc) [] no_e]
          | no_dc == falseDataCon = Just (no_e, yes_e)
        matchBoolGuardAlts _ = Nothing

        matchGuardSpec st test = matchCallback <|> matchPred
          where
            matchCallback = do
              guard (not (bs_root st))
              [PatVar p, PatCon dc _ [PatVar x, PatVar xs]] <- pure (bs_pats st)
              (Core.Var pred_fn, [Core.Var arg_v]) <- pure (Core.collectArgs (stripTicksE isSourceBreakpoint test))
              guard (dc == consDataCon && resolveCaseAlias (bs_aliases st) pred_fn == p &&
                     resolveCaseAlias (bs_aliases st) arg_v == x)
              pure (CallbackGuard p x xs)
            matchPred = do
              (Core.Var callee, arguments) <- pure (Core.collectArgs (stripTicksE isSourceBreakpoint test))
              table <- ccs_predicate spec callee
              let (type_args, fields) = splitHelperArgs callee table arguments
                  -- Preserve bs_known so a scrutinee already split by an outer
                  -- pattern match reconstructs its constructor argument.
                  st_pred = st { bs_susps = [], bs_projs = [] }
              args <- coreTypeArgs type_args
              guard (all public_kind args)
              (input_kinds, result_kind) <- helperKinds table args
              guard (result_kind `eqType` boolTy && lengthIs fields (length input_kinds))
              children_pairs <- zipWithM (checkLeaf [] False False st_pred) input_kinds fields
              let (children, b_flags) = unzip children_pairs
              PredicateGuard (RhsCall table args children) <$ guard (not (or b_flags))

        checkSelfCall st expr = checkSpecCall <|> checkDirectOrLocal
          where
            patterns = bs_pats st; aliases = bs_aliases st
            checkSpecCall = do
              worker <- ccs_spec_worker spec
              [_, other] <- pure terms
              [first@(PatCon con _ [PatVar hd, PatVar tl]), second] <- pure patterns
              (Core.Var callee, Core.Type x : Core.Type y : operands) <- pure (Core.collectArgs expr)
              guard (con == consDataCon && callee == worker && eqTypes [x, y] q_tys)
              [a_hd, a_tl, a_other] <- traverse (\case Core.Var v -> Just (resolveCaseAlias aliases v); _ -> Nothing) operands
              guard (a_hd == hd && a_tl == tl)
              (True, smaller) <- recursiveOperand (other, second) a_other
              pure (RhsSelf q_tys (map patToRhs [first, smaller]), False)

            checkDirectOrLocal = do
              (Core.Var callee, raw_args) <- pure (Core.collectArgs expr)
              operands <- if callee == target_loop
                then do
                  let (kind_args, val_args) = splitAt (length q_tys) raw_args
                  tys <- coreTypeArgs kind_args
                  val_args <$ guard (eqTypes tys q_tys && equalLength val_args terms)
                else case mb_local_worker of
                  Just (w_id, w_tys, w_arity, arg_template) | callee == w_id -> do
                    let (call_ty_args, call_val_args) = span Core.isTypeArg raw_args
                    call_tys <- coreTypeArgs call_ty_args
                    guard (eqTypes call_tys w_tys && not (any Core.isTyCoArg call_val_args) && lengthIs call_val_args w_arity)
                    pure [either Core.Var (call_val_args !!) slot | slot <- arg_template]
                  _ -> Nothing
              if ccs_allow_sct_self spec
                then do
                  (rhs_args, build_flags) <- unzip <$>
                    zipWithM (\orig arg_e -> checkLeaf [] True True st (varType orig) arg_e) terms operands
                  pure (RhsSelf q_tys rhs_args, or build_flags)
                else do
                  checked <- zipWithM checkRecArg (zip terms patterns) operands
                  let (dec_flags, rhs_args, build_flags) = unzip3 checked
                  guard (or dec_flags)
                  when (length [() | PatCon{} <- patterns] == 1 && not (ccs_allow_accum_self spec)) $
                    forM_ (zip3 terms patterns checked) $ \(orig, pat, (dec, _, _)) -> when dec $ case pat of
                      PatCon _ _ children ->
                        guard $ not $ null [v | Core.Var raw_v <- operands, let v = resolveCaseAlias aliases raw_v
                                              , any (\case PatVar c -> c == v; _ -> False) children, varType v `eqType` varType orig]
                      _ -> Nothing
                  pure (RhsSelf q_tys rhs_args, or build_flags)

            checkRecArg (orig, pat) arg_e
              | Core.Var raw_v <- stripTicksE isSourceBreakpoint arg_e = do
                  (dec, sub_pat) <- recursiveOperand (orig, pat) (resolveCaseAlias aliases raw_v)
                  pure (dec, patToRhs sub_pat, False)
              | ccs_allow_accum_self spec, PatVar _ <- pat = do
                  (acc_rhs, used_b) <- checkLeaf [] True True (st { bs_known = [] }) (varType orig) arg_e
                  pure (False, acc_rhs, used_b)
              | otherwise = Nothing

            recursiveOperand (orig, pat) field
              | field == orig = Just (False, pat)
              | PatCon _ _ cs <- pat, varType field `eqType` varType orig, any (hasPatVar field) cs = Just (True, PatVar field)
              | otherwise = Nothing
            patToRhs (PatVar v)        = RhsVar v
            patToRhs (PatCon dc ts fs) = RhsCon dc ts (map patToRhs fs)

        checkLeaf seen under_con allow_full st expected raw_expr = do
          let expr = stripTicksE isSourceBreakpoint raw_expr
              scoped v = any (hasPatVar v) (bs_pats st)
          guard (exprType expr `eqType` expected)
          case splitTyConApp_maybe expected of
            Just (tc, [el]) | tc == listTyCon, Just built <- unwrapBuildExpr el expr -> do
              (res, _) <- checkLeaf seen under_con allow_full st expected built
              pure (res, True)
            _ -> checkNonBuild seen under_con scoped expr
          where
            checkNonBuild _ _ _ expr | Just lit <- boxedIntRhs expr = Just (lit, False)
            checkNonBuild _ True scoped expr@(Core.Case (Core.Var arg) _ _ _)
              | let operand = resolveCaseAlias (bs_aliases st) arg
              , scoped operand
              , Just table <- ccs_inlined_helper spec arg expr
              = Just (RhsCall table [] [RhsVar operand], False)
            checkNonBuild seen_vs under_c scoped expr =
              (do Core.Cast inner_expr sym_co <- pure expr
                  (tc, args) <- caseDatatype expected
                  guard (isNewTyCon tc && public tc && all public_kind args)
                  nt_ax <- newTyConCo_maybe tc
                  [dc] <- pure (tyConDataCons tc)
                  [field_ty] <- openDataConFieldTypes dc args
                  guard (public_kind field_ty && isNewtypeWrapCo nt_ax field_ty expected sym_co)
                  (child, b_flag) <- checkLeaf seen_vs True allow_full st field_ty inner_expr
                  pure (RhsCon dc args [child], b_flag)) <|>
              (do guard under_c
                  (side, list_ty, self_rhs) <- matchSuspendedProj (bs_susps st) expr
                  (RhsTupleProj side list_ty self_rhs, False) <$ guard (list_ty `eqType` expected)) <|>
              (case Core.collectArgs expr of
                (Core.Var out_v, []) | isNothing (isDataConId_maybe out_v) ->
                  let sel = resolveCaseAlias (bs_aliases st) out_v
                  in (guard (scoped sel && varType sel `eqType` expected) $> (RhsVar sel, False)) <|>
                     (guard under_c *> ((, False) <$> lookup out_v (bs_projs st))) <|>
                     ((, False) <$> reconstructKnown scoped (bs_known st) sel) <|>
                     (do guard (out_v `notElem` seen_vs)
                         bound <- lookup out_v (bs_lets st) <|>
                                  (guard (not (isExternalName (idName out_v))) *> lookup out_v (ccs_bindings spec))
                         checkLeaf (out_v : seen_vs) under_c allow_full st expected bound) <|>
                     ((, False) <$> expandClosedGlobal seen_vs expected out_v [])

                (Core.Var worker, args)
                  | allow_full, Just list_ty <- unboxed_pair_mode, not under_c
                  , worker == dataConWorkId (tupleDataCon Unboxed 2)
                  , expected `eqType` mkTupleTy Unboxed [list_ty, list_ty]
                  , (_, [f1, f2]) <- span Core.isTypeArg args -> do
                      (c1, b1) <- checkLeaf seen_vs True allow_full st list_ty f1
                      (c2, b2) <- checkLeaf seen_vs True allow_full st list_ty f2
                      pure (RhsCon (tupleDataCon Unboxed 2) [list_ty, list_ty] [c1, c2], b1 || b2)

                (Core.Var con_id, arguments) | Just dc <- isDataConId_maybe con_id -> do
                  (args, fields) <- conAppFields con_id dc expected arguments
                  guard (public (dataConTyCon dc) && all public_kind args)
                  (children, b_flags) <- unzip <$> traverse (uncurry (checkLeaf seen_vs True allow_full st)) fields
                  pure (RhsCon dc args children, or b_flags)

                (Core.Var callee, arguments) | Just table <- ccs_helper spec callee -> do
                  let (type_args, fields) = splitHelperArgs callee table arguments
                  args <- coreTypeArgs type_args
                  guard (all public_kind args)
                  (input_kinds, result_kind) <- helperKinds table args
                  guard (result_kind `eqType` expected && lengthIs fields (length input_kinds))
                  (children, b_flags) <- unzip <$>
                    zipWithM (checkLeaf seen_vs (under_c || ccs_allow_call_self spec) allow_full st) input_kinds fields
                  pure (RhsCall table args children, or b_flags)

                _ ->
                  (guard (allow_full && (under_c || ccs_allow_tail_self spec)) *> checkSelfCall st expr) <|>
                  (do guard (allow_full && (under_c || ccs_allow_top_apply spec))
                      (Core.Var raw_fn, val_args@(_ : _)) <- pure (Core.collectArgs expr)
                      let fn = resolveCaseAlias (bs_aliases st) raw_fn
                      guard (scoped fn && not (any Core.isTyCoArg val_args))
                      (arg_doms, fn_res) <- peelFunArgs (length val_args) (varType fn)
                      guard (fn_res `eqType` expected)
                      (rhs_args, b_flags) <- unzip <$> zipWithM (checkLeaf seen_vs True allow_full st) arg_doms val_args
                      pure (RhsApply fn rhs_args, or b_flags)) <|>
                  (do (Core.Var out_v, ty_args@(_ : _)) <- pure (Core.collectArgs expr)
                      guard (isNothing (isDataConId_maybe out_v) && all Core.isTypeArg ty_args)
                      (, False) <$> expandClosedGlobal seen_vs expected out_v ty_args))

        instantiateClosedTypeArgs [] expr = Just expr
        instantiateClosedTypeArgs ty_args expr = do
          tys <- coreTypeArgs ty_args
          guard (all public_kind tys)
          let (lams, body) = Core.collectBinders (stripTicksE isSourceBreakpoint expr)
              (tvs, rest_lams) = splitAt (length tys) lams
          guard (lengthIs tvs (length tys) && all isTyVar tvs && null rest_lams)
          let in_scope = mkInScopeSet (unionVarSets [exprsFreeVars [body], tyCoVarsOfTypes tys])
              sub = CoreSubst.mkOpenSubst in_scope (zip tvs (map Core.Type tys))
          pure (CoreSubst.substExpr sub body)

        expandClosedGlobal seen_vs expected out_v ty_args = do
          guard (ccs_expand_closed_globals spec && out_v `notElem` seen_vs)
          (binder_v, bound) <- find ((== out_v) . fst) (ccs_bindings spec)
          guard (safeFinalCoreGlobal (ccs_blocked_globals spec) binder_v)
          inst_bound <- instantiateClosedTypeArgs ty_args bound
          checkClosedConTree (binder_v : seen_vs) [] expected inst_bound

        checkClosedConTree seen_vs closed_lets expected raw_expr = do
          let expr = stripTicksE isSourceBreakpoint raw_expr
          guard (exprType expr `eqType` expected)
          case expr of
            _ | Just lit <- boxedIntRhs expr -> Just lit
            Core.Let (Core.NonRec b r) body ->
              checkClosedConTree seen_vs ((b, r) : closed_lets) expected body
            Core.Cast inner_expr sym_co -> do
              (tc, args) <- caseDatatype expected
              guard (isNewTyCon tc && public tc && all public_kind args)
              nt_ax <- newTyConCo_maybe tc
              [dc] <- pure (tyConDataCons tc)
              [field_ty] <- openDataConFieldTypes dc args
              guard (public_kind field_ty && isNewtypeWrapCo nt_ax field_ty expected sym_co)
              child <- checkClosedConTree seen_vs closed_lets field_ty inner_expr
              pure (RhsCon dc args [child])
            _ -> case Core.collectArgs expr of
              (Core.Var con_id, arguments) | Just dc <- isDataConId_maybe con_id -> do
                (args, fields) <- conAppFields con_id dc expected arguments
                guard (public (dataConTyCon dc) && all public_kind args)
                children <- traverse (uncurry (checkClosedConTree seen_vs closed_lets)) fields
                pure (RhsCon dc args children)
              (Core.Var v, ty_args)
                | isNothing (isDataConId_maybe v), all Core.isTypeArg ty_args, v `notElem` seen_vs ->
                  (do guard (null ty_args)
                      bound <- lookup v closed_lets
                      checkClosedConTree (v : seen_vs) closed_lets expected bound) <|>
                  expandClosedGlobal seen_vs expected v ty_args
              _ -> Nothing

    (rows, used_build) <- descend init_st body0
    guard (not (null rows) || (ccs_allow_empty_root spec && any (isJust . emptyCaseDatatype) domains))
    forM_ (ccs_witness_root spec) $ \cons -> do
      let check_row (CompiledCoreRow [PatCon actual _ (PatVar witness : payloads)] (RhsVar value))
            | value == witness && all isPatVar payloads = Just actual
          check_row _ = Nothing
      actuals <- traverse check_row rows
      guard (lengthIs rows (length cons) && mkUniqSet actuals == mkUniqSet cons)
    pure CompiledCoreTable
      { cct_binders    = zipWith (\(Bndr v _) (Bndr _ vis) -> Bndr v vis) telescope declared_tele
      , cct_domains    = domains
      , cct_result     = result
      , cct_rows       = rows
      , cct_used_build = used_build
      }
  where
    ($>) = flip (<$)

    isNewtypeUnwrapCo nt_ax src_ty dst_ty co@(AxiomCo (UnbranchedAxiom ax) cos) =
      ax == nt_ax && all isReflCo cos &&
      coercionLKind co `eqType` src_ty && coercionRKind co `eqType` dst_ty
    isNewtypeUnwrapCo _ _ _ _ = False

    isNewtypeWrapCo nt_ax src_ty dst_ty (SymCo co) = isNewtypeUnwrapCo nt_ax dst_ty src_ty co
    isNewtypeWrapCo _ _ _ _                        = False

    exposeNewtypeUnwrap public public_kind st expr = do
      (scrut, nt_ax, dc, args, field_ty) <- findUnwrap expr
      let f_id = uniqAway (bs_scope st) (mkSysLocal (fsLit "nt") minLocalUnique ManyTy field_ty)
          in_scope' = extendInScopeSet (bs_scope st) f_id
          replace (PatVar v) | v == scrut = (True, PatCon dc args [PatVar f_id])
          replace pat@PatVar{}            = (False, pat)
          replace (PatCon con tys cs)     = let (fs, cs') = unzip (map replace cs) in (or fs, PatCon con tys cs')
          (replaced, patterns') = unzip (map replace (bs_pats st))
      guard (or replaced)
      let rewrite (Core.Cast (Core.Var actual) co)
            | resolveCaseAlias (bs_aliases st) actual == scrut
            , isNewtypeUnwrapCo nt_ax (varType scrut) field_ty co
            = Core.Var f_id
          rewrite (Core.App a b)        = Core.App (rewrite a) (rewrite b)
          rewrite (Core.Lam b e)        = Core.Lam b (rewrite e)
          rewrite (Core.Let b e)        = Core.Let (rewriteBind b) (rewrite e)
          rewrite (Core.Case s b t as)  = Core.Case (rewrite s) b t [Core.Alt c bs (rewrite r) | Core.Alt c bs r <- as]
          rewrite (Core.Cast e co)      = Core.Cast (rewrite e) co
          rewrite (Core.Tick t e)       = Core.Tick t (rewrite e)
          rewrite other                 = other
          rewriteBind (Core.NonRec b r) = Core.NonRec b (rewrite r)
          rewriteBind (Core.Rec ps)     = Core.Rec [(b, rewrite r) | (b, r) <- ps]
          st' = st { bs_root  = False
                   , bs_scope = in_scope'
                   , bs_pats  = patterns'
                   , bs_known = (scrut, (dc, args, [f_id])) : bs_known st }
      pure (st', rewrite expr)
      where
        is_pat_var v = any (hasPatVar v) (bs_pats st) &&
                       all (\case PatCon _ _ _ -> True; _ -> True) (bs_pats st) &&
                       isNothing (lookup v (bs_known st))
        findUnwrap (Core.Cast (Core.Var actual) co)
          | let scrut = resolveCaseAlias (bs_aliases st) actual
          , is_pat_var scrut
          , Just (tc, args) <- caseDatatype (varType scrut)
          , isNewTyCon tc && public tc && all public_kind args
          , Just nt_ax <- newTyConCo_maybe tc
          , [dc] <- tyConDataCons tc
          , Just [field_ty] <- openDataConFieldTypes dc args
          , public_kind field_ty
          , isNewtypeUnwrapCo nt_ax (varType scrut) field_ty co
          = Just (scrut, nt_ax, dc, args, field_ty)
        findUnwrap (Core.App a b)       = findUnwrap a <|> findUnwrap b
        findUnwrap (Core.Lam _ e)       = findUnwrap e
        findUnwrap (Core.Let (Core.NonRec _ r) e) = findUnwrap r <|> findUnwrap e
        findUnwrap (Core.Let (Core.Rec ps) e)     = foldr (<|>) (findUnwrap e) (map (findUnwrap . snd) ps)
        findUnwrap (Core.Case s _ _ as) = findUnwrap s <|> foldr (<|>) Nothing [findUnwrap r | Core.Alt _ _ r <- as]
        findUnwrap (Core.Cast e _)      = findUnwrap e
        findUnwrap (Core.Tick _ e)      = findUnwrap e
        findUnwrap _                    = Nothing

    collectValueLams (Core.Lam v e) | isId v = let (vs, rest) = collectValueLams e in (v : vs, rest)
    collectValueLams e = ([], e)

    unwrapWorkerWrapper parameters prefix_terms domains result raw_body
      | length prefix_terms == length domains, [p, ls] <- prefix_terms
      , Just (root, [_]) <- caseDatatype (varType ls), root == listTyCon
      , result `eqType` mkTupleTy Boxed [varType ls, varType ls]
      , Just call <- reboxedCall (varType ls) raw_body
      , Just worker <- guardedPairCall (mkTyVarTys parameters) p ls call, worker /= owner
      , Just w_expr <- lookup worker (ccs_bindings spec)
      , let w_rhs = stripTicksE isSourceBreakpoint w_expr, exprType w_rhs `eqType` varType worker
      , let (w_lams, w_body) = Core.collectBinders w_rhs
            (w_tvs, w_terms) = splitAt (length parameters) w_lams
      , lengthIs w_tvs (length parameters), all isTyVar w_tvs, lengthIs w_terms 2, all isId w_terms
      , let subst_in_scope = mkInScopeSet (exprsFreeVars [w_rhs, raw_body])
            w_terms' = [setIdType v (substTyWith w_tvs (mkTyVarTys parameters) (varType v)) | v <- w_terms]
            full_sub = CoreSubst.mkOpenSubst subst_in_scope
                         ([(tv, Core.Type (mkTyVarTy p_tv)) | (tv, p_tv) <- zip w_tvs parameters] ++
                          [(old_v, Core.Var new_v) | (old_v, new_v) <- zip w_terms w_terms'])
            inst_body = stripTicksE isSourceBreakpoint (CoreSubst.substExpr full_sub w_body)
      , eqTypes (map varType w_terms') domains
      = Just (w_terms', [], Nothing, worker, Just (varType (w_terms' !! 1)), inst_body)

      -- See Note [Unwrapping local worker-wrapper bindings].
      | Core.Let (Core.Rec [(worker, raw_worker_rhs)]) raw_invoke <- stripTicksE isSourceBreakpoint raw_body
      , let worker_rhs = stripTicksE isSourceBreakpoint raw_worker_rhs
            invoke     = stripTicksE isSourceBreakpoint raw_invoke
      , (Core.Var invoked, invoke_args) <- Core.collectArgs invoke, invoked == worker
      , let (invoke_ty_args, invoke_val_args) = span Core.isTypeArg invoke_args
      , Just invoke_tys <- coreTypeArgs invoke_ty_args
      , Just supplied <- traverse (\case Core.Var v -> Just v; _ -> Nothing) invoke_val_args
      , all (`elem` prefix_terms) supplied
      , sizeUniqSet (mkUniqSet supplied) == length supplied
      , let worker_fvs = exprsFreeVars [worker_rhs]
      , not (any (`elemVarSet` worker_fvs) supplied)
      , let (w_tvs, w_val_rhs) = Core.collectTyBinders worker_rhs
      , equalLength w_tvs invoke_tys
      , let inst_worker_rhs
              | null w_tvs = w_val_rhs
              | otherwise =
                  let sub_scope = mkInScopeSet (unionVarSets [exprsFreeVars [w_val_rhs], tyCoVarsOfTypes invoke_tys])
                      sub       = CoreSubst.mkOpenSubst sub_scope (zip w_tvs (map Core.Type invoke_tys))
                  in CoreSubst.substExpr sub w_val_rhs
            (w_params, w_body) = collectValueLams inst_worker_rhs
      , not (null w_params), length supplied <= length w_params
      , let (prefix_terms', prefix_slots) = unzip
              [ case elemIndex v supplied of
                  Just j  -> (w_params !! j, Right j)
                  Nothing -> (v, Left v)
              | v <- prefix_terms ]
            (extra_terms, extra_slots) = unzip
              [ (w, Right j) | (j, w) <- drop (length supplied) (zip [0 :: Int ..] w_params) ]
            terms = prefix_terms' ++ extra_terms
            arg_template = prefix_slots ++ extra_slots
      , length terms == length domains
      , sizeUniqSet (mkUniqSet terms) == length terms
      , eqTypes (map varType terms) domains
      = Just (terms, [], Just (worker, invoke_tys, length w_params, arg_template), owner, Nothing, w_body)

      | length prefix_terms == length domains = Just (prefix_terms, [], Nothing, owner, Nothing, raw_body)
      | otherwise = Nothing

    expandCaseDefaults in_scope True tc args (Core.Alt Core.DEFAULT [] def_body : rest) | not (null (tyConDataCons tc)) = do
      let explicit = [dc | Core.Alt (Core.DataAlt dc) _ _ <- rest]
          missing = filter (`notElem` explicit) (tyConDataCons tc)
          alloc sc [] = Just (sc, [])
          alloc sc (fty : ftys) = do
            let v' = uniqAway sc (mkSysLocal (fsLit "def") minLocalUnique ManyTy fty)
            (sc'', vs) <- alloc (extendInScopeSet sc v') ftys
            pure (sc'', v' : vs)
          build sc [] = Just (sc, [])
          build sc (dc : dcs) = do
            ftys <- openDataConFieldTypes dc args
            (sc', fs) <- alloc sc ftys
            (sc'', more) <- build sc' dcs
            pure (sc'', Core.Alt (Core.DataAlt dc) fs def_body : more)
      guard (equalLength explicit rest && not (null missing))
      (in_scope', inferred) <- build in_scope missing
      pure (in_scope', mergeAlts rest inferred)
    expandCaseDefaults in_scope _ _ _ alts = Just (in_scope, alts)

    samePat (PatVar a) (PatVar b) = a == b
    samePat (PatCon c1 _ fs1) (PatCon c2 _ fs2) = c1 == c2 && equalLength fs1 fs2 && and (zipWith samePat fs1 fs2)
    samePat _ _ = False

    publicFieldKind dc parameters fields public kind
      | Just (family, index) <- splitAppTy_maybe kind, any (eqType family) parameters, any (eqType index) fields = True
      | maybe False (dc `elem`) (ccs_witness_root spec) = caseKind (parameters ++ fields) kind
      | otherwise = casePublicKind public (parameters ++ fields) kind

    matchAbsurdLeaf aliases scoped expr
      | (Core.Var f, args) <- Core.collectArgs expr
      , (_ : _, [Core.Var raw_v]) <- span Core.isTypeArg args
      , Just m <- nameModule_maybe (idName f), moduleUnitId m == ghcInternalUnitId
      , occNameString (nameOccName (idName f)) == "absurd"
      , let v = resolveCaseAlias aliases raw_v
      , scoped v, isJust (emptyCaseDatatype (varType v)) = Just v
      | otherwise = Nothing

    matchSuspendedProj susp_pairs expr = do
      Core.Case (Core.Var pair_v) _ kind [Core.Alt (Core.DataAlt con) [first, second] (Core.Var sel)] <-
        pure (stripTicksE isSourceBreakpoint expr)
      (list_ty, self_rhs) <- lookup pair_v susp_pairs
      guard (con == tupleDataCon Boxed 2 && kind `eqType` list_ty)
      side <- if sel == first then Just CLeft else if sel == second then Just CRight else Nothing
      pure (side, list_ty, self_rhs)

    reconstructKnown scoped known u
      | scoped u = Just (RhsVar u)
      | Just (dc, c_args, fs) <- lookup u known = RhsCon dc c_args <$> traverse (reconstructKnown scoped known) fs
      | otherwise = Nothing

    unwrapBuildExpr el expr
      | ccs_allow_build spec
      , (Core.Var b_id, [Core.Type b_el, Core.Lam tv (Core.Lam c_id (Core.Lam n_id alg))]) <- Core.collectArgs expr
      , nameModule_maybe (idName b_id) == Just gHC_INTERNAL_BASE
      , occNameString (nameOccName (idName b_id)) == "build"
      , b_el `eqType` el, isTyVar tv, isId c_id, isId n_id = expandAlg c_id n_id (stripTicksE isSourceBreakpoint alg)
      | otherwise = Nothing
      where
        expandAlg _ n_id (Core.Var v) | v == n_id = Just (Core.mkConApp nilDataCon [Core.Type el])
        expandAlg c_id n_id e
          | (Core.Var hd_fn, [item, rest]) <- Core.collectArgs e, hd_fn == c_id =
              (\r -> Core.mkConApp consDataCon [Core.Type el, item, r]) <$> expandAlg c_id n_id (stripTicksE isSourceBreakpoint rest)
        expandAlg _ _ _ = Nothing

    -- See Note [Certifying imported record selectors].
    splitHelperArgs callee table arguments =
      case splitAt (helperInvisibleArity table) arguments of
        (type_args, [Core.Type mult, operand])
          | isManyTy mult, not (Core.isTyCoArg operand)
          , (ty, Just _) <- recordSelectorTypeAtMany callee
          , matchesSourceFamilyKind ty table -> (type_args, [operand])
        other -> other

    helperKinds table args = do
      let (invisible, visible) = span isInvisibleTyConBinder (tyConBinders table)
          vars = binderVars invisible; inst = substTyWith vars args
      guard (lengthIs args (length vars) && not (null visible) &&
             and (zipWith eqType (map typeKind args) (map (inst . varType) vars)))
      kinds <- traverse (\case Bndr v AnonTCB -> Just (varType v); _ -> Nothing) visible
      pure (map inst kinds, inst (tyConResKind table))

    peelFunArgs 0 ty = Just ([], ty)
    peelFunArgs n ty = do
      (dom, rest) <- caseArrow ty
      (\(ds, out) -> (dom : ds, out)) <$> peelFunArgs (n - 1) rest

guardedPairCall :: [Type] -> Id -> Id -> Core.CoreExpr -> Maybe Id
guardedPairCall types predicate input value = do
    (Core.Var function, args) <- pure (Core.collectArgs value)
    let (kind_args, terms) = span Core.isTypeArg args
    [Core.Var p, Core.Var ls] <- pure terms
    function <$ guard (p == predicate && ls == input && eqTypes (map Core.exprToType kind_args) types)

reboxedCall :: Type -> Core.CoreExpr -> Maybe Core.CoreExpr
reboxedCall list expr = do
    Core.Case call _ result [Core.Alt (Core.DataAlt con) [first, second] rhs] <- pure expr
    (Core.Var worker, args) <- pure (Core.collectArgs rhs)
    (_, [Core.Var left, Core.Var right]) <- pure (span Core.isTypeArg args)
    call <$ guard (con == tupleDataCon Unboxed 2 && result `eqType` mkTupleTy Boxed [list, list] &&
                   exprType call `eqType` mkTupleTy Unboxed [list, list] &&
                   worker == dataConWorkId (tupleDataCon Boxed 2) && left == first && right == second)

guardedListProjections :: Type -> TcM (Maybe (TyCon, TyCon))
guardedListProjections list = do
    envs <- tcGetFamInstEnvs
    left <- mkTyVarTy <$> freshSysTyVar "field" list
    right <- mkTyVarTy <$> freshSysTyVar "field" list
    let inputs = [list, list, mkTyConApp (promotedTupleDataCon Boxed 2) [list, list, left, right]]
        projection occ selected = do
          projected <- lookupBootModuleIdMaybe (mkGhcInternalModule (fsLit "GHC.Internal.Data.Tuple")) (mkVarOcc occ)
          pure $ do
            table <- projected >>= sourceTableId_maybe
            guard (sourceCaseVisibleArity table == Just 1)
            reduced <- reduceTyFamApp_maybe envs Nominal table inputs
            table <$ guard (reductionReducedType reduced `eqType` selected)
    (\a b -> (,) <$> a <*> b) <$> projection "fst" left <*> projection "snd" right

publishCompiledTable :: Id -> CompiledCoreTable -> TcM TyCon
publishCompiledTable owner cct = publishCompiledWithGuard owner cct >>= \case
    Just (table, []) -> pure table
    _ -> pprPanic "publishCompiledTable: unexpected guard or invalid branches" (ppr owner)

publishCompiledWithGuard :: Id -> CompiledCoreTable -> TcM (Maybe (TyCon, [TyCon]))
publishCompiledWithGuard owner cct = do
    let telescope = cct_binders cct; domains = cct_domains cct; result = cct_result cct; rows = cct_rows cct
        term = idName owner; loc = nameSrcSpan term
    mb_projs <- case [l | CompiledCoreRow _ r <- rows, Just l <- [findProjListTy r]] of
      l : _ -> guardedListProjections l
      []    -> pure (Just (listTyCon, listTyCon))
    case mb_projs of
      Nothing -> pure Nothing
      Just projs -> do
        (renaming, quantifiers) <- freshenTyVarBndrs (binderVars telescope)
        let kind_binders = zipWith mkNamedTyConBinder (map binderFlag telescope) quantifiers
            instantiate = substTyUnchecked renaming . expandTypeSynonyms
            q_tys = mkTyVarTys quantifiers; inst_res = instantiate result
        operands <- mapM (freshSysTyVar "arg" . instantiate) domains
        mb_guard <- if any (\(CompiledCoreRow _ r) -> rhsHasCallbackGuard r) rows
          then Just . Left <$> allocateCallbackGuard term kind_binders instantiate domains
          else if any (\(CompiledCoreRow _ r) -> rhsHasPredicateGuard r) rows
          then Just . Right <$> publishBooleanSelector owner kind_binders quantifiers inst_res
          else pure Nothing
        built <- forM rows $ \(CompiledCoreRow patterns rhs) -> do
          (lhs_pats, scoped) <- publishPats instantiate [] patterns
          let fields = reverse scoped
          pure (quantifiers ++ map snd fields, lhs_pats, fields, rhs)
        let checkValid = all (all isTyFamFree . coAxBranchLHS)
            branchesOf tc = maybe [] (fromBranches . coAxiomBranches) (closedFamilyTyConCoAxiom_maybe tc)
            hdr = kind_binders ++ mkAnonTyConBinders operands
        case mb_guard of
          Nothing -> do
            let mk_br (vars, lhs_pats, fields, rhs) fam =
                  mkCoAxBranch vars [] [] (q_tys ++ lhs_pats) (translateRhs fam projs instantiate fields rhs)
                    (map (const Nominal) vars) loc
            table <- makeSourceFamily term hdr inst_res (map mk_br built)
            pure (if checkValid (branchesOf table) then Just (table, []) else Nothing)
          Just (Right select) -> do
            let mk_br (vars, lhs_pats, fields, rhs) fam =
                  let rhs_ty = case rhs of
                        RhsGuard (PredicateGuard pr) nr yr ->
                          mkTyConApp select (q_tys ++ map (translateRhs fam projs instantiate fields) [pr, nr, yr])
                        _ -> translateRhs fam projs instantiate fields rhs
                  in mkCoAxBranch vars [] [] (q_tys ++ lhs_pats) rhs_ty (map (const Nominal) vars) loc
            table <- makeSourceFamily term hdr inst_res (map mk_br built)
            pure (if checkValid (branchesOf table) then Just (table, [select]) else Nothing)
          Just (Left (g_name, g_ax, g_binders)) -> do
            root_name <- newImplicitBinder term mkSourceTableOcc
            root_ax <- newImplicitBinder root_name mkInstTyCoOcc
            case built of
              [(nil_vars, nil_pats, nil_fs, nil_rhs),
               (cons_vars, cons_pats, cons_fs, RhsGuard (CallbackGuard p_id x_id xs_id) no_r yes_r)]
                | Just [p_tv, x_tv, xs_tv] <- traverse (`lookup` cons_fs) [p_id, x_id, xs_id] -> do
                    let p_ty = mkTyVarTy p_tv; x_ty = mkTyVarTy x_tv; xs_ty = mkTyVarTy xs_tv
                        g_tvs = quantifiers ++ [p_tv, x_tv, xs_tv]
                        mkG con arm _ = mkCoAxBranch g_tvs [] [] (q_tys ++ [mkTyConTy (promoteDataCon con), p_ty, x_ty, xs_ty])
                                          (translateRhs spine projs instantiate cons_fs arm) (map (const Nominal) g_tvs) loc
                        spine = buildSourceFamily root_name root_ax hdr inst_res
                                  [ \_ -> mkCoAxBranch nil_vars [] [] (q_tys ++ nil_pats)
                                            (translateRhs spine projs instantiate nil_fs nil_rhs) (map (const Nominal) nil_vars) loc
                                  , \_ -> mkCoAxBranch cons_vars [] [] (q_tys ++ cons_pats)
                                            (mkTyConApp guard_tc (q_tys ++ [mkAppTy p_ty x_ty, p_ty, x_ty, xs_ty]))
                                            (map (const Nominal) cons_vars) loc ]
                        guard_tc = buildSourceFamily g_name g_ax g_binders inst_res [mkG falseDataCon no_r, mkG trueDataCon yes_r]
                    pure (if checkValid (concatMap branchesOf [spine, guard_tc]) then Just (spine, [guard_tc]) else Nothing)
              _ -> pure Nothing
  where
    allocateCallbackGuard term kind_binders instantiate [pred_dom, list_dom] = do
      let pred_k = instantiate pred_dom; list_k = instantiate list_dom
          el_k = case caseDatatype list_k of { Just (_, [e]) -> e; _ -> liftedTypeKind }
      g_ops <- mapM (freshSysTyVar "arg") [boolTy, pred_k, el_k, list_k]
      g_name <- newImplicitBinder term filterGuardOcc
      g_ax <- newImplicitBinder g_name mkInstTyCoOcc
      pure (g_name, g_ax, kind_binders ++ mkAnonTyConBinders g_ops)
    allocateCallbackGuard term _ _ _ = pprPanic "allocateCallbackGuard" (ppr term)

findProjListTy :: CoreRhs -> Maybe Type
findProjListTy (RhsTupleProj _ l _)    = Just l
findProjListTy (RhsCon _ _ args)       = listToMaybe (mapMaybe findProjListTy args)
findProjListTy (RhsCall _ _ args)      = listToMaybe (mapMaybe findProjListTy args)
findProjListTy (RhsApply _ args)       = listToMaybe (mapMaybe findProjListTy args)
findProjListTy (RhsGuard _ no_r yes_r) = findProjListTy no_r <|> findProjListTy yes_r
findProjListTy _                       = Nothing

publishPats :: (Type -> Type) -> [(Id, TyVar)] -> [CorePat] -> TcM ([Type], [(Id, TyVar)])
publishPats _ scoped [] = pure ([], scoped)
publishPats instantiate scoped (p : ps) = do
  (t, s') <- publishPat instantiate scoped p
  (ts, s'') <- publishPats instantiate s' ps
  pure (t : ts, s'')

publishPat :: (Type -> Type) -> [(Id, TyVar)] -> CorePat -> TcM (Type, [(Id, TyVar)])
publishPat instantiate scoped (PatVar ident) = do
  let kind = instantiate (varType ident)
      indices = [(TermVarTy runtime, tv) | (runtime, tv) <- scoped]
      checked_k
        | not (anyFreeVarsOfType isId kind) = kind
        | Just abstracted <- abstractNativeIndices indices kind, not (anyFreeVarsOfType isId abstracted) = abstracted
        | otherwise = panic "publishCompiledWithGuard: unchecked field kind"
      occ_str = occNameString (nameOccName (varName ident))
  field <- flip mkTyVar checked_k <$> newSysName (mkTyVarOcc (if null occ_str then "field" else occ_str))
  pure (mkTyVarTy field, (ident, field) : scoped)
publishPat instantiate scoped (PatCon dc params children) = do
  (fs, s') <- publishPats instantiate scoped children
  pure (mkPromotedDataConApp dc (map instantiate params ++ fs), s')

translateRhs :: TyCon -> (TyCon, TyCon) -> (Type -> Type) -> [(Id, TyVar)] -> CoreRhs -> Type
translateRhs family (fst_tc, snd_tc) instantiate fields = go
  where
    fieldTy sel = maybe (panic "translateRhs: unbound field") mkTyVarTy (lookup sel fields)
    go (RhsVar sel)               = fieldTy sel
    go (RhsInt n)                 = mkPromotedDataConApp intDataCon [LitTy (IntPrimTyLit n)]
    go (RhsCon dc args children)  = mkPromotedDataConApp dc (map instantiate args ++ map go children)
    go (RhsCall tc args children) = mkTyConApp tc (map instantiate args ++ map go children)
    go (RhsSelf args children)    = mkTyConApp family (map instantiate args ++ map go children)
    go (RhsApply fn args)         = mkAppTys (fieldTy fn) (map go args)
    go (RhsTupleProj side l r)    = let il = instantiate l in mkTyConApp (pickLR side (fst_tc, snd_tc)) [il, il, go r]
    go RhsGuard{}                 = panic "translateRhs: nested RhsGuard"

-- | Synthesize the private @#guard:@ Boolean selector companion closed family,
-- quantifying any outer type variables of the owning function.
publishBooleanSelector :: Id -> [TyConBinder] -> [TyVar] -> Type -> TcM TyCon
publishBooleanSelector owner kind_binders quantifiers result = do
    let term = idName owner; loc = nameSrcSpan term
        q_tys = mkTyVarTys quantifiers
    binders <- traverse (uncurry freshSysTyVar) [("test", boolTy), ("no", result), ("yes", result)]
    no <- freshSysTyVar "no" result; yes <- freshSysTyVar "yes" result
    name <- newImplicitBinder term filterGuardOcc
    axiom <- newImplicitBinder name mkInstTyCoOcc
    let br_tvs = quantifiers ++ [no, yes]
        choose con sel _ = mkCoAxBranch br_tvs [] []
                             (q_tys ++ (mkTyConTy (promoteDataCon con) : mkTyVarTys [no, yes]))
                             (mkTyVarTy sel) (map (const Nominal) br_tvs) loc
    pure (buildSourceFamily name axiom (kind_binders ++ mkAnonTyConBinders binders) result
            [choose falseDataCon no, choose trueDataCon yes])

makeSourceFamily :: Name -> [TyConBinder] -> Kind -> [TyCon -> CoAxBranch] -> TcM TyCon
makeSourceFamily = makeSourceFamilyWithOcc mkSourceTableOcc

makeSourceFamilyWithOcc :: (OccName -> OccName) -> Name -> [TyConBinder] -> Kind
                        -> [TyCon -> CoAxBranch] -> TcM TyCon
makeSourceFamilyWithOcc mk_occ fun binders res_kind branches = do
    let derived parent occ
          | isExternalName parent = newImplicitBinder parent occ
          | otherwise = newSysName (occ (nameOccName parent))
    name <- derived fun mk_occ
    ax_name <- derived name mkInstTyCoOcc
    pure (buildSourceFamily name ax_name binders res_kind branches)

-- | Publish checked equations on the opaque @M.U:f@ family for a function
-- without callback or predicate guards.
publishUninterpCompiledTable :: Id -> CompiledCoreTable -> TcM (Maybe TyCon)
publishUninterpCompiledTable owner cct
  | any (\(CompiledCoreRow _ r) -> rhsHasCallbackGuard r || rhsHasPredicateGuard r) (cct_rows cct)
  = pure Nothing
  | otherwise = do
      let telescope = cct_binders cct; domains = cct_domains cct
          result = cct_result cct; rows = cct_rows cct
          term = idName owner; loc = nameSrcSpan term
          mk_uninterp_occ occ = mkTcOcc ("U:" ++ occNameString occ)
      mb_projs <- case [l | CompiledCoreRow _ r <- rows, Just l <- [findProjListTy r]] of
        l : _ -> guardedListProjections l
        []    -> pure (Just (listTyCon, listTyCon))
      case mb_projs of
        Nothing -> pure Nothing
        Just projs -> do
          (renaming, quantifiers) <- freshenTyVarBndrs (binderVars telescope)
          let kind_binders = zipWith mkNamedTyConBinder (map binderFlag telescope) quantifiers
              instantiate  = substTyUnchecked renaming . expandTypeSynonyms
              q_tys        = mkTyVarTys quantifiers
              inst_res     = instantiate result
          operands <- mapM (freshSysTyVar "arg" . instantiate) domains
          built <- forM rows $ \(CompiledCoreRow patterns rhs) -> do
            (lhs_pats, scoped) <- publishPats instantiate [] patterns
            let fields = reverse scoped
            pure (quantifiers ++ map snd fields, lhs_pats, fields, rhs)
          let checkValid = all (all isTyFamFree . coAxBranchLHS)
              branchesOf tc = maybe [] (fromBranches . coAxiomBranches) (closedFamilyTyConCoAxiom_maybe tc)
              hdr = kind_binders ++ mkAnonTyConBinders operands
              mk_br (vars, lhs_pats, fields, rhs) fam =
                mkCoAxBranch vars [] [] (q_tys ++ lhs_pats) (translateRhs fam projs instantiate fields rhs)
                  (map (const Nominal) vars) loc
          table <- makeSourceFamilyWithOcc mk_uninterp_occ term hdr inst_res (map mk_br built)
          let brs = branchesOf table
          pure (if not (null brs) && checkValid brs then Just table else Nothing)

buildSourceFamily :: Name -> Name -> [TyConBinder] -> Kind -> [TyCon -> CoAxBranch] -> TyCon
buildSourceFamily name ax_name binders res_kind branches =
    let flav = case branches of
          [] -> CTF Nothing
          _  -> CTF (Just axiom)
        fam_tc = mkFamilyTyCon name (mkTyConKindWithMatchability unmatchableDataConTy binders res_kind)
                   binders 0 res_kind Nothing (ClosedTypeFamilyTyCon flav) Nothing NotInjective
        axiom = mkBranchedCoAxiom Nominal ax_name fam_tc (map (tidySourceAxBranch . ($ fam_tc)) branches)
    in fam_tc

-- | Assign concise, non-colliding names to synthetic function-kinded branch
-- binders so interface headers remain readable.
tidySourceAxBranch :: CoAxBranch -> CoAxBranch
tidySourceAxBranch br
  | not (any (has_fun_ty . tyVarKind) tvs) = br
  | otherwise =
      let reserved = [occNameString (nameOccName (varName v)) | v <- tvs, not (has_fun_ty (tyVarKind v))]
          go _ _ _ _ [] = ([], [])
          go seen res old_tvs new_tys (tv : rest) =
            let k'   = substTyWith old_tvs new_tys (tyVarKind tv)
                occ0 = occNameString (nameOccName (varName tv))
                cand | not (has_fun_ty k') = occ0
                     | occ0 `elem` ho_pool && occ0 `notElem` seen = occ0
                     | otherwise = fromMaybe occ0
                         (find (\c -> c `notElem` seen && c `notElem` res) ho_pool
                          <|> find (`notElem` seen) ho_pool)
                nm'  = if cand == occ0 then varName tv else tidyNameOcc (varName tv) (mkTyVarOcc cand)
                tv'  = mkTyVar nm' k'
                ty'  = mkTyVarTy tv'
                (rest_tvs, rest_tys) = go (cand : seen) res (tv : old_tvs) (ty' : new_tys) rest
            in (tv' : rest_tvs, ty' : rest_tys)
          (tvs', tys') = go [] reserved [] [] tvs
          sub = substTyWith tvs tys'
          cvs = coAxBranchCoVars br
          cvs' = map (\cv -> setVarType cv (sub (varType cv))) cvs
          sub_all = substTy (zipTCvSubst (tvs ++ cvs) (tys' ++ map (CoercionTy . CoVarCo) cvs'))
      in mkCoAxBranch tvs' [] cvs'
           (map sub_all (coAxBranchLHS br)) (sub_all (coAxBranchRHS br))
           (coAxBranchRoles br) (coAxBranchSpan br)
  where
    tvs = coAxBranchTyVars br
    ho_pool = ["f", "g", "h", "k", "p", "q", "r", "a", "b", "c", "d", "e", "m", "n", "rel", "step"]
    has_fun_ty t = case coreFullView t of
      FunTy{}        -> True
      DepFunTy{}     -> True
      DepDictTy _ b  -> has_fun_ty b
      ForAllTy _ _ b -> has_fun_ty b
      ExistsTy _ _ b -> has_fun_ty b
      AppTy a b      -> has_fun_ty a || has_fun_ty b
      TyConApp _ as  -> any has_fun_ty as
      CastTy a _     -> has_fun_ty a
      _              -> False

-- ---------------------------------------------------------------------------
-- Canonical CoAxBranch equivalence & post-Simplifier verification (ST8)
-- ---------------------------------------------------------------------------

matchesCompiledTable :: TyCon -> Maybe TyCon -> CompiledCoreTable -> Bool
matchesCompiledTable table mb_guard cct = isJust $ do
    exp_branches <- case famTyConFlav_maybe table of
      Just (ClosedTypeFamilyTyCon (CTF Nothing))   -> Just []
      Just (ClosedTypeFamilyTyCon (CTF (Just ax))) -> Just (fromBranches (coAxiomBranches ax))
      _                                            -> Nothing
    let rows = cct_rows cct; telescope = cct_binders cct
        projs = case mb_guard >>= sourceTableCallees of
          Just cs -> let findOcc s = find (\tc -> occNameString (nameOccName (tyConName tc)) == s) cs
                     in fromMaybe (listTyCon, listTyCon) ((,) <$> findOcc "T:fst" <*> findOcc "T:snd")
          Nothing -> (listTyCon, listTyCon)
    case mb_guard of
      Nothing -> guard (equalLength rows exp_branches) >> zipWithM_ (matchRow table projs Nothing telescope) rows exp_branches
      Just guard_tc
        | Just sel <- booleanSelector table, sel == guard_tc ->
            guard (equalLength rows exp_branches) >> zipWithM_ (matchRow table projs (Just sel) telescope) rows exp_branches
        | otherwise -> do
            [exp_no, exp_yes] <- fromBranches . coAxiomBranches <$> closedFamilyTyConCoAxiom_maybe guard_tc
            [exp_nil, exp_cons] <- pure exp_branches
            [nil_row, CompiledCoreRow cons_pats (RhsGuard (CallbackGuard p_id x_id xs_id) no_r yes_r)] <- pure rows
            matchRow table projs Nothing telescope nil_row exp_nil
            let (params, fields) = splitAt (length telescope) (coAxBranchTyVars exp_cons)
                ids = concatMap patIds cons_pats
                inst = substTyWith (binderVars telescope) (mkTyVarTys params)
                f_map = zip ids fields
            guard (equalLength params telescope && equalLength ids fields && eqTypes (map (inst . varType) ids) (map varType fields))
            [p_tv, x_tv, xs_tv] <- traverse (`lookup` f_map) [p_id, x_id, xs_id]
            let p_ty = mkTyVarTy p_tv; x_ty = mkTyVarTy x_tv; xs_ty = mkTyVarTy xs_tv
            guard (coAxBranchRHS exp_cons `eqType` mkTyConApp guard_tc (mkTyVarTys params ++ [mkAppTy p_ty x_ty, p_ty, x_ty, xs_ty]))
            matchGuardArm table projs telescope [p_id, x_id, xs_id] no_r exp_no
            matchGuardArm table projs telescope [p_id, x_id, xs_id] yes_r exp_yes
  where
    matchRow fam projs mb_sel telescope (CompiledCoreRow pats rhs) branch = do
      let (params, fields) = splitAt (length telescope) (coAxBranchTyVars branch)
          ids = concatMap patIds pats
          inst = substTyWith (binderVars telescope) (mkTyVarTys params)
          f_map = zip ids fields
          patToTy (PatVar v)          = mkTyVarTy <$> lookup v f_map
          patToTy (PatCon dc c_as cs) =
            mkPromotedDataConApp dc . (map inst c_as ++) <$> traverse patToTy cs
          rhsToTy (RhsGuard (PredicateGuard pr) nr yr) | Just sel <- mb_sel =
            mkTyConApp sel (mkTyVarTys params ++ map (translateRhs fam projs inst f_map) [pr, nr, yr])
          rhsToTy r = translateRhs fam projs inst f_map r
      guard (null (coAxBranchCoVars branch) && equalLength params telescope && equalLength ids fields &&
             eqTypes (map (inst . varType) ids) (map varType fields))
      lhs_tys <- traverse patToTy pats
      guard (eqTypes (mkTyVarTys params ++ lhs_tys) (coAxBranchLHS branch) && rhsToTy rhs `eqType` coAxBranchRHS branch)

    matchGuardArm fam projs telescope ids arm_r g_branch = do
      let (g_params, g_fields) = splitAt (length telescope) (coAxBranchTyVars g_branch)
          inst = substTyWith (binderVars telescope) (mkTyVarTys g_params)
      guard (equalLength g_params telescope && equalLength ids g_fields &&
             translateRhs fam projs inst (zip ids g_fields) arm_r `eqType` coAxBranchRHS g_branch)

isValidMapperTable :: CompiledCoreTable -> Bool
isValidMapperTable cct = case cct_rows cct of
    [ CompiledCoreRow [PatVar _, PatCon nil _ []] (RhsCon r_nil _ [])
      , CompiledCoreRow [PatVar cb, PatCon cons _ [PatVar h, PatVar t]]
          (RhsCon r_cons _ [RhsApply f [RhsVar x], RhsSelf _ [RhsVar f', RhsVar xs]]) ] ->
      all (== nilDataCon) [nil, r_nil] && all (== consDataCon) [cons, r_cons] && cb == f && cb == f' && h == x && t == xs
    _ -> False

isValidAppendTable :: CompiledCoreTable -> Bool
isValidAppendTable cct = case cct_rows cct of
    [ CompiledCoreRow [PatCon nil _ [], PatVar r1] (RhsVar ret)
      , CompiledCoreRow [PatCon cons _ [PatVar h, PatVar t], PatVar r2]
          (RhsCon r_cons _ [RhsVar h', RhsSelf _ [RhsVar t', RhsVar r2']]) ] ->
      nil == nilDataCon && all (== consDataCon) [cons, r_cons] && r1 == ret && h == h' && t == t' && r2 == r2'
    _ -> False

isValidFoldTable :: CompiledCoreTable -> Bool
isValidFoldTable cct = case cct_rows cct of
    [ CompiledCoreRow [PatVar _, PatVar s1, PatCon nil _ []] (RhsVar ret)
      , CompiledCoreRow [PatVar cb, PatVar s2, PatCon cons _ [PatVar h, PatVar t]]
          (RhsApply f [RhsVar x, RhsSelf _ [RhsVar cb', RhsVar s2', RhsVar xs]]) ] ->
      nil == nilDataCon && cons == consDataCon && s1 == ret && cb == f && cb == cb' && s2 == s2' && h == x && t == xs
    _ -> False

isValidReverseWorkerTable :: CompiledCoreTable -> Bool
isValidReverseWorkerTable cct = case cct_rows cct of
    [ CompiledCoreRow [PatCon nil _ [], PatVar a1] (RhsVar ret)
      , CompiledCoreRow [PatCon cons _ [PatVar h, PatVar t], PatVar a2]
          (RhsSelf _ [RhsVar t', RhsCon p_cons _ [RhsVar h', RhsVar a2']]) ] ->
      nil == nilDataCon && all (== consDataCon) [cons, p_cons] && a1 == ret && h == h' && t == t' && a2 == a2'
    _ -> False

isValidZipTable :: CompiledCoreTable -> Bool
isValidZipTable cct = case cct_rows cct of
    [ CompiledCoreRow (_ : _) (RhsCon n1 _ [])
      , CompiledCoreRow (_ : _) (RhsCon n2 _ [])
      , CompiledCoreRow pats (RhsCon c _ [_, RhsSelf{}]) ] ->
      all (== nilDataCon) [n1, n2] && c == consDataCon && length [() | PatCon dc _ _ <- pats, dc == consDataCon] == 2
    _ -> False

directListReverseWrapper :: Id -> Core.CoreExpr -> Maybe ([ForAllTyBinder], Id, Type, Id)
directListReverseWrapper owner rhs = do
    guard (exprType rhs `eqType` varType owner)
    [Bndr _ visibility] <- listReverseWrapperType (varType owner)
    ([core_element, input], body) <- pure (Core.collectBinders (stripTicksE isSourceBreakpoint rhs))
    (Core.Var callee, [Core.Type kind, Core.Var operand, empty_e]) <- pure (Core.collectArgs body)
    (Core.Var nil, [Core.Type nil_kind]) <- pure (Core.collectArgs empty_e)
    guard (isTyVar core_element && isId input && kind `eqType` mkTyVarTy core_element && operand == input &&
           nil == dataConWorkId nilDataCon && nil_kind `eqType` kind)
    pure ([Bndr core_element visibility], input, kind, callee)

compileZipCore :: (TyCon -> Bool) -> Id -> Core.CoreExpr -> Maybe CompiledCoreTable
compileZipCore visible owner rhs = do
    let ty = varType owner
    guard (isJust (listZipWithType ty) || maybe False isTwoListCase (constructorCaseType ty))
    cct <- compileCoreEquations ((defaultCoreSpec visible) { ccs_allow_top_apply = False, ccs_check_kind_public = True }) owner rhs
    cct <$ guard (isValidZipTable cct)

compileStructuralCore :: (TyCon -> Bool) -> Id -> Core.CoreExpr -> Maybe CompiledCoreTable
compileStructuralCore visible owner rhs = do
    sig@(ConstructorCaseType _ _ _ _ pos _) <- constructorCaseType (varType owner)
    guard (isTwoStructuralCase sig || isSizeListCase sig)
    cct <- compileCoreEquations ((defaultCoreSpec visible) { ccs_allow_tail_self = isTwoStructuralCase sig }) owner rhs
    let checksOther 0 (CompiledCoreRow [_, PatCon{}] _) = True
        checksOther 1 (CompiledCoreRow [PatCon{}, _] _) = True
        checksOther _ _                                 = False
    cct <$ guard (any (checksOther pos) (cct_rows cct))

{- Note [Expanding closed global constants in post-Simplifier checks]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Under -O1/-O2, CSE can replace a closed constructor-tree branch in a
FinalCoreSourceTable function (for example a list literal desugared via build)
with a reference to an exported top-level 0-ary binding c = Node [V Z, V Z] in
the same module.

During post-Simplifier re-verification (verifyFinalCoreMapper and
checkedFinalCaseTable), compileCoreEquations expands such a top-level binding
only when ccs_expand_closed_globals is True and every condition below holds:

1. The binding's RHS expands to a closed constructor tree (data constructors,
   newtype casts, local NonRec lets, and other safe 0-ary bindings in
   ccs_bindings), with a cycle guard (seen_vs). It rejects recursive, partial,
   or function-calling bindings.
2. The binding has no active rewrite rules in mg_rules (ccs_blocked_globals) or
   in idCoreRules, was not mutated by a Core plugin (ccs_blocked_globals), is
   not marked OPAQUE, and does not have WithheldBodyId.
3. For imported callers, finalCoreRuleConflict also checks finalCoreReach on
   checkedMapperRules owners, so an untrusted orphan rule targeting the shared
   constant in a client module is still detected and verified.
-}

-- | Check whether the verifier can use a global binding's definition.
-- See Note [Expanding closed global constants in post-Simplifier checks].
safeFinalCoreGlobal :: NameSet -> Id -> Bool
safeFinalCoreGlobal blocked v =
    not (idName v `elemNameSet` blocked) &&
    all (isNeverActive . ruleActivation) (idCoreRules v) &&
    not (isOpaquePragma (idInlinePragma v)) &&
    case idDetails v of
      WithheldBodyId -> False
      _              -> True

{- Note [Forward CSE aliases in post-Simplifier checks]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Under -O1 and -O2, CSE can replace a top-level FinalCoreSourceTable binding
whose body matches another local binding (for example a recursive comparison
function that matches a derived Ord compare method) with a trivial alias
`owner = target` (or an eta-expanded wrapper around `target`).

During post-Simplifier re-verification (verifyFinalCoreMapper and
checkedFinalCaseTable), resolveFinalCoreAlias follows such a local forward
alias when every condition below holds:

1. `target` is a local binding in the same module with the same type as the
   owner, guarded against alias cycles.
2. `target` satisfies safeFinalCoreGlobal (no active local or Core rules, not
   mutated by a plugin, not OPAQUE, and not WithheldBodyId).
3. For imported callers, finalCoreRuleConflict checks finalCoreReach across
   exposed unfoldings, so an orphan rule on `target` in a client module is
   still detected through `owner`'s unfolding `target`.
-}

-- | Follow a safe local forward CSE alias to the binding whose body implements
-- a final-Core source-table owner.
-- See Note [Forward CSE aliases in post-Simplifier checks].
resolveFinalCoreAlias :: NameSet -> [(Id, Core.CoreExpr)] -> Id -> Core.CoreExpr -> (Id, Core.CoreExpr)
resolveFinalCoreAlias blocked_globals bindings = go emptyNameSet
  where
    go seen cur_owner cur_rhs = case peelEtaAlias cur_rhs of
      Just target
        | not (idName target `elemNameSet` seen)
        , idName target /= idName cur_owner
        , varType target `eqType` varType cur_owner
        , safeFinalCoreGlobal blocked_globals target
        , Just (target_bndr, target_rhs) <- find ((== target) . fst) bindings
        , safeFinalCoreGlobal blocked_globals target_bndr
        -> go (extendNameSet seen (idName cur_owner)) target_bndr target_rhs
      _ -> (cur_owner, cur_rhs)

    peelEtaAlias raw_e = case stripTicksE isSourceBreakpoint raw_e of
      Core.Var target -> Just target
      expr ->
        let (lams, body) = Core.collectBinders expr
            (head_e, args) = Core.collectArgs (stripTicksE isSourceBreakpoint body)
        in case head_e of
          Core.Var target
            | not (null lams)
            , equalLength lams args
            , and (zipWith matchesEta lams args)
            -> Just target
          _ -> Nothing

    matchesEta b (Core.Type (TyVarTy tv)) = isTyVar b && tv == b
    matchesEta b arg
      | isId b
      , Core.Var v <- stripTicksE isSourceBreakpoint arg = v == b
    matchesEta _ _ = False

verifyFinalCoreMapper :: NameSet -> [Core.CoreBind] -> Id -> Bool
verifyFinalCoreMapper blocked_globals binds original =
    case [p | p@(v, _) <- bindings, idName v == idName original] of
      [(owner, expression)]
        | not (varType owner `eqType` varType original) -> False
        | isIdentitySourceType (varType owner) -> verifyIdentity (unitNameSet (idName owner)) owner expression
        | isJust (compositionSourceType (varType owner)), Just table <- sourceTableId_maybe original ->
            let (eff_owner, eff_expr) = resolveFinalCoreAlias blocked_globals bindings owner expression
            in matchesSpec ((defaultCoreSpec (const True))
                 { ccs_allow_zero_cases = True, ccs_allow_top_apply = True, ccs_check_kind_public = False })
                 table Nothing eff_owner eff_expr
        | Just table <- sourceTableId_maybe original, isFinalCoreCaseTable table ->
            checkedFinalCaseTable blocked_globals bindings table
        | Just (_, constructors) <- indexedProjectionSource original ->
            let (eff_owner, eff_expr) = resolveFinalCoreAlias blocked_globals bindings owner expression
            in maybe False (\(_, rec_row) -> lengthIs constructors 1 || isJust rec_row)
                 (checkedIndexedProjection id eff_owner eff_expr)
        | otherwise ->
            let (eff_owner, eff_expr) = resolveFinalCoreAlias blocked_globals bindings owner expression
            in case finalCoreSourceFamilies original of
              [table] -> case compileCoreEquations ((defaultCoreSpec (const False))
                  { ccs_bindings = bindings, ccs_expand_closed_globals = True, ccs_blocked_globals = blocked_globals
                  , ccs_check_kind_public = False }) eff_owner eff_expr of
                Just cct -> (isValidMapperTable cct || isValidAppendTable cct) && matchesCompiledTable table Nothing cct
                Nothing  -> False
              [table, guard_tc] ->
                matchesSpec ((defaultCoreSpec (const True))
                  { ccs_bindings = bindings, ccs_expand_closed_globals = True, ccs_blocked_globals = blocked_globals
                  , ccs_allow_guard = True, ccs_allow_tail_self = True, ccs_check_kind_public = False })
                  table (Just guard_tc) eff_owner eff_expr
              _ -> False
      _ -> False
  where
    bindings = Core.flattenBinds binds
    matchesSpec s t g o e = maybe False (matchesCompiledTable t g) (compileCoreEquations s o e)
    verifyIdentity seen owner (Core.Var target)
      | not (idName target `elemNameSet` seen), varType target `eqType` varType owner
      , Just rhs <- lookup target bindings = verifyIdentity (extendNameSet seen (idName target)) target rhs
    verifyIdentity _ owner expression =
      case compileCoreEquations ((defaultCoreSpec (const False)) { ccs_allow_zero_cases = True }) owner expression of
        Just cct | [CompiledCoreRow [PatVar x] (RhsVar y)] <- cct_rows cct -> x == y
        _ -> False

-- | The final-Core list tables that post-Simplifier Core does not confirm.
-- A table of a nominal owner or of a checked closure is not a final-Core
-- table, so this check does not apply to it.
-- See Note [Withdrawing source tables after the Simplifier] in GHC.Driver.Main.Passes.
failedFinalListTables :: NameSet -> [Core.CoreBind] -> [Core.CoreBind] -> [TyCon] -> [TyCon]
failedFinalListTables blocked_globals original binds tables =
    [table | table <- tables, isFinalCoreListCaseTable table
           , not (tyConName table `elemNameSet` checked_elsewhere)
           , not (checkedFinalCaseTable blocked_globals (Core.flattenBinds binds) table)]
  where
    checked_elsewhere = mkNameSet [tyConName t | bind <- original, o <- Core.bindersOf bind, Just t <- [checked (idDetails o)]]
    checked (SourceTableId _ t NominalSourceTable) = Just t
    checked (CheckedClosureSourceTableId _ t _)    = Just t
    checked _                                      = Nothing

checkedFinalCaseTable :: NameSet -> [(Id, Core.CoreExpr)] -> TyCon -> Bool
checkedFinalCaseTable blocked_globals bindings table = isJust $ do
    (owner, raw_rhs) <- find (owns table . fst) bindings
    guard (sourceTableId_maybe owner == Just table)
    let (eff_owner, rhs) = resolveFinalCoreAlias blocked_globals bindings owner raw_rhs
        base_spec = (defaultCoreSpec (const True))
          { ccs_check_kind_public     = False
          , ccs_bindings              = bindings
          , ccs_expand_closed_globals = True
          , ccs_blocked_globals       = blocked_globals }
    case reverseWrapperWorker table of
      Just worker_tc -> do
        (_, _, _, callee) <- directListReverseWrapper eff_owner rhs
        guard (owns worker_tc callee)
        w_rhs <- lookup callee bindings
        w_cct <- compileCoreEquations (base_spec { ccs_allow_tail_self = True, ccs_allow_accum_self = True }) callee w_rhs
        guard (isValidReverseWorkerTable w_cct && matchesCompiledTable worker_tc Nothing w_cct)
      Nothing
        | Just select <- booleanSelector table -> do
            let pred_fn c = checkedBranchPredicate (fromMaybe c (fst <$> find ((== c) . fst) bindings))
            cct <- compileCoreEquations (base_spec { ccs_predicate = pred_fn, ccs_allow_guard = True }) eff_owner rhs
            guard (matchesCompiledTable table (Just select) cct)
        | isPartialConstructorCaseTable table -> do
            cct <- compileCoreEquations (base_spec { ccs_partial_root = True }) eff_owner rhs
            guard (matchesCompiledTable table Nothing cct)
        | isTwoListCaseTable table -> do
            let check mb_w = compileCoreEquations (base_spec { ccs_spec_worker = mb_w }) eff_owner rhs >>=
                             \cct -> guard (matchesCompiledTable table Nothing cct)
            check Nothing <|> (checkedSpecConstrWorker bindings table eff_owner >>= check . Just)
        | otherwise -> do
            let callee_tcs = fromMaybe [] (sourceTableCallees table)
                named_callee fn = find (\fam ->
                  nameModule_maybe (tyConName fam) == nameModule_maybe (idName fn) &&
                  sourceTableTermOcc (nameOccName (tyConName fam)) == Just (nameOccName (idName fn))) callee_tcs
                calleeLookup fn = (sourceTableId_maybe fn <|> named_callee fn) >>= \fam ->
                  fam <$ guard (isJust (sourceTableTermOcc (nameOccName (tyConName fam))))
                spec = base_spec
                  { ccs_helper           = if isFinalSourceListTable table then calleeLookup else const Nothing
                  , ccs_allow_tail_self  = isReverseWorkerTable table || isTwoStructuralCaseTable table
                  , ccs_allow_accum_self = isReverseWorkerTable table
                  , ccs_allow_call_self  = isFinalSourceListTable table
                  , ccs_allow_top_apply  = isListFoldTable table }
                check spec' = do
                  cct <- compileCoreEquations spec' eff_owner rhs
                  when (isListFoldTable table) (guard (isValidFoldTable cct))
                  when (isListZipWithTable table) (guard (isValidZipTable cct))
                  when (isReverseWorkerTable table) (guard (isValidReverseWorkerTable cct))
                  guard (matchesCompiledTable table Nothing cct)
                -- See Note [Inlined calls in final-Core source tables].
                helpers =
                  [ (callee, fam, input)
                  | fam <- callee_tcs
                  , tyConArity fam == 1
                  , hasSourceTableAxiom True (const True) fam
                  , (callee, _) <- maybeToList (find (owns fam . fst) bindings)
                  , sourceTableId_maybe callee == Just fam
                  , safeFinalCoreGlobal blocked_globals callee
                  , Just (input, _) <- [caseArrow (idType callee)]
                  , Just (tc, []) <- [caseDatatype input]
                  , isEnumerationTyCon tc ]
                inlinedHelper arg expr = do
                  [fam] <- pure
                    [ fam
                    | (callee, fam, input) <- helpers
                    , varType arg `eqType` input
                    , Just cct <- [compileCoreEquations base_spec callee (Core.Lam arg expr)]
                    , matchesCompiledTable fam Nothing cct ]
                  pure fam
            check spec <|> do
              guard (isFinalSourceListTable table && not (null helpers))
              check (spec { ccs_inlined_helper = inlinedHelper })
  where
    owns fam val = nameModule_maybe (idName val) == nameModule_maybe (tyConName fam) &&
                   sourceTableTermOcc (nameOccName (tyConName fam)) == Just (nameOccName (idName val))

{- Note [Inlined calls in final-Core source tables]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Suppose a checked source table has a row such as

    singleton (Just f) = [tag f]

The Simplifier can inline tag as a case on f inside the list field.
Checking only explicit calls would withdraw the row. Splitting the row on
the constructors of f would lose the equation for an open f.

On failure, check the final Core again with a limited way to recover a
call in a constructor field. Use only a local, rule-free helper from
the original table's dependencies. Abstract over the case scrutinee
and check the exact case against the helper's complete nominal table.
Both sides scrutinize the same argument, including when it is bottom.
Keep the case in its original field so that the enclosing constructor
does not force it. The outer comparison still checks the exact helper
family and operand at that position in the original equation. If more
than one helper matches, reject the case.
-}

checkedImportedSpecConstr :: RuleEnv -> Id -> TyCon -> CoreRule -> Maybe ()
checkedImportedSpecConstr env owner table rule = do
    worker <- checkSpecConstrRule owner rule
    guard (worker /= owner && nameModule_maybe (idName worker) == nameModule_maybe (idName owner) &&
           lazySpecConstrFields worker && null (activeMapperRules env worker))
    Core.CoreUnfolding { Core.uf_src = VanillaSrc, Core.uf_tmpl = rhs } <- pure (realIdUnfolding owner)
    let plain = (defaultCoreSpec (const True)) { ccs_check_kind_public = False }
    guard (isNothing (compileCoreEquations plain owner rhs))
    cct <- compileCoreEquations (plain { ccs_spec_worker = Just worker }) owner rhs
    guard (matchesCompiledTable table Nothing cct)

lazySpecConstrFields :: Id -> Bool
lazySpecConstrFields = all (not . isMarkedCbv) . take 2 . fromMaybe [] . idCbvMarks_maybe

checkedSpecConstrWorker :: [(Id, Core.CoreExpr)] -> TyCon -> Id -> Maybe Id
checkedSpecConstrWorker bindings table owner = do
    ConstructorCaseType telescope _ _ [left, right] 0 result <- constructorCaseType (varType owner)
    [Bndr a _, Bndr b _] <- pure telescope
    guard (eqTypes [left, right] (map (mkListTy . mkTyVarTy) [a, b]))
    [rule@Rule{ru_local = True}] <- pure (filter (not . isNeverActive . ruleActivation) (idCoreRules owner))
    target <- checkSpecConstrRule owner rule
    (worker, rhs) <- find ((== target) . fst) bindings
    guard (worker /= owner && not (isExternalName (idName worker)) &&
           eqType (varType target) (varType worker) && eqType (exprType rhs) (varType worker))
    (x : y : fields@[hd, tl, other], body) <- pure (Core.collectBinders (stripTicksE isSourceBreakpoint rhs))
    guard (all isTyVar [x, y] && all isId fields && eqTypes (map varType [x, y]) (map varType [a, b]))
    let instantiate = substTyWith [a, b] (mkTyVarTys [x, y])
    guard (eqTypes (map varType fields) (map instantiate [mkTyVarTy a, left, right]) &&
           maybe True null (idCbvMarks_maybe worker) && lazySpecConstrFields (tidyCbvInfoTop emptyNameSet worker rhs))
    (res_tc, res_args) <- caseDatatype (instantiate result)
    null_dc <- find (\dc -> dataConSourceArity dc == 0) (tyConDataCons res_tc)
    let list_arg = mkSysLocal (fsLit "spec_ls") minLocalUnique ManyTy (instantiate left)
        wrapper_ty = mkForAllTys (zipWith (\v (Bndr _ vis) -> (unmatchableDataConTy, Bndr v vis)) [x, y] telescope)
                       (mkVisFunTyManyU (instantiate left) (mkVisFunTyManyU (instantiate right) (instantiate result)))
        synth_case = Core.Case (Core.Var list_arg) list_arg (instantiate result)
                       [ Core.Alt (Core.DataAlt nilDataCon) [] (Core.mkConApp null_dc (map Core.Type res_args))
                       , Core.Alt (Core.DataAlt consDataCon) [hd, tl] body ]
        spec = (defaultCoreSpec (const True)) { ccs_spec_worker = Just worker, ccs_check_kind_public = False }
    cct <- compileCoreEquations spec (setIdType owner wrapper_ty) (Core.mkLams [x, y, list_arg, other] synth_case)
    axiom <- closedFamilyTyConCoAxiom_maybe table
    let isCons br = case drop (length telescope) (coAxBranchLHS br) of
          [p1, _] -> fmap fst (splitTyConApp_maybe p1) == Just (promoteDataCon consDataCon); _ -> False
        cons_rows = [r | r@(CompiledCoreRow [PatCon dc _ _, _] _) <- cct_rows cct, dc == consDataCon]
        sub_table = buildSourceFamily (tyConName table) (coAxiomName axiom) (tyConBinders table)
                      (tyConResKind table) (map const (filter isCons (fromBranches (coAxiomBranches axiom))))
    worker <$ guard (not (null cons_rows) && matchesCompiledTable sub_table Nothing (cct { cct_rows = cons_rows }))

checkSpecConstrRule :: Id -> CoreRule -> Maybe Id
checkSpecConstrRule owner Rule{ru_fn = fn, ru_origin = origin, ru_auto = True,
                               ru_bndrs = binders, ru_args = Core.Type left : Core.Type right : first : rest, ru_rhs = rhs} = do
    guard (fn == idName owner && Just origin == nameModule_maybe (idName owner))
    a <- getTyVar_maybe left; b <- getTyVar_maybe right
    (Core.Var cons, [Core.Type element, Core.Var hd, Core.Var tl]) <- pure (Core.collectArgs first)
    later <- traverse (\case Core.Var v -> Just v; _ -> Nothing) rest
    let captures = hd : tl : later
    guard (cons == dataConWorkId consDataCon && element `eqType` left && all isId captures &&
           eqTypes (map varType [hd, tl]) [left, mkListTy left] && (null later || eqTypes (map varType later) [mkListTy right]) &&
           exactRuleVars binders (a : b : captures))
    (Core.Var worker, Core.Type x : Core.Type y : arguments) <- pure (Core.collectArgs rhs)
    fields <- traverse (\case Core.Var v -> Just v; _ -> Nothing) arguments
    worker <$ guard (left `eqType` x && right `eqType` y && captures == fields &&
                     exprType (Core.mkApps (Core.Var owner) (Core.Type left : Core.Type right : first : rest)) `eqType` exprType rhs)
checkSpecConstrRule _ _ = Nothing

-- ---------------------------------------------------------------------------
-- Nullary and recursive GADT index projections (ST6)
-- ---------------------------------------------------------------------------

data IndexedProjection = IndexedProjection [ForAllTyBinder] (Type, Type) Type DataCon TyVar Type [Type]
data IndexedRecursion = IndexedRecursion DataCon TyVar Type [Type] Kind

indexedProjectionType :: Type -> Maybe IndexedProjection
indexedProjectionType ty = do
    let (binders, body) = splitForAllForAllTyBinders ty
    telescope <- traverse ordinaryCaseBinder binders
    (left, more) <- caseArrow body; (right, result) <- caseArrow more
    (tc, args) <- splitTyConApp_maybe left
    guard (not (null telescope) && isBoxedDataTyCon tc && isLiftedAlgTyCon tc && lengthIs args (tyConArity tc))
    [(con, slot, index, parameters)] <- pure (mapMaybe (refinement args) (tyConDataCons tc))
    let quantified = binderVars telescope
    guard (slot `elem` quantified && not (anyFreeVarsOfType (== slot) right) &&
           all (not . anyFreeVarsOfType (== slot) . varType) quantified)
    pure (IndexedProjection telescope (left, right) result con slot index parameters)
  where
    refinement args con = do
      (universals, [], [equation], [], [], _) <- pure (dataConFullSig con)
      guard (null (dataConStupidTheta con) && lengthIs universals (length args))
      slot <- lookup (eqSpecTyVar equation) (zip universals args) >>= getTyVar_maybe
      let index = eqSpecType equation
      guard (noFreeVarsOfType index && isTyFamFree index && typeKind index `eqType` varType slot)
      (con, slot, index,) <$> traverse (`lookup` zip universals args) (dataConUserTyVars con)

checkedIndexedProjection :: (Core.CoreExpr -> Core.CoreExpr) -> Id -> Core.CoreExpr
                         -> Maybe (IndexedProjection, Maybe IndexedRecursion)
checkedIndexedProjection prepare owner original = do
    projection@(IndexedProjection binders _ _ con slot _ _) <- indexedProjectionType (varType owner)
    guard (exprType original `eqType` varType owner)
    let (core_types, arguments) = splitAt (length binders) (fst (Core.collectBinders (prepare original)))
    [left, right] <- pure arguments
    Core.Case (Core.Var scrutinee) _ _ alts <- pure (snd (Core.collectBinders (prepare original)))
    guard (all isTyVar core_types && left == scrutinee && isId right)
    [rhs] <- pure [br | Core.Alt (Core.DataAlt dc) [ev] br <- alts, dc == con, isCoVar ev]
    case stripTicksTopE isSourceBreakpoint rhs of
      Core.Var v | v == right -> pure ()
      Core.Cast (Core.Var v) _ | v == right -> pure ()
      _ -> Nothing
    let recursion = do
          row <- indexedRecursionType projection
          row <$ checkIndexedRecursion owner (binderVars binders) slot core_types right alts row
    pure (projection, recursion)

publishIndexedProjection :: Id -> IndexedProjection -> Maybe IndexedRecursion -> TcM (Maybe TyCon)
publishIndexedProjection owner projection@(IndexedProjection telescope (left, right) result con slot index con_args) recursion = do
    (renaming, parameters) <- freshenTyVarBndrs (binderVars telescope)
    let named = zipWith mkNamedTyConBinder (map binderFlag telescope) parameters
        instantiate = substTyUnchecked renaming . expandTypeSynonyms
        specialize = instantiate . substTyWith [slot] [index]
        hidden = map (specialize . mkTyVarTy) (binderVars telescope)
        branch_params = [v | (old, v) <- zip (binderVars telescope) parameters, old /= slot]
        constructor = mkPromotedDataConApp con (map specialize con_args)
        term = idName owner
    families <- tcGetFamInstEnvs
    case projectionResultCoercion families (specialize right) (specialize result) of
      Just cast | typeKind constructor `eqType` specialize left -> do
        carried <- freshSysTyVar "carried" (specialize right)
        operands <- mapM (freshSysTyVar "arg" . instantiate) [left, right]
        let vars = branch_params ++ [carried]; right_pat = mkTyVarTy carried
            branch _ = mkCoAxBranch vars [] [] (hidden ++ [constructor, right_pat])
                         (mkCastTy right_pat cast) (map (const Nominal) vars) (nameSrcSpan term)
        recursive <- maybe (pure Nothing) (publishIndexedRecursion families projection parameters instantiate carried) recursion
        Just <$> makeSourceFamily term (named ++ mkAnonTyConBinders operands) (instantiate result) (branch : maybeToList recursive)
      _ -> pure Nothing

projectionResultCoercion :: FamInstEnvs -> Kind -> Kind -> Maybe Coercion
projectionResultCoercion families from to
  | from `eqType` to = Just (mkNomReflCo from)
  | otherwise = do
      (tc, left) <- splitTyConApp_maybe from
      (result_tc, right) <- splitTyConApp_maybe to
      guard (tc == result_tc && isLiftedDataOrNewTyCon tc && lengthIs left (length right))
      mkTyConAppCo Nominal tc <$> zipWithM check left right
  where
    check found expected
      | found `eqType` expected = Just (mkNomReflCo found)
      | otherwise = do
          (fam, args) <- splitTyConApp_maybe expected
          reduction <- reduceTyFamApp_maybe families Nominal fam args
          mkSymCo (reductionCoercion reduction) <$ guard (reductionReducedType reduction `eqType` found)

indexedRecursionType :: IndexedProjection -> Maybe IndexedRecursion
indexedRecursionType (IndexedProjection _ (left, _) _ nil slot _ _) = do
    (_, args) <- splitTyConApp_maybe left
    [row] <- pure (mapMaybe (refinement args) (tyConDataCons (dataConTyCon nil)))
    pure row
  where
    refinement args con = do
      (universals, [predecessor], [equation], [], fields, _) <- pure (dataConFullSig con)
      let instantiate = substTyWith universals args
      guard (null (dataConStupidTheta con) && lengthIs args (length universals) && isLazyDataConRep con &&
             all (not . isUnpacked) (dataConImplBangs con) && dataConRepArity con == length fields + 1 &&
             isTyVar predecessor && varType predecessor `eqType` varType slot)
      [head_kind, tail_kind] <- pure (map (instantiate . scaledThing) fields)
      actual_slot <- lookup (eqSpecTyVar equation) (zip universals args)
      let index = instantiate (eqSpecType equation)
      (successor, [argument]) <- splitTyConApp_maybe index
      _ <- isPromotedDataCon_maybe successor
      guard (actual_slot `eqType` mkTyVarTy slot && argument `eqType` mkTyVarTy predecessor &&
             not (anyFreeVarsOfType (\v -> v == predecessor || v == slot) head_kind) &&
             isLiftedTypeKind (typeKind head_kind) && tail_kind `eqType` substTyWith [slot] [argument] left)
      pure (IndexedRecursion con predecessor index (map (instantiate . mkTyVarTy) (dataConUserTyVars con)) head_kind)

checkIndexedRecursion :: Id -> [TyVar] -> TyVar -> [TyVar] -> Id -> [Core.CoreAlt] -> IndexedRecursion -> Maybe ()
checkIndexedRecursion owner parameters slot core_types carried alts (IndexedRecursion con _ _ _ _) = do
    [(predecessor, evidence, hd, tl, rhs)] <- pure [(p, co, x, xs, e) | Core.Alt (Core.DataAlt dc) [p, co, x, xs] e <- alts, dc == con]
    guard (isTyVar predecessor && isCoVar evidence && isId hd && isId tl)
    let value = case stripTicksTopE isSourceBreakpoint rhs of { Core.Cast b _ -> stripTicksTopE isSourceBreakpoint b; b -> b }
    (Core.Var rebuild, args) <- pure (Core.collectArgs value)
    [Core.Var first, recurse] <- pure (dropWhile Core.isTyCoArg args)
    (Core.Var self, arguments) <- pure (Core.collectArgs (stripTicksTopE isSourceBreakpoint recurse))
    let (types, terms) = splitAt (length parameters) arguments
        expected = [mkTyVarTy (if v == slot then predecessor else cv) | (v, cv) <- zip parameters core_types]
    actual <- coreTypeArgs types
    [Core.Var tail_arg, Core.Var carried_arg] <- pure terms
    guard (isDataConId_maybe rebuild == Just con && first == hd && self == owner &&
           eqTypes actual expected && tail_arg == tl && carried_arg == carried)

indexedRecursionResult :: IndexedProjection -> IndexedRecursion -> [Type] -> Type -> Maybe ([Type], [Type], Kind)
indexedRecursionResult (IndexedProjection telescope (left, _) result _ slot _ _)
                       (IndexedRecursion _ predecessor index args _) hidden pred_ty = do
    (input_tc, input_args) <- splitTyConApp_maybe left
    let parameters = binderVars telescope
        at applied = substTyWith parameters applied
        recur_args = zipWith (\v ty -> if v == slot then pred_ty else ty) parameters hidden
        match (inp, out) | getTyVar_maybe inp == Just slot = Just (Just out)
                         | at hidden inp `eqType` out = Just Nothing
                         | otherwise = Nothing
    (output_tc, output_args) <- splitTyConApp_maybe (at recur_args result)
    guard (input_tc == output_tc && lengthIs input_args (length output_args))
    [output_index] <- catMaybes <$> traverse match (zip input_args output_args)
    let inst = at hidden . substTyWith [predecessor] [output_index]
    pure (recur_args, map inst args, at (zipWith (\v ty -> if v == slot then inst index else ty) parameters hidden) left)

publishIndexedRecursion :: FamInstEnvs -> IndexedProjection -> [TyVar] -> (Type -> Type) -> TyVar
                        -> IndexedRecursion -> TcM (Maybe (TyCon -> CoAxBranch))
publishIndexedRecursion families projection@(IndexedProjection telescope (left, right) result _ slot _ _)
                        parameters instantiate carried row@(IndexedRecursion con predecessor index args head_kind) = do
    p <- freshSysTyVar "predecessor" (instantiate (varType slot))
    let p_ty = mkTyVarTy p
        specialized = instantiate . substTyWith [predecessor] [p_ty]
        hidden = [if v == slot then specialized index else instantiate (mkTyVarTy v) | v <- binderVars telescope]
        specialize = substTyWith (binderVars telescope) hidden
    hd <- freshSysTyVar "head" (specialize (specialized head_kind))
    tl <- freshSysTyVar "tail" (specialize (substTyWith [slot] [p_ty] left))
    pure $ do
      (recur_args, result_args, rebuilt_kind) <- indexedRecursionResult projection row hidden p_ty
      cast <- projectionResultCoercion families rebuilt_kind (specialize result)
      let h = mkTyVarTy hd; t = mkTyVarTy tl; ys = mkTyVarTy carried
          pat = mkPromotedDataConApp con (map (specialize . specialized) args ++ [h, t])
          vars = [v | (old, v) <- zip (binderVars telescope) parameters, old /= slot] ++ [p, hd, tl, carried]
      guard (typeKind pat `eqType` specialize left && typeKind ys `eqType` specialize right)
      pure $ \family ->
        let rhs = mkPromotedDataConApp con (result_args ++ [h, mkTyConApp family (recur_args ++ [t, ys])])
        in mkCoAxBranch vars [] [] (hidden ++ [pat, ys]) (mkCastTy rhs cast)
                        (map (const Nominal) vars) (nameSrcSpan (tyConName family))

indexedProjectionSource :: Id -> Maybe (TyCon, [DataCon])
indexedProjectionSource owner = do
    guard (finalCoreMapperOwner owner)
    table <- sourceTableId_maybe owner
    guard (tyConKind table `eqType` varType owner)
    projection@(IndexedProjection _ _ _ nil _ _ _) <- indexedProjectionType (varType owner)
    axiom <- closedFamilyTyConCoAxiom_maybe table
    guard (coAxiomRole axiom == Nominal)
    case fromBranches (coAxiomBranches axiom) of
      [empty_br] -> (table, [nil]) <$ checkIndexedSourceBranch projection table Nothing empty_br
      [empty_br, nonempty] -> do
        checkIndexedSourceBranch projection table Nothing empty_br
        row@(IndexedRecursion con _ _ _ _) <- indexedRecursionType projection
        (table, [nil, con]) <$ checkIndexedSourceBranch projection table (Just row) nonempty
      _ -> Nothing

checkIndexedSourceBranch :: IndexedProjection -> TyCon -> Maybe IndexedRecursion -> CoAxBranch -> Maybe ()
checkIndexedSourceBranch projection@(IndexedProjection telescope (left, right) result nil slot index con_args)
                         table recursion branch = do
    let parameters = binderVars telescope
        (hidden, operands) = splitAt (length parameters) (coAxBranchLHS branch)
        specialize = substTyWith parameters hidden
    guard (lengthIs hidden (length parameters) && null (coAxBranchCoVars branch))
    [constructor, carried] <- pure operands
    carried_var <- getTyVar_maybe carried
    [refined] <- pure [arg | (v, arg) <- zip parameters hidden, v == slot]
    hidden_vars <- traverse getTyVar_maybe [arg | (v, arg) <- zip parameters hidden, v /= slot]
    (local_vars, wanted) <- case recursion of
      Nothing -> ([] , carried) <$ guard (index `eqType` refined &&
                                          mkPromotedDataConApp nil (map specialize con_args) `eqType` constructor)
      Just row@(IndexedRecursion con predecessor result_index args head_kind) -> do
        (_, [pred_ty]) <- splitTyConApp_maybe refined
        pred_var <- getTyVar_maybe pred_ty
        (con', rest_con_args) <- splitPromotedDataConApp constructor
        let inst = specialize . substTyWith [predecessor] [pred_ty]
            (promoted_params, fields) = splitAt (length args) rest_con_args
        [hd, tl] <- pure fields
        field_vars <- traverse getTyVar_maybe fields
        guard (con' == con &&
               inst result_index `eqType` refined &&
               eqTypes (map inst args) promoted_params && typeKind hd `eqType` inst head_kind &&
               typeKind tl `eqType` specialize (substTyWith [slot] [pred_ty] left))
        (recur_args, result_args, _) <- indexedRecursionResult projection row hidden pred_ty
        pure (pred_var : field_vars, mkPromotedDataConApp con (result_args ++ [hd, mkTyConApp table (recur_args ++ [tl, carried])]))
    let rhs = coAxBranchRHS branch; vars = hidden_vars ++ local_vars ++ [carried_var]
    guard (coAxBranchTyVars branch == vars && sizeUniqSet (mkUniqSet vars) == length vars &&
           eqTypes (map typeKind hidden) (map (specialize . varType) parameters) &&
           lengthIs (coAxBranchRoles branch) (length vars) && all (== Nominal) (coAxBranchRoles branch) &&
           typeKind constructor `eqType` specialize left && typeKind carried `eqType` specialize right &&
           typeKind rhs `eqType` specialize result)
    case rhs of
      CastTy payload co -> guard (payload `eqType` wanted && coercionRole co == Nominal &&
                                  coercionLKind co `eqType` typeKind wanted && coercionRKind co `eqType` specialize result)
      _ -> guard (rhs `eqType` wanted)

-- ---------------------------------------------------------------------------
-- Partial pair builders, character cases, retained witnesses, and exports
-- ---------------------------------------------------------------------------

pairBuilderType :: Type -> Maybe ([ForAllTyBinder], [Type], Type, Type, Type)
pairBuilderType ty = do
    let (telescope, body) = splitForAllForAllTyBinders ty
        (_, arrows, result) = splitFunTys body
        domains = map scaledThing arrows
    (tc, [left, right]) <- splitTyConApp_maybe result
    guard (tc == tupleTyCon Boxed 2 && not (null domains) &&
           body `eqType` foldr mkVisFunTyManyU result domains && all (isLiftedTypeKind . typeKind) domains)
    (\bs -> (bs, domains, result, left, right)) <$> traverse liftedSourceBinder telescope

checkedPairBuilder :: Bool -> Id -> Core.CoreExpr -> Maybe (TcM (Maybe (Id, TyCon), [TyCon]))
checkedPairBuilder dependent_types owner rhs = do
    guard (exprType rhs `eqType` varType owner)
    (tvs, domains, result, left, right) <- pairBuilderType (exprType rhs)
    (signature, _, _, _, _) <- pairBuilderType (varType owner)
    let (types, terms) = splitAt (length tvs) (fst (Core.collectBinders rhs))
    guard (types == binderVars tvs && all isId terms && eqTypes domains (map varType terms))
    (Core.Var worker, [Core.Type l, Core.Type r, x, y]) <- pure (Core.collectArgs (snd (Core.collectBinders rhs)))
    guard (isDataConWorkId_maybe worker == Just (tupleDataCon Boxed 2) &&
           eqTypes [l, r, exprType x, exprType y] [left, right, left, right])
    let input (Core.Var v) | v `elem` terms = Just v; input _ = Nothing
        purePairField (Core.Var v) | v `elem` terms = True
        purePairField expr
          | (Core.Var w, args) <- Core.collectArgs expr, Just dc <- isDataConWorkId_maybe w
          , let (ty_as, val_as) = splitAt (length (dataConUnivTyVars dc)) args
          , Just inst_tys <- coreTypeArgs ty_as, isJust (openDataConFieldTypes dc inst_tys) = all purePairField val_as
          | otherwise = False
        floatingField kind (Core.App (Core.Var work_id) (Core.Lit lit))
          | Just con <- isDataConWorkId_maybe work_id =
              boxedFloatingLiteralType kind con lit
        floatingField _ _ = Nothing
        complete_poly other = not (null tvs) && all (polySourceType types) (result : domains) && purePairField other
        parameters = zipWith (\v (Bndr _ vis) -> Bndr v (NamedTCB vis)) types signature
        name = idName owner
        copiedPair known side other_kind occ other = do
          args <- forM domains (freshSysTyVar "arg")
          let binders = parameters ++ mkAnonTyConBinders args; vars = types ++ args; lhs = mkTyVarTys vars
              selected = maybe (panic "checkedPairBuilder") mkTyVarTy (lookup known (zip terms args))
          (other_ty, fields) <- case boxedCharResult other_kind other <|> floatingField other_kind other of
            Just literal | dependent_types -> pure (literal, [])
            _ -> do
              field_nm <- newImplicitBinder name occ
              let field = mkFamilyTyCon field_nm (mkTyConKindWithMatchability unmatchableDataConTy binders other_kind)
                            binders 0 other_kind Nothing (ClosedTypeFamilyTyCon (CTF Nothing)) Nothing NotInjective
              pure (mkTyConApp field lhs, [field])
          let pair_fs = pickLR side ([selected, other_ty], [other_ty, selected])
              pair = mkTyConApp (promotedTupleDataCon Boxed 2) ([left, right] ++ pair_fs)
          table <- makeSourceFamily name binders result
                     [\_ -> mkCoAxBranch vars [] [] lhs pair (map (const Nominal) vars) (nameSrcSpan name)]
          pure (Just (owner, table), fields)
    pure $ case (input x, input y) of
      (Just v, Nothing) | not (complete_poly y) -> copiedPair v CLeft right mkSourceSndOcc y
      (Nothing, Just v) | not (complete_poly x) -> copiedPair v CRight left mkSourceFstOcc x
      _ -> pure (Nothing, [])

sourcePairBuilderField :: TyCon -> Maybe (LeftOrRight, Int)
sourcePairBuilderField table = do
    owner <- sourceTableTermOcc (nameOccName (tyConName table))
    axiom <- closedFamilyTyConCoAxiom_maybe table
    [branch] <- pure (fromBranches (coAxiomBranches axiom))
    let lhs = coAxBranchLHS branch
        inputs = drop (helperInvisibleArity table) lhs
        opaque occ ty = case splitTyConApp_maybe ty of
          Just (tc, args) -> nameModule_maybe (tyConName tc) == nameModule_maybe (tyConName table) &&
                             nameOccName (tyConName tc) == occ owner && eqTypes args lhs &&
                             case famTyConFlav_maybe tc of { Just (ClosedTypeFamilyTyCon (CTF Nothing)) -> True; _ -> False }
          _ -> False
    (pair, [_, _, left, right]) <- splitTyConApp_maybe (coAxBranchRHS branch)
    guard (pair == promotedTupleDataCon Boxed 2 && coAxiomRole axiom == Nominal &&
           eqTypes lhs (mkTyVarTys (coAxBranchTyVars branch)) && null (coAxBranchCoVars branch))
    (side, copied) <- if opaque mkSourceSndOcc right then Just (CLeft, left)
                      else if opaque mkSourceFstOcc left then Just (CRight, right) else Nothing
    (side,) <$> findIndex (eqType copied) inputs

sourceCharacterTables :: NameEnv (Id, Core.CoreExpr) -> TcM [(Id, TyCon)]
sourceCharacterTables definitions = do
    env <- getGblEnv
    let candidates = sortBy (\(l, _) (r, _) -> stableNameCmp (idName l) (idName r)) (nonDetNameEnvElts definitions)
    direct <- fmap catMaybes $ forM candidates $ \(owner, rhs) -> case charCaseResultType (varType owner) of
      Just result
        | Just old <- sourceTableOccurrence env owner >>= sourceTableId_maybe -> pure (Just (owner, old))
        | Core.Var target <- rhs -> forwardSourceCharacter env result owner target
        | otherwise -> publishCertifiedCharacter owner rhs
      Nothing -> pure Nothing
    publishCharacterAliases env candidates direct

publishCharacterAliases :: TcGblEnv -> [(Id, Core.CoreExpr)] -> [(Id, TyCon)] -> TcM [(Id, TyCon)]
publishCharacterAliases env candidates direct = do
    let root_tables = mkNameEnv $
          [ (idName v, t)
          | v <- typeEnvIds (tcg_type_env env)
          , Just t <- [sourceTableId_maybe v] ] ++
          [(idName o, t) | (o, t) <- direct]
        aliases = [ DigraphNode (o, target, res) (idName o) [idName target]
                  | (o, Core.Var target) <- candidates, not (idName o `elemNameEnv` root_tables)
                  , nameModule_maybe (idName target) == Just (tcg_semantic_mod env)
                  , Just res <- [charCaseResultType (varType o)] ]
        step (tables, pub) (AcyclicSCC (o, target, res))
          | Just t <- lookupNameEnv tables (idName target), compatibleForwarding o target res t = do
              e@(_, alias) <- publishSourceCharacter o res [] (\arg_ty -> mkTyConApp t [arg_ty])
              pure (extendNameEnv tables (idName o) alias, e : pub)
        step checked _ = pure checked
    (_, forwarded) <- foldM step (root_tables, []) (stronglyConnCompFromEdgedVerticesUniq aliases)
    pure (direct ++ reverse forwarded)

publishCertifiedCharacter :: Id -> Core.CoreExpr -> TcM (Maybe (Id, TyCon))
publishCertifiedCharacter owner rhs
  | Right c <- certify owner rhs, certOwner c == idName owner = do
      env <- getGblEnv
      entry@(_, table) <- publishSourceCharacter owner (certResultType c) (certRows c) (certDefault c)
      pure (entry <$ guard (publicTableTypes env table))
  | otherwise = pure Nothing

compatibleForwarding :: Id -> Id -> Type -> TyCon -> Bool
compatibleForwarding owner target result table =
    varType target `eqType` varType owner && tyConResKind table `eqType` result &&
    case tyConTyVars table of { [arg] -> tyVarKind arg `eqType` charTy; _ -> False }

forwardSourceCharacter :: TcGblEnv -> Type -> Id -> Id -> TcM (Maybe (Id, TyCon))
forwardSourceCharacter env result owner target
  | Just target_mod <- nameModule_maybe (idName target), target_mod /= tcg_semantic_mod env, not (isHoleModule target_mod)
  , (installed, Nothing) <- getModuleInstantiation target_mod
  , Just IsBoot /= (gwib_isBoot <$> lookupInstalledModuleEnv (imp_boot_mods (tcg_imports env)) installed)
  , Just table <- sourceTableId_maybe target, compatibleForwarding owner target result table = do
      deps <- sourceTableDependencies table
      case deps of
        Just callees -> do
          let uses = [(v, Nothing) | v <- target : callees]
          changed <- changedSourceUse uses
          if isJust changed then pure Nothing else do
            forwarded <- publishSourceCharacter owner result [] (\arg_ty -> mkTyConApp table [arg_ty])
            Just forwarded <$ publishSourceUses uses
        Nothing -> pure Nothing
  | otherwise = pure Nothing

publishSourceCharacter :: Id -> Type -> [(Char, Type)] -> (Type -> Type) -> TcM (Id, TyCon)
publishSourceCharacter owner result rows fallback = do
    let loc = nameSrcSpan (idName owner)
        literal (inp, val) _ = mkCoAxBranch [] [] [] [mkCharLitTy inp] val [] loc
    var <- freshSysTyVar "c" charTy; arg <- freshSysTyVar "x" charTy
    let ty = mkTyVarTy var
    (owner,) <$> makeSourceFamily (idName owner) [mkAnonTyConBinder arg] result
                   (map literal rows ++ [\_ -> mkCoAxBranch [var] [] [] [ty] (fallback ty) [Nominal] loc])

sourceRetainedWitnessTables :: NameEnv (Id, Core.CoreExpr) -> TcM [(Id, TyCon)]
sourceRetainedWitnessTables definitions = do
    env <- getGblEnv; rdr_env <- getGlobalRdrEnv
    let available n | nameModule_maybe n == Just (tcg_semantic_mod env) = maybe False isLocalGRE (lookupGRE_Name rdr_env n)
                    | otherwise = ordinaryImport rdr_env n
        public = visibleCaseType available
    fmap catMaybes $ forM (sortBy (\(l, _) (r, _) -> stableNameCmp (idName l) (idName r)) (nonDetNameEnvElts definitions)) $
      \(owner, rhs) -> case directRetainedWitnessType (varType owner) >>= \(cons, _) ->
                            compileCoreEquations ((defaultCoreSpec public) { ccs_witness_root = Just cons }) owner rhs of
        Just cct -> Just . (owner,) <$> publishCompiledTable owner cct
        Nothing  -> fmap (owner,) <$> publishSpecializedWitness public owner rhs

{- Note [Specialized retained witness projections]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A direct projection from @Sigma Bool P@ can return the first field of
@Pair@ without demanding the second field. Its exact source-table kind
must have domain @Sigma Bool P@. An equation that matches @Pair@ at that
domain would put the type family @P@ on the left-hand side.

Check the specialized Core body before publishing either equation. Give
the exact owner a variable-only row. It calls a private companion whose
constructor row quantifies the datatype parameters. Both equations are
nominal and have family-free left-hand sides. The implementation uses
only the direct, complete, lazy constructor case and the identity of its
first retained field. It does not depend on any other term or selector.

The companion has no runtime binding. Install it with the checked owner.
An importer uses the companion from the defining module's interface.
It does not synthesize one from an unfolding. Verify its shape and exact
owner on use. Withhold or withdraw its equations with the owner's
equations. Never use the fallback for an unowned source family for this
companion.
-}

-- | Publish the source table for an exact, specialized first-field case.
-- See Note [Specialized retained witness projections].
publishSpecializedWitness :: (TyCon -> Bool) -> Id -> Core.CoreExpr -> TcM (Maybe TyCon)
publishSpecializedWitness public owner original
  | Just (con, args, domain, result) <- specializedRetainedWitnessType (varType owner)
  , public (dataConTyCon con)
  , let clean = stripTicksE isSourceBreakpoint original
  , ([arg], Core.Case (Core.Var scrutinee) _ rhs_type [Core.Alt (Core.DataAlt actual) fields (Core.Var selected)])
      <- Core.collectBinders clean
  , first : _ <- fields
  , actual == con, arg == scrutinee, selected == first, isId arg
  , all isNativeOpaqueValueId fields, lengthIs fields (dataConRepArity con)
  , varType arg `eqType` domain, varType first `eqType` result, rhs_type `eqType` result
  , exprType clean `eqType` varType owner
  , Core.nativeIndexArgKinds con args (map TermVarTy fields) = do
      (_, params) <- freshenTyVarBndrs (dataConUnivTyVars con)
      let generic = mkTyVarTys params
          generic_domain = mkTyConApp (dataConTyCon con) generic
          telescope = typeKind (mkPromotedDataConApp con generic)
      mb_fields <- genericFields telescope fields
      case mb_fields of
        Just field_vars@(witness : _) -> do
          let ty_fields = mkTyVarTys field_vars
              lhs = mkPromotedDataConApp con (generic ++ ty_fields)
              result_kind = varType witness
              instantiate = substTyWith params args
          if not (isTyFamFree lhs && Core.nativeIndexArgKinds con generic ty_fields &&
                  typeKind lhs `eqType` generic_domain && instantiate generic_domain `eqType` domain &&
                  instantiate result_kind `eqType` result)
            then pure Nothing
            else do
              generic_arg <- freshSysTyVar "arg" generic_domain
              operand <- freshSysTyVar "arg" domain
              let term = idName owner
                  branch vars pats rhs _ =
                    mkCoAxBranch vars [] [] pats rhs (map (const Nominal) vars) (nameSrcSpan term)
              companion <- makeSourceFamilyWithOcc witnessCompanionOcc term
                             (mkNamedTyConBinders Specified params ++ [mkAnonTyConBinder generic_arg]) result_kind
                             [branch (params ++ field_vars) (generic ++ [lhs]) (mkTyVarTy witness)]
              let input = mkTyVarTy operand
              Just <$> makeSourceFamily term [mkAnonTyConBinder operand] result
                         [branch [operand] [input] (mkTyConApp companion (args ++ [input]))]
        _ -> pure Nothing
  | otherwise = pure Nothing
  where
    genericFields _ [] = pure (Just [])
    genericFields kind (_ : rest)
      | Just (_, binder, _) <- splitPiTy_maybe kind = do
          field <- freshSysTyVar "field" (piTyBinderType binder)
          fmap (field :) <$> genericFields (piResultTy kind (mkTyVarTy field)) rest
      | otherwise = pure Nothing

publishRetainedRecordWitness :: [DataCon] -> FieldLabelString -> Id -> TcM TyCon
publishRetainedRecordWitness cons witness_lbl owner
  | Just (expected, ConstructorCaseType tele _ args domains _ result) <- retainedWitnessType (varType owner)
  , cons == expected = do
      rows <- forM cons $ \con -> do
        let fls = dataConFieldLabels con
            orig_tys = dataConOrigArgTys con
            rep_bndrs = case dataConRepArgBinders con of
              [] -> replicate (length orig_tys) Nothing
              bs -> bs
            instantiate = substTyWith (dataConUnivTyVars con) args
            mk_fields _ [] = pure []
            mk_fields pairs ((mb_b, st) : rest) = do
              let inst_fty = instRetainedFieldType pairs (instantiate (scaledThing st))
              v <- case mb_b of
                     Just w  -> pure (setIdType w inst_fty)
                     Nothing -> mkSysLocalM (fsLit "field") ManyTy inst_fty
              let pairs' = case mb_b of
                             Just w  -> (w, TermVarTy v) : pairs
                             Nothing -> pairs
              (v :) <$> mk_fields pairs' rest
        case elemIndex witness_lbl (map flLabel fls) of
          Just idx | fls `equalLength` orig_tys -> do
            fields <- mk_fields [] (zip rep_bndrs orig_tys)
            pure (CompiledCoreRow [PatCon con args (map PatVar fields)] (RhsVar (fields !! idx)))
          _ -> pprPanic "publishRetainedRecordWitness: invalid constructor" (ppr (con, witness_lbl))
      publishCompiledTable owner (CompiledCoreTable tele domains result rows False)
  | otherwise = pprPanic "publishRetainedRecordWitness: invalid selector" (ppr owner)

-- | Publish a source equation family for a total single-constructor record field selector
-- when @-fwrite-source-equations@ is active.
publishPlainRecordFieldSelector :: DataCon -> Int -> Id -> TcM (Maybe TyCon)
publishPlainRecordFieldSelector con idx owner = do
  write_eqs <- goptM Opt_WriteSourceEquations
  if not write_eqs then pure Nothing else
    case plain_selector_spec of
      Nothing -> pure Nothing
      Just (binders, args, domain, result, field_tys) -> do
        fields <- mapM (mkSysLocalM (fsLit "field") ManyTy) field_tys
        let target = fields !! idx
            row    = CompiledCoreRow [PatCon con args (map PatVar fields)] (RhsVar target)
        fmap fst <$> publishCompiledWithGuard owner (CompiledCoreTable binders [domain] result [row] False)
  where
    plain_selector_spec = do
      let tc = dataConTyCon con
          (telescope, body) = splitForAllForAllTyBinders (fst (recordSelectorTypeAtMany owner))
      guard (isVanillaAlgTyCon tc && isLiftedDataOrNewTyCon tc && [con] == tyConDataCons tc
             && isVanillaDataCon con && null (dataConRepArgBinders con))
      binders <- traverse ordinaryCaseBinder telescope
      (domain, result) <- caseArrow body
      (tc', args) <- caseDatatype domain
      guard (tc' == tc && all (tcIsLiftedTypeKind . varType) (binderVars binders)
             && eqTypes args (mkTyVarTys (binderVars binders)))
      let instantiate = substTyWith (dataConUnivTyVars con) args
          field_tys   = map (instantiate . scaledThing) (dataConOrigArgTys con)
      guard (idx >= 0 && idx < length field_tys
             && all (\t -> tcIsLiftedTypeKind (typeKind t) && isTauTy t) field_tys
             && result `eqType` (field_tys !! idx))
      pure (binders, args, domain, result, field_tys)

-- | Find the multiplicity to instantiate in an ordinary selector observation.
ordinaryRecordSelectorMultiplicity :: Id -> Maybe TyVar
ordinaryRecordSelectorMultiplicity owner = snd (recordSelectorTypeAtMany owner)

-- | Certify the nominal projection in an imported selector's own Core.
-- The caller excludes rule owners and supplies the body before alias resolution.
-- See Note [Certifying imported record selectors].
certifyImportedRecordSelector :: Id -> Core.CoreExpr -> TcM (Maybe (Id, TyCon))
certifyImportedRecordSelector owner rhs
  | details@RecSelId { sel_sourceTable = Nothing } <- idDetails owner
  , Just (tc, slots) <- ordinaryRecordSelectorFields owner
  , not (isNewTyCon tc || isOpaquePragma (idInlinePragma owner))
  , all (isVanillaDataCon . fst) slots
  , let (case_ty, mb_mult) = recordSelectorTypeAtMany owner
  , Just sig@(ConstructorCaseType binders root _ [_] 0 _) <- constructorCaseType case_ty
  , root == tc, isNothing (monomorphicEnumCaseArity case_ty)
  , Just case_rhs <- case mb_mult of { Nothing -> Just rhs; Just _ -> at_many binders }
  , Just cct <- compileOrdinaryCase (const True) (const Nothing) sig (setIdType owner case_ty) case_rhs
  , Just used <- traverse (projection_slot slots) (cct_rows cct)
  , lengthIs used (length slots), mkUniqSet used == mkUniqSet (map fst slots)
  , not (cct_used_build cct)
  = publishCompiledWithGuard owner cct >>= \case
      Just (t, [])
        | let updated = setIdDetails owner (details { sel_sourceTable = Just t })
        , sourceTableId_maybe updated == Just t -> pure (Just (updated, t))
      _ -> pure Nothing
  | otherwise = pure Nothing
  where
    at_many binders = do
      guard (exprType rhs `eqType` varType owner)
      let (tvs, inner) = Core.collectTyBinders (stripTicksE isSourceBreakpoint rhs)
      (params, mult) <- unsnoc tvs
      guard (params `equalLength` binders && tyVarKind mult `eqType` multiplicityTy)
      let subst = CoreSubst.mkOpenSubst (mkInScopeSet (exprsFreeVars [inner])) [(mult, Core.Type manyDataConTy)]
      pure (Core.mkLams params (CoreSubst.substExpr subst inner))

    projection_slot slots (CompiledCoreRow [PatCon con _ fields] (RhsVar result)) = do
      idx <- lookup con slots
      PatVar field : _ <- pure (drop idx fields)
      con <$ guard (lengthIs fields (dataConSourceArity con) && all isPatVar fields && result == field)
    projection_slot _ _ = Nothing

{- Note [Certifying imported record selectors]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A selector keeps its original RecSelId when the importer attaches a table.
The renamer needs the field label and parent. The desugarer needs the
selector and constructor information. Replacing the details with a generic
SourceTableId can break both users in the same client that checks a table.

Use the ordinary nominal case checker on the raw body and check the labeled
field of each constructor. The table cannot depend on an alias or on the
executable or final-Core path, whose provenance RecSelId does not represent.

An ordinary selector can have an inferred multiplicity after the datatype
parameters. The nominal table describes the unrestricted use. Check the full
type of the imported body before substituting Many for its actual Core type
lambda. That lambda can have a different unique from the binder in the Id's
type. Keep the actual Id polymorphic.

When a caller uses the selector as a helper, compare the unrestricted
selector type with the kind of its table. For example, the Core call
pick @a @Many r uses the equation T:pick @a r. Only omit the extra argument
for an ordinary selector applied at Many to one value. Check the original
Id for rules as usual.

The open and closed observers can instantiate the same inferred parameter
at Many. Both paths still use the real Id and the existing observation and
visibility checks. They do not create source equations.
-}

checkLocalRetainedWitnessExports :: TcGblEnv -> [Id] -> TcM ()
checkLocalRetainedWitnessExports env owners = do
    let exported = availsToNameSet (tcg_exports env)
        exported_tycons = tyConsOfTypes (exportedLargeElimInterfaceTypes exported (tcg_type_env env))
        method_targets = mkNameSet
          [target | v <- owners, (_, target) <- sourceMethodAliases v, isDerivedOccName (nameOccName target)]
        emit span_nm owner mb_dep detail = setSrcSpan (nameSrcSpan span_nm) $
          addErr (TcRnOpenTypeEval owner mb_dep ("The dependent type needs this equation. " ++ detail ++ " to make it available."))
    -- See Note [Export lists and published tables].
    forM_ owners $ \owner -> case sourceTableId_maybe owner of
      Just table
        | SourceTableId _ _ NominalSourceTable <- idDetails owner, isLargeElimTable table
        , let name = idName owner; exposed = table `elementOfUniqSet` exported_tycons
        , not (name `elemNameSet` method_targets)
        , name `elemNameSet` exported || exposed ->
            -- See Note [Export lists and published tables].
            case unexportedLargeElimCallees env exported table of
              callee : _ -> emit name name Nothing ("Export " ++ occNameString (nameOccName callee))
              [] | exposed, not (name `elemNameSet` exported) -> emit name name Nothing ("Export " ++ occNameString (nameOccName name))
              [] -> pure ()
      _ -> pure ()

sourceTableWithCallees :: TyCon -> [TyCon]
sourceTableWithCallees root = go emptyUniqSet [root]
  where
    go _ [] = []
    go seen (t : ts)
      | t `elementOfUniqSet` seen = go seen ts
      | otherwise =
          let seen'   = addOneToUniqSet seen t
              callees = fromMaybe [] (sourceTableCallees t)
          in t : go seen' (callees ++ ts)

tablePromotedParents :: Bool -> [TyCon] -> [TyCon]
tablePromotedParents include_lhs tables =
    nonDetEltsUniqSet $ mkUniqSet [dataConTyCon dc | tc <- nonDetEltsUniqSet (tyConsOfTypes branch_tys), Just dc <- [isPromotedDataCon_maybe tc]]
  where
    branch_tys = [ty | t <- tables, ax <- maybeToList (closedFamilyTyConCoAxiom_maybe t)
                     , br <- fromBranches (coAxiomBranches ax)
                     , ty <- coAxBranchRHS br : if include_lhs then coAxBranchLHS br else []]

-- | True when a residual kind is `Type` or a pure arrow kind ending in `Type`
-- (such as `Type -> Type` for higher-kinded large eliminations).
isLargeElimResultKind :: Type -> Bool
isLargeElimResultKind ty
  | tcIsLiftedTypeKind ty = True
  | Just (FTF_T_T, _, mult, dom, res) <- splitFunTy_maybe ty
  = isManyTy mult && isLargeElimResultKind dom && isLargeElimResultKind res
  | otherwise = False

-- | Convert residual term-level `%U` arrows in a large-elimination result kind
-- to standard kind-level `%M` (`matchableDataConTy`) arrows.
toKindMatchableArrows :: Type -> Type
toKindMatchableArrows ty
  | Just (FTF_T_T, _, mult, dom, res) <- splitFunTy_maybe ty
  = FunTy FTF_T_T matchableDataConTy mult (toKindMatchableArrows dom) (toKindMatchableArrows res)
  | otherwise = ty

-- | Compare a term owner's `varType` against a certified `SourceTable` `tyConKind`,
-- accounting for residual matchable kind arrows on higher-kinded large eliminations.
-- | Split a visible foreach binder over a lifted datatype. Return the binder
-- as a type variable, and the body with that type variable in place of the
-- runtime index of the binder.
-- See Note [Visible foreach owners of indexed tables] in GHC.Tc.Gen.SourceClosure.
splitRequiredForeach :: Type -> Maybe (TyVar, Type)
splitRequiredForeach ty = do
    DepFunTy DepFunVisible b body <- pure (coreFullView ty)
    tc <- tyConAppTyCon_maybe (varType b)
    guard (isManyTy (idMult b) && isAlgTyCon tc && isLiftedTypeKind (typeKind (varType b)))
    let tv = mkTyVar (idName b) (varType b)
        body' = replaceTermVarInType b (mkTyVarTy tv) body
    guard (tv `elem` tyCoVarsOfTypeList body')
    pure (tv, body')

-- | The kind of the source table of a term with the given type. Each visible
-- foreach binder becomes a required binder.
-- See Note [Visible foreach owners of indexed tables] in GHC.Tc.Gen.SourceClosure.
sourceTableKind :: Type -> Kind
sourceTableKind ty
  | Just (tv, body) <- splitRequiredForeach ty = mkForAllTy unmatchableDataConTy (Bndr tv Required) (sourceTableKind body)
  | otherwise = case coreFullView ty of
      ForAllTy ma bndr body    -> ForAllTy ma bndr (sourceTableKind body)
      FunTy af ma mult arg res -> FunTy (funTyShape af) ma mult arg (sourceTableKind res)
      _                        -> ty

matchesSourceFamilyKind :: Type -> TyCon -> Bool
matchesSourceFamilyKind term_ty fam
  | sourceTableKind term_ty `eqType` tyConKind fam = True
  | isLargeElimTable fam =
      let (tele, tau) = splitForAllForAllTyBinders term_ty
          vis_arity = length [() | Bndr _ AnonTCB <- tyConBinders fam]
          peel 0 t = toKindMatchableArrows t
          peel n t
            | Just (af, ma, mult, dom, cod) <- splitFunTy_maybe t
            , isFUNArg af
            = FunTy FTF_T_T ma mult dom (peel (n - 1) cod)
            | otherwise = t
          norm_ty = foldr (\(ma, bndr) acc -> ForAllTy ma bndr acc) (peel vis_arity tau) tele
      in norm_ty `eqType` tyConKind fam
  | otherwise = False

isLargeElimTable :: TyCon -> Bool
isLargeElimTable table =
  hasSourceTableAxiom False (const True) table && isLargeElimResultKind (tyConResKind table)

{- Note [Export lists and published tables]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
An exported large elimination publishes its table, also when its domain
type exports only some constructors, or none, and also when an equation
names a type that the module does not export. Eisenberg's thesis (section
4.4.6, "Import and export lists") lets the export list of a function decide
whether its body is visible. In Agda, `private` changes only the scope of
a name. GHC Proposal #378 does not cover this case. So an importer reduces
`tf MkT` when the provider exports `T (MkT)` and hides `Hidden`. A hidden
constructor can then appear in a normal form or an error message.

Every published table follows the same rule: value tables, case tables,
retained-witness tables, and the checked closure tables of
GHC.Tc.Gen.SourceClosure. So recursive and non-recursive functions over
indexed types behave alike. An equation can use a local type whatever the
export list says, and an imported type whose name comes from a non-boot
import, also when the import does not bring all its constructors into
scope. publicCaseType and visibleCaseType check only the name of the type.

publicTableTypes checks only the published table itself and its local
callee tables. An imported callee table already passed publicTableTypes in
its defining module, so a caller module does not have to import datatypes
that appear only inside that imported callee table.

A callee table is different. The interface contains the table of an
exported function only, so a published equation must not call the table
of a function that the module does not export. unexportedLargeElimCallees
lists these callees.
-}

-- | The functions whose tables a large elimination calls, but which the
-- module does not export.
-- See Note [Export lists and published tables].
unexportedLargeElimCallees :: TcGblEnv -> NameSet -> TyCon -> [Name]
unexportedLargeElimCallees env exported table = sortBy stableNameCmp hidden_callees
  where
    tables = sourceTableWithCallees table
    is_local name = nameModule_maybe name == Just (tcg_semantic_mod env)
    all_rhs_tys = [coAxBranchRHS br | t <- tables, ax <- maybeToList (closedFamilyTyConCoAxiom_maybe t), br <- fromBranches (coAxiomBranches ax)]
    raw_rhs_tcs = [tc | tc <- nonDetEltsUniqSet (tyConsOfTypes all_rhs_tys), isNothing (isPromotedDataCon_maybe tc), tc `notElem` tables]
    callee_owners = [ mkVarOcc (occNameString o)
                    | c <- drop 1 tables ++ raw_rhs_tcs
                    , is_local (tyConName c), Just o <- [sourceTableTermOcc (nameOccName (tyConName c))] ]
    hidden_callees = [idName v | v <- typeEnvIds (tcg_type_env env), is_local (idName v)
                               , nameOccName (idName v) `elem` callee_owners, not (idName v `elemNameSet` exported)]

exportedLargeElimInterfaceTypes :: NameSet -> TypeEnv -> [Type]
exportedLargeElimInterfaceTypes exported = concatMap entity_types . typeEnvElts
  where
    entity_types (AnId v) | idName v `elemNameSet` exported = [varType v]
    entity_types (AConLike (RealDataCon dc)) | dataConName dc `elemNameSet` exported = [varType (dataConWrapId dc), varType (dataConWorkId dc)]
    entity_types (ATyCon tc) | tyConName tc `elemNameSet` exported = tyConKind tc : maybeToList (synTyConRhs_maybe tc)
    entity_types _ = []

sourceEquationDatatypes :: [TyCon] -> [TyCon]
sourceEquationDatatypes tables =
    [parent | tc <- nonDetEltsUniqSet (tyConsOfTypes (concatMap eq_tys tables))
            , let parent = maybe tc dataConTyCon (isPromotedDataCon_maybe tc), isAlgTyCon parent]
  where
    eq_tys tc = tyConKind tc : [ty | ax <- maybeToList (closedFamilyTyConCoAxiom_maybe tc), br <- fromBranches (coAxiomBranches ax)
                                   , ty <- coAxBranchRHS br : coAxBranchLHS br ++ map tyVarKind (coAxBranchTyVars br)
                                           ++ map varType (coAxBranchCoVars br)]

isMonomorphicRetainedWitness :: Id -> Bool
isMonomorphicRetainedWitness owner =
    isJust (directRetainedWitnessType ty) || isJust (specializedRetainedWitnessType ty)
  where
    ty = varType owner

-- | Whether a published table can mention a datatype: a local one, or an
-- imported one that passes the given test.
-- See Note [Export lists and published tables].
publicCaseType :: TcGblEnv -> (Name -> Bool) -> TyCon -> Bool
publicCaseType env imported = visibleCaseType (\n -> nameModule_maybe n == Just (tcg_semantic_mod env) || imported n)

-- | Whether a table can mention a datatype whose name passes the test.
-- The export list and the scope of its constructors do not matter.
-- See Note [Export lists and published tables].
visibleCaseType :: (Name -> Bool) -> TyCon -> Bool
visibleCaseType available tc = available (tyConName tc)

-- | Whether a name of another module is in scope through a non-boot GRE.
ordinaryImport :: GlobalRdrEnv -> Name -> Bool
ordinaryImport rdr_env name = maybe False nonBootGRE (lookupGRE_Name rdr_env name)

-- | Whether a GRE of another module comes from a checked definition. A GRE
-- without an import spec names a top-level definition of a module that GHCi
-- loaded with *M scope, or of an earlier prompt command.
-- See Note [Source tables under GHCi module scope] in GHC.Tc.Module.
nonBootGRE :: GlobalRdrElt -> Bool
nonBootGRE gre = isEmptyBag imps || any ((== NotBoot) . is_isboot . is_decl) imps
  where
    imps = gre_imp gre

rebuildSourceFamilyWith :: (TyCon -> TyCon) -> TyCon -> TyCon
rebuildSourceFamilyWith subst_tc table
  | Just (ClosedTypeFamilyTyCon (CTF Nothing)) <- famTyConFlav_maybe table = table
  | Just ax <- closedFamilyTyConCoAxiom_maybe table =
      buildSourceFamily (tyConName table) (coAxiomName ax) (tyConBinders table) (tyConResKind table)
        [ \fam -> mkCoAxBranch (coAxBranchTyVars br) [] (coAxBranchCoVars br)
                    (coAxBranchLHS br) (map_rhs fam (coAxBranchRHS br)) (coAxBranchRoles br) (coAxBranchSpan br)
        | br <- fromBranches (coAxiomBranches ax) ]
  | otherwise = pprPanic "rebuildSourceFamilyWith: expected closed family" (ppr table)
  where
    map_rhs fam =
      let subst t | tyConName t == tyConName table = fam | otherwise = subst_tc t
          (map_ty, _, _, _) = mapTyCo TyCoMapper
            { tcm_tyvar = pure . mkTyVarTy, tcm_termvar = pure . TermVarTy, tcm_termbinder = \v k -> k v
            , tcm_covar = pure . mkCoVarCo, tcm_hole = pprPanic "rebuildSourceFamilyWith: coercion hole" . ppr
            , tcm_tycobinder = \tv _ k -> k tv
            , tcm_tcapp_ty = \_ tc tys -> Identity (TyConApp (subst tc) tys)
            , tcm_tcapp_co = \_ role tc cos -> Identity (mkTyConAppCo role (subst tc) cos) }
      in runIdentity . map_ty

-- ---------------------------------------------------------------------------
-- Embedded-type large eliminations (`HsEmbTy`) and Core-backed stage drivers
-- ---------------------------------------------------------------------------

data EmbPat
  = EmbPatVar (Maybe Id)
  -- | The constructor, the universal arguments, the existential type
  -- variables, the given equalities and the sub-patterns.
  | EmbPatCon DataCon [Type] [TyVar] [CoVar] [EmbPat]
  -- | A catch-all variable that 'expandEmbRows' replaced by a constructor
  -- pattern. See Note [Catch-all rows of large eliminations].
  | EmbPatAs Id EmbPat

data EmbRhs
  = EmbTypeRhs Type
  | EmbAbsurdRhs Id
  | EmbCallRhs Id [Type] [EmbRhs]
  | EmbApplyRhs Id [EmbRhs]

-- | A row: the location, the evidence bindings of its patterns, the argument
-- patterns in source order, and the right-hand side.
data EmbClause = EmbClause SrcSpan [TcEvBinds] [EmbPat] EmbRhs
data EmbSpec = EmbSpec Id Int [TyVar] [TcEvBinds] [EmbClause] [Type] [Id]

-- | The existential type variables of a pattern, outer first.
embPatExs :: EmbPat -> [TyVar]
embPatExs EmbPatVar{} = []
embPatExs (EmbPatAs _ p) = embPatExs p
embPatExs (EmbPatCon _ _ exs _ subs) = exs ++ concatMap embPatExs subs

-- | The given equalities of a pattern, outer first.
embPatGivens :: EmbPat -> [CoVar]
embPatGivens EmbPatVar{} = []
embPatGivens (EmbPatAs _ p) = embPatGivens p
embPatGivens (EmbPatCon _ _ _ givens subs) = givens ++ concatMap embPatGivens subs

-- | The pattern below the as-patterns at its root.
stripEmbAs :: EmbPat -> EmbPat
stripEmbAs (EmbPatAs _ p) = stripEmbAs p
stripEmbAs p = p

-- | The type arguments of the promoted constructor and the source fields,
-- at the type arguments of the column and the types of the existentials.
-- A constructor with an equality specification takes its user type
-- variables. See Note [Large eliminations over indexed constructors].
embConFields :: DataCon -> [Type] -> [Type] -> Maybe ([Type], [(Maybe Id, Type)])
embConFields dc tc_args ex_tys
  | isVanillaDataCon dc && dataConUserTyVars dc == dataConUnivTyVars dc
  = (tc_args,) <$> dataConSourceTelescope dc tc_args
  | indexedEmbDataCon dc
  , (_, exs, _, _, _, _) <- dataConFullSig dc
  , equalLength exs ex_tys
  , let sigma = zipTvSubst (dataConUnivTyVars dc ++ exs) (tc_args ++ ex_tys)
        tele = fromMaybe [ (Nothing, scaledThing t) | t <- dataConOrigArgTys dc ]
                         (promotedRetainedConFields dc)
  = Just ( map (substTyVar sigma) (dataConUserTyVars dc)
         , [ (mb_b, substTy sigma t) | (mb_b, t) <- tele ] )
  | otherwise = Nothing

-- | 'dataConCannotMatch', which also decides a constructor with retained
-- fields. Each retained field becomes a type variable that the unifier can
-- bind. See Note [Large eliminations over indexed constructors].
embConCannotMatch :: [Type] -> DataCon -> Bool
embConCannotMatch tc_args dc
  | null (dataConRepArgBinders dc) = dataConCannotMatch tc_args dc
  | otherwise = let (_, eqs, _) = embConInstSig dc tc_args in any (uncurry typesAreApart) eqs

-- | 'dataConInstSig' with each retained field binder as a type variable:
-- the existentials, the equalities and the field types. 'dataConInstSig'
-- refuses a constructor with retained fields.
embConInstSig :: DataCon -> [Type] -> ([TyVar], [(Type, Type)], [Type])
embConInstSig dc tc_args
  | null (dataConRepArgBinders dc)
  , (exs, theta, fields) <- dataConInstSig dc tc_args
  = (exs, map getEqPredTys theta, fields)
  | otherwise
  = ( exs'
    , [ (inst l, inst r) | (l, r) <- map getEqPredTys (dataConTheta dc) ]
    , map (inst . scaledThing) (dataConOrigArgTys dc) )
  where
    (univs, exs, _, _, _, _) = dataConFullSig dc
    (subst, exs') = substVarBndrs (zipTvSubst univs tc_args) exs
    inst = substTy subst . retainedAsTyVars dc

-- | Replace each retained field binder of a constructor by a type variable
-- with the same name.
retainedAsTyVars :: DataCon -> Type -> Type
retainedAsTyVars dc = instRetainedFieldType
  [ (b, mkTyVarTy (mkTyVar (idName b) (varType b))) | Just b <- dataConRepArgBinders dc ]

-- | The Ids that a pattern binds under retained fields, outer first. A given
-- of the pattern can mention them.
-- See Note [Large eliminations over indexed constructors].
embPatRetained :: EmbPat -> [Id]
embPatRetained EmbPatVar{} = []
embPatRetained (EmbPatAs _ p) = embPatRetained p
embPatRetained (EmbPatCon dc _ _ _ subs) =
  concat [ if isJust mb_b then ids sub else embPatRetained sub
         | (mb_b, sub) <- zip (dataConRepArgBinders dc ++ repeat Nothing) subs ]
  where
    ids (EmbPatVar mb_v) = maybeToList mb_v
    ids (EmbPatAs v p) = v : ids p
    ids (EmbPatCon _ _ _ _ ps) = concatMap ids ps

-- | The most rows that 'expandEmbRows' makes. The expansion of nested
-- patterns can make exponentially many rows. Above this limit the table
-- declines. See Note [Catch-all rows of large eliminations].
maxEmbRows :: Int
maxEmbRows = 256

-- | Instantiate the fields with just the datatype arguments. Constructors
-- with existential variables need more arguments and cannot use this check.
strictTableConFieldTypes :: DataCon -> [Type] -> Maybe [Type]
strictTableConFieldTypes dc args = do
  guard (null (dataConExTyCoVars dc) && equalLength (dataConUnivTyVars dc) args)
  map scaledThing <$> dataConInstOrigArgTys_maybe dc args

-- | Check that strict fields and newtype fields form an acyclic graph.
-- See Note [Strict fields in source tables].
strictFieldsAcyclic :: FamInstEnvs -> Type -> Bool
strictFieldsAcyclic envs ty = isJust (strictWalk emptyNameSet [] ty)
  where
    -- Nothing when a demanded field cannot be inspected or the walk finds
    -- a type constructor twice on one path.
    -- Otherwise the explored types, each with the type constructors on the
    -- paths from it, and the type constructors on the paths from this type.
    -- A path through an explored type has a repeat when the type
    -- constructors on the paths from that type include one in 'seen'.
    strictWalk :: NameSet -> [(Type, NameSet)] -> Type -> Maybe ([(Type, NameSet)], NameSet)
    strictWalk seen explored ty
      | Just (_, below) <- find (eqType ty . fst) explored =
          (explored, below) <$ guard (not (below `intersectsNameSet` seen))
      | otherwise = case dataFamInstApp envs ty <|> splitTyConApp_maybe ty of
          Just (tc, args)
            | tyConName tc `elemNameSet` seen -> Nothing
            | otherwise -> do
                let seen' = extendNameSet seen (tyConName tc)
                    field (done, below) f = do
                      (done', below_f) <- strictWalk seen' done f
                      pure (done', below `unionNameSet` below_f)
                    constructor acc dc = demandedFields args dc >>= foldM field acc
                (explored', below) <- foldM constructor (explored, unitNameSet (tyConName tc))
                                     (tyConDataCons tc)
                pure ((ty, below) : explored', below)
          Nothing -> Just (explored, emptyNameSet)

    demandedFields args dc
      | isNewTyCon (dataConTyCon dc) = strictTableConFieldTypes dc args
      | not (any isBanged bangs) = pure []
      | otherwise = do
          fields <- strictTableConFieldTypes dc args
          guard (equalLength bangs fields)
          pure [f | (bang, f) <- zip bangs fields, isBanged bang]
      where
        bangs = dataConImplBangs dc

-- | Expand catch-all positions. The domains use the type variables of the
-- function. Visit the rows in order. For each earlier
-- row, 'expansionPath' finds the position where the term match of the
-- earlier row looks at a variable of this row. If the family could fire
-- this row there, replace this row by one row for each constructor that
-- can match the column type at that position. Then visit the new rows
-- again. Nothing means that the table declines.
-- See Note [Catch-all rows of large eliminations].
expandEmbRows :: FamInstEnvs -> [Type] -> [EmbClause] -> TcM (Maybe [EmbClause])
expandEmbRows envs doms = go []
  where
    go done [] = pure (Just (reverse done))
    go done (clause@(EmbClause loc evs pats rhs) : rest)
      -- See Note [Strict fields in source tables].
      | Just mb_path <- asum [forcedVarPath False [i] pat | (i, pat) <- zip [0 ..] pats]
      = case mb_path >>= splitColumn pats of
          Just (col_ty, rebuild) | strictExpandable col_ty -> expand col_ty rebuild
          _ -> pure Nothing
      | otherwise =
      case [ path | EmbClause _ _ earlier e_rhs <- reverse done
                  , Just path <- [expansionPath earlier e_rhs pats rhs] ] of
        [] -> go (clause : done) rest
        -- The row must get a constructor at the path. If it cannot, the
        -- table declines.
        path : _ -> case splitColumn pats path of
          Just (col_ty, rebuild) -> expand col_ty rebuild
          Nothing -> pure Nothing
      where
        expand col_ty rebuild = do
          mb_pats <- conPatterns col_ty
          case mb_pats of
            Just con_pats
              | length done + length con_pats + length rest <= maxEmbRows
              -> go done ([EmbClause loc evs (rebuild pat) rhs | pat <- con_pats] ++ rest)
            _ -> pure Nothing

    splitColumn pats (i : path)
      | ty : _ <- drop i doms
      , (before, pat : after) <- splitAt i pats
      = fmap (\rebuild new -> before ++ rebuild new : after) <$> expandAt ty path pat
    splitColumn _ _ = Nothing

    -- The first position, from left to right, of a variable that the term
    -- match forces: a variable under a strict field, or under a newtype
    -- constructor at a forced position. Just Nothing when the fields of a
    -- constructor with a strict field do not line up with its bangs.
    forcedVarPath :: Bool -> [Int] -> EmbPat -> Maybe (Maybe [Int])
    forcedVarPath forced path (EmbPatAs _ q) = forcedVarPath forced path q
    forcedVarPath _ _ (EmbPatVar _) = Nothing
    forcedVarPath forced path (EmbPatCon dc _ _ _ subs)
      | any isBanged bangs, not (equalLength bangs subs) = Just Nothing
      | otherwise =
          asum [ case stripEmbAs sub of
                   EmbPatVar _ | strict -> Just (Just (reverse (i : path)))
                   _ -> forcedVarPath strict (i : path) sub
               | (i, strict, sub) <- zip3 [0 ..] stricts subs ]
      where
        bangs = dataConImplBangs dc
        -- A newtype has no box. Forcing it forces its field.
        stricts | isNewTyCon (dataConTyCon dc) = map (const forced) subs
                | otherwise                    = map isBanged bangs

    -- A strict field can be expanded when its type is a datatype whose
    -- constructors have only lifted fields, and that does not reach itself
    -- through strict fields or newtype fields. So a type variable, a function
    -- type, Type, Int and data SN = SZ | SS !SN make the table decline.
    strictExpandable ty = strictFieldsAcyclic envs ty && case caseDatatypeFam envs ty of
      Just (tc, args) ->
        and [ maybe False (all (tcIsLiftedTypeKind . typeKind))
                    (strictTableConFieldTypes dc args)
            | dc <- tyConDataCons tc, not (embConCannotMatch args dc) ]
      Nothing -> False

    -- The first index selects an argument, and the rest select its fields.
    -- Walk each argument and its fields from left to right, in the order of
    -- the term match.
    -- If p has a different constructor first, the term match of q fails
    -- there for every call that p matches, and p needs no expansion. If p
    -- has a variable first, at position pos, the term match of q looks at
    -- that variable. Expand p at pos if the family could fire p for a call
    -- with a variable at pos: q has a fixed index at an open position, two
    -- open positions of q are not on one path from the root (the family can
    -- find the call apart from q at the second one), the right-hand sides
    -- can be equal (the family then lets p fire past q), or at pos or below
    -- it q has a constructor whose column type has a constructor with a
    -- strict field (the term match of q evaluates that value and so its
    -- strict fields, see Note [Strict fields in source tables]).
    expansionPath :: [EmbPat] -> EmbRhs -> [EmbPat] -> EmbRhs -> Maybe [Int]
    expansionPath qs q_rhs ps p_rhs =
      case [ pos | pos@(_, _, status) <- positions, status /= PosSame ] of
        open@((path, _, PosVar) : _)
          | or [ indexed | (_, indexed, _) <- open ]
            || not (onePath [ pth | (pth, _, _) <- open ])
            || not (rhsApart q_rhs p_rhs)
            || or [ maybe True hasStrictConstructor (typeAt ty fields q)
                  | (i, ty, q) <- zip3 [0 ..] doms qs
                  , (pth@(_ : fields), _, _) <- conPositions [i] q Nothing
                  , path `isPrefixOf` pth ]
          -> Just path
        _ -> Nothing
      where
        positions = concat [conPositions [i] q (Just p) | (i, q, p) <- zip3 [0 ..] qs ps]

    -- True also for a type that is not a known datatype, so that an unknown
    -- type makes the row expand, or the table decline.
    hasStrictConstructor ty = case caseDatatypeFam envs ty of
      Just (tc, args) -> or [ any isBanged (dataConImplBangs dc)
                            | dc <- tyConDataCons tc, not (embConCannotMatch args dc) ]
      Nothing -> True

    onePath paths = and (zipWith isPrefixOf paths (drop 1 paths))

    -- The family compares the right-hand sides after it unifies the left-hand
    -- sides. That unifier maps pattern variables to constructor patterns. So
    -- a call (a family or a variable at the head) never becomes equal to a
    -- type with a generative type constructor at the head.
    rhsApart (EmbTypeRhs a) (EmbTypeRhs b) = typesAreApart a b
    rhsApart (EmbTypeRhs a) r | isCallRhs r = generativeHead a
    rhsApart r (EmbTypeRhs b) | isCallRhs r = generativeHead b
    rhsApart _ _ = False

    isCallRhs EmbCallRhs{}  = True
    isCallRhs EmbApplyRhs{} = True
    isCallRhs _             = False

    generativeHead t = maybe False (`isGenerativeTyCon` Nominal) (tyConAppTyCon_maybe t)

    -- The constructor positions of q in the order of the term match, each
    -- with whether the constructor has an equality specification and what
    -- p has there. Nothing for p means a variable above this position.
    conPositions :: [Int] -> EmbPat -> Maybe EmbPat -> [([Int], Bool, PosStatus)]
    conPositions path (EmbPatAs _ q) mp = conPositions path q mp
    conPositions _ (EmbPatVar _) _ = []
    conPositions path (EmbPatCon dq _ _ _ qsubs) mp =
      let (status, psubs) = case stripEmbAs <$> mp of
            Just (EmbPatCon dp _ _ _ ps)
              | dp == dq  -> (PosSame, map Just ps)
              | otherwise -> (PosClash, [])
            _ -> (PosVar, repeat Nothing)
          (_, _, specs, _, _, _) = dataConFullSig dq
      in (reverse path, not (null specs), status)
           : concat [ conPositions (i : path) qs ps | (i, qs, ps) <- zip3 [0 ..] qsubs psubs ]

    -- The column type at a position of a pattern.
    typeAt :: Type -> [Int] -> EmbPat -> Maybe Type
    typeAt ty [] _ = Just ty
    typeAt ty path (EmbPatAs _ p') = typeAt ty path p'
    typeAt ty (i : is) (EmbPatCon dp _ exs _ psubs)
      | Just (_, tc_args) <- dataFamInstApp envs ty <|> splitTyConApp_maybe ty
      , Just (_, fields) <- embConFields dp tc_args (mkTyVarTys exs)
      , (_, field_ty) : _ <- drop i fields
      , p_i : _ <- drop i psubs
      = typeAt field_ty is p_i
    typeAt _ _ _ = Nothing

    -- The column type at the position, and a function that puts a pattern
    -- there. The pattern has a variable at the position.
    expandAt :: Type -> [Int] -> EmbPat -> Maybe (Type, EmbPat -> EmbPat)
    expandAt ty path p = case (path, p) of
      (_, EmbPatAs x p') -> fmap (EmbPatAs x .) <$> expandAt ty path p'
      ([], EmbPatVar mb_x) -> Just (ty, \new -> maybe new (\x -> EmbPatAs x new) mb_x)
      (i : is, EmbPatCon dp ps exs gs psubs)
        | Just (_, tc_args) <- dataFamInstApp envs ty <|> splitTyConApp_maybe ty
        , Just (_, fields) <- embConFields dp tc_args (mkTyVarTys exs)
        , equalLength fields psubs
        , (_, field_ty) : _ <- drop i fields
        , p_i : _ <- drop i psubs
        -> fmap (\rb new -> EmbPatCon dp ps exs gs (take i psubs ++ rb new : drop (i + 1) psubs))
             <$> expandAt field_ty is p_i
      _ -> Nothing

    -- One pattern for each constructor that can match the column type, with
    -- wildcard fields. Its existentials and givens are fresh, as the type
    -- checker gives them for a source pattern.
    conPatterns :: Type -> TcM (Maybe [EmbPat])
    conPatterns ty = case caseDatatypeFam envs ty of
      Nothing -> pure Nothing
      Just (tc, args) ->
        sequence <$> traverse (conPattern args) (filter (not . embConCannotMatch args) (tyConDataCons tc))

    conPattern args dc = do
      let (univs, exs, specs, _, _, _) = dataConFullSig dc
          clone acc ex = do
            name <- newSysName (nameOccName (varName ex))
            let sigma = zipTvSubst (univs ++ take (length acc) exs) (args ++ mkTyVarTys acc)
            pure (acc ++ [mkTyVar name (substTy sigma (tyVarKind ex))])
      exs' <- foldM clone [] exs
      let sigma = zipTvSubst (univs ++ exs) (args ++ mkTyVarTys exs')
          -- A retained field gets a fresh Id, as the type checker gives a
          -- wildcard. The givens mention it.
          fresh acc b = do
            name <- newSysName (nameOccName (varName b))
            let ty = instRetainedFieldType [ (o, TermVarTy n) | (o, n) <- acc ] (substTy sigma (varType b))
            pure (acc ++ [(b, mkLocalId name manyDataConTy ty)])
      rets <- foldM fresh [] (catMaybes (dataConRepArgBinders dc))
      let ret_inst = instRetainedFieldType [ (o, TermVarTy n) | (o, n) <- rets ]
      givens <- forM (map ret_inst (substTheta sigma (eqSpecPreds specs))) $ \pred ->
        flip mkCoVar pred <$> newSysName (mkVarOcc "co")
      pure $ do
        (_, fields) <- embConFields dc args (mkTyVarTys exs')
        let field (mb_b, _) = EmbPatVar (mb_b >>= (`lookup` rets))
        pure (EmbPatCon dc args exs' givens (map field fields))

-- | What a later row has at a constructor position of an earlier row.
data PosStatus = PosSame | PosClash | PosVar
  deriving Eq

-- | The result of 'refineEmbRow'.
data EmbRowResult
  = EmbRowApart           -- ^ The givens never hold. The row is inaccessible.
  | EmbRowStuck           -- ^ The unifier cannot decide the givens.
  -- | The row substitution, the row type variables, and the type in the row
  -- of each Id that the pattern binds under a retained field.
  | EmbRow Subst [TyVar] [(Id, Type)]

-- | Unify the given equalities of a row. The first argument gives the
-- skolems of the row in scoped order. The second gives the Ids that the
-- pattern binds under retained fields ('embPatRetained'). Each of them is
-- also a skolem. The substitution maps each skolem to its type in the row,
-- and each given to a reflexive coercion. A skolem that the givens do not
-- fix gets a fresh row type variable.
-- See Note [Large eliminations over indexed constructors].
refineEmbRow :: [TyVar] -> [Id] -> [CoVar] -> TcM EmbRowResult
refineEmbRow skolems0 retained givens = do
  -- A pattern signature can leave a metavariable in a given or in the kind
  -- of a skolem. Zonk them before the unifier reads them.
  skolems1 <- liftZonkM (mapM zonkTyCoVarKind skolems0)
  ret_prs <- foldM (\acc v -> do
                      k <- liftZonkM (zonkTcType (varType v))
                      name <- newSysName (nameOccName (varName v))
                      let k' = instRetainedFieldType [ (o, mkTyVarTy t) | (o, t) <- acc ] k
                      pure (acc ++ [(v, mkTyVar name k')]))
                   [] retained
  let ret_inst = instRetainedFieldType [ (v, mkTyVarTy t) | (v, t) <- ret_prs ]
      skolems = skolems1 ++ map snd ret_prs
  raw <- liftZonkM $ forM givens $ \cv ->
    let (l, r, _) = coVarTypesRole cv in (,) <$> (ret_inst <$> zonkTcType l) <*> (ret_inst <$> zonkTcType r)
  -- A given can mention an earlier given in a cast.
  -- See Note [Large eliminations over indexed constructors].
  let raw_in_scope = mkInScopeSet (tyCoVarsOfTypes (concat [[l, r] | (l, r) <- raw]))
      cv_refl = foldl' (\sub (cv, (_, r)) -> extendCvSubst sub cv (mkNomReflCo (substTy sub r)))
                       (mkEmptySubst raw_in_scope) (zip givens raw)
      pairs = [ (substTy cv_refl l, substTy cv_refl r) | (l, r) <- raw ]
      (lhss, rhss) = unzip pairs
      sk_set = mkVarSet skolems
      bind_skolem tv _ | tv `elemVarSet` sk_set = BindMe
                       | otherwise              = DontBindMe
      -- The unifier finds a type family application, or a variable that it
      -- must not bind, apart from a constructor. Such a row is not
      -- inaccessible, so it must not be dropped.
      decidable = all isTyFamFree (lhss ++ rhss) &&
                  tyCoVarsOfTypes (lhss ++ rhss) `subVarSet` sk_set
  if not decidable then pure EmbRowStuck else
    case tcUnifyTysFG (\_ _ _ -> DontBindMe) bind_skolem lhss rhss of
      SurelyApart     -> pure EmbRowApart
      MaybeApart _ _  -> pure EmbRowStuck
      Unifiable theta -> do
        let fixed sk = case lookupTyVar theta sk of
              Just t  -> getTyVar_maybe t /= Just sk
              Nothing -> False
            -- A free skolem gets the kind under theta. The kind can mention
            -- a skolem that comes later in the scope, so sort again.
            free = scopedSort [ mkTyVar (varName sk) (substTy theta (tyVarKind sk))
                              | sk <- skolems, not (fixed sk) ]
            alloc prs sk = do
              name <- newSysName (nameOccName (varName sk))
              let kind = substTy (zipTvSubst (map fst prs) (map (mkTyVarTy . snd) prs)) (tyVarKind sk)
              pure (prs ++ [(sk, mkTyVar name kind)])
        prs <- foldM alloc [] free
        let fresh = zipTvSubst (map fst prs) (map (mkTyVarTy . snd) prs)
            images = [ if fixed sk then substTy fresh (substTy theta (mkTyVarTy sk))
                                   else substTyVar fresh sk
                     | sk <- skolems ]
            tv_subst = zipTvSubst skolems images
            given_ok (l, r) = substTy tv_subst l `eqType` substTy tv_subst r
            row_subst = foldl' (\s (cv, (l, _)) -> extendCvSubst s cv (mkNomReflCo (substTy tv_subst l)))
                               tv_subst (zip givens pairs)
        pure $ if all given_ok pairs
          then EmbRow row_subst (map snd prs) [ (v, substTyVar tv_subst t) | (v, t) <- ret_prs ]
          else EmbRowStuck

{- Note [Strict fields in source tables]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A constructor application evaluates each strict field:

  data KR (n :: Nat) where
    KRZ :: !Bool -> KR Z
    KRS :: Bool -> KR (S Z)

  kr :: forall (n :: Nat). KR n -> Type
  kr (KRZ _) = Int
  kr (KRS _) = Bool

To match the pattern KRZ _, the term call kr (KRZ b) evaluates KRZ b, and
the wrapper of KRZ evaluates b. So the term call is stuck for a rigid b.
A type does not evaluate the field. The row T:kr ('KRZ _) = Int fires for
every b.

So 'expandEmbRows' replaces a variable under a strict field of a
constructor pattern by one pattern for each constructor of the field type.
kr gets the rows T:kr ('KRZ 'True) = Int and T:kr ('KRZ 'False) = Int. A
call reduces only when the field is a constructor, as the term call does.
A variable at the root, or under a lazy field, does not force a value, so
it stays a variable. The new rows go through the expansion again, so a
strict field of the new constructor is forced too.

An earlier row also forces a value:

  data SB = MkSB !Bool | NoSB

  sb :: SB -> Type
  sb NoSB = Int
  sb _    = Bool

To match NoSB, the term call sb (MkSB b) evaluates MkSB b, and so b. But
the family finds MkSB b apart from NoSB and fires the second row. So
'expansionPath' expands a later row at a position where an earlier row has
a constructor, when a constructor of the column type has a strict field.
sb gets the rows for NoSB, MkSB 'True and MkSB 'False, and sb (MkSB b) is
stuck. The earlier row also evaluates the values at its deeper constructor
positions. For

  data D2 = MkD2 SB

  k :: D2 -> Type
  k (MkD2 NoSB) = Int
  k _           = Bool

the term call k (MkD2 (MkSB b)) evaluates the field of MkD2 to compare it
with NoSB, and so b. Thus 'expansionPath' checks each constructor position
of the earlier row at or below the variable of the later row.

A newtype has no box. A term match that forces a newtype value forces its
field. So for

  newtype N = MkN Bool
  data SB = MkSB !N

the variable in MkSB (MkN _) is forced, and the expansion gives
MkSB (MkN 'True) and MkSB (MkN 'False). A newtype constructor at a lazy
position forces nothing.

The table declines when it cannot list the values of the field type: a
type variable, a function type or Type. It also declines when a constructor
of the field type has an unlifted field, as I# in Int, and when the field
type reaches itself through strict fields or newtype fields, as in
data SN = SZ | SS !SN.
The term match then evaluates the whole spine of the field, so the rows
would not end. The check ('strictFieldsAcyclic') walks the types of the strict
fields and the newtype fields. It finds a type constructor twice on one
path, so it also stops on polymorphic recursion, as in
data L a = MkL !(L (Maybe a)).

A deep DAG of strict fields, where each type has two strict fields of the
type below it, has exponentially many paths but only linearly many types.
Thus the walk explores each type once. It keeps each explored type with the
type constructors on the paths from it. A later path that comes to an
explored type has a repeat when one of these type constructors is already
on the path. Thus the result is the same as for a walk of each path.

An unpacked field changes the representation of the constructor, so the
tables refuse it ('indexedSourceDataCon'), as closed evaluation does. The
term tables build an application only of a constructor without strict
fields ('conAppFields').
-}

{- Note [Catch-all rows of large eliminations]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A large elimination can end with a catch-all row:

  g :: T -> Type
  g MkT = Int
  g _   = Bool

'readEmbSpec' accepts a variable or a wildcard in any column of a row. 'checkExhaustiveEmbMatrix' requires that the rows cover every
constructor, and it lets rows overlap. The closed family keeps the rows in
source order. A branch of a closed family fires only when the target is
apart from each earlier branch that is incompatible with it (see
Note [Branched axioms] in "GHC.Core.Coercion.Axiom"). This is the first-match
rule of the source equations at the root. So T:g Hidden reduces to Bool,
and T:g x stays stuck for a rigid x, as the call g x does.

A large elimination has no runtime value. Its family must reduce a call
only where the term call reduces, as for every source table. All recursive
calls must decrease the same matched argument. Try the matched columns in
source order. For each column, check that each recursive call passes a
field from that column. The checks use the same elaborated rows and do
not change the order of the matches. Under
-XStrict each source row must match a constructor in every column. Each
argument is then demanded before the row can return a result.

With more than one matched column, an explicit empty case can occur after
all productive rows. The table drops that row after checking its empty
scrutinee. Dropping an earlier row could skip a match on a rigid argument
before reaching a later productive row.

A catch-all row after a row with a fixed index needs more care. For

  g :: forall (n :: Nat). KA n -> Type
  g KZ = Int
  g _  = Bool

the rows T:g Z 'KZ = Int and T:g n x = Bool would reduce T:g (S Z) k to
Bool for a rigid k, because S Z is apart from Z. The term-level table
does not reduce g k: the call stays stuck until k is a constructor. So
'expandEmbRows' replaces the catch-all position by one row for each
constructor that can match the column type, before the other checks:

  T:g Z     'KZ = Int
  T:g Z     'KZ = Bool
  T:g (S Z) 'KS = Bool

Now T:g (S Z) k stays stuck, and T:g (S Z) 'KS reduces to Bool. The
second row never fires, because the first row has the same left-hand
side. Each new row is an instance of the source row, so the rows still
agree with the source equations on every constructor.

The same problem occurs across arguments or fields, also without a fixed
index. The term match tries the rows in order. In a row, it visits each
argument and its fields from left to right, outer positions first. It stops at the first position
where the call has a different constructor (the row fails) or a variable
(the call is stuck). The family fires a row when each earlier incompatible
row is apart from the call at any position. For

  kp (MkP True True)  = Int
  kp (MkP _ False)    = Bool
  kp (MkP False True) = Char

the family finds kp (MkP x False) apart from the first row at the second
field, and fires the second row. The term match of the first row looks at
x first, and is stuck. The same holds for two arguments:
@k x False@ stays stuck when an earlier row is @k True True@ and a later
row is @k _ False@.

So 'expandEmbRows' compares each row p with each earlier row q. It walks
the constructor positions of q in the order of the term match:

 * If p has a different constructor first, the term match of q fails
   there for each call that p matches. p needs no expansion. So w (WP KS k)
   reduces when an earlier row is w (WP KZ KGZ).

 * If p has a variable first, at a position pos, the term match of q looks
   at the variable of a call that p matches. 'expandEmbRows' can replace p
   by one row for each constructor at pos.

This expansion never loses a reduction of the term call, because a call
with a variable at pos is stuck in the term match of q. But it adds rows,
so 'expansionPath' skips it when the family cannot fire p for a call with
a variable at pos. That is the case when all of these hold for the open
positions of q (the positions where p does not have the same
constructor):

 * No open position has a constructor with an equality specification.
   The family also compares the indexes that such a constructor fixes.

 * The open positions are on one path from the root. Then a call with a
   variable at pos has no other open position where it is apart from q.

 * The right-hand sides of q and p are apart. Then the two rows are not
   compatible, and the family does not fire p past q (see Note [Branched
   axioms] in "GHC.Core.Coercion.Axiom").

So g MkT = Int; g _ = Bool keeps its two rows, but cg True = Int;
cg _ = Int gets the rows for True and False. In kp, the second row becomes
the rows for MkP True False and MkP False False, and kp (MkP x False) stays
stuck.

'expandEmbRows' visits the new rows again. So fy (MkBox KZ) = Int;
fy _ = Bool first expands _ to MkBox _, and then expands that _ to KZ and
KS. This ends, because each new constructor is at a position where an
earlier row has a constructor. A new pattern gets fresh existentials and
fresh givens, as the type checker gives them for a source pattern. So
'refineEmbRow' treats it as a source pattern.

A named catch-all variable becomes an as-pattern: h x = Proxy x gives the
rows for x@KZ and x@KS. 'elabEmbPat' binds x to a type variable for the
right-hand side, and 'rewriteEmb' then replaces that variable by the type
of the pattern. The variable is not a binder of the row.

The expansion of nested patterns can make exponentially many rows: each
constructor of a column gets a row, and the new rows can expand again at
their fields. 'expandEmbRows' stops at 'maxEmbRows' rows, and the table
then declines. A declined table is safe: its calls stay stuck.

Under -XStrict, 'expandEmbRows' does not run. The check in
'checkExhaustiveEmbMatrix' then declines such a table. It also declines a
shape that the expansion cannot handle. See Note [Large eliminations over
indexed constructors].
-}

{- Note [Case expressions in large eliminations]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A large elimination can match a parameter with a case expression:

  pc :: B -> Type
  pc x = case x of
    B1 -> Int
    B2 -> Bool

'readEmbSpec' reads equations. So 'peelLeadingLams' turns the case into one
equation for each alternative: pc x@B1 = Int and pc x@B2 = Bool. The
as-pattern keeps x in scope in the right-hand side, as the case does. The
case must be the whole right-hand side of a single equation without guards
or local bindings. Its scrutinee must be a variable parameter of that
equation, and each alternative must have one pattern, no guards and no
local bindings. Otherwise the equation stays as it is, and the table can
decline. A case expression matches its alternatives from top to bottom
and its pattern from left to right, as equations do, so the equations
agree with the term.

'readEmbPat' reads an as-pattern as 'EmbPatAs'. 'elabEmbPat' binds the
variable to a type variable for the right-hand side, and 'rewriteEmb'
replaces it by the type of the pattern. See Note [Catch-all rows of large
eliminations].
-}

readEmbSpec :: HsBind GhcTc -> Maybe EmbSpec
readEmbSpec binding = sourceMatches Nothing binding >>= readEmbMatches

-- | Look up the logical indices of a lexical table in parameter order.
-- See Note [Closed local functions in types] in GHC.Tc.Gen.Bind.
lookupLocalSourceCaptures :: [Name] -> TcM (Maybe [Id])
lookupLocalSourceCaptures names = do
  level <- getThLevel
  case level of
    Comp -> sequence <$> mapM lookup_capture names
    _    -> pure Nothing
  where
    lookup_capture name = do
      found <- tcLookupLcl_maybe name
      pure $ case found of
        Just ATcId { tct_id = index, tct_info = NotLetBound }
          | idName index == name, varTermMode index == LogicalMode
          , isNativeIndexId index, isManyTy (idMult index)
          , noFreeVarsOfType (varType index) -> Just index
        _ -> Nothing

-- | Certify a lexical binding with an explicit parameter for each capture.
-- See Note [Closed local functions in types] in GHC.Tc.Gen.Bind.
certifyLocalSourceTable :: [Id] -> LHsBind GhcTc -> TcM (Maybe (Id, TyCon))
certifyLocalSourceTable captures located@(L _ binding)
  | Just matches@(fun, _, [], evs, _) <- checkedSourceMatches Nothing False binding
  , noFreeVarsOfType (varType fun)
  , not (hasPendingTypedSplice binding || hasExprHole binding)
  = do env <- getGblEnv
       case (captures, readEmbMatches matches) of
         ([], Just emb) -> do
           fam_envs <- tcGetFamInstEnvs
           certifyEmbSpec fam_envs False False env (const (pure Nothing)) [] emb
         _ | Just (tele, _, _) <- splitCoreSignature (varType fun)
           , null captures || null tele -> do
               clean <- allM emptyEvidence evs
               if not clean then pure Nothing else do
                 dflags <- getDynFlags
                 (_, _, checked, _, _, _, _) <-
                   withReadOnlyFinalZonk (zonkTopDecls emptyBag [located] [] [] [] [])
                 mb_rhs <- case checked of
                   [bind] -> bindingCore bind fun
                   _ -> pure Nothing
                 let spec = (defaultCoreSpec (const True))
                       { ccs_check_kind_public = False, ccs_allow_top_apply = True
                       , ccs_allow_tail_self = True, ccs_allow_sct_self = True
                       , ccs_allow_call_self = True
                       , ccs_helper = \callee -> sourceTableOccurrence env callee >>= sourceTableId_maybe }
                     compile (owner, rhs) = (owner,) <$> (
                       compileCoreEquations spec owner (safeSimpleOptExpr (initSimpleOpts dflags) rhs)
                       >>= checkNominalCoreShapeWithOpts False True False)
                 worker <- case (captures, mb_rhs) of
                   ([], _) -> pure ((fun,) <$> mb_rhs)
                   (_, Just rhs)
                     | let free = exprsFreeVars [rhs]
                     , let indices = mkVarSet captures
                     -- A top-level function in this module can still be a
                     -- LocalId. Leave such calls to the helper check above.
                     , let allowed v = v == fun
                                    || v `elemVarSet` indices
                                    || (isNonCoVarId v && isExternalName (idName v))
                     , indices `subVarSet` free, allVarSet allowed free -> do
                         args <- forM captures $ \index -> do
                           name <- newSysName (mkVarOcc "$local_index")
                           pure (mkLocalId name ManyTy (varType index))
                         let owner_ty = mkVisFunTysManyU (map varType args) (varType fun)
                             owner = setIdType fun owner_ty
                             self_call = Core.mkApps (Core.Var owner) (map Core.Var args)
                             scope = mkInScopeSet (extendVarSetList (extendVarSet free owner) args)
                             subst = CoreSubst.mkOpenSubst scope
                                       ((fun, self_call) : zip captures (map Core.Var args))
                             abstracted = Core.mkLams args (CoreSubst.substExpr subst rhs)
                         pure (Just (owner, abstracted))
                   _ -> pure Nothing
                 case worker >>= compile of
                   Just (owner, cct) -> do
                     published <- publishCompiledWithGuard owner cct
                     pure $ do
                       (table, []) <- published
                       pure (fun, table)
                   Nothing -> pure Nothing
           | otherwise -> pure Nothing
  | otherwise = pure Nothing

readEmbMatches :: SourceMatches -> Maybe EmbSpec
readEmbMatches (fun, mono, body_tvs, evidence, raw_matches) = do
    let matches = peelLeadingLams raw_matches
    guard (not (null matches))
    guard (has_type_codomain False (varType fun))
    arity <- case matches of
      L _ Match{m_pats = L _ ps} : rest
        | not (null ps)
        , all (\(L _ Match{m_pats = L _ qs}) -> length qs == length ps) rest
        -> Just (length ps)
      _ -> Nothing
    clauses <- traverse (readClause mono fun body_tvs) matches
    let emb_tys  = concatMap (rhs_tys . clause_rhs) clauses
        call_ids = concatMap (rhs_callees . clause_rhs) clauses
    EmbSpec fun arity body_tvs evidence clauses emb_tys call_ids
      <$ guard (any (not . is_absurd . clause_rhs) clauses)
  where
    stripLamWrap (HsPar _ (L _ e))           = stripLamWrap e
    stripLamWrap (XExpr (WrapExpr WpHole e)) = stripLamWrap e
    -- See Note [Eta-expanding Type-valued definitions] in GHC.Tc.Gen.Expr.
    stripLamWrap (XExpr (ExpandedThingTc (HSE _ (L _ e)))) = stripLamWrap e
    stripLamWrap e                           = e

    -- Peel leading lambda binders (`f = \x -> ...`, `f x = \y -> ...`) and
    -- top-level `\case` / `\cases` into ordinary match clauses.
    peelLeadingLams [L loc m@Match{ m_pats = L ploc pats
                                  , m_grhss = GRHSs _ (L _ (GRHS _ [] (L _ rhs)) :| []) (L lb (EmptyLocalBinds lbe)) }] =
      case stripLamWrap rhs of
        HsLam _ LamSingle MG{ mg_alts = L _ [L _ Match{ m_pats = L _ lps
                                                      , m_grhss = GRHSs ext' (L gloc' (GRHS gext' [] rhs') :| []) (L _ (EmptyLocalBinds _)) }] } ->
          peelLeadingLams
            [L loc m{ m_pats = L ploc (pats ++ lps)
                    , m_grhss = GRHSs ext' (L gloc' (GRHS gext' [] rhs') :| []) (L lb (EmptyLocalBinds lbe)) }]
        HsLam _ LamCase MG{ mg_alts = L _ lam_alts } | null pats -> lam_alts
        HsLam _ LamCases MG{ mg_alts = L _ lam_alts } | null pats -> lam_alts
        -- f x = case x of { p1 -> e1; ... } gives the clauses f x@p1 = e1, ...
        -- See Note [Case expressions in large eliminations].
        HsCase _ (L _ scrut) MG{ mg_alts = L _ alts }
          | HsVar _ (L _ v) <- stripLamWrap scrut
          , [(i, lv)] <- [ (i, lv) | (i, p) <- zip [0 :: Int ..] pats
                                   , VarPat _ lv@(L _ pv) <- [unParen p], pv == v ]
          , Just new_ms <- traverse (caseClause i lv) alts
          -> concatMap (peelLeadingLams . pure) new_ms
        _ -> [L loc m]
      where
        caseClause i lv (L _ alt@Match{ m_pats = L _ [ap]
                                      , m_grhss = GRHSs _ (_ :| []) (L _ (EmptyLocalBinds _)) }) =
          Just (L loc m{ m_pats = L ploc (take i pats ++ L (getLoc ap) (AsPat noExtField lv ap) : drop (i + 1) pats)
                       , m_grhss = m_grhss alt })
        caseClause _ _ _ = Nothing
    peelLeadingLams ms = ms

    has_type_codomain seen ty = case splitForAllTyCoVar_maybe ty of
      Just (_, _, inner) -> has_type_codomain seen inner
      Nothing -> case caseArrow ty of
        Just (_, rest) -> has_type_codomain True rest
        Nothing        -> seen && isLargeElimResultKind ty

    clause_rhs (EmbClause _ _ _ r) = r
    is_absurd EmbAbsurdRhs{} = True; is_absurd _ = False
    rhs_tys (EmbTypeRhs t)         = [t]
    rhs_tys EmbAbsurdRhs{}         = []
    rhs_tys (EmbCallRhs _ ts args) = ts ++ concatMap rhs_tys args
    rhs_tys (EmbApplyRhs _ args)   = concatMap rhs_tys args
    rhs_callees (EmbCallRhs f _ args) = f : concatMap rhs_callees args
    rhs_callees (EmbApplyRhs _ args)  = concatMap rhs_callees args
    rhs_callees _                     = []

    unParen (L _ (ParPat _ p)) = unParen p; unParen (L _ p) = p
    readEmbPat :: LPat GhcTc -> Maybe ([TcEvBinds], EmbPat)
    readEmbPat lp = case unParen lp of
      VarPat _ (L _ v) -> Just ([], EmbPatVar (Just v))
      WildPat _        -> Just ([], EmbPatVar Nothing)
      SigPat _ inner _ -> readEmbPat inner
      AsPat _ (L _ v) inner -> fmap (EmbPatAs v) <$> readEmbPat inner
      -- See Note [Redundant bang patterns on constructor patterns].
      BangPat _ inner | isStrictConPat inner -> readEmbPat inner
      XPat (ExpansionPat _ inner) -> readEmbPat (noLocA inner)
      XPat (CoPat WpHole inner _) -> readEmbPat (noLocA inner)
      -- See Note [Data family instance domains in tables].
      XPat (CoPat (WpCast co) inner _) | dataFamInstCast co -> readEmbPat (noLocA inner)
      -- The givens of a constructor with an equality specification are
      -- nominal coercion variables.
      -- See Note [Large eliminations over indexed constructors].
      ConPat (ConPatTc ps exs givens cevs WpHole []) (L _ (RealDataCon con)) details
        | all isTyVar exs, all (\g -> isCoVar g && coVarRole g == Nominal) givens -> do
        fs <- case details of
          PrefixCon _ xs -> Just xs
          InfixCon _ x1 x2 -> Just [x1, x2]
          _ -> Nothing
        (sub_evs, sub_pats) <- unzip <$> traverse readEmbPat fs
        Just (cevs : concat sub_evs, EmbPatCon con ps exs givens sub_pats)
      TuplePat ps fs Boxed | length fs /= 1 -> do
        (sub_evs, sub_pats) <- unzip <$> traverse readEmbPat fs
        Just (concat sub_evs, EmbPatCon (tupleDataCon Boxed (length fs)) ps [] [] sub_pats)
      ListPat elem_ty fs ->
        foldr (\hd acc -> do
                 (e1, p1) <- readEmbPat hd
                 (e2, p2) <- acc
                 Just (e1 ++ e2, EmbPatCon consDataCon [elem_ty] [] [] [p1, p2]))
              (Just ([], EmbPatCon nilDataCon [elem_ty] [] [] []))
              fs
      _ -> Nothing

    patBinders :: EmbPat -> [Maybe Id]
    patBinders (EmbPatVar mb_v)         = [mb_v]
    patBinders (EmbPatAs v p)           = Just v : patBinders p
    patBinders (EmbPatCon _ _ _ _ subs) = concatMap patBinders subs

    readClause mono fun body_tvs
               (L loc (Match { m_pats = L _ pats, m_grhss = GRHSs _ (L _ (GRHS _ [] (L _ rhs)) :| []) (L _ (EmptyLocalBinds _)) })) = do
      (evs, row) <- unzip <$> traverse readEmbPat pats
      let local_scope = mkUniqSet (catMaybes (concatMap patBinders row))
      EmbClause (locA loc) (concat evs) row <$> parseEmbRhs mono fun body_tvs local_scope rhs
    readClause _ _ _ _ = Nothing

    parseEmbRhs mono fun body_tvs scope = go_top
      where
        go_top (HsPar _ e) = go_top (unLoc e)
        go_top (XExpr (WrapExpr WpHole e)) = go_top e
        go_top (XExpr (ExpandedThingTc (HSE (ExprCtxt HsEmbTy{}) (L _ (XExpr (WrapExpr (WpCompose (WpTyApp t) (WpTyLam _)) _)))))) =
          Just (EmbTypeRhs t)
        go_top (HsCase _ scrut (MG { mg_alts = L _ [] })) | Just v <- hsVar (unLoc scrut) = Just (EmbAbsurdRhs v)
        go_top (HsApp _ fn arg)
          | Just f <- hsHead (unLoc fn), Just m <- nameModule_maybe (idName f), moduleUnitId m == ghcInternalUnitId
          , occNameString (nameOccName (idName f)) == "absurd", Just v <- hsVar (unLoc arg) = Just (EmbAbsurdRhs v)
        go_top (HsVar _ (L _ v))
          | v `elementOfUniqSet` scope, isLargeElimResultKind (varType v) = Just (EmbTypeRhs (TermVarTy v))
        go_top e = parse_call e

        go_arg (HsPar _ e) = go_arg (unLoc e)
        go_arg (XExpr (WrapExpr WpHole e)) = go_arg e
        go_arg (XExpr (ExpandedThingTc (HSE (ExprCtxt HsEmbTy{}) (L _ (XExpr (WrapExpr (WpCompose (WpTyApp t) (WpTyLam _)) _)))))) =
          Just (EmbTypeRhs t)
        go_arg (HsVar _ (L _ v))
          | v `elementOfUniqSet` scope = Just (EmbTypeRhs (TermVarTy v))
        go_arg (XExpr (ConLikeTc (RealDataCon con)))
          | isVanillaDataCon con, isEnumerationTyCon (dataConTyCon con)
          , tyConArity (promoteDataCon con) == 0
          = Just (EmbTypeRhs (mkPromotedDataConApp con []))
        go_arg e = parse_call e

        parse_call e = do
          (raw_head, ty_args, val_exprs) <- split_app_spine e []
          guard (not (null val_exprs))
          if raw_head `elementOfUniqSet` scope && null ty_args
            then EmbApplyRhs raw_head <$> traverse go_arg val_exprs
            else do
              let (target, inst_tys)
                    | raw_head == mono = (fun, if null ty_args then mkTyVarTys body_tvs else ty_args)
                    | otherwise        = (raw_head, ty_args)
              guard ((idName target == idName fun || isExternalName (idName target))
                     && isNothing (isDataConId_maybe target))
              parsed_args <- traverse go_arg val_exprs
              pure (EmbCallRhs target inst_tys parsed_args)

        split_app_spine (HsPar _ inner) vals = split_app_spine (unLoc inner) vals
        split_app_spine (HsApp _ fn arg) vals = split_app_spine (unLoc fn) (unLoc arg : vals)
        split_app_spine head_e vals = do
          (f, tys) <- split_ty_head head_e []
          pure (f, tys, vals)

        split_ty_head (HsPar _ inner) tys = split_ty_head (unLoc inner) tys
        split_ty_head (HsVar _ (L _ f)) tys = Just (f, tys)
        split_ty_head (XExpr (WrapExpr wp inner)) tys = do
          wp_tys <- wrap_ty_apps wp
          split_ty_head inner (wp_tys ++ tys)
        split_ty_head _ _ = Nothing

        wrap_ty_apps WpHole = Just []
        wrap_ty_apps (WpTyApp t) = Just [t]
        wrap_ty_apps (WpCompose w1 w2) = (++) <$> wrap_ty_apps w2 <*> wrap_ty_apps w1
        wrap_ty_apps _ = Nothing

    hsVar (HsPar _ e) = hsVar (unLoc e); hsVar (XExpr (WrapExpr WpHole e)) = hsVar e
    hsVar (HsVar _ (L _ v)) = Just v; hsVar _ = Nothing

    hsHead (HsPar _ e) = hsHead (unLoc e); hsHead (HsVar _ (L _ f)) = Just f
    hsHead (HsAppType _ fn _) = hsHead (unLoc fn); hsHead (XExpr (WrapExpr _ fn)) = hsHead fn
    hsHead _ = Nothing

data PreparedEmb = PreparedEmb
  { pe_fun         :: Id
  , pe_spec        :: EmbSpec
  , pe_doms        :: [Type]
  , pe_res_kind    :: Kind
  , pe_binders     :: [TyConBinder]
  , pe_placeholder :: TyCon
  , pe_rows        :: [EmbClause]
  }

data EmbRecMode
  = EmbSingleStrict
  | EmbMutualSct

{- Note [Mutually recursive large eliminations]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A strongly connected component of two or more Type-valued large eliminations
(for example @evenTy@/@oddTy@ via value calls, or @evenWrap@/@oddWrap@ via
embedded type expressions) cannot certify one member at a time because each
peer depends on the other's source table.

When 'sourceTableTyCons' encounters a cyclic SCC whose members are all
embedded large eliminations, 'certifyMutualEmbScc' certifies the whole SCC:
1. Run 'prepareEmbMember' on each member to validate its evidence, domain,
   and pattern matrix exhaustiveness, and allocate one abstract placeholder
   family (@CTF_Abstract@) with its final @T:f@ name.
2. Compile every member's clauses via 'compileEmbMember' in 'EmbMutualSct'
   mode with all peer placeholders and resolved external callees in scope.
   Each saturated peer or self application is kind-checked with 'appliedKind'
   and 'check_app_kinds', and type synonyms that expose a self or pending
   table are expanded.
3. Require either @{-# TERMINATING #-}@ on every member of the SCC or
   size-change termination ('checkMutualEmbSct' via 'GHC.Tc.Gen.SizeChange')
   across all self-calls and peer calls in the compiled branches.
4. Build the closed families (reusing already-staged families at
   @final_exports@ when all peers are already installed), tie the knot
   across the SCC with 'rebuildSourceFamilyWith', and at @final_exports@
   verify that every peer is exported and no unexported callee leaks.
-}

certifyEmbSpec :: FamInstEnvs -> Bool -> Bool -> TcGblEnv -> (Id -> TcM (Maybe TyCon)) -> [Id] -> EmbSpec -> TcM (Maybe (Id, TyCon))
certifyEmbSpec fam_envs strict final_exports env lookup_callee emb_callees emb@(EmbSpec fun _ _ _ _ _ _) = do
    callee_tcs <- traverse (\c -> fmap (c,) <$> lookup_callee c) emb_callees
    case sequence callee_tcs of
      Nothing -> pure Nothing
      Just resolved_callees -> do
        mb_prep <- prepareEmbMember fam_envs strict emb
        case mb_prep of
          Nothing -> pure Nothing
          Just prep -> do
            mb_brs <- compileEmbMember fam_envs env EmbSingleStrict resolved_callees prep
            case mb_brs of
              Just real_brs -> do
                table <- case if final_exports then sourceTableOccurrence env fun >>= sourceTableId_maybe else Nothing of
                  Just existing -> pure existing
                  Nothing ->
                    makeSourceFamily (varName fun) (pe_binders prep) (pe_res_kind prep) real_brs
                let exported = availsToNameSet (tcg_exports env)
                -- See Note [Export lists and published tables].
                if final_exports && (not (idName fun `elemNameSet` exported) || not (null (unexportedLargeElimCallees env exported table)))
                  then pure Nothing else pure (Just (pe_fun prep, table))
              Nothing -> pure Nothing

-- | Validate one large-elimination candidate and allocate its placeholder family.
-- See Note [Mutually recursive large eliminations].
prepareEmbMember :: FamInstEnvs -> Bool -> EmbSpec -> TcM (Maybe PreparedEmb)
prepareEmbMember fam_envs strict emb@(EmbSpec fun arity body_tvs evidence clauses _ _) = do
    clean <- allM emptyEvidence evidence
    if not clean then pure Nothing else do
      ty <- liftZonkM (zonkTcType (varType fun))
      case checkDom ty of
        Nothing -> pure Nothing
        Just (tv_flags, doms, res_kind) -> do
          -- See Note [Catch-all rows of large eliminations].
          mb_rows <- if strict then pure (Just clauses) else expandEmbRows fam_envs doms clauses
          let rows = fromMaybe [] mb_rows
              vis_flags = map snd tv_flags
              nested p = case stripEmbAs p of
                EmbPatCon _ _ _ _ subs -> any hasConstructor subs
                _ -> False
              rows_ok = isJust mb_rows &&
                        not (strict && any (\(EmbClause _ _ ps _) -> any nested ps) rows) &&
                        checkExhaustiveEmbMatrix doms [ps | EmbClause _ _ ps _ <- rows]
          if not rows_ok then pure Nothing else do
            -- A later binder kind can mention an earlier binder, as a :: k in
            -- forall k (a :: k). So substitute the earlier binders into it.
            vars <- foldM (\acc sk -> do
                             name <- newSysName (nameOccName (varName sk))
                             let earlier = zipTvSubst (take (length acc) body_tvs) (mkTyVarTys acc)
                             pure (acc ++ [mkTyVar name (substTy earlier (tyVarKind sk))]))
                          [] body_tvs
            let inst_hdr = substTyWith body_tvs (mkTyVarTys vars)
            args <- zipWithM freshSysTyVar ("x" : "y" : map (("arg" ++) . show) [3 :: Int ..]) (map inst_hdr doms)
            fam_name <- if isExternalName (idName fun)
                          then newImplicitBinder (idName fun) mkSourceTableOcc
                          else pure (varName fun)
            let fam_binders = zipWith mkNamedTyConBinder vis_flags vars ++ mkAnonTyConBinders args
                placeholder_fam =
                  mkFamilyTyCon fam_name
                    (mkTyConKindWithMatchability unmatchableDataConTy fam_binders res_kind)
                    fam_binders 0 res_kind Nothing
                    (ClosedTypeFamilyTyCon CTF_Abstract) Nothing NotInjective
            pure (Just PreparedEmb
              { pe_fun         = setIdType fun ty
              , pe_spec        = emb
              , pe_doms        = doms
              , pe_res_kind    = res_kind
              , pe_binders     = fam_binders
              , pe_placeholder = placeholder_fam
              , pe_rows        = rows
              })
  where
    hasConstructor p = case stripEmbAs p of { EmbPatCon{} -> True; _ -> False }

    matchedColumns rows =
      [i | (i, ps) <- zip [0 ..] (transpose [row | EmbClause _ _ row _ <- rows]), any hasConstructor ps]

    embBinder (ma, Bndr tv vis@(Invisible _))
      | ma `eqType` unmatchableDataConTy, isTyVar tv
      , tcIsLiftedTypeKind (typeKind (tyVarKind tv)) = Just (tv, vis)
    embBinder _ = Nothing

    embCarried tvs arg
      | isLargeElimResultKind arg = True
      | Just tv <- getTyVar_maybe arg = tv `elem` tvs && tcIsLiftedTypeKind (typeKind (tyVarKind tv))
      | Just (FTF_T_T, ma, mult, dom, res) <- splitFunTy_maybe arg
      = ma `eqType` unmatchableDataConTy && isManyTy mult && embCarried tvs dom && embCarried tvs res
      | tcIsLiftedTypeKind (typeKind arg), isTyFamFree arg, all (`elem` tvs) (tyCoVarsOfTypeList arg)
      -- A data family application is a type of values too.
      -- See Note [Data family instance domains in tables].
      , Just (tc, _) <- splitTyConApp_maybe arg
      = (isAlgTyCon tc && isLiftedDataOrNewTyCon tc) || isDataFamilyTyCon tc
      | otherwise = False

    peelNArrows 0 ty = Just ([], ty)
    peelNArrows n ty
      | n > 0, Just (arg, rest) <- caseArrow ty = do
          (args, res) <- peelNArrows (n - 1) rest
          pure (arg : args, res)
    peelNArrows _ _ = Nothing

    -- Verify that a constructor/variable pattern matrix is exhaustive. Rows
    -- can overlap, and the first matching row wins.
    -- See Note [Catch-all rows of large eliminations].
    checkExhaustiveEmbMatrix :: [Type] -> [[EmbPat]] -> Bool
    checkExhaustiveEmbMatrix [] rows = not (null rows)
    checkExhaustiveEmbMatrix (ft : fts) rows0
      | null rows = isJust (emptyCaseDatatype ft) || noConMatches ft
      | all is_var_pat (map head rows) =
          checkExhaustiveEmbMatrix fts (map tail rows)
      | otherwise = isJust $ do
          guard (not strict || all is_con_pat (map head rows))
          -- See Note [Large eliminations over indexed constructors].
          guard (not (any is_var_pat (dropWhile (not . is_indexed_pat) (map head rows))))
          (tc, tc_args) <- caseDatatypeFam fam_envs ft
          guard (null (tyConStupidTheta tc))
          forM_ (tyConDataCons tc) $ \dc -> unless (embConCannotMatch tc_args dc) $ do
            -- A later field type can mention a retained field.
            -- See Note [Large eliminations over retained constructors].
            (refine, d_fts) <- embConFieldTypes dc tc_args
            let spec_row (EmbPatCon dc' _ _ _ sub_ps : rest_ps)
                  | dc' == dc = [sub_ps ++ rest_ps | length sub_ps == length d_fts]
                  | otherwise = []
                spec_row (EmbPatAs _ p : rest_ps) = spec_row (p : rest_ps)
                spec_row (EmbPatVar _ : rest_ps) =
                  [replicate (length d_fts) (EmbPatVar Nothing) ++ rest_ps]
                spec_row [] = []
                sub_rows = concatMap spec_row rows
            -- See Note [Large eliminations over indexed constructors].
            guard (checkExhaustiveEmbMatrix (d_fts ++ substTys refine fts) sub_rows)
      where
        is_var_pat EmbPatVar{} = True; is_var_pat _ = False
        is_con_pat EmbPatCon{} = True; is_con_pat _ = False
        noConMatches ty = case caseDatatypeFam fam_envs ty of
          Just (tc, tc_args) -> null (tyConStupidTheta tc) && all (embConCannotMatch tc_args) (tyConDataCons tc)
          Nothing -> False
        is_indexed_pat (EmbPatCon dc _ _ _ _) | (_, _, specs, _, _, _) <- dataConFullSig dc = not (null specs)
        is_indexed_pat _ = False
        rows = [stripEmbAs p : ps | p : ps <- rows0]

    -- The field types of a constructor in a column of type T tc_args, and
    -- the substitution that its equalities give. For a constructor with an
    -- equality specification, unify the equalities with all variables
    -- flexible.
    -- See Note [Large eliminations over indexed constructors].
    embConFieldTypes :: DataCon -> [Type] -> Maybe (Subst, [Type])
    embConFieldTypes dc tc_args
      | isVanillaDataCon dc && dataConUserTyVars dc == dataConUnivTyVars dc
      = (emptySubst,) . map snd <$> dataConSourceTelescope dc tc_args
      | indexedEmbDataCon dc
      , (_, eqs, arg_tys) <- embConInstSig dc tc_args
      = do subst <- uncurry (tcUnifyTys alwaysBindTv) (unzip eqs)
           pure (subst, substTys subst arg_tys)
      | otherwise = Nothing

    checkDom ty = do
      let (telescope, tau) = splitForAllForAllTyBinders ty
      guard (equalLength telescope body_tvs && arity > 0)
      tv_flags <- traverse embBinder telescope
      let tvs = map fst tv_flags
      (doms, raw_res_ty) <- peelNArrows arity tau
      let lhs_fvs = concatMap tyCoVarsOfTypeList doms
          inst_body = substTyWith tvs (mkTyVarTys body_tvs)
          matched = matchedColumns clauses
          single_match = lengthIs matched 1
          hasAbsurd (EmbClause _ _ _ EmbAbsurdRhs{}) = True
          hasAbsurd _ = False
      guard (not (null matched) || lengthIs clauses 1)
      guard (single_match || all hasAbsurd (dropWhile (not . hasAbsurd) clauses))
      guard (isLargeElimResultKind raw_res_ty &&
             (not strict || all (\(EmbClause _ _ pats _) -> all hasConstructor pats) clauses))
      doms' <- forM (zip [0 ..] doms) $ \(i, domain) ->
        if i `elem` matched
          then checkMatchedDom tvs lhs_fvs inst_body domain
          else do
            guard (embCarried tvs domain && all (`elem` lhs_fvs) tvs)
            pure (inst_body domain)
      pure (tv_flags, doms', toKindMatchableArrows raw_res_ty)

    checkMatchedDom tvs lhs_fvs inst_body arg_ty = do
      -- The arguments of the domain can be any types over the variables of
      -- the function. See Note [Large eliminations over indexed constructors].
      let indexed_dom = do
            (tc, args) <- caseDatatypeFam fam_envs arg_ty
            guard (not strict && null (tyConStupidTheta tc) && isTyFamFree arg_ty &&
                   all (`elem` tvs) (concatMap tyCoVarsOfTypeList args) && all (`elem` lhs_fvs) tvs)
            indexedDom tc args
            pure (tc, map inst_body args)
      -- Try the indexed domain after the other alternatives.
      (tc, iargs) <- (<|> indexed_dom) $ case tvs of
        [] | Just (tc, ps) <- ordinaryDataType arg_ty -> pure (tc, ps)
           | not strict, Just (tc, as) <- caseDatatype arg_ty, polySourceType [] arg_ty -> pure (tc, as)
           | Just (tc, ps) <- retainedDataType arg_ty -> pure (tc, ps)
           | otherwise -> Nothing
        _  | Just (tc, []) <- ordinaryDataType arg_ty -> (tc, []) <$ guard (not strict && all (`elem` lhs_fvs) tvs)
           | otherwise -> do
               (tc, args) <- caseDatatype arg_ty
               params <- traverse getTyVar_maybe args
               guard (equalLength params (nubBy (==) params) && all (`elem` tvs) params && all (`elem` lhs_fvs) tvs)
               unless (tc == listTyCon) $ do
                 guard (not strict && null (tyConStupidTheta tc))
                 case retainedSourceDataType tc args of
                   -- A field kind can mention an earlier retained field.
                   Just teles -> forM_ teles $ \tele ->
                     guard (all (caseKind (args ++ [TermVarTy b | (Just b, _) <- tele]) . snd) tele)
                   Nothing -> do
                     guard (strictlyPositiveTyCon tc)
                     forM_ (tyConDataCons tc) $ \con -> do
                       guard (isVanillaDataCon con && dataConUserTyVars con == dataConUnivTyVars con)
                       openDataConFieldTypes con args >>= guard . all (caseKind args)
               pure (tc, map inst_body args)
      -- The domain of a data instance stays the family application.
      -- See Note [Data family instance domains in tables].
      pure (if isDataFamInstTyCon tc then inst_body arg_ty else mkTyConApp tc iargs)

    -- A domain T args whose constructors are vanilla or have an equality
    -- specification or existentials.
    -- See Note [Large eliminations over indexed constructors].
    indexedDom tc args =
      forM_ (tyConDataCons tc) $ \con -> do
        (exs, fields) <-
          if isVanillaDataCon con && dataConUserTyVars con == dataConUnivTyVars con
            then ([],) <$> strictDataConFieldTypes con args
            else do
              guard (indexedEmbDataCon con)
              let (exs, _, fields) = embConInstSig con args
                  rets = [ mkTyVar (idName b) (varType b) | Just b <- dataConRepArgBinders con ]
              pure (exs ++ rets, fields)
        guard (all (\f -> tcIsLiftedTypeKind (typeKind f) && isTauTy f && isTyFamFree f &&
                          fieldKind (args ++ mkTyVarTys exs) f &&
                          strictlyPositiveRetainedField (unitNameSet (tyConName tc)) emptyVarSet f)
                   fields)

    -- 'openDataConFieldTypes', which also accepts strict fields that are
    -- not unpacked, and the constructors of a data instance. Their wrappers
    -- cast to the family type. See Note [Strict fields in source tables] and
    -- Note [Data family instance domains in tables].
    strictDataConFieldTypes con args
      | any isBanged bangs || isDataFamInstTyCon (dataConTyCon con) = do
          guard (not (any isUnpacked bangs) && null (dataConRepArgBinders con) &&
                 null (dataConStupidTheta con) && not (isTypeDataCon con))
          strictTableConFieldTypes con args
      | otherwise = openDataConFieldTypes con args
      where bangs = dataConImplBangs con

    -- 'caseKind', which also accepts a promoted data constructor.
    -- See Note [Large eliminations over indexed constructors].
    fieldKind params ty
      | ty `eqType` liftedTypeKind || any (eqType ty) params = True
      | Just (_, args) <- caseDatatype ty = all (fieldKind params) args
      | Just (tc, args) <- splitTyConApp_maybe ty, isPromotedDataCon tc = all (fieldKind params) args
      | otherwise = False

-- | Compile the clauses of a prepared large elimination into branch builders.
compileEmbMember :: FamInstEnvs -> TcGblEnv -> EmbRecMode -> [(Id, TyCon)] -> PreparedEmb
                 -> TcM (Maybe [TyCon -> CoAxBranch])
compileEmbMember fam_envs env rec_mode resolved_callees
                 PreparedEmb{ pe_fun = fun, pe_spec = EmbSpec _ arity body_tvs _ clauses _ _
                            , pe_doms = doms, pe_res_kind = res_kind
                            , pe_placeholder = placeholder_fam, pe_rows = rows } = do
    -- See Note [Large eliminations over indexed constructors] for the
    -- evidence of a row.
    let build clause@(EmbClause _ c_evs pats _) =
          refineEmbRow (body_tvs ++ concatMap embPatExs pats) (concatMap embPatRetained pats)
                       (concatMap embPatGivens pats) >>= \case
            EmbRowApart -> pure (Just (const (Just Nothing)))
            EmbRowStuck -> pure Nothing
            EmbRow row_subst row_tvs ret_imgs -> do
              clean_row <- allM emptyEvidence c_evs
              if not clean_row then pure Nothing else
                buildEmbClause placeholder_fam res_kind doms
                               (varName fun) resolved_callees row_subst row_tvs ret_imgs clause
        rec_cols = case rec_mode of
          EmbMutualSct -> [Nothing]
          EmbSingleStrict -> case matchedColumns clauses of
            []   -> [Nothing]
            cols -> map Just cols
    mb_builders <- traverse build rows
    pure $ do
      builders <- sequence mb_builders
      branches <- asum [traverse ($ col) builders | col <- rec_cols]
      let real_brs = catMaybes branches
      real_brs <$ guard (not (null real_brs))
  where
    hasConstructor p = case stripEmbAs p of { EmbPatCon{} -> True; _ -> False }

    matchedColumns rs =
      [i | (i, ps) <- zip [0 ..] (transpose [row | EmbClause _ _ row _ <- rs]), any hasConstructor ps]

    buildEmbClause placeholder_fam res_kind doms owner_name resolved_callees
                   row_subst row_tvs ret_imgs (EmbClause loc _ pats emb_rhs) = do
      let inst = substTy row_subst
          fam_args = map inst (mkTyVarTys body_tvs)
          allocVar mb_v k = flip mkTyVar k <$> newSysName (maybe (mkTyVarOcc "_") (setOccNameSpace tvName . nameOccName . varName) mb_v)
          -- The first argument maps the source Ids that the pattern binds
          -- to the left to their table types.
          -- See Note [Large eliminations over retained constructors].
          -- The result is the elaborated type, the variables that the
          -- pattern binds, and the type of each as-pattern variable.
          elabEmbPat :: [(Id, Type)] -> Type -> EmbPat -> TcM (Maybe (Type, [(Maybe Id, TyVar)], [(TyVar, Type)]))
          elabEmbPat src exp_ty (EmbPatVar mb_v) = do
            mb_v_ty <- liftZonkM (traverse (zonkTcType . varType) mb_v)
            if not (maybe True (\vt -> exp_ty `eqType` instRetainedFieldType src (inst vt)) mb_v_ty)
              then pure Nothing
              -- An Id under a retained field has its type in the row from
              -- 'refineEmbRow'. A row type variable is used again. A fixed
              -- type is used as for an as-pattern.
              -- See Note [Large eliminations over indexed constructors].
              else case mb_v >>= (`lookup` ret_imgs) of
                Just img | Just tv <- getTyVar_maybe img -> pure (Just (img, [(mb_v, tv)], []))
                Just img -> do
                  tv <- allocVar mb_v exp_ty
                  pure (Just (img, [(mb_v, tv)], [(tv, img)]))
                Nothing -> do
                  tv <- allocVar mb_v exp_ty
                  pure (Just (mkTyVarTy tv, [(mb_v, tv)], []))
          -- See Note [Catch-all rows of large eliminations].
          elabEmbPat src exp_ty (EmbPatAs v pat) = do
            v_ty <- liftZonkM (zonkTcType (varType v))
            mb_sub <- elabEmbPat src exp_ty pat
            case mb_sub of
              Just (lhs_ty, scope, as_prs)
                | exp_ty `eqType` instRetainedFieldType src (inst v_ty) -> do
                    tv <- allocVar (Just v) exp_ty
                    pure (Just (lhs_ty, scope ++ [(Just v, tv)], (tv, lhs_ty) : as_prs))
              _ -> pure Nothing
          elabEmbPat src exp_ty (EmbPatCon dc pat_args pat_exs _ sub_pats) = do
            z_args <- liftZonkM (zonkTcTypes pat_args)
            case dataFamInstApp fam_envs exp_ty <|> splitTyConApp_maybe exp_ty of
              Just (exp_tc, exp_tc_args)
                | dataConTyCon dc == exp_tc
                , eqTypes (map inst z_args) exp_tc_args
                , Just (user_args, fields) <- embConFields dc exp_tc_args (map (inst . mkTyVarTy) pat_exs)
                , length sub_pats == length fields -> do
                    mb_subs <- elabFields src [] (zip fields sub_pats)
                    pure $ do
                      (sub_lhs_tys, sub_scopes, sub_as) <- unzip3 <$> mb_subs
                      let value_args = user_args ++ sub_lhs_tys
                      kind <- appliedKind (tyConKind (promoteDataCon dc))
                                          (promotedDataConMatchabilityArgs dc ++ value_args)
                      guard (kind `eqType` exp_ty)
                      pure (mkPromotedDataConApp dc value_args, concat sub_scopes, concat sub_as)
              _ -> pure Nothing
          -- Elaborate the fields from left to right. Replace each earlier
          -- retained binder by its elaborated type in the later field types.
          elabFields _ _ [] = pure (Just [])
          elabFields src done (((mb_binder, field_ty), pat) : rest) = do
            mb_sub <- elabEmbPat src (instRetainedFieldType done field_ty) pat
            case mb_sub of
              Nothing -> pure Nothing
              Just sub@(lhs_ty, scope, _) ->
                fmap (sub :) <$>
                  elabFields (src ++ [(v, mkTyVarTy tv) | (Just v, tv) <- scope])
                             (done ++ [(b, lhs_ty) | Just b <- [mb_binder]]) rest
      mb_elab <- sequence <$> zipWithM (elabEmbPat [] . inst) doms pats
      case mb_elab of
        Nothing -> pure Nothing
        Just cols -> do
          let (lhs_cols, scopes, as_pairs) = unzip3 cols
              fields_scope = concat scopes
              as_prs = concat as_pairs
              -- An as-pattern variable is not a binder of the row. The
              -- right-hand side gets its type instead.
              bound_ids = catMaybes (map fst fields_scope)
              as_tvs = map fst as_prs
              field_tvs = filter (\tv -> tv `notElem` as_tvs && tv `notElem` row_tvs) (map snd fields_scope)
              patterns = fam_args ++ lhs_cols
              binders = scopedSort (row_tvs ++ field_tvs)
              valid = all isTyFamFree patterns &&
                      sizeUniqSet (mkUniqSet bound_ids) == length bound_ids &&
                      all (\b -> not (any (`elem` as_tvs) (tyCoVarsOfTypeList (tyVarKind b)))) binders
          case emb_rhs of
            EmbAbsurdRhs v -> pure $ do
              tv <- lookup (Just v) fields_scope
              const (Just Nothing) <$ guard (valid && scopedKind inst fields_scope v `eqType` tyVarKind tv &&
                                             isJust (emptyCaseDatatype (tyVarKind tv)))
            _ -> do
              zonked_rhs <- zonk_emb_rhs emb_rhs
              pure $ do
                guard (valid && clean_emb_rhs zonked_rhs)
                pure $ \rec_col -> do
                  let rewrite fam = rewriteEmb rec_col fam row_subst binders inst fam_args fields_scope scopes as_prs zonked_rhs
                  rhs0 <- rewrite placeholder_fam
                  -- A runtime Id must not reach the axiom.
                  -- See Note [Large eliminations over indexed constructors].
                  guard (not (anyFreeVarsOfTypes (\v -> isId v && not (isCoVar v))
                                                 (rhs0 : patterns ++ map tyVarKind binders)))
                  pure $ Just $ \fam ->
                    let rhs_t = fromMaybe (panic "certifyEmbSpec") (rewrite fam)
                    in mkCoAxBranch binders [] [] patterns rhs_t (map (const Nominal) binders) loc
      where
        -- The kind of a source variable, with each field Id that the pattern
        -- binds replaced by its table variable.
        -- See Note [Large eliminations over retained constructors].
        scopedKind inst fields_scope v =
          instRetainedFieldType [(f, mkTyVarTy tv) | (Just f, tv) <- fields_scope] (inst (varType v))

        zonk_emb_rhs (EmbTypeRhs t) = EmbTypeRhs <$> liftZonkM (zonkTcType t)
        zonk_emb_rhs (EmbCallRhs f ts args) =
          EmbCallRhs <$> (setIdType f <$> liftZonkM (zonkTcType (varType f)))
                     <*> liftZonkM (zonkTcTypes ts)
                     <*> traverse zonk_emb_rhs args
        zonk_emb_rhs (EmbApplyRhs v args) =
          EmbApplyRhs <$> (setIdType v <$> liftZonkM (zonkTcType (varType v)))
                      <*> traverse zonk_emb_rhs args
        zonk_emb_rhs r = pure r

        clean_emb_rhs (EmbTypeRhs zonked_ty) =
          not (hasCoercionHole zonked_ty) &&
          not (any isMetaTyVar (tyCoVarsOfTypeList zonked_ty)) &&
          typeKind zonked_ty `eqType` res_kind
        clean_emb_rhs (EmbCallRhs _ ts args) =
          all (\t -> not (hasCoercionHole t) && not (any isMetaTyVar (tyCoVarsOfTypeList t))) ts &&
          all clean_emb_arg args
        clean_emb_rhs (EmbApplyRhs _ args) =
          all clean_emb_arg args
        clean_emb_rhs _ = False

        clean_emb_arg (EmbTypeRhs t) =
          not (hasCoercionHole t) && not (any isMetaTyVar (tyCoVarsOfTypeList t))
        clean_emb_arg c@EmbCallRhs{}  = clean_emb_arg_call c
        clean_emb_arg c@EmbApplyRhs{} = clean_emb_arg_call c
        clean_emb_arg _ = False

        clean_emb_arg_call (EmbCallRhs _ ts args) =
          all (\t -> not (hasCoercionHole t) && not (any isMetaTyVar (tyCoVarsOfTypeList t))) ts &&
          all clean_emb_arg args
        clean_emb_arg_call (EmbApplyRhs _ args) = all clean_emb_arg args
        clean_emb_arg_call _ = False

        peel_emb_carry fields_scope (ForAllTy _ (Bndr tv (Invisible InferredSpec)) inner)
          | let s = occNameString (nameOccName (varName tv))
          , Just occ <- if take 11 s == "$emb_carry:" then Just (drop 11 s) else Nothing
          = case find (\(mb_v, _) -> maybe False (\v -> occNameString (nameOccName (idName v)) == occ) mb_v) fields_scope of
              Just (_, target_tv) -> do
                (rest_pairs, rest_selfs, body) <- peel_emb_carry fields_scope inner
                pure ((tv, target_tv) : rest_pairs, rest_selfs, body)
              Nothing | not (isExternalName owner_name)
                      , occ == occNameString (nameOccName owner_name)
                      , tyVarKind tv `eqType` varType fun -> do
                (rest_pairs, rest_selfs, body) <- peel_emb_carry fields_scope inner
                pure (rest_pairs, tv : rest_selfs, body)
              Nothing -> Nothing
        peel_emb_carry _ ty = pure ([], [], ty)

        check_app_kinds :: Kind -> [Type] -> Bool
        check_app_kinds _ [] = True
        check_app_kinds fn_k (a : as) = case splitFunTy_maybe fn_k of
          Just (FTF_T_T, _, _, dom_k, cod_k) -> typeKind a `eqType` dom_k && check_app_kinds cod_k as
          _ -> False

        rewriteEmb rec_col fam row_subst binders inst fam_args fields_scope scopes as_prs root_rhs = do
          let bndr_set = mkVarSet binders
              is_self t = tyConName t == tyConName placeholder_fam ||
                          (nameModule_maybe (tyConName t) == nameModule_maybe owner_name &&
                           nameOccName (tyConName t) == mkSourceTableOcc (nameOccName owner_name))
              -- Lift local recursive self-applications (`TermVarTy go args` or
              -- carried `TyVarTy $emb_carry:go args`) inside embedded types
              -- (such as `Maybe (go n)`) to `placeholder_fam` so
              -- `check_self_args` validates them.
              lift_local_self self_tvs ty
                | not (isExternalName owner_name)
                , (hd, args@(_ : _)) <- splitAppTys ty
                , case hd of
                    TermVarTy v -> idName v == owner_name
                    TyVarTy tv  -> tv `elem` self_tvs
                    _           -> False
                = mkTyConApp placeholder_fam (map (lift_local_self self_tvs) args)
              lift_local_self self_tvs (TyConApp tc args) = TyConApp tc (map (lift_local_self self_tvs) args)
              lift_local_self self_tvs (AppTy f a) = AppTy (lift_local_self self_tvs f) (lift_local_self self_tvs a)
              lift_local_self self_tvs (FunTy af ma m a r) =
                FunTy af (lift_local_self self_tvs ma) (lift_local_self self_tvs m) (lift_local_self self_tvs a) (lift_local_self self_tvs r)
              lift_local_self self_tvs (ForAllTy ma (Bndr tv fl) b) =
                ForAllTy (lift_local_self self_tvs ma) (Bndr (setVarType tv (lift_local_self self_tvs (varType tv))) fl) (lift_local_self self_tvs b)
              lift_local_self self_tvs (ExistsTy fl tv b) =
                ExistsTy fl (setVarType tv (lift_local_self self_tvs (varType tv))) (lift_local_self self_tvs b)
              lift_local_self self_tvs (CastTy t co) = CastTy (lift_local_self self_tvs t) co
              lift_local_self _ other = other
              is_pending t | Just (ClosedTypeFamilyTyCon CTF_Abstract) <- famTyConFlav_maybe t =
                               isJust (sourceTableTermOcc (nameOccName (tyConName t)))
                           | otherwise = False
              resolve_callee t = listToMaybe [rt | (cid, rt) <- resolved_callees
                                                 , nameModule_maybe (tyConName t) == nameModule_maybe (idName cid)
                                                 , nameOccName (tyConName t) == mkSourceTableOcc (nameOccName (idName cid))]
              resolve_callee_id cid =
                listToMaybe [rt | (c, rt) <- resolved_callees, idName c == idName cid] <|>
                (sourceTableOccurrence env cid >>= sourceTableId_maybe)
              check_callee_app rt mapped = do
                guard (length mapped >= tyConArity rt)
                let (sat, extra) = splitAt (tyConArity rt) mapped
                res_k <- appliedKind (tyConKind rt) sat
                guard (check_app_kinds res_k extra)
                pure (mkAppTys (mkTyConApp rt sat) extra)
              check_self_args mapped = case rec_mode of
                EmbMutualSct -> check_callee_app fam mapped
                EmbSingleStrict -> do
                  i <- rec_col
                  (before, dom, after) <- splitCaseOperand i doms
                  field_scope : _ <- pure (drop i scopes)
                  pat : _ <- pure (drop i pats)
                  guard (case pat of { EmbPatCon{} -> True; _ -> False })
                  let fam_arity = length fam_args + arity
                  guard (length mapped >= fam_arity)
                  let (self_mapped, extra_args) = splitAt fam_arity mapped
                      (t_args, v_args) = splitAt (length fam_args) self_mapped
                  (c_before, rec_arg, c_after) <- splitCaseOperand i v_args
                  ftv <- getTyVar_maybe rec_arg
                  -- A recursive call can instantiate the domain at different
                  -- indices. The other argument kinds must still agree with
                  -- those of the row.
                  -- See Note [Large eliminations over indexed constructors].
                  guard (ftv `elem` map snd field_scope &&
                         tyVarKind ftv `eqType` substTyWith body_tvs t_args dom &&
                         eqTypes (map typeKind (c_before ++ c_after)) (map inst (before ++ after)))
                  let base_app = mkTyConApp fam (t_args ++ v_args)
                  guard (check_app_kinds (typeKind base_app) extra_args)
                  pure (mkAppTys base_app extra_args)
              -- The row substitution maps each skolem to its type in the row
              -- and each given to a reflexive coercion.
              -- See Note [Large eliminations over indexed constructors].
              map_with extra_sk =
                let (map_ty, _, _, _) = mapTyCo TyCoMapper
                      { tcm_tyvar = \tv -> pure (maybe (substTyVar row_subst tv) mkTyVarTy (lookup tv extra_sk))
                      , tcm_termvar = \v -> lookup (Just v) fields_scope >>= \tv -> mkTyVarTy tv <$ guard (scopedKind inst fields_scope v `eqType` tyVarKind tv)
                      , tcm_termbinder = \_ _ -> Nothing, tcm_covar = lookupCoVar row_subst, tcm_hole = \_ -> Nothing
                      , tcm_tycobinder = \tv _ k -> guard (not (tv `elemVarEnv` getTvSubstEnv row_subst)) *> k tv
                      , tcm_tcapp_ty = \_ tc mapped ->
                          if is_self tc then check_self_args mapped
                          else case resolve_callee tc of
                            Just rt -> check_callee_app rt mapped
                            Nothing
                              | isTypeSynonymTyCon tc, Just expanded <- coreView (mkTyConApp tc mapped)
                              , any (\t -> is_self t || is_pending t) (nonDetEltsUniqSet (tyConsOfTypes [expandTypeSynonyms expanded])) -> map_ty expanded
                              | otherwise -> mkTyConApp tc mapped <$ guard (not (is_pending tc))
                      , tcm_tcapp_co = \_ role tc cos -> mkTyConAppCo role tc cos <$ guard (not (is_self tc) && not (is_pending tc)) }
                in map_ty
              go_rhs (EmbTypeRhs raw_ty) = do
                (carry_pairs, self_tvs, inner_ty) <- peel_emb_carry fields_scope raw_ty
                map_with carry_pairs (lift_local_self self_tvs inner_ty)
              go_rhs (EmbApplyRhs v arg_rhss) = do
                tv <- lookup (Just v) fields_scope
                guard (scopedKind inst fields_scope v `eqType` tyVarKind tv)
                mapped_args <- traverse go_rhs arg_rhss
                guard (check_app_kinds (tyVarKind tv) mapped_args)
                pure (mkAppTys (mkTyVarTy tv) mapped_args)
              go_rhs (EmbCallRhs target ty_args arg_rhss) = do
                mapped_tys  <- traverse (map_with []) ty_args
                mapped_args <- traverse go_rhs arg_rhss
                let mapped = mapped_tys ++ mapped_args
                if idName target == owner_name
                  then check_self_args mapped
                  else do
                    rt <- resolve_callee_id target
                    guard (matchesSourceFamilyKind (varType target) rt)
                    check_callee_app rt mapped
              go_rhs EmbAbsurdRhs{} = Nothing
          -- Replace each as-pattern variable by the type of its pattern.
          rewritten <- uncurry substTyWith (unzip as_prs) <$> go_rhs root_rhs
          rewritten <$ guard (not (hasNativeDependentExpr (Core.Type rewritten)) &&
                              all (`elemVarSet` bndr_set) (tyCoVarsOfTypeList rewritten) &&
                              typeKind rewritten `eqType` res_kind)

-- | Check size-change termination across a mutually recursive SCC of large
-- eliminations. See Note [Mutually recursive large eliminations].
checkMutualEmbSct :: [TyCon] -> [[CoAxBranch]] -> Bool
checkMutualEmbSct ph_tcs branch_lists =
    case traverse checkMember (zip [0 :: Int ..] (zip ph_tcs branch_lists)) of
      Nothing     -> False
      Just graphs -> checkSctGraphs (concat graphs)
  where
    peerIndex tc = findIndex (\ph -> tyConName ph == tyConName tc) ph_tcs

    splitConArgs dc args = do
      guard (null (dataConTeleBndrs dc))
      let n_vals = dataConSourceArity dc
      guard (length args >= n_vals)
      pure (splitAt (length args - n_vals) args)

    typeToSizePat (CastTy ty _) = typeToSizePat ty
    typeToSizePat ty
      | Just tv <- getTyVar_maybe ty = Just (SizeVar tv)
      | Just (prom_tc, args) <- splitTyConApp_maybe ty
      , Just dc <- isPromotedDataCon_maybe prom_tc
      , Just (ty_args, val_args) <- splitConArgs dc args =
          SizeCon dc ty_args <$> traverse typeToSizePat val_args
      | otherwise = Nothing

    typeToSizeArg shadowed (CastTy ty _) = typeToSizeArg shadowed ty
    typeToSizeArg shadowed ty
      | Just tv <- getTyVar_maybe ty
      , not (tv `elemVarSet` shadowed) = ArgVar tv
      | Just (prom_tc, args) <- splitTyConApp_maybe ty
      , Just dc <- isPromotedDataCon_maybe prom_tc
      , Just (ty_args, val_args) <- splitConArgs dc args =
          ArgCon dc ty_args (map (typeToSizeArg shadowed) val_args)
      | otherwise = ArgOther

    collectPeerCalls shadowed (TyConApp tc args) =
      let here = case peerIndex tc of
            Just dst_idx ->
              let dst_tc = ph_tcs !! dst_idx
                  val_args = [typeToSizeArg shadowed a | (Bndr _ AnonTCB, a) <- zip (tyConBinders dst_tc) args]
              in [(dst_idx, val_args)]
            Nothing -> []
      in here ++ concatMap (collectPeerCalls shadowed) args
    collectPeerCalls shadowed (AppTy a b) = collectPeerCalls shadowed a ++ collectPeerCalls shadowed b
    collectPeerCalls shadowed (FunTy _ ma mult a r) = concatMap (collectPeerCalls shadowed) [ma, mult, a, r]
    collectPeerCalls shadowed (ForAllTy ma (Bndr tv _) b) =
      collectPeerCalls shadowed ma
      ++ collectPeerCalls shadowed (varType tv)
      ++ collectPeerCalls (extendVarSet shadowed tv) b
    collectPeerCalls shadowed (ExistsTy _ tv b) =
      collectPeerCalls shadowed (varType tv)
      ++ collectPeerCalls (extendVarSet shadowed tv) b
    collectPeerCalls shadowed (DepFunTy _ v b) =
      collectPeerCalls shadowed (varType v)
      ++ collectPeerCalls (extendVarSet shadowed v) b
    collectPeerCalls shadowed (DepDictTy v b) =
      collectPeerCalls shadowed (varType v)
      ++ collectPeerCalls (extendVarSet shadowed v) b
    collectPeerCalls shadowed (ClassAppTy _ ts d o k) =
      concatMap (collectPeerCalls shadowed) (d : o : k : ts)
    collectPeerCalls shadowed (TermAppTy _ a) = collectPeerCalls shadowed a
    collectPeerCalls shadowed (CastTy t _) = collectPeerCalls shadowed t
    collectPeerCalls _ (TyVarTy _) = []
    collectPeerCalls _ (TermVarTy _) = []
    collectPeerCalls _ (LitTy _) = []
    collectPeerCalls _ (CoercionTy _) = []

    checkMember (src_idx, (src_tc, brs)) = fmap concat $ flip traverse brs $ \br -> do
      pats <- traverse typeToSizePat
                [t | (Bndr _ AnonTCB, t) <- zip (tyConBinders src_tc) (coAxBranchLHS br)]
      pure [callGraph basicSct src_idx pats dst_idx args | (dst_idx, args) <- collectPeerCalls emptyVarSet (coAxBranchRHS br)]

type SourceMatches = (Id, Id, [TyVar], [TcEvBinds], [LMatch GhcTc (LHsExpr GhcTc)])

sourceMatches :: Maybe Module -> HsBind GhcTc -> Maybe SourceMatches
sourceMatches codata_module binding = do
    matches@(fun, _, _, _, _) <- checkedSourceMatches codata_module False binding
    matches <$ guard (isExternalName (varName fun))

checkedSourceMatches :: Maybe Module -> Bool -> HsBind GhcTc -> Maybe SourceMatches
checkedSourceMatches codata_module nested binding = do
    (fun, mono, body_tvs, MG { mg_ext = MatchGroupTc { mg_origin = origin }, mg_alts = L _ matches }, evidence) <-
      case binding of
        XHsBindsLR (AbsBinds { abs_tvs = outer_tvs, abs_ev_vars = givens, abs_ev_binds = evs
                             , abs_exports = [ABE { abe_poly = fun, abe_mono = mono, abe_wrap = WpHole }]
                             , abs_binds = body_binds, abs_sig = has_sig })
          | if nested then sourceEmbContext (map varType givens) else null outer_tvs && null givens -> do
              (bound, body_tvs, wrap_evs, matches) <- listToMaybe
                [ fb | L _ b <- body_binds, Just fb@(f, _, _, _) <- [innerBind b], f == mono ]
              let tvs = outer_tvs ++ body_tvs
              (fun, mono, tvs, matches, evs ++ wrap_evs) <$ guard (bound == mono && (null tvs || has_sig))
        _ -> do
          (f, [], wrap_evs, ms) <- funBind binding
          pure (f, f, [], ms, wrap_evs)
    guard (origin == FromSource ||
           (origin == Generated OtherExpansion SkipPmc &&
            maybe False (\here -> isNamedCodataProjection here fun matches) codata_module))
    pure (fun, mono, body_tvs, evidence, matches)
  where
    innerBind (XHsBindsLR AbsBinds{abs_tvs = [], abs_ev_vars = [], abs_ev_binds = evs
                                 , abs_exports = [ABE{abe_poly = poly, abe_mono = mono, abe_wrap = WpHole}]
                                 , abs_binds = bs})
      | nested
      = listToMaybe [(poly, tvs, evs ++ wrap_evs, ms)
                    | L _ b <- bs, Just (bound, tvs, wrap_evs, ms) <- [innerBind b], bound == mono]
    innerBind b = funBind b

    -- Signed polymorphic bindings place solved implication dictionaries in a
    -- WpLet wrapper on the inner FunBind; collect them so emptyEvidence checks
    -- that every bound dictionary is a certified instance DFun.
    peelEvLets WpHole          = Just []
    peelEvLets (WpLet ev)      = Just [ev]
    peelEvLets (WpSubType w)   = peelEvLets w
    peelEvLets (WpCompose a b) = (++) <$> peelEvLets a <*> peelEvLets b
    peelEvLets _               = Nothing

    funBind (FunBind { fun_ext = (wrap, []), fun_id = L _ f, fun_matches = mg })
      | (tvs, rest) <- collectHsWrapBinders wrap
      , Just wrap_evs <- peelEvLets rest
      , all (\tv -> isTyVar tv && (tcIsLiftedTypeKind (tyVarKind tv)
                                   || isJust (ordinaryDataType (tyVarKind tv))
                                   || tcIsLiftedTypeKind (typeKind (tyVarKind tv)))) tvs
      = Just (f, tvs, wrap_evs, mg)
    funBind _ = Nothing

emptyEvidence :: TcEvBinds -> TcM Bool
emptyEvidence ev_binds = do
    env <- getGblEnv
    binds <- case ev_binds of
      EvBinds bs    -> pure ( foldr (:) [] bs )
      TcEvBinds var -> foldr (:) [] . evBindMapBinds <$> getTcEvBindsMap var
    allM (certified_ev_bind env) binds
  where
    certified_ev_bind env EvBind{eb_rhs = EvExpr e} = certified_dict_expr env e
    certified_ev_bind _ _                           = pure False

    certified_dict_expr env expr =
      let (hd, args) = Core.collectArgs expr
      in case hd of
           Core.Var v -> do
             cur <- currentImportedId env (installed_id env v)
             case idDetails cur of
               DFunId{} | not (null (sourceMethodAliases cur)) ->
                 allM (\a -> if Core.isTypeArg a then pure True else certified_dict_expr env a) args
               _ -> pure False
           _ -> pure False

    installed_id env v = case lookupTypeEnv (tcg_type_env env) (idName v) of
      Just (AnId cur) -> cur
      _               -> v

rewriteCertifiedDictCalls :: TcGblEnv -> Core.CoreExpr -> TcM Core.CoreExpr
rewriteCertifiedDictCalls env = go
  where
    installed_id v = case lookupTypeEnv (tcg_type_env env) (idName v) of
      Just (AnId cur) -> cur
      _               -> v

    isHigherOrderArg e =
      not (Core.isTyCoArg e)
      && isJust (caseArrow (exprType e))
      && case stripTicksTopE isSourceBreakpoint e of
           Core.Var{} -> False
           _          -> True

    -- Read the Core template of a certified method worker. At -O0,
    -- Opt_IgnoreInterfacePragmas drops non-compulsory unfoldings on imported
    -- Ids, so read the interface declaration or simplified Core. External
    -- package interfaces in eps_PIT strip mi_decls, so read the interface file
    -- when the module is not in the home unit graph.
    lookupMethodTemplate target
      | Just tmpl <- maybeUnfoldingTemplate (realIdUnfolding target) = pure (Just tmpl)
      | Just mod <- nameModule_maybe (idName target)
      , mod /= tcg_semantic_mod env
      , not (isHoleModule mod || isInteractiveModule mod)
      , (installed, Nothing) <- getModuleInstantiation mod = do
          hsc_env <- getTopEnv
          from_hpt <- liftIO (lookupHugByModule mod (hsc_HUG hsc_env))
          mb_iface <- case from_hpt of
            Just hmi -> pure (Just (hm_iface hmi))
            Nothing  -> do
              loaded <- liftIO (findAndReadIface hsc_env (text "source method unfolding") installed mod NotBoot)
              pure $ case loaded of
                Succeeded (iface, _) -> Just iface
                Failed _             -> Nothing
          case mb_iface of
            Nothing -> pure Nothing
            Just iface ->
              case listToMaybe
                     [ tmpl
                     | (_, IfaceId { ifName = nm, ifIdInfo = items }) <- mi_decls iface
                     , nm == idName target
                     , HsUnfold _ (IfCoreUnfold _ _ _ tmpl) <- items ] of
                Just if_expr ->
                  Just <$> initIfaceTcRn (initIfaceLcl mod (text "source method unfolding") NotBoot (tcIfaceExpr if_expr))
                Nothing ->
                  case [ rhs
                       | Just sc <- [mi_simplified_core iface]
                       , IfaceNonRec (IfGblTopBndr nm) (IfRhs rhs) <- mi_sc_extra_decls sc
                       , nm == idName target ] of
                    if_expr : _ ->
                      Just <$> initIfaceTcRn (initIfaceLcl mod (text "source method core") NotBoot (tcIfaceExpr if_expr))
                    [] -> pure Nothing
      | otherwise = pure Nothing

    -- Check that none of the erased selector, dictionary function, or target
    -- worker can be rewritten by an active untrusted rewrite rule.
    methodCallRulesClean sel dfun target = do
      rules <- goptM Opt_EnableRewriteRules
      if not rules
        then pure True
        else do
          visible <- visibleSourceMethodRules env
          unloaded <- unloadedSourceRuleHeads env
          let local_rules = sourceRuleOwners (tcg_rules env)
              plain v = not (idName v `elemNameSet` local_rules
                             || idName v `elemNameSet` unloaded
                             || hasSourceMethodRule visible v)
          pure (all plain [sel, dfun, target])

    tryBetaInlineMethod target call_args
      | any isHigherOrderArg call_args
      , not (finalCoreMapperOwner target) = do
          mb_tmpl <- lookupMethodTemplate target
          case mb_tmpl of
            Just tmpl
              | not (target `elemVarSet` exprsFreeVars [tmpl])
              , sameTemplateType (exprType tmpl) (varType target) -> do
                  -- The equations of this module get a copy of the body.
                  recordReadBodies [idName target]
                  pure (Just (Core.mkApps tmpl call_args))
            _ -> pure Nothing
      | otherwise = pure Nothing

    go expr
      | (Core.Var sel, args) <- Core.collectArgs expr
      , Just cls <- isClassOpId_maybe sel
      , let n_cls = length (classTyVars cls)
      , (ty_args, dfun_expr : rest_args) <- splitAt n_cls args
      , Just selector_tys <- coreTypeArgs ty_args
      , let pred_tys = classOpPredicateArgs cls sel selector_tys
      , (Core.Var raw_dfun, dfun_args) <- Core.collectArgs (stripTicksTopE isSourceBreakpoint dfun_expr)
      , Just dfun_ty_args <- coreTypeArgs dfun_args
      = do
          dfun <- currentImportedId env (installed_id raw_dfun)
          case sourceMethodTarget_maybe dfun sel of
            Just target_name -> do
              mb_target <- lookupInstalledOrGlobalId env target_name
              case mb_target of
                Just target
                  | isJust (sourceTableId_maybe target)
                  , Just applied_ty <- erasedMethodType (varType target) dfun_ty_args
                  , applied_ty `eqType` classMethodInstTy sel pred_tys
                  -> do
                      clean <- methodCallRulesClean sel dfun target
                      if not clean
                        then go_default expr
                        else do
                          rest_args' <- traverse go rest_args
                          let call_args = map Core.Type dfun_ty_args ++ rest_args'
                          mb_inlined <- tryBetaInlineMethod target call_args
                          pure (fromMaybe (Core.mkApps (Core.Var target) call_args) mb_inlined)
                _ -> go_default expr
            Nothing -> go_default expr
    go expr = go_default expr

    go_default (Core.App f a)                 = Core.App <$> go f <*> go a
    go_default (Core.Lam b e)                 = Core.Lam b <$> go e
    go_default (Core.Let (Core.NonRec b r) e) = Core.Let <$> (Core.NonRec b <$> go r) <*> go e
    go_default (Core.Let (Core.Rec ps) e)     = Core.Let . Core.Rec <$> traverse (\(b, r) -> (b,) <$> go r) ps <*> go e
    go_default (Core.Case s b t as)           = Core.Case <$> go s <*> pure b <*> pure t <*> traverse (\(Core.Alt c bs r) -> Core.Alt c bs <$> go r) as
    go_default (Core.Cast e co)               = (`Core.Cast` co) <$> go e
    go_default (Core.Tick t e)                = Core.Tick t <$> go e
    go_default other                          = pure other

{- Note [No pattern-match checks in certification]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Certification desugars each candidate binding on its own to read its Core
('bindingCore'). With the default warning flags, that desugaring also runs
the pattern-match checker, and the checker runs the type-checker solver for
its oracle. 'bindingCore' drops the messages of this run; it only asks
whether there are errors. The desugaring of the module runs the checker
again and reports its warnings.

Thus 'bindingCore' turns off the warning flags that run the checker
('allPmCheckWarnings'). This is safe because the desugared Core does not
depend on the checker: its results only give long-distance information for
other warnings, and the implicit absurd alternatives come from the program
text, not from the oracle. -ddump-ds is the same with and without these
flags, and the certified equations in the interfaces do not change. The
desugaring of the module keeps the flags, so the module reports the same
warnings and errors as before.

On modules with many proof matches, this change reduces the allocation of
the compiler by 5-8%.
-}

-- | Desugar inside 'TcM' with pattern-match checking and warnings disabled.
-- See Note [No pattern-match checks in certification].
initDsTcNoPmCheck :: DsM a -> TcM (Messages DsMessage, Maybe a)
initDsTcNoPmCheck action = do
  env <- getGblEnv
  let patsyn_ids = mkNameSet
        [ nm
        | ps <- tcg_patsyns env
        , let (m_nm, _, _) = patSynMatcher ps
        , nm <- m_nm : [b_nm | Just (b_nm, _, _) <- [patSynBuilder ps]]
        , isNothing (lookupTypeEnv (tcg_type_env env) nm) ]
  extra_ids <- if isEmptyNameSet patsyn_ids
    then pure []
    else do
      let raw_ids =
            [ v
            | b <- tcg_binds env
            , v <- collectHsBindBinders CollNoDictBinders (unLoc b)
            , idName v `elemNameSet` patsyn_ids ]
      liftZonkM (mapM zonkId raw_ids)
  let run = updTopFlags (\df -> foldl' wopt_unset df allPmCheckWarnings)
              (initDsTc (updPmNablas NoPmc action))
  if null extra_ids
    then run
    else updGblEnv (\g -> g { tcg_type_env = extendTypeEnvWithIds (tcg_type_env g) extra_ids }) run

{- Note [Desugaring for the final tables]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
At the end of a module, 'sourceTableTyCons' and then 'sourceCaseTables' read
the Core of bindings. Between the two passes, GHC does not change the types
and tables of this module, so the desugarer writes the same calls in both.
The first pass can give a table to an imported function. This does not change
the Core: an occurrence in a checked binding keeps its Id, and the passes look
up the table of an imported callee again. So 'shareBindingCore' keeps the Core
of each binding that one pass desugars, and the other pass uses it again.

Do not share this Core with other readers:

* 'uninterpEquationTables' and the desugarer proper run after GHC installed
  the new tables. The desugarer writes the table of a function into the calls
  of that function ('ds_app_finish' in GHC.HsToCore.Expr), and a table can
  occur in the type of a dependent application. The desugarer proper also
  runs the pattern-match checker, adds ticks, and works inside the top-level
  evidence.
* In an early batch, types can still change.
* For a mutual group, 'sourceTableTyCons' desugars one exported function at a
  time ('unpackSourceBinds'), and 'sourceCaseTables' desugars the whole group.
  So 'shareBindingCore' does not keep the Core of a whole group.

'caseTablesFromCore' reads the Core of its candidates and of the helpers that
they call. Only a list function with a predicate argument needs all bindings.
To desugar a binding can load interfaces, also ones with user rules. This does not
matter for the rule checks that follow, because the rules that count do not depend
on the loaded interfaces. See Note [Rules that count for a module] in
GHC.Iface.RuleScope.
-}

-- | How to get the Core of a binding for one of its binders. The result is
-- 'Nothing' when the desugarer reports an error.
type BindingCore = LHsBind GhcTc -> Id -> TcM (Maybe Core.CoreExpr)

-- | Make a 'bindingCore' that desugars a binding once. All uses must see the
-- same tables. See Note [Desugaring for the final tables].
shareBindingCore :: TcM BindingCore
shareBindingCore = do
    cores_ref <- newTcRef emptyNameEnv
    let core_of bind owner
          | XHsBindsLR AbsBinds{abs_exports = _ : _ : _} <- unLoc bind = bindingCore bind owner
          | otherwise = do
              cores <- readTcRef cores_ref
              case lookupNameEnv cores (idName owner) of
                Just mb_core -> pure mb_core
                Nothing -> do
                  mb_core <- bindingCore bind owner
                  updTcRef cores_ref (\env -> extendNameEnv env (idName owner) mb_core)
                  pure mb_core
    pure core_of

bindingCore :: BindingCore
bindingCore bind owner = do
    let mono_to_poly = case unLoc bind of
          XHsBindsLR AbsBinds{abs_tvs = [], abs_ev_vars = [], abs_exports = exports} ->
            [(abe_mono, Core.Var abe_poly) | ABE{abe_poly = abe_poly, abe_mono = abe_mono, abe_wrap = WpHole} <- exports]
          _ -> []
    -- See Note [No pattern-match checks in certification]
    (messages, bindings) <- initDsTcNoPmCheck (dsTopLHsBinds [bind])
    pure $ case bindings of
      Just core | not (errorsFound messages), [raw_rhs] <- [e | (i, e) <- fromOL core, idName i == idName owner] ->
        Just (unwrapMutualRec mono_to_poly raw_rhs)
      _ -> Nothing
  where
    unwrapMutualRec pairs (Core.Let (Core.Rec rec_binds) (Core.Var target))
      | not (null pairs)
      , Just body <- lookup target rec_binds
      , all (\(m, _) -> isJust (lookup m pairs)) rec_binds
      = let in_scope = mkInScopeSet (exprsFreeVars (map snd rec_binds ++ map snd pairs))
            sub      = CoreSubst.mkOpenSubst in_scope pairs
        in CoreSubst.substExpr sub body
    unwrapMutualRec _ expr = expr

unpackSourceBinds :: LHsBinds GhcTc -> [LHsBind GhcTc]
unpackSourceBinds = concatMap split_one
  where
    split_one (L loc (XHsBindsLR abs_b@AbsBinds{abs_tvs = [], abs_ev_vars = [], abs_exports = exports@(_ : _ : _)})) =
      [L loc (XHsBindsLR (abs_b { abs_exports = [abe] })) | abe <- exports]
    split_one b = [b]

-- | Does a checked binding contain a pending typed splice? 'zonkExpr' runs
-- such a splice, so a read-only observation of the binding must skip it.
hasPendingTypedSplice :: Data a => a -> Bool
hasPendingTypedSplice node = case cast node :: Maybe (HsExpr GhcTc) of
    Just HsTypedSplice{} -> True
    _ -> or (gmapQ hasPendingTypedSplice node)

-- | Does a checked binding contain an expression hole outside a typed splice?
hasExprHole :: Data a => a -> Bool
hasExprHole node = case cast node :: Maybe (HsExpr GhcTc) of
    Just HsHole{}        -> True
    Just HsTypedSplice{} -> False
    _                    -> or (gmapQ hasExprHole node)

{- Note [Fallback for uncertified local source functions]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The renamer allocates a private source-table name @T:f@ for a signed local
function @f@ before typechecking. Core certification later succeeds only when
@f@ lies in a certified structural, mapper, or closure fragment.

A valid program can still apply a total local non-structural function @f@ to
open variables in a type, for example an accumulator loop with a local
recursive @where@ helper, a function with literal pattern matches and a
@DEFAULT@ branch, or a wrapper around a guarded local helper. When @T:f@ has
no certified closed family, type elaboration falls back to open evaluation and
then to the uninterpreted closed family @U:f@.

The function can be partial, divergent, or a large elimination. GHC
Proposal #378 has no termination or coverage requirement: a term in a type
is a skolem that is equal only to itself. @U:f@ has no equations and stays
opaque, so it adds no equalities. A large elimination has no useful Core
for the open evaluator, so its calls reach @U:f@.

Demotion makes the calls of @f@ go to the open evaluator first. That
evaluator follows call-by-need semantics. Under @-XStrict@ or HPC the
runtime code of @f@ can disagree with it, and a @SPECIALISE@ pragma can
change which code runs. So without a typechecker plugin, GHC does not demote
@f@ in these modes and reports 'TcRnNoSourceTable' instead. A function
without pattern-match failures, whose type-level uses are all closed calls,
is the exception: the closed evaluator runs the compiled code itself.
-}

-- | Drop unreferenced non-recursive 'Core.Let' bindings left behind by
-- pattern-match desugaring (such as unused @fail@ continuations calling
-- 'patErrorId').
pruneDeadNonRecLets :: Core.CoreExpr -> Core.CoreExpr
pruneDeadNonRecLets (Core.App f a)  = Core.App (pruneDeadNonRecLets f) (pruneDeadNonRecLets a)
pruneDeadNonRecLets (Core.Lam v b)  = Core.Lam v (pruneDeadNonRecLets b)
pruneDeadNonRecLets (Core.Cast b c) = Core.Cast (pruneDeadNonRecLets b) c
pruneDeadNonRecLets (Core.Tick t b) = Core.Tick t (pruneDeadNonRecLets b)
pruneDeadNonRecLets (Core.Let (Core.NonRec v r) b) =
  let b' = pruneDeadNonRecLets b
  in if v `elemVarSet` exprsFreeVars [b']
       then Core.Let (Core.NonRec v (pruneDeadNonRecLets r)) b'
       else b'
pruneDeadNonRecLets (Core.Let (Core.Rec pairs) b) =
  Core.Let (Core.Rec [(v, pruneDeadNonRecLets r) | (v, r) <- pairs]) (pruneDeadNonRecLets b)
pruneDeadNonRecLets (Core.Case s cb ty alts) =
  Core.Case (pruneDeadNonRecLets s) cb ty
    [Core.Alt con bs (pruneDeadNonRecLets r) | Core.Alt con bs r <- alts]
pruneDeadNonRecLets expr = expr

{- Note [Redundant bang patterns on constructor patterns]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Matching a non-newtype data constructor, a list pattern, or a literal pattern
already forces the scrutinee to WHNF. An outer bang pattern such as @!(S n)@
or @!Z@ therefore has the same runtime strictness as @(S n)@ or @Z@.
'isStrictConPat' recognizes only those already-strict patterns and rejects
variable, wildcard, lazy, tuple (which may be irrefutable under
@-firrefutable-tuples@), and newtype patterns so genuine strictness changes
such as @!m@ or @!(MkNewtype x)@ remain excluded from source-table
certification.
-}

-- | True when matching the pattern already forces its scrutinee to WHNF.
-- See Note [Redundant bang patterns on constructor patterns].
isStrictConPat :: LPat GhcTc -> Bool
isStrictConPat (L _ p) = case p of
  ParPat _ inner              -> isStrictConPat inner
  SigPat _ inner _            -> isStrictConPat inner
  AsPat _ _ inner             -> isStrictConPat inner
  BangPat _ inner             -> isStrictConPat inner
  XPat (ExpansionPat _ inner) -> isStrictConPat (noLocA inner)
  XPat (CoPat WpHole inner _) -> isStrictConPat (noLocA inner)
  LitPat{}                    -> True
  ListPat{}                   -> True
  ConPat (ConPatTc _ [] [] _ WpHole []) (L _ (RealDataCon dc)) _ ->
    not (isNewTyCon (dataConTyCon dc))
  _                           -> False

{- Note [Generated named codata projections in nominal tables]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The renamer makes one ordinary projection for each observation. The final
Core case pass can certify that projection. The earlier nominal pass needs
its table when it checks a function that calls the projection.

Use the named layout on the checked receiver TyCon and the exact typed match
to identify the projection. Require the local constructor, the uniform
receiver telescope and the unique observation slot. The match returns just
that slot. Keep the generated origin and its pattern-match checking policy.

This exception only admits a candidate to sourceTableTyCons. The evidence,
desugared Core, termination, visibility and rule checks still apply.
-}

-- | Recognize the typed projection of a uniform named codata observation.
isNamedCodataProjection :: Module -> Id -> [LMatch GhcTc (LHsExpr GhcTc)] -> Bool
isNamedCodataProjection here fun matches = isJust $ do
    guard (nameModule_maybe (idName fun) == Just here)
    (binders, [receiver], _) <- splitCoreSignature (varType fun)
    (tc, args) <- splitTyConApp_maybe receiver
    guard (nameModule_maybe (tyConName tc) == Just here &&
           eqTypes args (mkTyVarTys (binderVars binders)))
    let names = tyConNamedCodataObservations tc
    [selected] <- pure [i | (i, name) <- zip [0 :: Int ..] names, name == nameOccName (idName fun)]
    [L _ Match
      { m_pats = L _ [L _ (ConPat (ConPatTc _ [] [] _ WpHole [])
                               (L _ (RealDataCon con)) (PrefixCon _ fields))]
      , m_grhss = GRHSs _ (L _ (GRHS _ [] (L _ (HsVar _ (L _ result)))) :| [])
                         (L _ (EmptyLocalBinds _)) }] <- pure matches
    let selects i (L _ (VarPat _ (L _ field))) = i == selected && field == result
        selects i (L _ WildPat{})              = i /= selected
        selects _ _                           = False
    guard (nameModule_maybe (dataConName con) == Just here &&
           tyConDataCons tc == [con] && equalLength names fields &&
           and (zipWith selects [0..] fields))

{- Note [Unwrapping local worker-wrapper bindings]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A top-level function can delegate recursion to a local @let@ or @where@
worker, such as @sz n = go n where go Z = Z; go (S m) = S (go m)@ or
@addL x y = go x where go Z = y; go (S m) = S (go m)@.
'unwrapWorkerWrapper' recognises a single recursive worker invocation
@letrec worker = \w_params -> w_body in worker supplied@ and maps each
recursive call of @worker@ back to a self-call of the outer owner.

Three soundness invariants apply:
1. Every outer variable in @supplied@ must be distinct, so recursive calls
   cannot break aliasing invariants between repeated arguments.
2. No outer variable in @supplied@ may occur free in @worker_rhs@. A
   recursive call updates @w_params@, while a captured outer variable still
   holds the initial call argument. Aliasing them would produce unsound
   equations (for example @bug n = go n where go Z = n; go (S m) = go m@
   returns @S Z@ on @S Z@, not @Z@).
3. Outer parameters not in @supplied@ stay fixed across recursive calls and
   are recorded as @Left v@ slots in @arg_template@, while @w_params@ map
   to @Right j@ slots. Because no @supplied@ variable occurs free in
   @worker_rhs@, every free outer parameter in @w_body@ is directly in
   @terms@ and @init_aliases@ stays empty.
-}

nominalBindPrecheck :: Maybe Module -> HsBind GhcTc -> Maybe (Id, [TyVar], [TcEvBinds])
-- See Note [Stand-in for a reused definition] in GHC.Hs.Expr.
nominalBindPrecheck _ (VarBind { var_rhs = L _ (XExpr (ReusedDefinitionTc fun facts)) })
  = (fun, [], []) <$ guard (sf_has_equations facts)
nominalBindPrecheck codata_module binding = do
    (fun, _, body_tvs, evs, matches) <- sourceMatches codata_module binding
    guard (not (null matches) && not (hasPendingTypedSplice binding) && not (hasExprHole binding))
    (\pevs -> (fun, body_tvs, evs ++ concat pevs)) <$> traverse checkMatch matches
  where
    checkMatch (L _ Match{m_pats = L _ pats, m_grhss = GRHSs _ (L _ (GRHS _ [] _) :| []) (L _ local_binds)}) = do
      pevs <- concat <$> traverse checkPat pats
      levs <- checkLocalBinds local_binds
      pure (pevs ++ levs)
    checkMatch _ = Nothing
    checkLocalBinds (EmptyLocalBinds _) = Just []
    checkLocalBinds (HsValBinds _ (XValBindsLR (HsVBG grps _))) =
      concat <$> traverse (checkLocalBind . unLoc) (concatMap snd grps)
    checkLocalBinds _ = Nothing
    checkLocalBind (XHsBindsLR AbsBinds{abs_ev_vars = [], abs_ev_binds = levs
                                       , abs_exports = [ABE{abe_mono = mono, abe_wrap = WpHole}]
                                       , abs_binds = bs}) = do
      (bound, wrap_evs, lms) <- listToMaybe [fb | L _ b <- bs, Just fb <- [localFunBind b], (\(f, _, _) -> f == mono) fb]
      guard (bound == mono && not (null lms))
      m_evs <- concat <$> traverse checkMatch lms
      pure (levs ++ wrap_evs ++ m_evs)
    checkLocalBind b = do
      (_, wrap_evs, lms) <- localFunBind b
      guard (not (null lms))
      m_evs <- concat <$> traverse checkMatch lms
      pure (wrap_evs ++ m_evs)
    localFunBind FunBind{fun_ext = (wrap, []), fun_id = L _ f
                        , fun_matches = MG{mg_ext = MatchGroupTc{mg_origin = FromSource}, mg_alts = L _ lms}}
      | (tvs, rest) <- collectHsWrapBinders wrap
      , all isTyVar tvs
      , Just wrap_evs <- peelLocalEvLets rest
      = Just (f, wrap_evs, lms)
    localFunBind _ = Nothing
    peelLocalEvLets WpHole          = Just []
    peelLocalEvLets (WpLet ev)      = Just [ev]
    peelLocalEvLets (WpSubType w)   = peelLocalEvLets w
    peelLocalEvLets (WpCompose a b) = (++) <$> peelLocalEvLets a <*> peelLocalEvLets b
    peelLocalEvLets _               = Nothing
    checkPat (L _ p) = case p of
      ParPat _ inner -> checkPat inner
      SigPat _ inner _ -> checkPat inner
      AsPat _ _ inner -> checkPat inner
      -- See Note [Redundant bang patterns on constructor patterns].
      BangPat _ inner | isStrictConPat inner -> checkPat inner
      VarPat{} -> Just []; WildPat{} -> Just []; LitPat{} -> Just []
      ListPat _ ps -> concat <$> traverse checkPat ps
      TuplePat _ ps Boxed | length ps /= 1 -> concat <$> traverse checkPat ps
      XPat (ExpansionPat _ inner) -> checkPat (noLocA inner)
      XPat (CoPat WpHole inner _) -> checkPat (noLocA inner)
      ConPat (ConPatTc _ [] [] cevs WpHole []) (L _ (RealDataCon _)) details ->
        (cevs :) . concat <$> traverse checkPat (hsConPatArgs details)
      -- See Note [Expanding pattern synonyms in source tables].
      ConPat (ConPatTc _ [] [] cevs cwrap []) (L _ (PatSynCon ps)) details
        | let (_, req, exs, prov, _, _) = patSynSig ps
        , null req, null exs, null prov
        , isPureTyAppWrap cwrap ->
            (cevs :) . concat <$> traverse checkPat (hsConPatArgs details)
      _ -> Nothing
    isPureTyAppWrap WpHole          = True
    isPureTyAppWrap (WpTyApp _)     = True
    isPureTyAppWrap (WpCompose a b) = isPureTyAppWrap a && isPureTyAppWrap b
    isPureTyAppWrap _               = False

{- Note [The TERMINATING pragma]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A nominal source table normally needs a termination proof: size-change
termination (Note [Size-change termination] in GHC.Tc.Gen.SizeChange)
must accept its self-calls. Without a proof, the function has no equations
and stays opaque in types, as a partial def in Lean 4.

Under DependentTypes, the pragma {-# TERMINATING f #-} asserts that f
terminates, as the pragma of the same name does in Agda. GHC then publishes
the equations of f without the size-change check. Reduction in types then
relies on the reduction-depth limit, as Eisenberg's thesis (section 4.4.7)
describes: "GHC counts reduction steps and halts with an error message if
the count gets too high". A function that does not terminate gives a
reduction stack overflow, and GHC does not hang. A closed call of such a
function runs in the interpreter, which has no limit, so it does not
terminate either. See Note [No time limit for closed calls] in
GHC.Tc.Gen.ClosedEval.

Consistency does not depend on termination. The rows of a table come from
complete constructor splits: expandCaseDefaults expands a DEFAULT branch
into the missing constructors, and completeCase requires all of them. So the
equations are pairwise apart, as for the instances of an open type family.

The pragma changes only the termination check. Every other check of the
certifier still applies, so a function outside the certified fragment stays
opaque. The closure certifier for scope-indexed data reads the pragma too:
see Note [The TERMINATING pragma in the closure certifier] in
GHC.Tc.Gen.SourceClosure. For a mutual group, every member must carry the pragma. The renamer
records the names in tcg_terminating and accepts the pragma only at the top
level. Without DependentTypes the lexer does not know the pragma (Note
[Pragmas of DependentTypes] in GHC.Parser.Lexer), as in stock GHC. The
advisory totality report reads tcg_terminating and reports the function and
its callers as "total assuming TERMINATING" (flagged by -Wterminating-pragmas,
included in -Wtotality), because the pragma does not prove termination.
-}

{- Note [List literals in nominal source tables]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
With -fenable-rewrite-rules on, dsExplicitList desugars a non-empty list
literal such as [x] to a call of GHC.Internal.Base.build. unwrapBuildExpr
checks that the argument of build is a literal list algebra, so the
desugared body matches the nominal equations unless an active untrusted
rewrite rule targets the owner, a callee, or GHC.Internal.Base.build (or a
Core pass introduces a newly reached local binding with an active rule;
see Note [Withdrawing source tables after the Simplifier] in
GHC.Driver.Main.Passes).

Record GHC.Internal.Base.build in CheckedClosureSourceTableId rather than
marking the owner as FinalCoreSourceTable. sourceTableDependencies then
includes build for both local uses and downstream importers, so any rule
on build is still rejected with GHC-83605, while ordinary Simplifier
optimisations (such as worker/wrapper or inlining a mutually recursive
helper) do not cause post-Simplifier shape matching to withdraw the table.
-}

{- Note [Expanding pattern synonyms in source tables]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A function whose equations match or construct a pattern synonym @P@ desugars
to calls of the matcher @$mP@ and the builder @$bP@. Before
@compileCoreEquations@ runs, @sourceTableTyCons@ expands calls of eligible
@$mP@ and @$bP@ helpers directly from their Core definitions:

* Eligibility: @P@ must be a constraint-free, non-existential 'PatSyn'
  (no required theta, no existential type variables, and no provided theta).
  Matchers and builders marked @OPAQUE@, @NOINLINE@ (never active), or
  withheld stay unexpanded, so the caller stays opaque.
* Same-module vs. imported Core: same-module @$mP@ and @$bP@ bindings come
  from @tcg_binds@ (zonked read-only during early rounds); imported helpers
  come from @realIdUnfolding@ (at @-O1@/@-O2@) or from the
  @ghc.type-eval-bodies.v1@ interface field via @readRuleIfaceUnfolding@
  (at @-O0@; see Note [Type-level evaluation bodies in interfaces] in
  GHC.Iface.Make). Every expanded Core template must satisfy
  @sameTemplateType@.
* Soundness: when pattern-synonym helpers are present, expansion is bounded
  (at most 8 rounds and 4000 Core nodes before each expansion step),
  simplifies each step with @safeSimpleOptExpr@ and @pruneDeadNonRecLets@,
  and runs before @compileCoreEquations@ and @checkNominalCoreShapeWithSct@.
  Functions without pattern-synonym helpers bypass the expansion node cap
  so large ordinary functions keep their source tables.
  Partial matchers leave @patError@, strict builders leave explicit @Case@
  expressions, and uncertified view functions fail @matchGuardSpec@, so the
  existing nominal certifier rejects all unsound shapes automatically.
* Rewrite rules and interface retention: every expanded @$mP@ and @$bP@
  helper is recorded in 'CheckedClosureSourceTableId'. @installSourceTables@
  and @sourceTableDependencies@ check active rewrite rules on every helper
  (rejecting rules with GHC-83605) and keep local helpers alive in @mi_decls@
  for downstream importers.
-}

isPatSynHelperOcc :: OccName -> Bool
isPatSynHelperOcc = isJust . patSynHelperTargetOcc

patSynHelperTargetOcc :: OccName -> Maybe OccName
patSynHelperTargetOcc occ
  | isVarOcc occ
  , '$' : tag : rest@(c : _) <- occNameString occ
  , tag == 'm' || tag == 'b'
  , isUpper c || c == ':'
  = Just (mkDataOcc rest)
  | otherwise = Nothing

-- | Return the certified owner tables, the Maybe SCC owners, and any staged
-- Maybe SCC owners that did not pass the final check. The sets use family names.
sourceTableTyCons :: BindingCore -> Bool -> Bool -> LHsBinds GhcTc -> TcM ([(Id, TyCon)], NameSet, NameSet)
sourceTableTyCons core_of local final_exports raw_binds = do
    let binds = unpackSourceBinds raw_binds
    dep_types <- xoptM LangExt.DependentTypes
    strict <- xoptM LangExt.Strict
    rules <- goptM Opt_EnableRewriteRules
    dflags <- getDynFlags
    env <- getGblEnv
    -- See Note [The TERMINATING pragma].
    terminating <- readTcRef (tcg_terminating env)
    let asserted owner = dep_types && idName owner `elemNameSet` terminating
    let generates_code = backendGeneratesCode (backend dflags)
        produces_iface = gopt Opt_WriteInterface dflags || not (isOneShot (ghcMode dflags))
        no_code_final = not generates_code && final_exports && produces_iface &&
                        gopt Opt_WriteSourceEquations dflags &&
                        not (gopt Opt_WriteIfSimplifiedCore dflags) &&
                        not (gopt Opt_Hpc dflags)
        checks_final_core = generates_code || no_code_final
        prepare = safeSimpleOptExpr (initSimpleOpts dflags)
    units <- hsc_units <$> getTopEnv
    (visible_rules, unloaded_rules, local_rules, build_clean, mb_build_name) <- if rules && checks_final_core
      then do
        visible <- visibleSourceMethodRules env
        unloaded <- unloadedSourceRuleHeads env
        let local_r = sourceRuleOwners (tcg_rules env)
        build_ready <- isBootModuleReady gHC_INTERNAL_BASE
        build_name <- lookupOrig gHC_INTERNAL_BASE (mkVarOcc "build")
        mb_build <- if build_ready then tcLookupIdMaybe build_name else pure Nothing
        let ok = build_ready && not (build_name `elemNameSet` local_r) &&
                 not (build_name `elemNameSet` unloaded) && maybe True (not . hasSourceMethodRule visible) mb_build
        pure (Just visible, unloaded, local_r, ok, if build_ready then Just build_name else Nothing)
      else pure (Nothing, emptyNameSet, emptyNameSet, False, Nothing)

    let bind_owners = concatMap (collectHsBindBinders CollNoDictBinders . unLoc) raw_binds
        local_names = mkNameSet (map idName bind_owners)
        isBuiltin v | Just m <- nameModule_maybe (idName v), moduleUnitId m == ghcInternalUnitId =
                        occNameString (nameOccName (idName v)) `elem` ["build", "absurd"]
                    | otherwise = False
        calleeClean c = not (idName c `elemNameSet` local_rules) &&
          (if finalCoreMapperOwner c
             then maybe True (\vis -> isNothing (finalCoreRuleConflict units vis unloaded_rules local_rules c)) visible_rules
             else not (idName c `elemNameSet` unloaded_rules) && not (maybe False (`hasSourceMethodRule` c) visible_rules))
        -- See Note [Expanding pattern synonyms in source tables].
        local_ps_binds = mkNameEnv
          [ (idName bndr, (bndr, b))
          | b <- tcg_binds env
          , bndr <- collectHsBindBinders CollNoDictBinders (unLoc b)
          , isPatSynHelperOcc (nameOccName (idName bndr)) ]
        ps_is_eligible ps =
          let (_, req, exs, prov, _, _) = patSynSig ps
          in null req && null exs && null prov
        ps_owns_helper ps nm =
          let (m, _, _) = patSynMatcher ps
          in m == nm || maybe False (\(b, _, _) -> b == nm) (patSynBuilder ps)
        is_ps_withheld_or_opaque v =
          isOpaquePragma (idInlinePragma v)
          || isNeverActive (idInlineActivation v)
          || case idDetails v of
               WithheldBodyId           -> True
               UninterpTableId _ _ True -> True
               _                        -> False
        lookupEligiblePatSynHelper v
          | not (isNonCoVarId v) || not (isExternalName (idName v)) = pure Nothing
          | Just ps_occ <- patSynHelperTargetOcc (nameOccName (idName v))
          , Just mod <- nameModule_maybe (idName v) =
              if mod == tcg_semantic_mod env
                then pure $ find (\ps -> ps_owns_helper ps (idName v) && ps_is_eligible ps) (tcg_patsyns env)
                else do
                  ps_name <- lookupOrig mod ps_occ
                  mb_thing <- tryTcDiscardingErrs (pure Nothing) (Just <$> tcLookupGlobal ps_name)
                  pure $ case mb_thing of
                    Just (AConLike (PatSynCon ps))
                      | ps_owns_helper ps (idName v) && ps_is_eligible ps -> Just ps
                    _ -> Nothing
          | otherwise = pure Nothing
    ps_cache_ref <- newTcRef emptyNameEnv
    let fetchPatSynHelperCore v = do
          cache <- readTcRef ps_cache_ref
          case lookupNameEnv cache (idName v) of
            Just res -> pure res
            Nothing -> do
              res <- load_core
              updTcRef ps_cache_ref (\m -> extendNameEnv m (idName v) res)
              pure res
          where
            load_core = do
              mb_ps <- lookupEligiblePatSynHelper v
              case mb_ps of
                Nothing -> pure Nothing
                Just _
                  | nameModule_maybe (idName v) == Just (tcg_semantic_mod env) ->
                      case lookupNameEnv local_ps_binds (idName v) of
                        Nothing -> pure Nothing
                        Just (bndr_id, b)
                          | hasPendingTypedSplice b || hasExprHole b -> pure Nothing
                          | otherwise -> do
                              let v_cur = case lookupTypeEnv (tcg_type_env env) (idName v) of
                                            Just (AnId actual) -> actual
                                            _                  -> bndr_id
                              if is_ps_withheld_or_opaque v_cur || is_ps_withheld_or_opaque bndr_id
                                 || (rules && not (calleeClean v_cur))
                                then pure Nothing
                                else tryTcDiscardingErrs (pure Nothing) $ do
                                  zb <- if final_exports then pure b else do
                                    (_, _, [zb'], _, _, _, _) <- withReadOnlyFinalZonk $
                                      zonkTopDecls emptyBag [b] [] [] [] []
                                    pure zb'
                                  mb_body <- core_of zb v_cur
                                  pure $ case mb_body of
                                    Just body | sameTemplateType (exprType body) (idType v_cur) -> Just body
                                    _ -> Nothing
                  | otherwise -> do
                      v_cur <- currentImportedId env v
                      if is_ps_withheld_or_opaque v_cur || (rules && not (calleeClean v_cur))
                        then pure Nothing
                        else case maybeUnfoldingTemplate (realIdUnfolding v_cur) of
                          Just body | sameTemplateType (exprType body) (idType v_cur) -> pure (Just body)
                          _ -> readRuleIfaceUnfolding v_cur
        find_ps_helpers = exprSomeFreeVarsList
          (\v -> isNonCoVarId v && isExternalName (idName v) && isPatSynHelperOcc (nameOccName (idName v)))
        -- Top-level pattern-synonym matchers and builders have closed Core
        -- bodies and may be GlobalIds (imported) or LocalIds (same-module).
        -- CoreSubst.substExpr skips GlobalIds, so replace by external Name
        -- and let 'prepare' freshen binders during simplification.
        subst_ps_helpers :: NameEnv Core.CoreExpr -> Core.CoreExpr -> Core.CoreExpr
        subst_ps_helpers rep_env = go_e
          where
            go_e e = case e of
              Core.Var v
                | isExternalName (idName v)
                , Just body <- lookupNameEnv rep_env (idName v) -> body
              Core.App f a                    -> Core.App (go_e f) (go_e a)
              Core.Lam b body                 -> Core.Lam b (go_e body)
              Core.Let (Core.NonRec b r) body -> Core.Let (Core.NonRec b (go_e r)) (go_e body)
              Core.Let (Core.Rec prs) body    -> Core.Let (Core.Rec [(b, go_e r) | (b, r) <- prs]) (go_e body)
              Core.Case s b ty alts           -> Core.Case (go_e s) b ty [Core.Alt con bs (go_e r) | Core.Alt con bs r <- alts]
              Core.Cast x co                  -> Core.Cast (go_e x) co
              Core.Tick t x                   -> Core.Tick t (go_e x)
              Core.Pack p w x                 -> Core.Pack p w (go_e x)
              Core.Unpack w p s b             -> Core.Unpack w p (go_e s) (go_e b)
              _                               -> e
        float_bool_case :: Core.CoreExpr -> Core.CoreExpr
        float_bool_case = go_e
          where
            go_e e = case e of
              Core.Case (Core.Case s b1 ty1 alts1) b2 ty2 alts2
                | ty1 `eqType` boolTy
                , let outer_fvs = exprsFreeVars [r | Core.Alt _ _ r <- alts2] `unionVarSet` tyCoVarsOfType ty2
                , not (b1 `elemVarSet` outer_fvs)
                , not (b2 `elemVarSet` outer_fvs)
                , Just alts' <- traverse (match_arm outer_fvs alts2) alts1
                -> Core.Case (go_e s) b1 ty2 alts'
              Core.App f a                    -> Core.App (go_e f) (go_e a)
              Core.Lam b body                 -> Core.Lam b (go_e body)
              Core.Let (Core.NonRec b r) body -> Core.Let (Core.NonRec b (go_e r)) (go_e body)
              Core.Let (Core.Rec prs) body    -> Core.Let (Core.Rec [(b, go_e r) | (b, r) <- prs]) (go_e body)
              Core.Case s b ty alts           -> Core.Case (go_e s) b ty [Core.Alt con bs (go_e r) | Core.Alt con bs r <- alts]
              Core.Cast x co                  -> Core.Cast (go_e x) co
              Core.Tick t x                   -> Core.Tick t (go_e x)
              Core.Pack p w x                 -> Core.Pack p w (go_e x)
              Core.Unpack w p s b             -> Core.Unpack w p (go_e s) (go_e b)
              _                               -> e
            match_arm outer_fvs alts2 (Core.Alt con bs rhs1)
              | not (any (`elemVarSet` outer_fvs) bs)
              , Core.Var dc_id <- stripTicksE isSourceBreakpoint rhs1
              , Just dc <- isDataConId_maybe dc_id
              , dc == trueDataCon || dc == falseDataCon
              , Just (Core.Alt _ [] rhs2) <- findAlt (Core.DataAlt dc) alts2
              = Just (Core.Alt con bs (go_e rhs2))
              | otherwise = Nothing
        expandPatSynCalls :: Core.CoreExpr -> TcM (Maybe (Core.CoreExpr, [Name]))
        expandPatSynCalls = go (8 :: Int) emptyNameSet
          where
            go !n acc expr = case find_ps_helpers expr of
              [] -> pure (Just (expr, nameSetElemsStable acc))
              hs
                | n <= 0 -> pure Nothing
                | exprWeightExceeds 4000 (const 1) expr -> pure Nothing
                | otherwise -> do
                    mb_pairs <- forM hs $ \h -> fmap (h,) <$> fetchPatSynHelperCore h
                    case sequence mb_pairs of
                      Nothing -> pure Nothing
                      Just pairs -> do
                        let rep_env = mkNameEnv [(idName h, stripTicksE isSourceBreakpoint body) | (h, body) <- pairs]
                            clean_e = stripTicksE isSourceBreakpoint expr
                            stepped = pruneDeadNonRecLets (prepare (float_bool_case (prepare (subst_ps_helpers rep_env clean_e))))
                            acc'    = extendNameSetList acc (map (idName . fst) pairs)
                        go (n - 1) acc' stepped

    prepared <- fmap catMaybes $ forM binds $ \bind -> case readEmbSpec (unLoc bind) of
      Just emb@(EmbSpec fun _ _ _ _ emb_tys call_ids) -> do
        let call_name_set = mkNameSet (map idName call_ids)
            emb_calls = [ o | o <- bind_owners, o /= fun
                            , idName o `elemNameSet` call_name_set ||
                              any (\tc -> let tn = tyConName tc in
                                     maybe False (\to -> nameModule_maybe (idName o) == nameModule_maybe tn && nameOccName (idName o) == to)
                                           (sourceTableTermOcc (nameOccName tn)))
                                  (nonDetEltsUniqSet (tyConsOfTypes (map expandTypeSynonyms emb_tys))) ]
        pure (Just (fun, Left (emb, emb_calls), emb_calls))
      Nothing -> case nominalBindPrecheck (Just (tcg_semantic_mod env)) (unLoc bind) of
        Nothing -> pure Nothing
        Just (fun, _, evs) -> do
          ty <- liftZonkM (zonkTcType (varType fun))
          if any isMetaTyVar (tyCoVarsOfTypeList ty)
             || not (isJust (splitCoreSignature ty) || isJust (charCaseResultType ty))
            then pure Nothing else do
            clean <- allM emptyEvidence evs
            if not clean then pure Nothing else do
              zonked_bind <- if final_exports then pure bind else do
                let orig_for_zonk = case unLoc bind of
                      XHsBindsLR AbsBinds{abs_exports = [abe]} ->
                        fromMaybe bind $ find (\orig_b -> case unLoc orig_b of
                          XHsBindsLR orig_abs -> any (\e -> idName (abe_poly e) == idName (abe_poly abe)) (abs_exports orig_abs)
                          _ -> False) raw_binds
                      _ -> bind
                (_, _, [zb], _, _, _, _) <- withReadOnlyFinalZonk $ zonkTopDecls emptyBag [orig_for_zonk] [] [] [] []
                pure $ case unLoc zb of
                  XHsBindsLR zb_abs@AbsBinds{abs_exports = exports@(_ : _ : _)}
                    | Just abe' <- find (\e -> idName (abe_poly e) == idName fun) exports ->
                        L (getLoc zb) (XHsBindsLR (zb_abs { abs_exports = [abe'] }))
                  _ -> zb
              let owner = setIdType fun ty
              mb_rhs <- core_of zonked_bind owner
              case mb_rhs of
                Nothing -> pure Nothing
                Just rhs -> do
                  mb_expanded <- expandPatSynCalls (prepare rhs)
                  case mb_expanded of
                    Nothing -> pure Nothing
                    Just (expanded_rhs, ps_helpers) -> do
                      rewritten <- rewriteCertifiedDictCalls env expanded_rhs
                      let opt_rhs = prepare rewritten
                          -- A constructor wrapper is not a callee. 'conAppFields'
                          -- checks its application. See Note [Constructors with
                          -- an equality specification in tables] and Note
                          -- [Retained constructors in character case results]
                          -- in GHC.Core.CharCase.
                          callees = exprSomeFreeVarsList
                            (\v -> isId v && isExternalName (idName v) && idName v /= idName owner &&
                                   not (v `hasKey` patErrorIdKey) && isNothing (isDataConId_maybe v) && not (isBuiltin v))
                            opt_rhs
                      pure (Just (owner, Right (rhs, opt_rhs, callees, ps_helpers), callees))

    structural <- if local && not strict
      then fmap catMaybes $ forM prepared $ \(owner, payload, _) -> case payload of
        Right (_, opt_rhs, [], []) -> do
          let tryRev = do
                sig <- constructorCaseType (varType owner); guard (isBinaryListCase sig)
                cct <- compileCoreEquations ((defaultCoreSpec (const True))
                         { ccs_allow_tail_self = True, ccs_allow_accum_self = True, ccs_check_kind_public = False }) owner opt_rhs
                cct <$ guard (isValidReverseWorkerTable cct)
              tryStruct = do
                sig <- constructorCaseType (varType owner); guard (isTwoStructuralCase sig)
                cct <- compileStructuralCore (const True) owner opt_rhs
                cct <$ guard (lengthIs (cct_rows cct) 3)
          maybe (pure Nothing) (\cct -> Just . (owner,) <$> publishCompiledTable owner cct) (tryStruct <|> tryRev)
        _ -> pure Nothing
      else pure []

    let struct_names = mkNameSet (map (idName . fst) structural)
        remaining = [c | c@(f, _, _) <- prepared, not (idName f `elemNameSet` struct_names)]
        cand_names = extendNameSetList struct_names [idName f | (f, _, _) <- remaining]
        -- See Note [Maybe result continuations in nominal source SCCs].
        installed_maybe_tables
          | dep_types && final_exports && any isMaybeResultCompanion (tcg_tcs env) =
              mkNameSet [ tyConName table
                        | group <- maybeResultSourceSccs staged_owner_tables
                        , table <- group, not (isMaybeResultCompanion table) ]
          | otherwise = emptyNameSet
        staged_owner_tables =
          mapMaybe (\owner -> sourceTableOccurrence env owner >>= sourceTableId_maybe) bind_owners
        stagedMaybeOwner owner = not (isEmptyNameSet installed_maybe_tables) && fromMaybe False (do
          table <- sourceTableOccurrence env owner >>= sourceTableId_maybe
          pure (tyConName table `elemNameSet` installed_maybe_tables))
        -- See Note [Certifying imported callees during source-table construction].
        lookupCallee checked actual = do
          let current = case lookupTypeEnv (tcg_type_env env) (idName actual) of
                Just (AnId fun) | fun == actual -> sourceTableId_maybe fun; _ -> Nothing
          (actual', table) <-
            if idName actual `elemNameSet` local_names
              then pure (actual, snd <$> find ((== actual) . fst) checked)
              else if nameModule_maybe (idName actual) == Just (tcg_semantic_mod env)
                then pure (actual, current)
                else do
                  cur <- currentImportedId env actual
                  pure (cur, sourceTableId_maybe cur)
          -- See Note [Certifying imported record selectors].
          ty <- liftZonkM (zonkTcType (fst (recordSelectorTypeAtMany actual')))
          pure (table >>= \fam -> (actual', fam) <$ guard (matchesSourceFamilyKind ty fam && tyConArity fam > 0))
        attachCheckedHelpers owner table ps_hs used_build =
          let extra_hs = nameSetElemsStable $ mkNameSet $
                ps_hs ++ [bn | Just bn <- [mb_build_name], rules && used_build]
          in if null extra_hs
               then owner
               else setIdDetails owner (CheckedClosureSourceTableId (idName owner) table extra_hs)
        certifyNominal callee_pairs owner raw_rhs opt_rhs ps_hs = do
          let owner_clean = isDefaultInlinePragma (idInlinePragma owner) && calleeClean owner && all (calleeClean . fst) callee_pairs
              -- See Note [List literals in nominal source tables].
              allow_build = not rules || (checks_final_core && build_clean && owner_clean)
              spec = (defaultCoreSpec (const True))
                { ccs_helper = (`lookup` callee_pairs), ccs_predicate = (`lookup` callee_pairs)
                , ccs_allow_build = allow_build
                , ccs_allow_zero_cases = not strict, ccs_allow_empty_root = dep_types && not strict
                , ccs_allow_tail_self = dep_types && not strict, ccs_allow_sct_self = dep_types && not strict
                , ccs_allow_top_apply = dep_types && not strict, ccs_allow_guard = dep_types && not strict
                , ccs_allow_call_self = True, ccs_check_kind_public = False }
          case compileCoreEquations spec owner opt_rhs >>= checkNominalCoreShapeWithSct strict (not (asserted owner)) of
            Just cct -> do
              mb_pub <- case if final_exports then sourceTableOccurrence env owner >>= sourceTableId_maybe else Nothing of
                Just existing -> pure (Just (existing, []))
                Nothing       -> publishCompiledWithGuard owner cct
              case mb_pub of
                Nothing -> pure Nothing
                Just (table, _)
                  | final_exports && not (publicTableTypes env table) -> pure Nothing
                  | otherwise ->
                      pure $ Just (attachCheckedHelpers owner table ps_hs (cct_used_build cct), table)
            Nothing
              | null callee_pairs, isJust (charCaseResultType (varType owner)) -> do
                  mb_ch <- if null ps_hs then publishCertifiedCharacter owner raw_rhs else pure Nothing
                  mb_ch' <- case mb_ch of
                    Just _  -> pure mb_ch
                    Nothing -> publishCertifiedCharacter owner opt_rhs
                  case mb_ch' of
                    Just (o, tbl) | not final_exports || publicTableTypes env tbl ->
                      pure (Just (attachCheckedHelpers o tbl ps_hs False, tbl))
                    _ -> pure Nothing
              | otherwise -> pure Nothing
        mkPlaceholderFamily owner = case splitCoreSignature (varType owner) of
          Nothing -> pure Nothing
          Just (tele, domains, result) -> do
            (renaming, quantifiers) <- freshenTyVarBndrs (binderVars tele)
            let kind_binders = zipWith mkNamedTyConBinder (map binderFlag tele) quantifiers
                instantiate  = substTyUnchecked renaming . expandTypeSynonyms
            operands <- mapM (freshSysTyVar "arg" . instantiate) domains
            fam_name <- newImplicitBinder (idName owner) mkSourceTableOcc
            let hdr      = kind_binders ++ mkAnonTyConBinders operands
                inst_res = instantiate result
                ph_tc    = mkFamilyTyCon fam_name (mkTyConKindWithMatchability unmatchableDataConTy hdr inst_res)
                             hdr 0 inst_res Nothing (ClosedTypeFamilyTyCon CTF_Abstract) Nothing NotInjective
            pure (Just ph_tc)
        certifyMutualScc checked group
          | strict || not dep_types = pure ([], False)
          | otherwise = do
              let extract_mem (o, Right (raw_r, opt_r, cs, ps_hs), _) = Just (o, raw_r, opt_r, cs, ps_hs)
                  extract_mem _                                       = Nothing
                  extract_emb (o, Left (emb, cs), _)                  = Just (o, emb, cs)
                  extract_emb _                                       = Nothing
              case traverse extract_mem group of
                Nothing -> case traverse extract_emb group of
                  Just emb_members -> certifyMutualEmbScc checked emb_members
                  Nothing          -> pure ([], False)
                Just members -> do
                  let group_set = mkNameSet [idName o | (o, _, _, _, _) <- members]
                      ext_callees = nubBy (\a b -> idName a == idName b)
                                      [c | (_, _, _, cs, _) <- members, c <- cs, not (idName c `elemNameSet` group_set)]
                  resolved_ext <- traverse (lookupCallee checked) ext_callees
                  mb_phs <- traverse (\(o, _, _, _, _) -> mkPlaceholderFamily o) members
                  case (sequence resolved_ext, sequence mb_phs) of
                    (Just ext_pairs, Just ph_tcs) -> do
                      let peer_pairs = [(o, ph) | ((o, _, _, _, _), ph) <- zip members ph_tcs]
                          all_helpers = peer_pairs ++ ext_pairs
                          owners_clean = all (\(o, _, _, _, _) -> isDefaultInlinePragma (idInlinePragma o) && calleeClean o) members &&
                                         all (calleeClean . fst) ext_pairs
                          allow_build = not rules || (checks_final_core && build_clean && owners_clean)
                          spec = (defaultCoreSpec (const True))
                            { ccs_helper = (`lookup` all_helpers), ccs_allow_build = allow_build
                            , ccs_allow_zero_cases = True, ccs_allow_empty_root = True
                            , ccs_allow_tail_self = True, ccs_allow_sct_self = True
                            , ccs_allow_top_apply = True, ccs_allow_guard = False
                            , ccs_allow_call_self = True, ccs_check_kind_public = False }
                          mb_ccts = [ compileCoreEquations spec o opt_r >>= checkNominalCoreShapeWithSct False False
                                    | (o, _, opt_r, _, _) <- members ]
                      let staged_maybe = any (\(o, _, _, _, _) -> stagedMaybeOwner o) members
                      case if staged_maybe then Nothing else sequence mb_ccts of
                        Just ccts | all (\(o, _, _, _, _) -> asserted o) members
                                    || checkMutualSizeChangeTermination (zip ph_tcs ccts) -> do
                          mb_raw_pubs <- zipWithM (\(o, _, _, _, _) cct ->
                            case if final_exports then sourceTableOccurrence env o >>= sourceTableId_maybe else Nothing of
                              Just existing -> pure (Just (existing, []))
                              Nothing       -> publishCompiledWithGuard o cct) members ccts
                          case sequence mb_raw_pubs of
                            Just raw_pubs | all (null . snd) raw_pubs -> do
                              let raw_tcs   = map fst raw_pubs
                                  subst_env = mkNameEnv (zip (map tyConName ph_tcs) tied_tcs ++ zip (map tyConName raw_tcs) tied_tcs)
                                  subst_tc tc = fromMaybe tc (lookupNameEnv subst_env (tyConName tc))
                                  tied_tcs  = map (rebuildSourceFamilyWith subst_tc) raw_tcs
                              if final_exports && not (all (publicTableTypes env) tied_tcs)
                                then pure ([], False)
                                else pure ([ (attachCheckedHelpers o tbl ps_hs (cct_used_build cct), tbl)
                                           | ((o, _, _, _, ps_hs), cct, tbl) <- zip3 members ccts tied_tcs ], False)
                            _ -> pure ([], False)
                        Nothing
                          | all (\(_, _, _, _, ps_hs) -> null ps_hs) members ->
                              (, True) <$> certifyMaybeScc ext_pairs [(o, rhs) | (o, _, rhs, _, _) <- members]
                          | otherwise -> pure ([], False)
                        _ -> pure ([], False)
                    _ -> pure ([], False)
        -- See Note [Mutually recursive large eliminations].
        certifyMutualEmbScc checked emb_members = do
          fam_envs <- tcGetFamInstEnvs
          let group_set = mkNameSet [idName o | (o, _, _) <- emb_members]
              ext_callees = nubBy (\a b -> idName a == idName b)
                              [c | (_, _, cs) <- emb_members, c <- cs, not (idName c `elemNameSet` group_set)]
          resolved_ext <- traverse (lookupCallee checked) ext_callees
          mb_preps <- traverse (\(_, emb, _) -> prepareEmbMember fam_envs strict emb) emb_members
          case (sequence resolved_ext, sequence mb_preps) of
            (Just ext_pairs, Just preps) -> do
              let ph_tcs      = map pe_placeholder preps
                  peer_pairs  = [(pe_fun p, pe_placeholder p) | p <- preps]
                  all_callees = peer_pairs ++ ext_pairs
              mb_br_lists <- traverse (compileEmbMember fam_envs env EmbMutualSct all_callees) preps
              case sequence mb_br_lists of
                Just br_lists
                  | let inst_brs = zipWith (\p brs -> map ($ pe_placeholder p) brs) preps br_lists
                  , all (asserted . pe_fun) preps || checkMutualEmbSct ph_tcs inst_brs -> do
                      let mb_existings =
                            [ if final_exports then sourceTableOccurrence env (pe_fun p) >>= sourceTableId_maybe else Nothing
                            | p <- preps ]
                      tied_tcs <- case sequence mb_existings of
                        Just existings -> pure existings
                        Nothing -> do
                          raw_tcs <- zipWithM (\p brs -> makeSourceFamily (varName (pe_fun p)) (pe_binders p) (pe_res_kind p) brs)
                                              preps br_lists
                          let subst_env = mkNameEnv (zip (map tyConName ph_tcs) tied ++ zip (map tyConName raw_tcs) tied)
                              subst_tc tc = fromMaybe tc (lookupNameEnv subst_env (tyConName tc))
                              tied = map (rebuildSourceFamilyWith subst_tc) raw_tcs
                          pure tied
                      let exported = availsToNameSet (tcg_exports env)
                      -- See Note [Export lists and published tables].
                      if final_exports &&
                         (not (all ((`elemNameSet` exported) . idName . pe_fun) preps) ||
                          not (all (null . unexportedLargeElimCallees env exported) tied_tcs))
                        then pure ([], False)
                        else pure (zip (map pe_fun preps) tied_tcs, False)
                _ -> pure ([], False)
            _ -> pure ([], False)
        certifyMaybeScc ext_pairs original = do
          let owners = map fst original
          lifted <- liftSccMaybeCase original
          case lifted of
            Nothing -> pure []
            Just (rewritten, continuation) -> do
              let members = rewritten ++ [continuation]
              placeholders <- traverse (mkPlaceholderFamily . fst) members
              case sequence placeholders of
                Nothing -> pure []
                Just phs -> do
                  let spec = (defaultCoreSpec (const True))
                        { ccs_helper = (`lookup` (zip (map fst members) phs ++ ext_pairs))
                        , ccs_allow_zero_cases = True, ccs_allow_empty_root = True
                        , ccs_allow_tail_self = True, ccs_allow_sct_self = True
                        , ccs_allow_top_apply = True, ccs_allow_call_self = True
                        , ccs_check_kind_public = False }
                      compile (o, rhs) = compileCoreEquations spec o rhs >>= checkNominalCoreShapeWithSct False False
                  case traverse compile members of
                    Just ccts | all (not . cct_used_build) ccts
                              , checkMutualSizeChangeTermination (zip phs ccts) -> do
                      raw <- zipWithM (publishCompiledWithGuard . fst) members ccts
                      pure $ fromMaybe [] $ do
                        raw_pubs <- sequence raw
                        guard (all (null . snd) raw_pubs)
                        let raw_tcs = map fst raw_pubs
                            subst t = fromMaybe t (lookupNameEnv tied (tyConName t))
                            tables = map (rebuildSourceFamilyWith subst) raw_tcs
                            tied = mkNameEnv (zip (map tyConName phs) tables)
                            staged = map (lookupTypeEnv (tcg_type_env env) . tyConName) tables
                            staged_owners = map installedOwnerTable owners
                        guard (singleSourceScc tables)
                        when final_exports (guard (all (publicTableTypes env) tables))
                        unless (all isNothing staged && all isNothing staged_owners) $
                          guard (and (zipWith sameTableName tables staged_owners) &&
                                 matchesStagedMaybeScc (zip tables ccts) staged &&
                                 matchesStagedMaybeScc (zip tables ccts) (map (fmap ATyCon) staged_owners))
                        pure (zip owners tables)
                    _ -> pure []
        installedOwnerTable owner = sourceTableOccurrence env owner >>= \fn -> case idDetails fn of
          SourceTableId _ table NominalSourceTable -> Just table
          _ -> Nothing
        sameTableName table = maybe False ((== tyConName table) . tyConName)
        sccs = stronglyConnCompFromEdgedVerticesUniq
          [ DigraphNode cand (idName owner) [idName c | c <- cs, idName c `elemNameSet` cand_names]
          | cand@(owner, _, cs) <- remaining ]
        stepScc (available, checked, maybe_names) (AcyclicSCC (owner, payload, cs))
          | not (stagedMaybeOwner owner)
          , all (\f -> not (idName f `elemNameSet` cand_names) || idName f `elemNameSet` available) cs = do
              mb_tbl <- case payload of
                Left (emb, emb_calls) -> do
                  fam_envs <- tcGetFamInstEnvs
                  certifyEmbSpec fam_envs strict final_exports env (fmap (fmap snd) . lookupCallee checked) emb_calls emb
                Right (raw_rhs, opt_rhs, callees, ps_hs) -> do
                  resolved <- traverse (lookupCallee checked) callees
                  maybe (pure Nothing) (\pairs -> certifyNominal pairs owner raw_rhs opt_rhs ps_hs) (sequence resolved)
              pure $ case mb_tbl of
                Nothing        -> (available, checked, maybe_names)
                Just e@(fn, _) -> (extendNameSet available (idName fn), checked ++ [e], maybe_names)
          | otherwise = pure (available, checked, maybe_names)
        stepScc (available, checked, maybe_names) (CyclicSCC group)
          | all (\(_, _, cs) -> all (\f -> idName f `elemNameSet` grp_set || not (idName f `elemNameSet` cand_names) || idName f `elemNameSet` available) cs) group
          = do
              (new_entries, has_continuation) <- certifyMutualScc checked group
              let new_names | has_continuation = extendNameSetList maybe_names (map (tyConName . snd) new_entries)
                            | otherwise = maybe_names
              if null new_entries
                then pure (available, checked, maybe_names)
                else pure (extendNameSetList available (map (idName . fst) new_entries),
                           checked ++ new_entries, new_names)
          | otherwise = pure (available, checked, maybe_names)
          where
            grp_set = mkNameSet [idName o | (o, _, _) <- group]
    (_, tables, maybe_names) <- foldM stepScc (struct_names, structural, emptyNameSet) sccs
    pure (tables, maybe_names, installed_maybe_tables `minusNameSet` maybe_names)

{- Note [Maybe result continuations in nominal source SCCs]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
This retry changes only the Core expression that the source checker reads.
It replaces one tail case on a peer call with one saturated call to a
private continuation. The continuation matches its first argument. Inlining
that argument gives the original scrutinee at the original demand point.
The two explicit, disjoint Maybe alternatives keep their original bodies.
The continuation takes only lifted, unrestricted local captures. Use Core
Ids for the capture list and for the replacement, so shadowing is safe.

The continuation is a member of the same size-change check as the source
owners. The peer call stays in a continuation operand. The call collector
visits operands and the continuation rows, and sees all recursive calls.
The retry uses no guarded or build rules. All members must pass. If any
table is already installed in the final pass, the complete group must match
the recompiled tables before any member can be reused.

The permanent installer adds each private continuation to 'tcg_tcs' with
its owners. The ordered stage defers their installation together. The
other early callers can register ordinary tables and continuations in a
temporary environment. Discarding that environment discards both. Final
zonking retains 'tcg_tcs'. It also restores the staged details of each
owner. Use the local TyCon list to skip discovery when there is no
continuation. Recover the staged group from the owners' equation edges.
The final check still looks up every group member in the type environment.
An absent entry or different equations reject the whole staged group.
A reduction through the continuation also requires its exact source owner
and the normal rule checks. The local synthetic-table fallback does not
apply to the continuation.
-}

-- | Give one tail Maybe case its own source checker input.
-- See Note [Maybe result continuations in nominal source SCCs].
liftSccMaybeCase :: [(Id, Core.CoreExpr)]
                 -> TcM (Maybe ([(Id, Core.CoreExpr)], (Id, Core.CoreExpr)))
liftSccMaybeCase members = case candidates of
    [(owner, binder, scrut, result, alts, captures)] -> do
      name <- newImplicitBinder (idName owner) maybeResultOcc
      arg <- mkSysLocalM (fsLit "scrut") ManyTy (varType binder)
      let params = arg : captures
          body = Core.mkLams params (Core.Case (Core.Var arg) binder result alts)
          helper = mkLocalId name ManyTy (exprType body)
          replace e | isJust (candidate owner e) =
            pure (Core.mkApps (Core.Var helper) (scrut : map Core.Var captures))
          replace e = pure e
          rewrite (o, rhs)
            | o == owner = (o, runIdentity (mapSourceTailCases replace rhs))
            | otherwise = (o, rhs)
      pure (Just (map rewrite members, (helper, body)))
    _ -> pure Nothing
  where
    member_ids = mkVarSet (map fst members)
    candidates = concat
      [ getConst (mapSourceTailCases (\e -> Const (maybeToList (candidate owner e))) rhs)
      | (owner, rhs) <- members ]

    candidate owner (Core.Case scrut binder result
                     alts@[Core.Alt (Core.DataAlt no) [] _, Core.Alt (Core.DataAlt yes) [field] _]) = do
      guard (isExternalName (idName owner))
      ([], _, owner_result) <- splitCoreSignature (varType owner)
      (Core.Var peer, args) <- pure (Core.collectArgs scrut)
      guard (peer /= owner && peer `elemVarSet` member_ids)
      ([], domains, peer_result) <- splitCoreSignature (varType peer)
      (tc, [payload]) <- caseDatatype peer_result
      guard (tc == maybeTyCon && no == nothingDataCon && yes == justDataCon &&
             isId field && varType field `eqType` payload &&
             varType binder `eqType` peer_result && result `eqType` owner_result &&
             not (any Core.isTyCoArg args) && eqTypes domains (map exprType args))
      let as_case = Core.Case (Core.Var binder) binder result alts
          captures = exprSomeFreeVarsList (\v -> v /= binder && not (isExternalName (varName v))) as_case
          captured v = isId v && not (isJoinId v) && isManyTy (idMult v) && definitelyLiftedType (varType v)
          bodies = [e | Core.Alt _ _ e <- alts]
      guard (not (binder `elemVarSet` exprsFreeVars bodies) && all captured captures)
      pure (owner, binder, scrut, result, alts, captures)
    candidate _ _ = Nothing

-- | Visit computed cases at the tail of ordinary Core decision-tree arms.
mapSourceTailCases :: Applicative f => (Core.CoreExpr -> f Core.CoreExpr) -> Core.CoreExpr -> f Core.CoreExpr
mapSourceTailCases visit = go
  where
    go (Core.Lam b e) = Core.Lam b <$> go e
    go (Core.Let bind e) = Core.Let bind <$> go e
    go (Core.Case scrut@Core.Var{} b ty alts) = Core.Case scrut b ty <$> traverse alt alts
    go e@Core.Case{} = visit e
    go e = pure e
    alt (Core.Alt con bs e) = Core.Alt con bs <$> go e

-- | Test the closed equations from the whole group after tying its references.
singleSourceScc :: [TyCon] -> Bool
singleSourceScc tables = case stronglyConnCompFromEdgedVerticesUniq (sourceSccNodes tables) of
    [CyclicSCC _] -> True
    _ -> False

sourceSccNodes :: [TyCon] -> [Node Name TyCon]
sourceSccNodes tables =
    [ DigraphNode tc (tyConName tc) (map tyConName (fromMaybe [] (sourceTableCallees tc)))
    | tc <- tables ]

-- | Compare the installed group, including the private continuation, with the
-- rows from the final source check.
matchesStagedMaybeScc :: [(TyCon, CompiledCoreTable)] -> [Maybe TyThing] -> Bool
matchesStagedMaybeScc expected staged = fromMaybe False $ do
    actual <- traverse onlyTable staged
    pure (all matches actual && all (all matches . localCallees) actual)
  where
    by_name = mkNameEnv [(tyConName tc, (tc, cct)) | (tc, cct) <- expected]
    matches tc = case lookupNameEnv by_name (tyConName tc) of
      Just (planned, cct) -> tyConKind planned `eqType` tyConKind tc && matchesCompiledTable tc Nothing cct
      Nothing -> False
    localCallees tc = [callee | callee <- fromMaybe [] (sourceTableCallees tc),
                              tyConName callee `elemNameEnv` by_name]
    onlyTable (Just (ATyCon tc)) = Just tc
    onlyTable _ = Nothing

-- | Check that every promoted datatype mentioned in a published source table
-- and its local callee tables is publicly visible and not from an hs-boot
-- module.
-- See Note [Export lists and published tables].
publicTableTypes :: TcGblEnv -> TyCon -> Bool
publicTableTypes env table =
  let here = Just (tcg_semantic_mod env)
      is_local t = t == table || nameModule_maybe (tyConName t) == here
      tables = go emptyUniqSet [table]
        where
          go _ [] = []
          go seen (t : ts)
            | t `elementOfUniqSet` seen || not (is_local t) = go seen ts
            | otherwise = t : go (addOneToUniqSet seen t) (fromMaybe [] (sourceTableCallees t) ++ ts)
      rdr_env = tcg_rdr_env env; imported = ordinaryImport rdr_env
      not_boot n | nameModule_maybe n == here = True
                 | Just gre <- lookupGRE_Name rdr_env n = nonBootGRE gre
                 | otherwise = True
      builtin tc = tc == listTyCon || isBoxedTupleTyCon tc || isKindTyCon tc
  in all (\tc -> builtin tc || publicCaseType env imported tc) (tablePromotedParents True tables) &&
     all (\tc -> builtin tc || not_boot (tyConName tc)) (sourceEquationDatatypes tables)

{- Note [Equations of functions in a boot file]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A module can use a function of a boot file in a type:

  module B where { f :: [Bool] -> Bool }     -- B.hs-boot
  module A   import {-# SOURCE #-} B
             data Box = Box (Pick (f '[]))   -- stores Pick (B.U:f '[])
  module B   import A
             f [] = False
             f (_ : xs) = g xs               -- g of A has no table
  module Z   import A
             use (Box x) = x `seq` ()

The hash of Box covers only what the boot file says about f. If the real B gave
equations to U:f, Z could reduce the type of x, and the code of Z would depend
on the body of f. But no usage of Z names f, so after a change of f GHC would
keep Z. A module that accepts a proof in this way would keep a false proof.

So a function that the boot file of its own module exports gets no equations on
U:f, and the call in the type stays stuck. A function with a table T:f behaves
in the same way: A cannot see the table, so it wrote U:f.

This is a limit of the recompilation check, not a rule of the language. See
entry L14 in docs/dependent-haskell/LIMITATIONS.md.
-}

-- | Build checked equations on the opaque @M.U:f@ family for top-level
-- functions that lack a @T:f@ table because one or more equations call an
-- uncertified helper. See entry L2 in
-- docs/dependent-haskell/IMPLEMENTATION-NOTES.md.
uninterpEquationTables :: Bool -> (Id -> Int -> TcM (Maybe TyCon))
                       -> LHsBinds GhcTc -> TcM [(Id, TyCon)]
uninterpEquationTables final_exports getUninterp raw_binds = do
    dep_types <- xoptM LangExt.DependentTypes
    strict    <- xoptM LangExt.Strict
    hpc       <- goptM Opt_Hpc
    if not dep_types || strict || hpc
      then pure []
      else do
        env         <- getGblEnv
        dflags      <- getDynFlags
        terminating <- readTcRef (tcg_terminating env)
        let binds       = unpackSourceBinds raw_binds
            prepare     = safeSimpleOptExpr (initSimpleOpts dflags)
            local_rules = sourceRuleOwners (tcg_rules env)
            boot        = bootExports (tcg_self_boot env)  -- See Note [Equations of functions in a boot file]
            asserted o  = idName o `elemNameSet` terminating
            already_has o = case lookupTypeEnv (tcg_type_env env) (idName o) of
              Just (AnId v)
                | isJust (sourceTableId_maybe v) -> True
                | Just ut <- uninterpTableId_maybe v
                , isJust (closedFamilyTyConCoAxiom_maybe ut) -> True
              _ -> False
        prepared <- fmap catMaybes $ forM binds $ \bind ->
          case readEmbSpec (unLoc bind) of
            Just {} -> pure Nothing
            Nothing -> case nominalBindPrecheck Nothing (unLoc bind) of
              Nothing -> pure Nothing
              Just (fun, _, evs)
                | already_has fun
                || not (isDefaultInlinePragma (idInlinePragma fun))
                || idName fun `elemNameSet` local_rules
                || idName fun `elemNameSet` boot -> pure Nothing
                | otherwise -> do
                    ty <- liftZonkM (zonkTcType (varType fun))
                    if any isMetaTyVar (tyCoVarsOfTypeList ty)
                       || isNothing (splitCoreSignature ty)
                      then pure Nothing
                      else do
                        clean <- allM emptyEvidence evs
                        if not clean then pure Nothing else do
                          zonked_bind <- if final_exports then pure bind else do
                            let orig_for_zonk = case unLoc bind of
                                  XHsBindsLR AbsBinds{abs_exports = [abe]} ->
                                    fromMaybe bind $ find (\orig_b -> case unLoc orig_b of
                                      XHsBindsLR orig_abs -> any (\e -> idName (abe_poly e) == idName (abe_poly abe)) (abs_exports orig_abs)
                                      _ -> False) raw_binds
                                  _ -> bind
                            (_, _, [zb], _, _, _, _) <- withReadOnlyFinalZonk $ zonkTopDecls emptyBag [orig_for_zonk] [] [] [] []
                            pure $ case unLoc zb of
                              XHsBindsLR zb_abs@AbsBinds{abs_exports = exports@(_ : _ : _)}
                                | Just abe' <- find (\e -> idName (abe_poly e) == idName fun) exports ->
                                    L (getLoc zb) (XHsBindsLR (zb_abs { abs_exports = [abe'] }))
                              _ -> zb
                          let owner = setIdType fun ty
                          mb_rhs <- bindingCore zonked_bind owner
                          case mb_rhs of
                            Nothing -> pure Nothing
                            Just rhs -> do
                              rewritten <- rewriteCertifiedDictCalls env (prepare rhs)
                              let opt_rhs = prepare rewritten
                                  callees = exprSomeFreeVarsList
                                    (\v -> isId v && isExternalName (idName v)
                                           && idName v /= idName owner
                                           && not (v `hasKey` patErrorIdKey)
                                           && isNothing (isDataConWorkId_maybe v))
                                    opt_rhs
                              if null callees
                                then pure Nothing
                                else pure (Just (owner, opt_rhs, callees))
        let cand_names = mkNameSet [idName o | (o, _, _) <- prepared]
            sccs = stronglyConnCompFromEdgedVerticesUniq
              [ DigraphNode cand (idName owner) [idName c | c <- cs, idName c `elemNameSet` cand_names]
              | cand@(owner, _, cs) <- prepared ]
            resolveCallee built actual = do
              let local_tbl = case lookupTypeEnv (tcg_type_env env) (idName actual) of
                    Just (AnId v) | v == actual ->
                      fmap (, False) (sourceTableId_maybe v)
                      <|> fmap (, True) (uninterpTableId_maybe v)
                    _ -> Nothing
              (actual', mb_cert) <- case snd <$> find ((== actual) . fst) built of
                Just ut -> pure (actual, Just (ut, True))
                Nothing
                  | nameModule_maybe (idName actual) == Just (tcg_semantic_mod env) ->
                      pure (actual, local_tbl)
                  | otherwise -> do
                      cur <- currentImportedId env actual
                      pure (cur, fmap (, False) (sourceTableId_maybe cur)
                                 <|> fmap (, True) (uninterpTableId_maybe cur))
              ty <- liftZonkM (zonkTcType (fst (recordSelectorTypeAtMany actual')))
              case mb_cert of
                Just (fam, used_u)
                  | matchesSourceFamilyKind ty fam && tyConArity fam > 0
                  , used_u || not (idName actual' `elemNameSet` local_rules)
                  -> pure (Just (actual', fam, used_u))
                _ -> do
                  let (_, rho) = splitForAllInvisTyBinders ty
                      (_, domains, _) = splitFunTys rho
                      arity = length domains
                  if arity > 0 && isNothing (isClassOpId_maybe actual')
                    then do
                      mb_ufam <- getUninterp actual' arity
                      pure $ do
                        ufam <- mb_ufam
                        guard (matchesSourceFamilyKind ty ufam && tyConArity ufam > 0)
                        pure (actual', ufam, True)
                    else pure Nothing
            stepScc built (AcyclicSCC (owner, opt_rhs, callees)) = do
              resolved <- traverse (resolveCallee built) callees
              case sequence resolved of
                Just triples | any (\(_, _, used_u) -> used_u) triples -> do
                  let callee_pairs = [(c, fam) | (c, fam, _) <- triples]
                      spec = (defaultCoreSpec (const True))
                        { ccs_helper = (`lookup` callee_pairs)
                        , ccs_predicate = (`lookup` callee_pairs)
                        , ccs_allow_build = False
                        , ccs_allow_zero_cases = True
                        , ccs_allow_empty_root = True
                        , ccs_allow_tail_self = True
                        , ccs_allow_sct_self = True
                        , ccs_allow_top_apply = True
                        , ccs_allow_guard = False
                        , ccs_allow_call_self = True
                        , ccs_check_kind_public = False }
                  case compileCoreEquations spec owner opt_rhs
                         >>= checkNominalCoreShapeWithSct False (not (asserted owner)) of
                    Just cct -> do
                      mb_tbl <- publishUninterpCompiledTable owner cct
                      case mb_tbl of
                        Just tbl | not final_exports || publicTableTypes env tbl ->
                          let owner' = setIdDetails owner (UninterpTableId (idName owner) tbl False)
                          in pure (built ++ [(owner', tbl)])
                        _ -> pure built
                    Nothing -> pure built
                _ -> pure built
            stepScc built (CyclicSCC _) = pure built
        foldM stepScc [] sccs

-- See Note [Size-change termination] in GHC.Tc.Gen.SizeChange.
buildCallSctGraph :: Int -> [CorePat] -> Int -> [CoreRhs] -> SctGraph
buildCallSctGraph src pats dst args = callGraph basicSct src (map sizePat pats) dst (map sizeArg args)
  where
    sizePat (PatVar v)        = SizeVar v
    sizePat (PatCon dc ts fs) = SizeCon dc ts (map sizePat fs)
    sizeArg (RhsVar v)        = ArgVar v
    sizeArg (RhsCon dc ts as) = ArgCon dc ts (map sizeArg as)
    sizeArg _                 = ArgOther

checkSingleSizeChangeTermination :: CompiledCoreTable -> Bool
checkSingleSizeChangeTermination cct =
    checkSctGraphs [ buildCallSctGraph 0 pats 0 args
                   | CompiledCoreRow pats rhs <- cct_rows cct
                   , args <- collectSelfCalls rhs ]
  where
    collectSelfCalls r =
      (case r of { RhsSelf _ as -> [as]; _ -> [] }) ++
      case r of
        RhsCon _ _ as                    -> concatMap collectSelfCalls as
        RhsCall _ _ as                   -> concatMap collectSelfCalls as
        RhsSelf _ as                     -> concatMap collectSelfCalls as
        RhsApply _ as                    -> concatMap collectSelfCalls as
        RhsGuard (PredicateGuard pr) n y -> collectSelfCalls pr ++ collectSelfCalls n ++ collectSelfCalls y
        RhsGuard _ n y                   -> collectSelfCalls n ++ collectSelfCalls y
        RhsTupleProj _ _ inner           -> collectSelfCalls inner
        RhsVar _                         -> []
        RhsInt _                         -> []

checkMutualSizeChangeTermination :: [(TyCon, CompiledCoreTable)] -> Bool
checkMutualSizeChangeTermination members =
    checkSctGraphs [ buildCallSctGraph src_idx pats dst_idx args
                   | (src_idx, (_, cct)) <- zip [0 ..] members
                   , CompiledCoreRow pats rhs <- cct_rows cct
                   , (dst_idx, args) <- collectPeerCalls src_idx rhs ]
  where
    peer_index tc = findIndex (\(ph, _) -> tyConName ph == tyConName tc) members
    collectPeerCalls self_idx r =
      (case r of
         RhsSelf _ as    -> [(self_idx, as)]
         RhsCall tc _ as | Just j <- peer_index tc -> [(j, as)]
         _               -> []) ++
      case r of
        RhsCon _ _ as                    -> concatMap (collectPeerCalls self_idx) as
        RhsCall _ _ as                   -> concatMap (collectPeerCalls self_idx) as
        RhsSelf _ as                     -> concatMap (collectPeerCalls self_idx) as
        RhsApply _ as                    -> concatMap (collectPeerCalls self_idx) as
        RhsGuard (PredicateGuard pr) n y -> collectPeerCalls self_idx pr ++ collectPeerCalls self_idx n ++ collectPeerCalls self_idx y
        RhsGuard _ n y                   -> collectPeerCalls self_idx n ++ collectPeerCalls self_idx y
        RhsTupleProj _ _ inner           -> collectPeerCalls self_idx inner
        RhsVar _                         -> []
        RhsInt _                         -> []

checkNominalCoreShapeWithSct :: Bool -> Bool -> CompiledCoreTable -> Maybe CompiledCoreTable
checkNominalCoreShapeWithSct strict run_sct = checkNominalCoreShapeWithOpts strict run_sct False

checkNominalCoreShapeWithOpts :: Bool -> Bool -> Bool -> CompiledCoreTable -> Maybe CompiledCoreTable
checkNominalCoreShapeWithOpts strict run_sct allow_phantom_tvs cct = do
  let tele = cct_binders cct; domains = cct_domains cct; result = cct_result cct; rows = cct_rows cct; tvs = binderVars tele
      validNominalBinder (Bndr tv (Invisible _)) =
        isTyVar tv && (tcIsLiftedTypeKind (tyVarKind tv)
                       || isJust (ordinaryDataType (tyVarKind tv))
                       || tcIsLiftedTypeKind (typeKind (tyVarKind tv)))
      validNominalBinder _ = False
      allowedNominalType ty
        | polySourceArgType tvs ty = True
        | Just (d, r) <- caseArrow ty = allowedNominalType d && allowedNominalType r
        | otherwise = False
  guard (all validNominalBinder tele)
  case rows of
    [] -> do
      guard (not strict &&
             (allow_phantom_tvs || all (`elem` concatMap tyCoVarsOfTypeList (result : domains)) tvs) &&
             any (isJust . emptyCaseDatatype) domains &&
             all (\d -> isJust (emptyCaseDatatype d) || allowedNominalType d) domains &&
             allowedNominalType result)
      pure cct
    [CompiledCoreRow pats rhs] | all isPatVar pats -> do
      let is_prod RhsCon{}                  = True
          is_prod RhsCall{}                 = True
          is_prod (RhsGuard PredicateGuard{} _ _) = True
          is_prod _                         = False
      guard (allow_phantom_tvs || all (`elem` concatMap tyCoVarsOfTypeList domains) tvs)
      cct <$ guard (not strict && is_prod rhs && not (rhsHasSelf rhs) &&
                    all allowedNominalType domains && allowedNominalType result)
    CompiledCoreRow pats0 _ : _ -> do
      guard (allow_phantom_tvs || all (`elem` concatMap tyCoVarsOfTypeList domains) tvs)
      guard (all (\(CompiledCoreRow ps _) -> equalLength ps domains) rows)
      guard (any (\(CompiledCoreRow ps _) -> any isPatCon ps) rows)
      if strict
        then do
          col_idx <- findIndex isPatCon pats0
          guard ((col_idx == 0 || (col_idx == 1 && lengthIs domains 2)) &&
                 all (\(CompiledCoreRow ps _) -> isPatCon (ps !! col_idx) &&
                                                 all (\(i, p) -> i == col_idx || isPatVar p) (zip [0 ..] ps)) rows)
          let has_nested = any (\(CompiledCoreRow ps _) -> case ps !! col_idx of { PatCon _ _ cs -> any isPatCon cs; _ -> False }) rows
              arg_ty     = domains !! col_idx
              carried    = [d | (i, d) <- zip [0 ..] domains, i /= col_idx]
          guard (null carried && not has_nested)
          case tvs of
            [] -> () <$ (ordinaryDataType arg_ty >> ordinaryDataType result >>= \(_, as) -> guard (null as))
            _  -> do
              (tc, args) <- caseDatatype arg_ty
              params <- traverse getTyVar_maybe args
              guard (tc == listTyCon && equalLength params tvs && mkUniqSet params == mkUniqSet tvs && result `eqType` arg_ty)
          when run_sct (guard (checkSingleSizeChangeTermination cct))
          pure cct
        else do
          let colHasCon i = any (\(CompiledCoreRow ps _) -> isPatCon (ps !! i)) rows
          forM_ (zip [0 ..] domains) $ \(i, dom) ->
            if colHasCon i
              then guard (polySourceType tvs dom || isJust (emptyCaseDatatype dom))
              else guard (allowedNominalType dom)
          guard (allowedNominalType result)
          when run_sct (guard (checkSingleSizeChangeTermination cct))
          pure cct

-- | Identify single-column nominal equations that stay ahead of final-Core
-- case certification when publishing module exports. The matched column can
-- be any visible argument. Otherwise 'sourceCaseTables' proposes a final-Core
-- table for the owner instead, and when the final Core does not check that
-- table, the owner is left with no equations.
isSimpleNominalTable :: Id -> TyCon -> Bool
isSimpleNominalTable owner table
  | finalCoreMapperOwner owner = False
  | Just cs <- sourceTableCallees table
  , any isSourceFilterGuard cs = False
  | Just ax <- closedFamilyTyConCoAxiom_maybe table
  , let brs = fromBranches (coAxiomBranches ax)
        (invis, vis) = span isInvisibleTyConBinder (tyConBinders table)
        n_invis = length invis
        n_vis   = length vis
  , not (null brs), n_vis > 0
  , all (noAppTy . coAxBranchRHS) brs
  = case brs of
      [br] | let pats = drop n_invis (coAxBranchLHS br)
           , all isTyVarTy pats ->
        let rhs = coAxBranchRHS br
        in not (isTyVarTy rhs) && not (table `elementOfUniqSet` tyConsOfTypes [rhs])
      br0 : _ -> isJust $ do
        let pats0 = drop n_invis (coAxBranchLHS br0)
        col_idx <- findIndex isPromotedConPat pats0
        let has_self = any (\b -> table `elementOfUniqSet` tyConsOfTypes [coAxBranchRHS b]) brs
        forM_ brs $ \br -> do
          let pats = drop n_invis (coAxBranchLHS br)
          guard (length pats == n_vis)
          guard (all (\(i, p) -> if i == col_idx then isPromotedConPat p else isTyVarTy p) (zip [0 ..] pats))
          when has_self $ do
            field_tvs <- directConFields (pats !! col_idx)
            guard (validSelfCalls n_invis col_idx field_tvs (coAxBranchRHS br))
  | otherwise = False
  where
    isPromotedConPat ty
      | Just (tc, _) <- splitTyConApp_maybe ty = isPromotedDataCon tc
      | otherwise = False
    directConFields ty
      | Just (tc, args) <- splitTyConApp_maybe ty
      , isPromotedDataCon tc
      , let n_fields = length (filter isVisibleTyConBinder (tyConBinders tc))
            fields   = drop (length args - n_fields) args
      = traverse getTyVar_maybe fields
      | otherwise = Nothing
    noAppTy ty = case coreFullView ty of
      AppTy{}         -> False
      TyConApp _ as   -> all noAppTy as
      FunTy _ m w a r -> all noAppTy [m, w, a, r]
      ForAllTy m b r  -> noAppTy m && noAppTy (binderType b) && noAppTy r
      CastTy t _      -> noAppTy t
      _               -> True
    validSelfCalls n_invis col_idx field_tvs ty = case coreFullView ty of
      TyConApp tc as
        | tc == table ->
            (case drop (n_invis + col_idx) as of
               arg : _ | Just tv <- getTyVar_maybe arg -> tv `elem` field_tvs
               _ -> False) &&
            all (validSelfCalls n_invis col_idx field_tvs) as
        | otherwise -> all (validSelfCalls n_invis col_idx field_tvs) as
      AppTy f a       -> validSelfCalls n_invis col_idx field_tvs f && validSelfCalls n_invis col_idx field_tvs a
      FunTy _ m w a r -> all (validSelfCalls n_invis col_idx field_tvs) [m, w, a, r]
      ForAllTy m b r  -> all (validSelfCalls n_invis col_idx field_tvs) [m, binderType b, r]
      CastTy t _      -> validSelfCalls n_invis col_idx field_tvs t
      _               -> True

{- Note [Type-valued instance methods]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A method that returns Type needs the checked source clauses. Desugaring
replaces a Type expression with an error term. 'certifyLocalInstanceMethods'
reads the checked binding of the verified dictionary field. The outer
AbsBinds supplies the instance type variables. The inner binding supplies
the user's clauses and any method variables. The table keeps these
variables in the method's binder order.

An instance context can contain ordinary classes without superclasses.
The equation checker rejects uses of the given evidence. The table has no
arguments for this evidence. A caller still resolves the entire ground
dictionary tree, verifies that the solver selected that tree, and records
the dictionary functions as dependencies.

As for term-valued methods, a private external Id owns the table and the
DFun links the selector to that Id. A use checks dictionary selection before
applying the family. The method table cannot depend on a local source family:
the method alias alone does not ensure that the interface publishes it.
-}

-- | Allow ordinary context dictionaries that supply no superclass evidence.
-- See Note [Type-valued instance methods].
sourceEmbContext :: [PredType] -> Bool
sourceEmbContext = all $ \pred_ty -> case getClassPredTys_maybe pred_ty of
  Just (cls, _) -> null (classSCTheta cls) && not (isEqualityClass cls || isCTupleClass cls)
  Nothing -> False

-- | Certify local instance methods. Type-valued methods use their checked
-- source clauses. Other methods use the desugared instance bindings.
certifyLocalInstanceMethods
  :: TcGblEnv -> LHsBinds GhcTc -> [(Id, Core.CoreExpr)]
  -> TcM ([LHsBind GhcTc], [(Id, TyCon)], [(Id, [(Id, Id)])])
certifyLocalInstanceMethods env0 checked_binds pairs
  | null dfun_candidates = pure ([], [], [])
  | otherwise = do
      strict <- xoptM LangExt.Strict
      dep_types <- xoptM LangExt.DependentTypes
      fam_envs <- tcGetFamInstEnvs
      dflags <- getDynFlags
      mb_and_id <- lookupBootModuleIdMaybe gHC_CLASSES (mkVarOcc "&&")
      let mb_and_tc = mb_and_id >>= sourceTableId_maybe
          prepare = safeSimpleOptExpr (initSimpleOpts dflags)
          local_rules = sourceRuleOwners (tcg_rules env0)
          owners = mkNameEnv [(idName v, (v, rhs)) | (v, rhs) <- pairs]
          installed_id env v = case lookupTypeEnv (tcg_type_env env) (idName v) of
            Just (AnId cur) -> cur
            _               -> v
          step env eq_tables acc_binds acc_tables acc_dfuns [] =
            pure (reverse acc_binds, reverse acc_tables, reverse acc_dfuns)
          step env eq_tables acc_binds acc_tables acc_dfuns pending = do
            results <- forM pending $ \cand@(dfun, cls, dfun_tvs, dfun_theta, pred_args, rhs_tvs, rhs_dicts, slots) ->
              if idName dfun `elemNameSet` local_rules
                then pure (Left cand)
                else do
                  slot_res <- fmap catMaybes $ forM slots $ \(sel, field) ->
                    case Core.collectArgs (stripTicksTopE isSourceBreakpoint field) of
                      (Core.Var worker, field_args)
                        | not (idName sel `elemNameSet` local_rules)
                        , let (f_ty_args, f_dict_args) = splitAt (length rhs_tvs) field_args
                        , Just f_tys <- coreTypeArgs f_ty_args
                        , eqTypes f_tys (mkTyVarTys rhs_tvs)
                        , Just f_ds <- traverse (\case { Core.Var d -> Just d; _ -> Nothing }) f_dict_args
                        , f_ds == rhs_dicts
                        , Just (meth_id, raw_rhs) <- lookupNameEnv owners (idName worker)
                        , not (idName meth_id `elemNameSet` local_rules)
                        , let expected_meth_ty =
                                mkForAllTys
                                  (map (\v -> (unmatchableDataConTy, Bndr v (Invisible InferredSpec))) dfun_tvs)
                                  (foldr (\p r -> mkFunTy FTF_C_T unmatchableDataConTy manyDataConTy p r)
                                         (classMethodInstTy sel pred_args) dfun_theta)
                        , varType meth_id `eqType` expected_meth_ty -> do
                            rewritten <- rewriteCertifiedDictCalls env (prepare raw_rhs)
                            let clean_rhs = prepare rewritten
                                helper_lookup v
                                  | idName v `elemNameSet` local_rules = Nothing
                                  | otherwise = sourceTableId_maybe (installed_id env v)
                                spec = (defaultCoreSpec (const True))
                                  { ccs_helper = helper_lookup
                                  , ccs_allow_call_self = True
                                  , ccs_allow_top_apply = True
                                  , ccs_allow_zero_cases = True
                                  , ccs_check_kind_public = False }
                                norm_rhs = rewriteSelfDictCalls dfun cls sel meth_id dfun_tvs pred_args clean_rhs
                            mb_struct <- if null dfun_theta
                              then do
                                pure $
                                  (guard (null dfun_tvs && isJust (sourceBinarySelector sel)) *>
                                     compileStructuralCore (const True) meth_id norm_rhs) <|>
                                  (guard (not strict) *>
                                     (compileCoreEquations spec meth_id norm_rhs >>= checkNominalCoreShapeWithOpts strict True True))
                              else if strict then pure Nothing else do
                                mb_cb <- abstractDictParamsToCallbacks dfun cls sel meth_id dfun_tvs dfun_theta pred_args clean_rhs
                                pure $ do
                                  (cb_worker, cb_rhs) <- mb_cb
                                  compileCoreEquations spec cb_worker cb_rhs >>= checkNominalCoreShapeWithOpts strict True True
                            mb_cct <- case (mb_struct, dfun_tvs, dfun_theta, pred_args) of
                              (Just cct, _, _, _) -> pure (Just cct)
                              (Nothing, [], [], [inst_ty]) ->
                                compileDerivedEqCoreM mb_and_id mb_and_tc eq_tables cls sel inst_ty dfun meth_id norm_rhs
                              _ -> pure Nothing
                            case mb_cct of
                              Nothing
                                | dep_types, sourceEmbContext dfun_theta ->
                                    certify_emb fam_envs strict env dfun cls sel dfun_tvs dfun_theta pred_args meth_id
                                | otherwise -> pure Nothing
                              Just cct -> do
                                (target_id, mb_bind) <- if isExternalName (idName meth_id) && null dfun_theta
                                  then pure (meth_id, Nothing)
                                  else do
                                    (target, bind) <- methodTableOwner dfun cls sel meth_id dfun_tvs dfun_theta pred_args
                                    pure (target, Just bind)
                                table <- publishCompiledTable target_id cct
                                let target_details
                                      | target_id /= meth_id && isExternalName (idName meth_id)
                                      = CheckedClosureSourceTableId (idName target_id) table [idName meth_id]
                                      | otherwise
                                      = SourceTableId (idName target_id) table NominalSourceTable
                                    certified_id = setIdDetails target_id target_details
                                pure (Just (sel, certified_id, table, mb_bind))
                      _ -> pure Nothing
                  if null slot_res
                    then pure (Left cand)
                    else pure (Right (dfun, cls, dfun_tvs, dfun_theta, pred_args, slot_res))
            let progressed = [ r | Right r <- results ]
                remaining  = [ c | Left c <- results ]
            if null progressed
              then pure (reverse acc_binds, reverse acc_tables, reverse acc_dfuns)
              else do
                let new_binds  = [ b | (_, _, _, _, _, ss) <- progressed, (_, _, _, Just b) <- ss ]
                    new_tables = [ (cid, tbl) | (_, _, _, _, _, ss) <- progressed, (_, cid, tbl, _) <- ss ]
                    new_dfuns  = [ (dfun, [(sel, cid) | (sel, cid, _, _) <- ss]) | (dfun, _, _, _, _, ss) <- progressed ]
                    new_eqs    = [ (inst_ty, tbl, cid)
                                 | (_, cls, [], [], [inst_ty], ss) <- progressed, cls `hasKey` eqClassKey
                                 , (sel, cid, tbl, _) <- ss, nameOccName (idName sel) == eqClassOpOcc ]
                    upd_dfun_ids = [ let cur = case lookupTypeEnv (tcg_type_env env) (idName dfun) of
                                           Just (AnId d) -> d
                                           _             -> dfun
                                     in addSourceMethods cur m_pairs
                                   | (dfun, m_pairs) <- new_dfuns ]
                    env' = env { tcg_type_env = extendTypeEnvWithIds (tcg_type_env env)
                                                  (map fst new_tables ++ upd_dfun_ids) }
                step env' (new_eqs ++ eq_tables)
                     (reverse new_binds ++ acc_binds)
                     (reverse new_tables ++ acc_tables)
                     (reverse new_dfuns ++ acc_dfuns)
                     remaining
      step env0 [] [] [] [] dfun_candidates
  where
    -- See Note [Type-valued instance methods].
    checked_methods = mkNameEnv
      [ (idName fun, (mono, tvs, evs, matches))
      | L _ b@(XHsBindsLR AbsBinds{abs_exports = [ABE{abe_poly = owner}]}) <- checked_binds
      , InstMethId{} <- [idDetails owner]
      , Just (fun, mono, tvs, evs, matches) <- [checkedSourceMatches Nothing True b] ]

    certify_emb fam_envs strict env dfun cls sel dfun_tvs dfun_theta pred_args meth_id =
      case lookupNameEnv checked_methods (idName meth_id) of
        Nothing -> pure Nothing
        Just (mono, tvs, evs, matches) -> do
          (target, bind) <- methodTableOwner dfun cls sel meth_id dfun_tvs dfun_theta pred_args
          let clause_owner
                | null dfun_theta = target
                | otherwise = setIdType target
                    (mkForAllTys (map (\v -> (unmatchableDataConTy, Bndr v (Invisible InferredSpec))) dfun_tvs)
                                 (classMethodInstTy sel pred_args))
          case readEmbMatches (clause_owner, mono, tvs, evs, matches) of
            Just emb -> do
              checked <- certifyEmbSpec fam_envs strict False env (const (pure Nothing)) [] emb
              pure $ do
                (owner, table) <- checked
                guard (null (unexportedLargeElimCallees env emptyNameSet table))
                let method_owner = if null dfun_theta then owner else target
                    target_id = setIdDetails method_owner (SourceTableId (idName owner) table NominalSourceTable)
                pure (sel, target_id, table, Just bind)
            Nothing -> pure Nothing

    methodTableOwner dfun cls sel meth_id dfun_tvs dfun_theta pred_args = do
      ext_name <- newImplicitBinder (idName dfun) $ \df_occ ->
        mkVarOcc (occNameString df_occ ++ "_" ++ occNameString (nameOccName (idName meth_id)))
      (ren, synth_tvs) <- freshenTyVarBndrs dfun_tvs
      let synth_theta = map (substTy ren) dfun_theta
          synth_pred_args = map (substTy ren) pred_args
      synth_dicts <- mapM (mkSysLocalM (fsLit "d") manyDataConTy) synth_theta
      let synth = setIdExported (mkLocalId ext_name manyDataConTy (varType meth_id))
          dfun_app = Core.mkApps (Core.Var dfun)
                       (map Core.Type (mkTyVarTys synth_tvs) ++ map Core.Var synth_dicts)
          wrap = mkWpTyLams synth_tvs
             <.> mkWpEvLams synth_dicts
             <.> mkWpEvApps [EvExpr dfun_app]
             <.> mkWpTyApps (classOpSelectorArgs cls sel synth_pred_args)
          rhs_tc = mkLHsWrap wrap (noLocA (HsVar noExtField (noLocA sel)))
      pure (synth, mkVarBind synth rhs_tc)

    dfun_candidates =
      [ (dfun, cls, dfun_tvs, dfun_theta, pred_args, rhs_tvs, rhs_dicts,
         [s | s@(sel, _) <- slots, sel `elem` classMethods cls])
      | (dfun, rhs) <- pairs
      , DFunId{} <- [idDetails dfun]
      , let cur_dfun = case lookupTypeEnv (tcg_type_env env0) (idName dfun) of
              Just (AnId d) -> d
              _             -> dfun
      , null (sourceMethodAliases cur_dfun)
      , exprType rhs `eqType` varType dfun
      , Just (dfun_tvs, dfun_theta, cls, pred_args) <- [splitSourceDFunTy (varType dfun)]
      , all isTyFamFree pred_args && all isTyFamFree dfun_theta
      , let (bndrs, body) = Core.collectBinders rhs
            (rhs_tvs, rhs_dicts) = splitAt (length dfun_tvs) bndrs
      , all isTyVar rhs_tvs && equalLength rhs_tvs dfun_tvs
      , all isId rhs_dicts && equalLength rhs_dicts dfun_theta
      , let inst_pred_args = map (substTyWith dfun_tvs (mkTyVarTys rhs_tvs)) pred_args
      , Just slots <- [dictionarySlotsMulti cls inst_pred_args body] ]

    peelNLams :: Int -> Core.CoreExpr -> Maybe ([Core.CoreBndr], Core.CoreExpr)
    peelNLams 0 e = Just ([], e)
    peelNLams k e = case stripTicksTopE isSourceBreakpoint e of
      Core.Lam b rest -> do
        (bs, body) <- peelNLams (k - 1) rest
        pure (b : bs, body)
      _ -> Nothing

    -- Rewrite recursive calls through @sel \@pred_args (dfun \@tvs)@ inside a
    -- context-free instance worker to direct self-calls on @meth_id@.
    rewriteSelfDictCalls dfun cls sel meth_id dfun_tvs pred_args rhs
      | Just (w_tvs, w_body) <- peelNLams (length dfun_tvs) rhs
      , all isTyVar w_tvs
      , let inst_pred_args = map (substTyWith dfun_tvs (mkTyVarTys w_tvs)) pred_args
            selector_args = classOpSelectorArgs cls sel inst_pred_args
            w_tv_tys = mkTyVarTys w_tvs
            is_self_dict aliases e = case stripTicksTopE isSourceBreakpoint e of
              Core.Var d | d `elem` aliases -> True
              Core.Cast inner _ -> is_self_dict aliases inner
              e' | (Core.Var hd, as) <- Core.collectArgs e'
                 , hd == dfun, Just ts <- coreTypeArgs as, eqTypes ts w_tv_tys -> True
                 | (Core.Var hd, as) <- Core.collectArgs e'
                 , hd == meth_id, Just ts <- coreTypeArgs as, eqTypes ts w_tv_tys -> True
                 | otherwise -> False
            go aliases (Core.Let (Core.NonRec b r) rest)
              | isId b, is_self_dict aliases r = go (b : aliases) rest
              | otherwise = Core.Let (Core.NonRec b (go aliases r)) (go (filter (/= b) aliases) rest)
            go aliases (Core.Let (Core.Rec ps) rest) =
              let bs = map fst ps
                  al' = filter (`notElem` bs) aliases
              in Core.Let (Core.Rec [(b, go al' r) | (b, r) <- ps]) (go al' rest)
            go aliases e@(Core.App _ _)
              | (Core.Var hd, all_args) <- Core.collectArgs e
              , hd == sel
              , (ty_args, dict_e : rest) <- splitAt (length inst_pred_args) all_args
              , Just ts <- coreTypeArgs ty_args
              , eqTypes ts selector_args
              , is_self_dict aliases dict_e
              = Core.mkApps (Core.Var meth_id) (map Core.Type w_tv_tys ++ map (go aliases) rest)
            go aliases (Core.App f a)   = Core.App (go aliases f) (go aliases a)
            go aliases (Core.Lam b e)   = Core.Lam b (go (filter (/= b) aliases) e)
            go aliases (Core.Case s b t alts) =
              Core.Case (go aliases s) b t
                [Core.Alt c bs (go (filter (`notElem` (b : bs)) aliases) r) | Core.Alt c bs r <- alts]
            go aliases (Core.Cast e co) = Core.Cast (go aliases e) co
            go aliases (Core.Tick t e)  = Core.Tick t (go aliases e)
            go _ other                  = other
      = Core.mkLams w_tvs (go [] w_body)
      | otherwise = rhs

    -- Abstract dictionary parameters of a constrained instance worker into
    -- pure callback parameters so 'compileCoreEquations' can certify a closed
    -- higher-order source-table family.
    abstractDictParamsToCallbacks dfun cls sel meth_id dfun_tvs dfun_theta pred_args rhs
      | Just (w_tvs, after_tvs) <- peelNLams (length dfun_tvs) rhs
      , all isTyVar w_tvs
      , Just (w_dicts, w_body) <- peelNLams (length dfun_theta) after_tvs
      , all isId w_dicts
      , let tv_tys = mkTyVarTys w_tvs
            inst_theta = map (substTyWith dfun_tvs tv_tys) dfun_theta
            inst_pred_args = map (substTyWith dfun_tvs tv_tys) pred_args
      , eqTypes (map varType w_dicts) inst_theta
      , Just sub_specs <- sequence
          [ do (sub_cls, sub_args) <- getClassPredTys_maybe p
               sub_sel <- canonicalSubMethod cls sel sub_cls
               let cb_ty = classMethodInstTy sub_sel sub_args
               guard (isJust (caseArrow cb_ty))
               pure (d, sub_sel, classOpSelectorArgs sub_cls sub_sel sub_args, cb_ty)
          | (d, p) <- zip w_dicts inst_theta ]
      = do
          cbs <- mapM (\(_, _, _, cb_ty) -> mkSysLocalM (fsLit "cb") manyDataConTy cb_ty) sub_specs
          let selector_args = classOpSelectorArgs cls sel inst_pred_args
              cb_worker_ty =
                mkForAllTys
                  (map (\v -> (unmatchableDataConTy, Bndr v (Invisible InferredSpec))) w_tvs)
                  (foldr mkVisFunTyManyU (classMethodInstTy sel inst_pred_args) (map varType cbs))
          cb_worker <- mkSysLocalM (fsLit "cb_worker") manyDataConTy cb_worker_ty
          let cb_map = [ (d, sub_sel, sub_args, cb) | ((d, sub_sel, sub_args, _), cb) <- zip sub_specs cbs ]
              resolve_dict d_al v = fromMaybe v (lookup v d_al)
              matches_w_args d_al all_args =
                let (t_args, rest1) = splitAt (length w_tvs) all_args
                    (d_args, rest2) = splitAt (length w_dicts) rest1
                in case (coreTypeArgs t_args, traverse (\case { Core.Var d -> Just (resolve_dict d_al d); _ -> Nothing }) d_args) of
                     (Just ts, Just ds) | eqTypes ts tv_tys && ds == w_dicts -> Just rest2
                     _ -> Nothing
              is_self_dict aliases d_al e = case stripTicksTopE isSourceBreakpoint e of
                Core.Var d | d `elem` aliases -> True
                Core.Cast inner _ -> is_self_dict aliases d_al inner
                e' | (Core.Var hd, as) <- Core.collectArgs e'
                   , hd == dfun || hd == meth_id
                   , Just [] <- matches_w_args d_al as -> True
                   | otherwise -> False
              match_sub_call d_al hd all_args = listToMaybe
                [ (cb, rest)
                | (d, sub_sel, sub_selector_args, cb) <- cb_map
                , hd == sub_sel
                , (t_args, dict_e : rest) <- [splitAt (length sub_selector_args) all_args]
                , Just ts <- [coreTypeArgs t_args]
                , eqTypes ts sub_selector_args
                , Core.Var d' <- [stripTicksTopE isSourceBreakpoint dict_e]
                , resolve_dict d_al d' == d ]
              go aliases d_al (Core.Let (Core.NonRec b r) rest)
                | isId b
                , Core.Var d <- stripTicksTopE isSourceBreakpoint r
                , let root = resolve_dict d_al d
                , root `elem` w_dicts
                = go aliases ((b, root) : d_al) rest
                | isId b, is_self_dict aliases d_al r
                = go (b : aliases) d_al rest
                | otherwise
                = Core.Let (Core.NonRec b (go aliases d_al r))
                           (go (filter (/= b) aliases) (filter ((/= b) . fst) d_al) rest)
              go aliases d_al (Core.Let (Core.Rec ps) rest) =
                let bs = map fst ps
                    al' = filter (`notElem` bs) aliases
                    d_al' = filter ((`notElem` bs) . fst) d_al
                in Core.Let (Core.Rec [(b, go al' d_al' r) | (b, r) <- ps]) (go al' d_al' rest)
              go aliases d_al e@(Core.App _ _)
                | (Core.Var hd, all_args) <- Core.collectArgs e
                , Just (cb, rest) <- match_sub_call d_al hd all_args
                = Core.mkApps (Core.Var cb) (map (go aliases d_al) rest)
                | (Core.Var hd, all_args) <- Core.collectArgs e
                , hd == meth_id
                , Just rest <- matches_w_args d_al all_args
                = Core.mkApps (Core.Var cb_worker) (map Core.Type tv_tys ++ map Core.Var cbs ++ map (go aliases d_al) rest)
                | (Core.Var hd, all_args) <- Core.collectArgs e
                , hd == sel
                , (t_args, dict_e : rest) <- splitAt (length inst_pred_args) all_args
                , Just ts <- coreTypeArgs t_args
                , eqTypes ts selector_args
                , is_self_dict aliases d_al dict_e
                = Core.mkApps (Core.Var cb_worker) (map Core.Type tv_tys ++ map Core.Var cbs ++ map (go aliases d_al) rest)
              go aliases d_al (Core.App f a)   = Core.App (go aliases d_al f) (go aliases d_al a)
              go aliases d_al (Core.Lam b e)
                = Core.Lam b (go (filter (/= b) aliases) (filter ((/= b) . fst) d_al) e)
              go aliases d_al (Core.Case s b t alts) =
                Core.Case (go aliases d_al s) b t
                  [Core.Alt c bs (go (filter (`notElem` (b : bs)) aliases)
                                     (filter ((`notElem` (b : bs)) . fst) d_al) r)
                  | Core.Alt c bs r <- alts]
              go aliases d_al (Core.Cast e co) = Core.Cast (go aliases d_al e) co
              go aliases d_al (Core.Tick t e)  = Core.Tick t (go aliases d_al e)
              go _ _ other                     = other
              rewritten = go [] [] w_body
              cb_rhs = Core.mkLams (w_tvs ++ cbs) rewritten
              fvs = exprsFreeVars [rewritten]
          if any (`elemVarSet` fvs) w_dicts || not (exprType cb_rhs `eqType` varType cb_worker)
            then pure Nothing
            else pure (Just (cb_worker, cb_rhs))
      | otherwise = pure Nothing

    compileDerivedEqCoreM mb_and_id mb_and_tc eq_tables cls sel inst_ty dfun meth_id rhs
      | cls `hasKey` eqClassKey
      , nameOccName (idName sel) == eqClassOpOcc
      , Just (tc, tc_args) <- splitTyConApp_maybe inst_ty
      , isBoxedDataTyCon tc, not (isTypeDataTyCon tc)
      , let dcs = tyConDataCons tc
      , not (null dcs)
      , all (\dc -> dataConUserTyVars dc == dataConUnivTyVars dc && isJust (openDataConFieldTypes dc tc_args)) dcs
      , let all_ids = exprSomeFreeVarsList isId rhs
            has_tag_op = any (\v -> maybe False (\op -> op == DataToTagSmallOp || op == DataToTagLargeOp) (isPrimOpId_maybe v)) all_ids
            ext_ids = [ v | v <- all_ids, isExternalName (idName v), isNothing (isDataConWorkId_maybe v) ]
            ok_ext v = v == dfun || v == meth_id || v == sel || v `hasKey` patErrorIdKey
                    || maybe False (\m -> moduleUnitId m == ghcInternalUnitId) (nameModule_maybe (idName v))
                    || isCertifiedFieldEqDFun v
      , lengthIs dcs 1 || has_tag_op
      , all ok_ext ext_ids = do
          mb_rows <- sequence [ build_eq_row tc_args dc1 dc2 | dc1 <- dcs, dc2 <- dcs ]
          pure (CompiledCoreTable [] [inst_ty, inst_ty] boolTy <$> sequence mb_rows <*> pure False)
      | otherwise = pure Nothing
      where
        field_worker_set = mkVarSet (meth_id : [cid | (_, _, cid) <- eq_tables])

        isCertifiedFieldEqDFun v
          | DFunId{} <- idDetails v
          , Just (c, [fty]) <- getClassPredTys_maybe (varType v)
          , c `hasKey` eqClassKey = any (\(t, _, _) -> eqType fty t) eq_tables
          | otherwise = any (\(_, _, cid) -> cid == v) eq_tables

        lookupEqEntry fty = find (\(t, _, _) -> eqType fty t) eq_tables

        -- Symbolically verify each (dc1, dc2) equation against rhs via OpenWhnf
        -- so hand-written non-structural Eq instances cannot fabricate equations.
        eq_obtain unfold_and v _
          | v `elemVarSet` field_worker_set || v == dfun || v == sel = pure Nothing
          | not unfold_and, Just and_id <- mb_and_id, v == and_id    = pure Nothing
          | maybe False (\m -> moduleUnitId m == ghcInternalUnitId) (nameModule_maybe (idName v))
          = pure (unfoldingTemplateOrDFun (realIdUnfolding v))
          | otherwise = pure Nothing

        verify_eq_row tc_args dc1 dc2 xs ys expected_expr = do
          let con1 = Core.mkApps (Core.Var (dataConWorkId dc1)) (map Core.Type tc_args ++ map Core.Var xs)
              con2 = Core.mkApps (Core.Var (dataConWorkId dc2)) (map Core.Type tc_args ++ map Core.Var ys)
              actual_expr = Core.mkApps rhs [con1, con2]
              rigid = mkVarSet (xs ++ ys)
              fresh ty = (\u -> mkSysLocal (fsLit "eqv") u manyDataConTy ty) <$> newUnique
              limit = mkIntWithInf 128
          ok1 <- openExprEqM limit (eq_obtain False) fresh rigid actual_expr expected_expr
          if ok1 then pure True
                 else openExprEqM limit (eq_obtain True) fresh rigid actual_expr expected_expr

        build_eq_row tc_args dc1 dc2
          | Just ftys1 <- openDataConFieldTypes dc1 tc_args
          , Just ftys2 <- openDataConFieldTypes dc2 tc_args = do
              xs <- mapM (mkSysLocalM (fsLit "eq_x") manyDataConTy) ftys1
              ys <- mapM (mkSysLocalM (fsLit "eq_y") manyDataConTy) ftys2
              let lhs = [PatCon dc1 tc_args (map PatVar xs), PatCon dc2 tc_args (map PatVar ys)]
                  mb_pair
                    | dc1 /= dc2 = Just (RhsCon falseDataCon [] [], Core.Var (dataConWorkId falseDataCon))
                    | otherwise = case zip3 ftys1 xs ys of
                        [] -> Just (RhsCon trueDataCon [] [], Core.Var (dataConWorkId trueDataCon))
                        [(fty, x, y)] -> field_cmp fty x y
                        triples
                          | Just and_id <- mb_and_id
                          , Just and_tc <- mb_and_tc -> do
                              (r0, e0) : rest <- traverse (\(fty, x, y) -> field_cmp fty x y) triples
                              let r_all = foldr (\(a, _) b -> RhsCall and_tc [] [a, b]) r0 rest
                                  e_all = foldr (\(_, a) b -> Core.mkApps (Core.Var and_id) [a, b]) e0 rest
                              pure (r_all, e_all)
                          | otherwise -> Nothing
              case mb_pair of
                Nothing -> pure Nothing
                Just (row_rhs, expected_expr) -> do
                  ok <- verify_eq_row tc_args dc1 dc2 xs ys expected_expr
                  pure (if ok then Just (CompiledCoreRow lhs row_rhs) else Nothing)
          | otherwise = pure Nothing

        field_cmp fty x y
          | fty `eqType` inst_ty =
              Just (RhsSelf [] [RhsVar x, RhsVar y], Core.mkApps (Core.Var meth_id) [Core.Var x, Core.Var y])
          | Just (_, eq_tc, cid) <- lookupEqEntry fty =
              Just (RhsCall eq_tc [] [RhsVar x, RhsVar y], Core.mkApps (Core.Var cid) [Core.Var x, Core.Var y])
          | otherwise = Nothing

isPartialRootRow :: TyCon -> CompiledCoreRow -> Bool
isPartialRootRow root (CompiledCoreRow (PatCon dc _ fs : carried) _) =
  dataConTyCon dc == root && all isPatVar fs && all isPatVar carried
isPartialRootRow _ _ = False

compileBooleanGuardCase :: Maybe TyCon -> (TyCon -> Bool) -> (Id -> Maybe TyCon) -> Id -> Core.CoreExpr -> TcM (Maybe ((Id, TyCon), TyCon))
compileBooleanGuardCase mb_root public predicate owner body
  | Just cct <- compileCoreEquations ((defaultCoreSpec public) { ccs_predicate = predicate, ccs_allow_guard = True }) owner body
  , any (\(CompiledCoreRow _ r) -> rhsHasPredicateGuard r) (cct_rows cct)
  , maybe True (\root -> all (isPartialRootRow root) (cct_rows cct)) mb_root = do
      mb_pub <- publishCompiledWithGuard owner cct
      pure $ case mb_pub of { Just (table, [sel]) -> Just ((owner, table), sel); _ -> Nothing }
  | otherwise = pure Nothing

sourceCaseTables :: BindingCore -> NameSet -> LHsBinds GhcTc -> TcM ([(Id, TyCon)], [TyCon])
sourceCaseTables core_of nominal_owners binds = do
  env <- getGblEnv
  char_tables <- xoptM LangExt.DependentTypes
  dflags <- getDynFlags
  rdr_env <- getGlobalRdrEnv
  eps <- getEps
  let generates_code = backendGeneratesCode (backend dflags)
      produces_iface = gopt Opt_WriteInterface dflags || not (isOneShot (ghcMode dflags))
      no_code_structural = not generates_code &&
                           not (gopt Opt_WriteIfSimplifiedCore dflags)
      scope = CaseTableScope
        { cts_public     = publicCaseType env (ordinaryImport rdr_env)
        , cts_characters = char_tables
        , cts_witness_companions = True
        , cts_final_core = generates_code || (no_code_structural && produces_iface &&
                                              gopt Opt_WriteSourceEquations dflags && not (gopt Opt_Hpc dflags))
        , cts_structural = generates_code || no_code_structural
        , cts_changed    = Nothing }
      imported = ordinaryImport rdr_env
      -- See Note [Certifying imported callees during source-table construction].
      callee actual
        | imported (idName actual) =
            case lookupTypeEnv (eps_PTE eps) (idName actual) of
              Just (AnId cur) | Just tbl <- sourceTableId_maybe cur -> Just tbl
              _ -> sourceTableId_maybe actual
        | otherwise = Nothing
  caseTablesFromCore scope callee nominal_owners
    [(core_of b o, o) | b <- binds, o <- collectHsBindBinders CollNoDictBinders (unLoc b)]

-- | What 'caseTablesFromCore' may assume about the module that defines the
-- functions.
data CaseTableScope = CaseTableScope
  { cts_public     :: TyCon -> Bool -- ^ The datatypes that a table can mention.
  , cts_characters :: Bool          -- ^ Certify 'Char' cases and literal pair fields.
  , cts_witness_companions :: Bool   -- ^ Publish owned witness companions in the defining module.
  , cts_final_core :: Bool          -- ^ The Core is the final Core of the module.
  , cts_structural :: Bool          -- ^ Certify structural and partial cases.
  , cts_changed    :: Maybe (Id -> Bool)
    -- ^ The functions that a rule can change. 'Nothing' asks the rules
    -- that the current module can see.
  }

-- | Certify the case tables of the given functions from their Core. The
-- current 'TcGblEnv' describes the module that defines the functions. The
-- second argument gives the table of a function from another module.
caseTablesFromCore :: CaseTableScope -> (Id -> Maybe TyCon) -> NameSet
                   -> [(TcM (Maybe Core.CoreExpr), Id)] -> TcM ([(Id, TyCon)], [TyCon])
caseTablesFromCore scope callee nominal_owners owners = do
  env <- getGblEnv
  dflags <- getDynFlags
  let char_tables = cts_characters scope
      checks_final_core = cts_final_core scope
      can_struct = cts_structural scope
      exported = availsToNameSet (tcg_exports env); ruled = sourceRuleOwners (tcg_rules env)
      public = cts_public scope
      eligible_case owner
        | Just kinds <- monomorphicEnumCaseKinds (varType owner) =
            all (maybe False (public . fst) . caseDatatype) kinds
        | Just (con : _, _) <- monomorphicRetainedWitnessType (varType owner) = public (dataConTyCon con)
        | cts_witness_companions scope
        , Just (con, _, _, _) <- specializedRetainedWitnessType (varType owner) = public (dataConTyCon con)
        | Just sig@(ConstructorCaseType _ tc _ domains pos _) <- constructorCaseType (varType owner)
        , not (isBinaryListCase sig || isTwoStructuralCase sig || isSizeListCase sig) =
            (pos == 1 && (tc == listTyCon || public tc)) || (isPermutingConstructorCase sig && public tc) ||
            nameModule_maybe (tyConName tc) == Just (tcg_semantic_mod env) ||
            (maybe False (\(_, dom, _) -> isRetainedCaseRoot dom tc) (splitCaseOperand pos domains) && public tc)
        | otherwise = False
      list_case_position o
        | checks_final_core, let ty = varType o
        , Just (ConstructorCaseType _ tc _ _ pos _) <- constructorCaseType ty <|> monomorphicGuardedListCaseType ty
        , tc == listTyCon = Just pos
        | otherwise = Nothing
      indexed_cand o = checks_final_core && maybe False (\(IndexedProjection _ _ _ c _ _ _) -> public (dataConTyCon c)) (indexedProjectionType (varType o))
      struct_cand o = can_struct && isNothing (sourceTableOccurrence env o >>= sourceTableId_maybe) &&
                      maybe False (\s -> isTwoStructuralCase s || isSizeListCase s) (constructorCaseType (varType o))
      partial_cand o = can_struct && not (idName o `elemNameSet` nominal_owners) &&
                       isNothing (sourceTableOccurrence env o >>= sourceTableId_maybe) && isJust (partialConstructorCaseType (varType o))
      final_cand o = isJust (list_case_position o) || indexed_cand o || struct_cand o || partial_cand o
      bin_list_cand o = not (idName o `elemNameSet` nominal_owners) && list_case_position o == Just 0
      fold_cand o = can_struct && isJust (listFoldType (varType o))
      zip_cand o = checks_final_core && isJust (listZipWithType (varType o))
      rev_wrap_cand o = checks_final_core && isJust (listReverseWrapperType (varType o))
      id_cand o = checks_final_core && isIdentitySourceType (varType o)
      comp_cand o = checks_final_core && isJust (compositionSourceType (varType o))
      -- A list function with a predicate argument can call any binding.
      guarded_cand o
        | isJust (list_case_position o), let ty = varType o
        , Just (ConstructorCaseType _ tc [el] [pred_ty, inp] 1 res) <- constructorCaseType ty <|> monomorphicGuardedListCaseType ty
        = tc == listTyCon && pred_ty `eqType` mkVisFunTyManyU el boolTy
          && (res `eqType` inp || res `eqType` mkTupleTy Boxed [inp, inp])
        | otherwise = False
      is_exported o = idName o `elemNameSet` exported && not (idName o `elemNameSet` nominal_owners)
      eligible o = is_exported o && (final_cand o || not (idName o `elemNameSet` ruled)) &&
                   ((char_tables && isJust (charCaseResultType (varType o))) || isJust (pairCaseType (varType o)) ||
                    isJust (pairBuilderType (varType o)) || eligible_case o)
      candidates = [(b, o) | (b, o) <- owners, eligible o ||
                    (is_exported o && (id_cand o || comp_cand o || final_cand o || rev_wrap_cand o || fold_cand o || zip_cand o))]
  if isHsBootOrSig (tcg_src env) || null candidates then pure ([], []) else do
    changed <- case cts_changed scope of
      Just changed -> pure changed
      Nothing -> do
        visible <- visibleSourceMethodRules env
        unloaded <- unloadedSourceRuleHeads env
        pure (\o -> idName o `elemNameSet` ruled || idName o `elemNameSet` unloaded || hasSourceMethodRule visible o)
    let prepare = safeSimpleOptExpr (initSimpleOpts dflags)
        finalOwner o t = setIdDetails o (SourceTableId (idName o) t FinalCoreSourceTable)
    -- See Note [Desugaring for the final tables].
    all_bind_pairs <- if any (guarded_cand . snd) candidates
      then fmap catMaybes $ forM owners $ \(core, o) -> fmap (o,) <$> core
      else pure []
    prepared <- fmap catMaybes $ forM candidates $ \(bind, owner) -> do
      let ruled_owner = changed owner
      if ruled_owner && not (final_cand owner || id_cand owner || fold_cand owner || zip_cand owner || rev_wrap_cand owner)
        then pure Nothing
        else do
          mb_body <- maybe bind (pure . Just) (lookup owner all_bind_pairs)
          pure $ flip fmap mb_body $ \body ->
            let guarded_cct
                  | guarded_cand owner
                  , let g_spec = (defaultCoreSpec public)
                          { ccs_bindings = all_bind_pairs, ccs_allow_guard = True, ccs_allow_tail_self = True, ccs_check_kind_public = False }
                  , Just cct <- compileCoreEquations g_spec owner (prepare body)
                  , any (\(CompiledCoreRow _ r) -> rhsHasCallbackGuard r) (cct_rows cct) = Just cct
                  | otherwise = Nothing
            in (owner, body, ruled_owner, guarded_cct)

    let root_cores = [(o, body) | (o, body, False, Nothing) <- prepared, eligible o]
        tryFinal o raw_b opt_b ruled_o =
          (guard ruled_o *> compileCoreEquations ((defaultCoreSpec (const False)) { ccs_check_kind_public = False }) o raw_b >>=
             \c -> c <$ guard (isValidMapperTable c)) <|>
          (do guard (bin_list_cand o)
              let s_app = (defaultCoreSpec (const False)) { ccs_check_kind_public = False }
                  s_rev = s_app { ccs_allow_tail_self = True, ccs_allow_accum_self = True }
              (compileCoreEquations s_app o raw_b >>= \c -> c <$ guard (isValidAppendTable c)) <|>
                (compileCoreEquations s_rev o opt_b >>= \c -> c <$ guard (isValidReverseWorkerTable c)) <|>
                (do sig@(ConstructorCaseType _ _ _ ds _ _) <- constructorCaseType (varType o); guard (isTwoListCase sig)
                    let el_ks = [el | d <- ds, Just (_, [el]) <- [caseDatatype d]]
                    compileCoreEquations ((defaultCoreSpec public) { ccs_fixed_kinds = el_ks }) o opt_b <|>
                      compileZipCore public o opt_b)) <|>
          (guard (struct_cand o) *> compileStructuralCore public o opt_b) <|>
          (do guard (partial_cand o)
              ConstructorCaseType _ root _ _ _ _ <- partialConstructorCaseType (varType o)
              cct <- compileCoreEquations ((defaultCoreSpec public) { ccs_partial_root = True }) o opt_b
              cct <$ guard (all (isPartialRootRow root) (cct_rows cct) && length (cct_rows cct) < length (tyConDataCons root))) <|>
          (guard (fold_cand o) *>
             compileCoreEquations ((defaultCoreSpec (const True)) { ccs_allow_top_apply = True, ccs_check_kind_public = False }) o opt_b >>=
             \c -> c <$ guard (isValidFoldTable c)) <|>
          (guard (zip_cand o) *> compileZipCore public o opt_b) <|>
          (do guard (comp_cand o)
              cct <- compileCoreEquations ((defaultCoreSpec (const True))
                       { ccs_allow_zero_cases = True, ccs_allow_top_apply = True, ccs_check_kind_public = False }) o raw_b
              case cct_rows cct of
                [CompiledCoreRow [PatVar f, PatVar g, PatVar x] (RhsApply f' [RhsApply g' [RhsVar x']])]
                  | f == f', g == g', x == x' -> pure cct
                _ -> Nothing)

    final <- forM prepared $ \(owner, body, ruled_owner, mb_guarded) -> case mb_guarded of
      Just cct -> publishCompiledWithGuard owner cct >>= \case
        Just (table, gs) -> pure (Just (finalOwner owner table, table), gs)
        Nothing          -> pure (Nothing, [])
      Nothing
        | Just cct <- tryFinal owner body (prepare body) ruled_owner -> do
            table <- publishCompiledTable owner cct
            pure (Just (finalOwner owner table, table), [])
        | indexed_cand owner, Just (proj, rec_r) <- checkedIndexedProjection prepare owner body -> do
            checked <- publishIndexedProjection owner proj rec_r
            pure (fmap (\t -> (finalOwner owner t, t)) checked, [])
        | otherwise -> pure (Nothing, [])

    let final_entries = catMaybes (map fst final)
        checked_preds = mkNameEnv [(idName v, v) | (v, _) <- final_entries, isFinalStructuralSource v]
        predicate c
          | nameModule_maybe (idName c) == Just (tcg_semantic_mod env)
          , not (idName c `elemNameSet` exported) = Nothing
          | otherwise = checkedBranchPredicate (fromMaybe c (lookupNameEnv checked_preds (idName c)))
    boolean_cases <- fmap catMaybes $ forM [(o, prepare b) | (o, b, _, Nothing) <- prepared, partial_cand o] $
      \(o, b) -> case partialConstructorCaseType (varType o) of
        Just (ConstructorCaseType _ root _ _ _ _) ->
          fmap (\((o', t), sel) -> ((finalOwner o' t, t), sel)) <$>
            compileBooleanGuardCase (Just root) public predicate o b
        Nothing -> pure Nothing

    let reverse_workers = mkNameEnv [(idName w, t) | (Just (w, t), _) <- final, isReverseWorkerTable t]
    reverse_wrappers <- forM
      [ (o, bs, op, el, w_tc) | (o, body, _, _) <- prepared, rev_wrap_cand o
      , Just (bs, op, el, callee) <- [directListReverseWrapper o (prepare body)]
      , Just w_tc <- [lookupNameEnv reverse_workers (idName callee)] ] $ \(o, bs, op, el, w_tc) -> do
        let dom = varType op
            row = CompiledCoreRow [PatVar op] (RhsCall w_tc [el] [RhsVar op, RhsCon nilDataCon [el] []])
        table <- publishCompiledTable o (CompiledCoreTable bs [dom] dom [row] False)
        pure (finalOwner o table, table)

    let references = map idName . exprSomeFreeVarsList (\v -> isId v && nameModule_maybe (idName v) == Just (tcg_semantic_mod env))
        local_owners = mkNameEnv [(idName o, (b, o)) | (b, o) <- owners]
        helperCore name
          | Just (b, o) <- lookupNameEnv local_owners name, isExternalName name, not (eligible o)
          , not (changed o), isJust (constructorHelperType (varType o)) = fmap (o,) <$> b
          | otherwise = pure Nothing
        collectHelpers _ [] = pure []
        collectHelpers seen (nm : rest)
          | nm `elemNameSet` seen = collectHelpers seen rest
          | otherwise = helperCore nm >>= \case
              Just (o, rhs) -> let direct = references rhs in (DigraphNode (o, rhs) nm direct :) <$> collectHelpers (extendNameSet seen nm) (direct ++ rest)
              Nothing -> collectHelpers (extendNameSet seen nm) rest
        lookupHelper helpers actual
          | nameModule_maybe (idName actual) == Just (tcg_semantic_mod env) = lookup actual helpers
          | Just table <- callee actual = Just table
          | otherwise = Nothing
        buildHelper done (AcyclicSCC (o, rhs))
          | Just cct <- compileCoreEquations ((defaultCoreSpec public) { ccs_helper = lookupHelper done, ccs_allow_zero_cases = True }) o rhs
          , [CompiledCoreRow pats _] <- cct_rows cct, all isPatVar pats = (\t -> (o, t) : done) <$> publishCompiledTable o cct
          | Just sig <- constructorCaseType (varType o)
          , not (isBinaryListCase sig || isTwoStructuralCase sig || isSizeListCase sig)
          , Just cct <- compileOrdinaryCase public (lookupHelper done) sig o rhs = (\t -> (o, t) : done) <$> publishCompiledTable o cct
        buildHelper done _ = pure done

    helper_cores <- collectHelpers emptyNameSet (concatMap (references . snd) (filter (eligible_case . fst) root_cores))
    helpers <- foldM buildHelper [] (stronglyConnCompFromEdgedVerticesUniq helper_cores)
    let isEnumBinRow (CompiledCoreRow [PatCon{}, PatVar{}] r) = case r of { RhsVar{} -> True; RhsCon _ _ [] -> True; _ -> False }
        isEnumBinRow _ = False
        certifyRoot (o, rhs)
          | Just build <- checkedPairBuilder char_tables o rhs = build
          | cts_witness_companions scope
          , isJust (specializedRetainedWitnessType (varType o)) =
              (, []) . fmap (o,) <$> publishSpecializedWitness public o rhs
          | otherwise = (, []) <$> case rhs of
              Core.Var target | Just res <- charCaseResultType (varType o) -> forwardSourceCharacter env res o target
              _ | isJust (pairCaseType (varType o)), Just cct <- compilePairCase o rhs ->
                    Just . (o,) <$> publishCompiledTable o cct
                | let enum_arity = monomorphicEnumCaseArity (varType o)
                , eligible_case o
                , Just (con_mb, sig) <- ((\(c, s) -> (Just c, s)) <$> directRetainedWitnessType (varType o)) <|>
                                        ((Nothing,) <$> constructorCaseType (varType o))
                , Just cct <- compileOrdinaryCaseWithWitness con_mb public (lookupHelper helpers) sig o rhs
                , enum_arity /= Just 2 || all isEnumBinRow (cct_rows cct) -> do
                    table <- publishCompiledTable o cct
                    pure $ Just (if isJust enum_arity then setIdDetails o (SourceTableId (idName o) table ExecutableSourceTable) else o, table)
                | otherwise -> publishCertifiedCharacter o rhs

    (root_entries, fields) <- unzip <$> traverse certifyRoot root_cores
    roots <- publishCharacterAliases env root_cores (catMaybes root_entries)
    let helper_tables = mkNameEnv [(tyConName t, t) | (_, t) <- helpers]
        closeH seen [] = seen
        closeH seen (nm : rest)
          | nm `elemNameSet` seen = closeH seen rest
          | Just t <- lookupNameEnv helper_tables nm = closeH (extendNameSet seen nm) (maybe [] (map tyConName) (sourceTableCallees t) ++ rest)
          | otherwise = closeH seen rest
        used = closeH emptyNameSet (concatMap (maybe [] (map tyConName) . sourceTableCallees . snd) roots)
        used_helpers = filter (\(_, t) -> tyConName t `elemNameSet` used) helpers
        helper_owners = mkNameSet (map (idName . fst) used_helpers)
    identities <- fmap catMaybes $ forM
      [ (o, cct) | (o, body, _, _) <- prepared, id_cand o, not (idName o `elemNameSet` helper_owners)
      , Just cct <- [compileCoreEquations ((defaultCoreSpec (const False)) { ccs_allow_zero_cases = True }) o body]
      , [CompiledCoreRow [PatVar x] (RhsVar y)] <- [cct_rows cct], x == y
      ] $ \(o, cct) -> Just . (\t -> (finalOwner o t, t)) <$> publishCompiledTable o cct

    let (boolean_tables, boolean_selectors) = unzip boolean_cases
        boolean_owners = mkNameSet (map (idName . fst) boolean_tables)
        other_final = filter (\(v, _) -> not (idName v `elemNameSet` boolean_owners)) final_entries
    pure (other_final ++ boolean_tables ++ reverse_wrappers ++ identities ++ roots ++ used_helpers,
          concatMap snd final ++ boolean_selectors ++ concat fields)

compilePairCase :: Id -> Core.CoreExpr -> Maybe CompiledCoreTable
compilePairCase owner rhs = do
    _ <- pairCaseType (varType owner)
    cct <- compileCoreEquations (defaultCoreSpec (const False)) owner rhs
    case cct_rows cct of
      [CompiledCoreRow [PatCon dc _ [PatVar a, PatVar b]] r]
        | dc == tupleDataCon Boxed 2
        , let ok (RhsVar v) = v == a || v == b; ok _ = False
        , ok r || case r of { RhsCon dc' _ [f1, f2] -> dc' == dc && ok f1 && ok f2; _ -> False } -> pure cct
      _ -> Nothing

compileOrdinaryCase :: (TyCon -> Bool) -> (Id -> Maybe TyCon) -> ConstructorCaseType -> Id -> Core.CoreExpr
                    -> Maybe CompiledCoreTable
compileOrdinaryCase = compileOrdinaryCaseWithWitness Nothing

compileOrdinaryCaseWithWitness :: Maybe [DataCon] -> (TyCon -> Bool) -> (Id -> Maybe TyCon)
                               -> ConstructorCaseType -> Id -> Core.CoreExpr -> Maybe CompiledCoreTable
compileOrdinaryCaseWithWitness mb_cons public helper sig@(ConstructorCaseType _ _ _ _ pos _) owner rhs = do
    let spec = (defaultCoreSpec public) { ccs_helper = helper, ccs_fixed_kinds = fixedMapTypes sig, ccs_witness_root = mb_cons }
    cct <- compileCoreEquations spec owner rhs
    let multi = isTwoListCase sig || isTwoStructuralCase sig || isSizeListCase sig
    cct <$ guard (all (\(CompiledCoreRow ps _) -> pos < length ps && isPatCon (ps !! pos) &&
                        (multi || all (\(i, p) -> i == pos || isPatVar p) (zip [0 ..] ps))) (cct_rows cct))

sourceMapperTable :: Id -> Core.CoreExpr -> TcM (Maybe (Id, TyCon))
sourceMapperTable owner rhs = do
    env <- getGblEnv
    let public = visibleCaseType (\n -> nameModule_maybe n == Just (tcg_semantic_mod env) || ordinaryImport (tcg_rdr_env env) n)
        mb_cct = (constructorCaseType (varType owner) >>= \sig -> compileOrdinaryCase public (const Nothing) sig owner rhs) <|>
                 (guard (isPairPermutationType (varType owner)) *> compilePairCase owner rhs)
    maybe (pure Nothing) (\cct -> Just . (owner,) <$> publishCompiledTable owner cct) mb_cct

-- | Re-expand a trivial Core RHS whose arrow multiplicities differ from the
-- owner signature after eta-reduction (for example @succN = Succ@ where
-- @Succ :: Nat %1 -> Nat@ but @succN :: Nat -> Nat@).
etaExpandMultiplicityReduced :: Id -> Core.CoreExpr -> Core.CoreExpr
etaExpandMultiplicityReduced owner expr
  | exprType expr `eqType` varType owner = expr
  | exprType expr `eqTypeIgnoringMultiplicity` varType owner
  , let (lams, inner) = Core.collectBinders expr
  , all isTyVar lams
  , exprIsTrivial inner
  , Just (tele, domains, _) <- splitCoreSignature (varType owner)
  , let tvs = binderVars tele
        in_scope0 = mkInScopeSet (extendVarSetList (exprsFreeVars [expr]) tvs)
        alloc sc [] = []
        alloc sc (d : ds) =
          let v = uniqAway sc (mkSysLocal (fsLit "eta") minLocalUnique ManyTy d)
          in v : alloc (extendInScopeSet sc v) ds
        xs = alloc in_scope0 domains
  = if null lams
      then Core.mkLams (tvs ++ xs)
             (Core.mkApps expr (map (Core.Type . mkTyVarTy) tvs ++ map Core.Var xs))
      else if lams `equalLength` tvs
             then let sub = CoreSubst.mkOpenSubst in_scope0
                              [(tv, Core.Type (mkTyVarTy p)) | (tv, p) <- zip lams tvs]
                      inner' = CoreSubst.substExpr sub inner
                  in Core.mkLams (tvs ++ xs) (Core.mkApps inner' (map Core.Var xs))
             else expr
  | otherwise = expr

safeSimpleOptExpr :: SimpleOpts -> Core.CoreExpr -> Core.CoreExpr
safeSimpleOptExpr opts expr
  | hasExistentialExpr expr || hasNativeDependentExpr expr = expr
  | otherwise                                              = simpleOptExpr (opts { so_eta_red = False }) expr

sourceLocalBooleanCases :: NameEnv (Id, Core.CoreExpr) -> NameEnv (Id, Core.CoreExpr) -> TcM ([(Id, TyCon)], [TyCon])
sourceLocalBooleanCases roots definitions = do
    env <- getGblEnv; rdr_env <- getGlobalRdrEnv; dflags <- getDynFlags
    let public = visibleCaseType (\n -> if nameModule_maybe n == Just (tcg_semantic_mod env)
                                          then maybe False isLocalGRE (lookupGRE_Name rdr_env n)
                                          else ordinaryImport rdr_env n)
        prepare = safeSimpleOptExpr (initSimpleOpts dflags)
        fresh o = isNothing (sourceTableOccurrence env o >>= sourceTableId_maybe)
        ordered = sortBy (\a b -> stableNameCmp (idName (fst a)) (idName (fst b))) . nonDetNameEnvElts
    predicates <- forM
      [ (o, cct) | (o, body) <- ordered definitions, fresh o
      , Just sig@(ConstructorCaseType _ _ _ _ _ res) <- [constructorCaseType (varType o)]
      , isTwoStructuralCase sig, res `eqType` boolTy
      , Just cct <- [compileStructuralCore public o (prepare body)]
      ] $ \(o, cct) -> (o,) <$> publishCompiledTable o cct
    let local_map = mkNameEnv [(idName o, t) | (o, t) <- predicates]
        predicate c = lookupNameEnv local_map (idName c) <|> (sourceTableOccurrence env c >>= checkedBranchPredicate)
    pairs <- fmap catMaybes $ forM [(o, prepare b) | (o, b) <- ordered roots, fresh o, isJust (partialConstructorCaseType (varType o))] $
      uncurry (compileBooleanGuardCase Nothing public predicate)
    let (cases, selectors) = unzip pairs
        used = mkNameSet [tyConName c | (_, t) <- cases, c <- fromMaybe [] (sourceTableCallees t)]
    pure (filter ((`elemNameSet` used) . tyConName . snd) predicates ++ cases, selectors)
