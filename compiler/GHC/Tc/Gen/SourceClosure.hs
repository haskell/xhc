-- | Certify and publish closed type-family equations for scope-indexed GADTs,
-- rank-2 renaming and substitution closures, and indexed environment lookups.
--
-- See Note [Certifying a checked source closure] and
-- Note [Indexed GADT decision-tree and continuation compilation].
module GHC.Tc.Gen.SourceClosure
  ( publishCheckedSourceClosures
  , hasCheckedSourceClosureCandidates
  , earlyClosureCandidateType
  , retainedOnlyIndexedType
  , earlyIndexedLookups
  , pruneUnusedIndexedLookups
  , sourceEarlyClosureTables
  , checkLocalIndexedLookupExports
  , validateEarlyIndexedLookups
  , finalizeEarlyClosureTypes
  ) where

import GHC.Prelude

import Control.Applicative ((<|>))
import Control.Monad (foldM, guard, unless, when, zipWithM, zipWithM_)
import Control.Monad.Fix (mfix)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Maybe (MaybeT(..))
import Data.Foldable (asum, for_)
import Data.List (elemIndex, find, findIndex, isPrefixOf, nubBy, partition, sortBy, sortOn)
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, listToMaybe, mapMaybe, maybeToList)

import GHC.Builtin.KnownKeys (buildIdKey, patErrorIdKey, wildCardKey)
import GHC.Builtin.Modules (gHC_INTERNAL_BASE)
import GHC.Builtin.WiredIn.Types (consDataCon, manyDataConTy, matchableDataConTy, nilDataCon, unmatchableDataConTy)
import GHC.Core (CoreBind, CoreExpr, CoreRule, isNativeIndexDataAlt, isNativeIndexedDataAlt)
import qualified GHC.Core as Core
import GHC.Core.Coercion (abstractNativeIndices, coercionLKind, coercionRKind, coercionRole, isReflCo, lookupCoVar, mkNomReflCo, mkSymCo, mkTransCo, mkTyConAppCo, setNominalRole_maybe)
import GHC.Core.Coercion.Axiom
  ( CoAxBranch, ClosedTyFam(CTF), CoAxiomRule(UnbranchedAxiom), Role(Nominal, Representational)
  , coAxiomBranches, coAxiomName, coAxiomRole, coAxBranchCoVars, coAxBranchLHS, coAxBranchRHS, coAxBranchTyVars, fromBranches, numBranches )
import GHC.Core.ConLike (ConLike(PatSynCon, RealDataCon))
import GHC.Core.PatSyn (patSynSig)
import qualified GHC.Core.DataCon as DC
import GHC.Core.Dependent (hasExistentialExpr, hasNativeDependentExpr)
import GHC.Core.FamInstEnv (emptyFamInstEnvs, mkBranchedCoAxiom, mkCoAxBranch, normaliseTcAppWithFuel)
import GHC.Core.FVs (exprFreeVars, exprSomeFreeVarsList)
import GHC.Core.Make (mkWildValBinder)
import GHC.Core.OpenWhnf (appliedKind, checkedMultiplicityCast, checkedPromoted)
import GHC.Core.Predicate (isDictId, mkNomEqPred, tyCoVarsOfTypesWellScoped)
import GHC.Core.Reduction (reductionReducedType)
import GHC.Core.Rules (RuleEnv)
import GHC.Core.SimpleOpt (SimpleOpts(so_eta_red), simpleOptExpr)
import GHC.Core.Subst (Subst(Subst), extendCvSubst, extendIdSubst, extendTvSubst, mkEmptySubst, mkOpenSubst, substCo, substExpr, substTy)
import GHC.Core.TyCo.Compare (eqType, eqTypes)
import GHC.Core.TyCo.FVs (tyCoVarsOfCo, tyCoVarsOfType, tyConsOfType, tyConsOfTypes)
import GHC.Core.TyCo.Rep (Coercion(..), MCoercion(MRefl), Scaled(..), Type(..), UnivCoDeps(..), UnivCoProvenance(ZappedProv), scaledThing)
import GHC.Core.TyCon
  ( AlgTyConFlav(VanillaAlgTyCon), FamTyConFlav(ClosedTypeFamilyTyCon), Injectivity(NotInjective)
  , TyCon, TyConBinder, TyConBndrVis(AnonTCB, NamedTCB), closedFamilyTyConCoAxiom_maybe, famTyConFlav_maybe
  , isAlgTyCon, isBoxedDataTyCon, isFamilyTyCon, isNewTyCon, isPromotedDataCon, isPromotedDataCon_maybe, isTypeDataTyCon, isTypeFamilyTyCon
  , isDataFamilyTyCon, isDataFamInstTyCon, tyConDataFamCoercion_maybe
  , mkAlgTyCon, mkAnonTyConBinder, mkFamilyTyCon, mkLevPolyDataTyConRhs, mkNamedTyConBinder
  , mkNamedTyConBinders, mkTyConKind, mkTyConKindWithMatchability, synTyConRhs_maybe, tyConArity
  , tyConBinders, tyConDataCons, tyConKind, tyConName, tyConRepName_maybe, unwrapNewTyConEtad_maybe )
import GHC.Core.TyCon.Set (TyConSet)
import GHC.Core.Type
  ( FunTyFlag(FTF_T_T), Kind, coreFullView, getTyVar_maybe, isLiftedTypeKind, isManyTy, isOneTy
  , liftedTypeKind, lookupTyVar, mkAppTys, mkCastTy, mkSpecForAllTys, mkTyConApp, mkTyVarTy, mkTyVarTys
  , mkVisFunTyManyU, splitForAllForAllTyBinders, splitForAllTyVars, splitFunTy_maybe, splitFunTys
  , splitTyConApp_maybe, substTyUnchecked, substTyWith, tyConAppTyCon_maybe, tyCoVarsOfTypes, typeKind, zipTvSubst )
import GHC.Core.Unify (alwaysBindTv, tcMatchTys, tcUnifyTys)
import GHC.Core.Utils (exprType, stripTicksE)
import GHC.Data.Graph.Directed (Node(..), SCC(..), flattenSCC, stronglyConnCompFromEdgedVerticesUniq)
import GHC.Driver.Config (initSimpleOpts)
import GHC.Driver.DynFlags (GeneralFlag(Opt_EnableRewriteRules, Opt_Hpc), HasDynFlags(getDynFlags))
import GHC.Driver.Env (visibleSourceRuleHeads)
import GHC.Iface.RuleScope (countsForModule, loadRuleScope)
import GHC.Driver.Plugins (hasActiveCorePlugins)
import GHC.Hs.Utils (CollectFlag(CollNoDictBinders), collectHsBindBinders)
import GHC.Iface.Env (lookupOrig)
import GHC.Iface.Recomp.Tables (followsTable, reachedFamilies)
import GHC.Tc.Errors.Types (RetainedQuantificationError(RetainedSourceRule), TcRnMessage(..))
import GHC.Tc.Gen.SizeChange (SizeArg(..), SizePat(..), basicSct, callGraph, checkSctGraphs)
import GHC.Tc.Gen.SourceTable
  ( currentImportedId, hasSourceMethodRule, isBootModuleReady, isNominalStructuralSource, isReflexiveNominalProof, ordinaryImport
  , rebuildSourceFamilyWith, recordReadBodies, sourceEquationDatatypes, sourceRuleOwners, sourceTableCallees, sourceTableKind
  , sourceTableOwner, splitRequiredForeach, strictFieldsAcyclic, strictTableConFieldTypes, tidySourceAxBranch, visibleSourceMethodRules )
import GHC.Tc.TyCl.Build (buildDataCon, newImplicitBinder, newTyConRepName)
import GHC.Tc.Types (tcVisibleOrphanMods)
import GHC.Tc.Utils.Env (tcLookupIdMaybe)
import GHC.Tc.Utils.Instantiate (freshenTyVarBndrs)
import GHC.Tc.Utils.Monad
  ( SourceCheckState(..), TcGblEnv(..), TcM, TcRef, addErr, allM, failIfErrsM, getGblEnv, getGlobalRdrEnv, getTopEnv, goptM
  , liftIO, newSysName, newTcRef, orM, readTcRef, setSrcSpan, writeTcRef )
import GHC.Tc.Utils.TcType (isTyFamFree)
import GHC.Types.Avail (AvailInfo, availsToNameSet)
import GHC.Types.Basic (SourceTableOrigin(NominalSourceTable))
import GHC.Types.Id
  ( Id, idCoreRules, idDetails, idMult, idName, isClassOpId_maybe, isDFunId, isDataConWorkId_maybe
  , isDataConWrapId_maybe, isDeadBinder, isFCallId, isJoinId, isPrimOpId_maybe
  , mkLocalCoVar, mkLocalId, setIdExported, sourceTableId_maybe )
import GHC.Types.Id.Info (IdDetails(CheckedClosureSourceTableId, SourceTableId, UninterpTableId, VanillaId))
import GHC.Types.Id.Make (DataConBangOpts(FixedBangOpts))
import GHC.Types.InlinePragma (isNeverActive)
import GHC.Types.Name
  ( Name, NamedThing(getName), isExternalName, isWiredInName, mkDataOcc, mkInstTyCoOcc
  , mkSourceTableOcc, mkTcOcc, mkTyVarOcc, mkVarOcc, nameModule_maybe, nameOccName, nameSrcSpan
  , nameStableString, occNameString, stableNameCmp )
import GHC.Types.Name.Env (NameEnv, emptyNameEnv, extendNameEnvList, filterNameEnv, isEmptyNameEnv, lookupNameEnv, mapNameEnv, mkNameEnv, nonDetNameEnvElts, plusNameEnv_C)
import GHC.Types.Name.Occurrence (lookupOccEnv, mkOccEnv_C, sourceTableTermOcc)
import GHC.Types.Name.Reader (isLocalGRE, lookupGRE_Name)
import GHC.Types.Name.Set (NameSet, elemNameSet, emptyNameSet, extendNameSet, extendNameSetList, intersectsNameSet, mkNameSet, nameSetElemsStable, unionNameSet, unionNameSets)
import GHC.Types.SourceText (SourceText(NoSourceText))
import GHC.Types.SrcLoc (noSrcSpan, unLoc)
import GHC.Types.Tickish (GenTickish(Breakpoint, ProfNote, SourceNote))
import GHC.Types.TyThing (TyThing(ACoAxiom, AConLike, ATyCon, AnId), implicitTyConThings)
import GHC.Types.TypeEnv (TypeEnv, lookupTypeEnv, typeEnvElts, typeEnvIds)
import GHC.Types.Unique (hasKey)
import GHC.Types.Unique.DSet (isEmptyUniqDSet)
import GHC.Types.Unique.Set (addOneToUniqSet, delOneFromUniqSet, elementOfUniqSet, emptyUniqSet, mkUniqSet, nonDetEltsUniqSet, unionManyUniqSets, unionUniqSets)
import GHC.Types.Var
  ( CoVar, ForAllTyFlag(Inferred, Required, Specified), TyVar, Var, VarBndr(Bndr), eqForAllVis, isCoVar, isFUNArg, isId
  , isLocalId, isTyVar, mkTyVar, mkTyVarBinders, setIdDetails, setVarType, varType )
import GHC.Types.Var.Env (VarEnv, delVarEnvList, elemVarEnv, emptyVarEnv, extendVarEnv, extendVarEnvList, isEmptyVarEnv, lookupVarEnv, mapVarEnv, mkInScopeSet, mkVarEnv)
import GHC.Types.Var.Set (VarSet, anyVarSet, dVarSetElems, elemVarSet, emptyVarSet, extendVarSet, intersectsVarSet, isEmptyVarSet, mkVarSet, subVarSet, unionVarSet)

{- Note [Certifying a checked source closure]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Functions that substitute or rename de Bruijn variables pass higher-order
callbacks under binders. Direct promotion cannot express a fresh lambda at each
recursive step because promoted Haskell types lack general type-level lambdas
(GHC Proposal #378, §4.6 and §4.11; GHC Proposal #509). Following Eisenberg and
Stolarek (Haskell Symposium 2014) and Danvy and Nielsen (PPDP 2001 / BRICS
RS-01-23), `GHC.Tc.Gen.SourceClosure` certifies unary (`UTerm n`, `Fin n`) and
binary (`Term g a`, `Lookup g a`) renaming and substitution chains by
defunctionalizing inline replacement callbacks into a private closure GADT
(`$closure:`) interpreted by nominal closed type families (`$apply:`, `$lookup:`).

When a provider exports the underlying operations (`ext`, `rename`, `exts`,
`subst` or their unary counterparts), each operation receives its own nominal
closed type family over unmatchable (`%U`, GHC Proposal #242; Kiss et al.,
ICFP 2019) callback kinds. Every generated equation preserves call-by-need
definedness (Johann and Voigtländer, Fundam. Inform. 2006; Schmidt-Schauß,
Sabel, and Machkasova, LMCS 2015):
  1. GHC compiles the equations from desugared Core. An early table is not
     compiled again after the Simplifier ('validateEarlyIndexedLookups').
     Without plugins, HPC, or an active user `RULES` on the owner or a
     reachable helper, the Simplifier keeps the meaning of the owner. So the
     equations still describe the code that runs: when the Simplifier
     inlines a helper, the shape of the Core changes, but the result does
     not. The nominal certifier uses the same argument for its ordinary
     tables (Note [Certifying source equations from Core] in
     GHC.Tc.Gen.SourceTable, item 3). The three conditions stay: with a
     plugin or HPC, GHC does not accept the early table, and an active user
     rule gives the error `RetainedSourceRule`. A traversal recipe
     (`$closure:`, `$substMap:`, `$weaken:`) must still be identical in
     desugared and post-Simplifier Core.

     A late indexed table ('publishCheckedSourceClosures') also compiles
     the final RHS of the owner. If the final RHS compiles, its rows must
     agree with the desugared rows. If it does not compile, the desugared
     rows stand in for it, under the same conditions as an early table:
     no HPC, no Core plugin, no late plugin, no active user rule on the
     owner or a reachable helper, and only certified calls in desugared
     Core. A rule does not give an error here; GHC only publishes no table.
     The reachable helpers come from desugared Core, from final Core
     (because after CSE the final RHS can be another function such as
     `countR = sizeR`), and from the transitive closure of called source
     tables and their companion families. A tidied Id has no rules, so the
     rule check reads the rules of this module from 'tcg_rules' for both
     compiled final rows and desugared fallback rows. If the final RHS
     compiles but its rows do not agree, GHC publishes no table. The
     compiler of the final RHS uses the desugared rows as hints for an
     inlined helper or callback. If a compiled branch disagrees with its
     hint, GHC records a semantic mismatch and publishes no table instead
     of falling back to the desugared rows. In a mutually recursive group,
     the desugared rows stand in only for the members whose final RHS does
     not compile without a hint mismatch.
  2. Constructor fields and scrutinized branches must stay lazy.
  3. Referenced source datatypes and constructors must be exported or ordinarily
     imported, with no active user `RULES` on the owner or reachable helpers.
  4. GHCi `Breakpoint` ticks and dead lifted local bindings are ignored during
     inspection while leaving the executable Core untouched.
-}

{- Note [Indexed GADT decision-tree and continuation compilation]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Scope-indexed functions outside inline-closure chains share `compileIndexedCore`:
  1. Mixed `forall`/value telescopes (`splitMixedPiTys`) preserve `Inferred` and
     `Specified` binders, rank-2 callback domains, and point-free unary lazy
     constructors (`ids = UVar`, `shift = FS`).
  2. Single-constructor existential input packages (`Marked g -> Found g`)
     unwrap a local worker (`$wfindMarked`) when all fields forward in order.
  3. Exhaustive `Case (Var v)` trees refine nominal GADT `EqSpec` equalities
     (`tcUnifyTys alwaysBindTv`; Cockx and Abel, ICFP 2018; Maranget, ML 2008).
     Missing or `patError` branches are refuted when constructor unification
     leaves another value parameter uninhabited (`dataConCannotMatch`).
  4. A direct single-constructor existential `Case` on a structurally smaller
     recursive call compiles to a private `$case:` continuation family.
  5. Leaf expressions support bound variables, neutral callback applications,
     lazy promoted constructors, floated constructor helpers, certified
     `SourceTable` calls (including `-O2` inlined callback verification against
     `normaliseTcApp`), and structurally decreasing recursive calls.
  6. The checked rows are the certificate. The number of value parameters and
     the presence of recursion or table calls do not change it. Thus
     `certifiedShape` accepts a non-recursive function with one parameter, as
     it does a recursive one. Only a non-recursive function with a callback
     parameter has an additional shape check on its result.
  7. A recursive call passes each value parameter in one of three forms. It
     passes the parameter unchanged. It passes a value built from the fields
     of the pattern of that parameter, which is smaller or the same. Or, if
     the row matches the parameter only with a variable, it passes any leaf
     expression without a recursive call. Examples are a changed accumulator
     (`depthAcc (S acc) b`) and a changed callback built by a certified call
     (`mapVars (extU f) b`). At least one parameter must get smaller.
     Every parameter that a row scrutinises has a constructor pattern in that
     row, because `descendTree` expands each `DEFAULT` branch into the missing
     constructors. So a scrutinised parameter never grows. A rebuilt value
     that is not smaller is the same value, so it selects the same branch.
     Along a chain of calls, the first scrutinised parameter of the tree
     eventually stays the same, then the next one on the path stays the same,
     and so on. The tree is finite, so a chain in which each call makes a
     scrutinised parameter smaller is finite. This is a lexicographic order
     along the decision tree; compare the size-change argument in
     Note [Size-change termination] in GHC.Tc.Gen.SizeChange.
-}

type BindEnv = VarEnv CoreExpr
type MixedPiSpec = Either (ForAllTyFlag, TyVar) Type

mkBindEnv :: [(Id, CoreExpr)] -> BindEnv
mkBindEnv = mkVarEnv . reverse

-- | Ticks that do not change pure value semantics or strictness.
-- Keep 'HpcTick' excluded to preserve the HPC soundness guard in
-- Note [Fallback for uncertified local source functions] in
-- GHC.Tc.Gen.SourceTable.
isSourceBreakpoint :: GenTickish pass -> Bool
isSourceBreakpoint Breakpoint{} = True
isSourceBreakpoint SourceNote{} = True
isSourceBreakpoint ProfNote{}   = True
isSourceBreakpoint _            = False

stripBreakpointTicks :: [CoreBind] -> [(Id, CoreExpr)]
stripBreakpointTicks binds = [(v, stripTicksE isSourceBreakpoint rhs) | (v, rhs) <- Core.flattenBinds binds]

{- Note [Expanding desugared build list literals in source closures]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
When '-fenable-rewrite-rules' is active (for example at '-O1' and '-O2'), the
desugarer lowers a non-empty list literal @[e1, e2]@ into a call to
@GHC.Internal.Base.build@:

  build @el (\@a c n -> c e1 (c e2 n))

Without expansion, 'hasOnlyAllowedCalls' and 'compileIndexedCore' reject the
binding because @build@ is neither a data constructor nor a source-table
callee.

'expandBuildListLiterals' rewrites closed list-literal calls to
@GHC.Internal.Base.build@ back into @(:)@ and @[]@ constructor applications
when all of the following hold:
  1. No local, visible, or unloaded rewrite rule targets @build@
     ('buildListLiteralsClean').
  2. None of the list elements mentions the @build@ algebra binders
     (@a@, @c@, @n@).

Whenever a binding (or a reachable helper) uses this expansion, the owner's
'CheckedClosureSourceTableId' records @GHC.Internal.Base.build@ in its helper
list. This preserves soundness across local rule validation
('validateEarlyIndexedLookups'), interface serialization, and downstream
clients that import an unfolding (for example under @INLINABLE@) while
defining an orphan rule on @build@.
-}

-- | Expand GHC-desugared list-literal calls to @GHC.Internal.Base.build@
-- back into @(:)@ and @[]@ constructors, returning the @build@ 'Id' when any
-- expansion occurred.
-- See Note [Expanding desugared build list literals in source closures].
expandBuildListLiterals :: CoreExpr -> (CoreExpr, Maybe Id)
expandBuildListLiterals = go
  where
    go expr
      | Just (b_id, expanded) <- unwrap_build expr = (expanded, Just b_id)
    go (Core.App f a) =
      let (f', b1) = go f; (a', b2) = go a
      in (Core.App f' a', b1 <|> b2)
    go (Core.Lam b e) =
      let (e', b1) = go e
      in (Core.Lam b e', b1)
    go (Core.Let bind e) =
      let (bind', b1) = go_bind bind; (e', b2) = go e
      in (Core.Let bind' e', b1 <|> b2)
    go (Core.Case s b t alts) =
      let (s', b0) = go s
          (alts', bs) = unzip [let (rhs', br) = go rhs in (Core.Alt con vs rhs', br) | Core.Alt con vs rhs <- alts]
      in (Core.Case s' b t alts', asum (b0 : bs))
    go (Core.Cast e co) =
      let (e', b1) = go e
      in (Core.Cast e' co, b1)
    go (Core.Tick tk e) =
      let (e', b1) = go e
      in (Core.Tick tk e', b1)
    go e = (e, Nothing)

    go_bind (Core.NonRec b e) =
      let (e', b1) = go e
      in (Core.NonRec b e', b1)
    go_bind (Core.Rec bs) =
      let (bs', bs_used) = unzip [let (e', bu) = go e in ((b, e'), bu) | (b, e) <- bs]
      in (Core.Rec bs', asum bs_used)

    unwrap_build expr
      | (Core.Var b_id, [Core.Type el, lam_arg]) <- Core.collectArgs expr
      , b_id `hasKey` buildIdKey
      , Core.Lam tv lam1 <- stripTicksE isSourceBreakpoint lam_arg
      , Core.Lam c_id lam2 <- stripTicksE isSourceBreakpoint lam1
      , Core.Lam n_id alg <- stripTicksE isSourceBreakpoint lam2
      , isTyVar tv, isValueVar c_id, isValueVar n_id, c_id /= n_id
      = (b_id,) <$> expand_alg (mkVarSet [tv, c_id, n_id]) el c_id n_id (stripTicksE isSourceBreakpoint alg)
      | otherwise = Nothing

    expand_alg _ el _ n_id (Core.Var v)
      | v == n_id = Just (Core.mkConApp nilDataCon [Core.Type el])
    expand_alg bound el c_id n_id e
      | (Core.Var hd_fn, [item, rest]) <- Core.collectArgs e
      , hd_fn == c_id
      , not (Core.isTyCoArg item), not (Core.isTyCoArg rest)
      , not (exprFreeVars item `intersectsVarSet` bound)
      = let (item', _) = go item
        in (\r -> Core.mkConApp consDataCon [Core.Type el, item', r])
           <$> expand_alg bound el c_id n_id (stripTicksE isSourceBreakpoint rest)
    expand_alg _ _ _ _ _ = Nothing

-- | Lazily apply 'expandBuildListLiterals' to each binding when enabled,
-- returning the expanded pairs and a per-binding map recording whether @build@
-- was expanded.
-- See Note [Expanding desugared build list literals in source closures].
expandBuildBinds :: Bool -> [(Id, CoreExpr)] -> ([(Id, CoreExpr)], NameEnv (Maybe Id))
expandBuildBinds False pairs = (pairs, emptyNameEnv)
expandBuildBinds True pairs =
    let results = [(v, expandBuildListLiterals rhs) | (v, rhs) <- pairs]
    in ([(v, fst r) | (v, r) <- results], mkNameEnv [(idName v, snd r) | (v, r) <- results])

-- | Return @[GHC.Internal.Base.build]@ when any binding in @names@ expanded a
-- desugared @build@ list literal.
buildDepsOf :: NameEnv (Maybe Id) -> [Name] -> [Id]
buildDepsOf build_used names
  | isEmptyNameEnv build_used = []
  | otherwise = take 1 [b | n <- names, Just (Just b) <- [lookupNameEnv build_used n]]

-- | True when @GHC.Internal.Base.build@ has no local, visible, or unloaded
-- rewrite rules under '-fenable-rewrite-rules'.
-- See Note [Expanding desugared build list literals in source closures].
buildListLiteralsClean :: RuleEnv -> NameSet -> NameSet -> TcM Bool
buildListLiteralsClean visible rule_heads local_rules = do
    rewriting <- goptM Opt_EnableRewriteRules
    if not rewriting
      then pure False
      else do
        build_ready <- isBootModuleReady gHC_INTERNAL_BASE
        if not build_ready
          then pure False
          else do
            build_name <- lookupOrig gHC_INTERNAL_BASE (mkVarOcc "build")
            mb_build <- tcLookupIdMaybe build_name
            pure $ not (build_name `elemNameSet` local_rules)
                && not (build_name `elemNameSet` rule_heads)
                && maybe True (not . hasSourceMethodRule visible) mb_build

safeSimpleOptBind :: SimpleOpts -> (Id, CoreExpr) -> (Id, CoreExpr)
safeSimpleOptBind opts (v, rhs)
  | hasNativeDependentExpr (Core.Type (varType v)) || hasNativeDependentExpr rhs || hasExistentialExpr rhs = (v, rhs)
  | otherwise = (v, simpleOptExpr (opts { so_eta_red = False }) rhs)

isValueVar :: Id -> Bool
isValueVar v = isId v && not (isCoVar v)

isConstructorId :: Id -> Bool
isConstructorId v = isJust (isDataConWorkId_maybe v <|> isDataConWrapId_maybe v)

lazyConstructor :: DC.DataCon -> Bool
lazyConstructor con =
    not (any DC.isBanged (DC.dataConImplBangs con)) &&
    null (DC.dataConRepArgBinders con) && null (DC.dataConStupidTheta con)

constructorOnlyExpr :: CoreExpr -> Bool
constructorOnlyExpr expr = maybe False (all constructorOnlyExpr . snd) (constructorCall expr)

isPatErrorExpr :: BindEnv -> CoreExpr -> Bool
isPatErrorExpr bindings = check (2 :: Int)
  where
    check 0 _ = False
    check d expr = case snd (collectMixedBinders expr) of
      Core.Case scrut _ _ [] -> check d scrut
      body | (Core.Var v, _) <- Core.collectArgs body ->
               v `hasKey` patErrorIdKey || maybe False (check (d - 1)) (lookupVarEnv bindings v)
           | otherwise -> False

isPatErrorHelper :: BindEnv -> Id -> Bool
isPatErrorHelper bind_env v = maybe False (isPatErrorExpr bind_env) (lookupVarEnv bind_env v)

-- | A private binding that the simplifier floated out of a table owner:
-- a constructor tree, possibly under type lambdas. A constant such as
-- @lvl = S Z@ has no type lambda. expandTypeHelper puts the body back.
isFloatedConstructorHelper :: (Id -> Bool) -> BindEnv -> Id -> Bool
isFloatedConstructorHelper is_public bind_env v
  | not (is_public v), Just decl <- lookupVarEnv bind_env v =
      (case function decl of { Just (_, [], body) -> constructorOnlyExpr body; _ -> False }) ||
      isJust (validConstructorAliasBody decl)
  | otherwise = False

hasOnlyAllowedCalls :: (Id -> Bool) -> [Name] -> CoreExpr -> Bool
hasOnlyAllowedCalls allow_extra allowed =
    null . exprSomeFreeVarsList
      (\v -> isValueVar v && not (v `hasKey` patErrorIdKey) && idName v `notElem` allowed &&
             not (isConstructorId v) && not (allow_extra v))

reachable :: BindEnv -> Id -> [Name]
reachable bind_env root = walk emptyVarSet [] [root]
  where
    walk !_ acc [] = acc
    walk !seen acc (v : rest)
      | v `elemVarSet` seen = walk seen acc rest
      | Just body <- lookupVarEnv bind_env v =
          let fvs = exprSomeFreeVarsList (\u -> u `elemVarEnv` bind_env && not (isPatErrorHelper bind_env u)) body
          in walk (extendVarSet seen v) (idName v : acc) (fvs ++ rest)
      | otherwise = walk seen acc rest

expandTypeHelper :: BindEnv -> CoreExpr -> CoreExpr
expandTypeHelper bindings rhs
  | (Core.Var helper, args) <- Core.collectArgs rhs
  , Just decl <- lookupVarEnv bindings helper
  , Just (tvs, [], body) <- function decl
  , Just tys <- traverse indexedTypeArg args, length tvs == length tys
  , let in_scope = mkInScopeSet (foldl' unionVarSet (exprFreeVars body) (map (exprFreeVars . Core.Type) tys))
        sub = foldl' (\s (tv, ty) -> extendTvSubst s tv ty) (mkEmptySubst in_scope) (zip tvs tys)
        expanded = substExpr sub body
  , exprType expanded `eqType` exprType rhs = expanded
  | otherwise = rhs

indexedTypeArg :: CoreExpr -> Maybe Type
indexedTypeArg (Core.Type ty) = Just ty
indexedTypeArg _              = Nothing

isSafeMultOrReflCo :: Coercion -> Bool
isSafeMultOrReflCo co
  | coercionLKind co `eqType` coercionRKind co || checkedMultiplicityCast co = True
isSafeMultOrReflCo (UnivCo _ _ lhs rhs _)
  | Just (FTF_T_T, ma, mult, arg, res) <- splitFunTy_maybe lhs
  , Just (FTF_T_T, ma', mult', arg', res') <- splitFunTy_maybe rhs =
      okMa ma ma' && okMult mult mult' && arg `eqType` arg' && res `eqType` res'
  where
    okMa a b = a `eqType` b || (a `eqType` matchableDataConTy && b `eqType` unmatchableDataConTy)
    okMult a b = a `eqType` b || (isOneTy a && isManyTy b)
isSafeMultOrReflCo (SubCo c) = isSafeMultOrReflCo c
isSafeMultOrReflCo (TransCo c1 c2) = isSafeMultOrReflCo c1 && isSafeMultOrReflCo c2
isSafeMultOrReflCo ForAllCo{ fco_tcv = tv, fco_visL = l, fco_visR = r, fco_ma = ma, fco_kind = MRefl, fco_body = b } =
    isTyVar tv && (eqForAllVis l r || (isInvisiblePiFlag l && isInvisiblePiFlag r)) &&
    (coercionLKind ma `eqType` coercionRKind ma ||
     (coercionLKind ma `eqType` matchableDataConTy && coercionRKind ma `eqType` unmatchableDataConTy)) &&
    isSafeMultOrReflCo b
isSafeMultOrReflCo FunCo{ fco_afl = FTF_T_T, fco_afr = FTF_T_T, fco_ma = cm, fco_mult = cw, fco_arg = c1, fco_res = c2 } =
    (coercionLKind cm `eqType` coercionRKind cm ||
     (coercionLKind cm `eqType` matchableDataConTy && coercionRKind cm `eqType` unmatchableDataConTy)) &&
    (coercionLKind cw `eqType` coercionRKind cw || (isOneTy (coercionLKind cw) && isManyTy (coercionRKind cw))) &&
    coercionLKind c1 `eqType` coercionRKind c1 && coercionLKind c2 `eqType` coercionRKind c2
isSafeMultOrReflCo _ = False

weakeningBody :: CoreExpr -> Maybe CoreExpr
weakeningBody (Core.Cast body co) = guard (isSafeMultOrReflCo co) *> weakeningBody body
weakeningBody body                = Just body

caseCoercion :: [Var] -> Coercion -> Bool
caseCoercion scope = go
  where
    go (Refl _)            = True
    go (GRefl _ _ MRefl)   = True
    go (CoVarCo cv)        = cv `elem` scope
    go (TyConAppCo _ _ cs) = all go cs
    go (AppCo a b)         = go a && go b
    go (TransCo a b)       = go a && go b
    go (SubCo c)           = go c
    go (SymCo c)           = go c
    go (SelCo _ c)         = go c
    go _                   = False

-- | Check a coercion argument to a constructor application. Accept the
-- coercions allowed by 'caseCoercion', plus a nominal zapped 'UnivCo'
-- whose dependencies have no coercion holes and all lie in @scope@.
-- The caller still requires the substituted endpoints to agree ('eqType')
-- or match a pattern 'CoVar', so no 'UnivCo' enters a published branch.
-- See Note [Telescope proofs in indexed tables].
conProofCoercion :: [Var] -> Coercion -> Bool
conProofCoercion scope = go
  where
    go (Refl _)            = True
    go (GRefl _ _ MRefl)   = True
    go (CoVarCo cv)        = cv `elem` scope
    go (UnivCo { uco_prov = ZappedProv, uco_role = Nominal, uco_deps = deps }) =
      case deps of
        NoUnivCoDeps      -> True
        UnivCoDeps cvs hs -> isEmptyUniqDSet hs && all (`elem` scope) (dVarSetElems cvs)
    go (TyConAppCo _ _ cs) = all go cs
    go (AppCo a b)         = go a && go b
    go (TransCo a b)       = go a && go b
    go (SubCo c)           = go c
    go (SymCo c)           = go c
    go (SelCo _ c)         = go c
    go _                   = False

-- | The proofs of a row that unification uses. A proof with a runtime index
-- on its left side stays only a Given of the row.
-- See Note [Visible foreach owners of indexed tables].
unifiedProofs :: [CoVar] -> [Coercion]
unifiedProofs proofs =
    [co | p <- proofs, let co = CoVarCo p, not (isRuntimeIndex (coercionLKind co))]
  where
    isRuntimeIndex ty = case coreFullView ty of { TermVarTy{} -> True; _ -> False }

branchBody :: [Var] -> CoreExpr -> Maybe CoreExpr
branchBody binders (Core.Cast body co) = guard (caseCoercion (filter isCoVar binders) co) *> branchBody binders body
branchBody _ body                      = Just body

isDeadLocalLet :: Var -> CoreExpr -> Bool
isDeadLocalLet b e = isLocalId b && isLiftedTypeKind (typeKind (varType b)) && not (b `elemVarSet` exprFreeVars e)

function :: CoreExpr -> Maybe ([TyVar], [Id], CoreExpr)
function expr = do
    let (binders, body) = collect [] expr
        (ty_binders, tm_binders) = span isTyVar binders
    guard (all isValueVar tm_binders)
    pure (ty_binders, tm_binders, body)
  where
    collect bs (Core.Lam b body) = collect (b : bs) body
    collect bs (Core.Let (Core.NonRec b _) body) | isDeadLocalLet b body = collect bs body
    collect bs body = (reverse bs, body)

collectMixedBinders :: CoreExpr -> ([Var], CoreExpr)
collectMixedBinders = go []
  where
    go acc (Core.Lam b e) | isTyVar b || isValueVar b = go (b : acc) e
    go acc (Core.Let (Core.NonRec b _) e) | isDeadLocalLet b e = go acc e
    go acc (Core.Cast e co) | isSafeMultOrReflCo co = go acc e
    go acc e = (reverse acc, e)

application :: CoreExpr -> Maybe (CoreExpr, [CoreExpr])
application expr = do
    let (head_expr, args) = Core.collectArgs expr
        (_, values) = span Core.isTyCoArg args
    guard (all (not . Core.isTyCoArg) values)
    pure (head_expr, values)

constructorCall :: CoreExpr -> Maybe (DC.DataCon, [CoreExpr])
constructorCall rhs = do
    (head_expr, fields) <- weakeningBody rhs >>= application
    Core.Var make <- weakeningBody head_expr
    con <- isDataConWorkId_maybe make <|> isDataConWrapId_maybe make
    pure (con, fields)

caseOn :: Id -> CoreExpr -> Maybe [(DC.DataCon, [Var], CoreExpr)]
caseOn target (Core.Case (Core.Var scrutinee) _ _ alts) | target == scrutinee =
    traverse (\case Core.Alt (Core.DataAlt con) bs rhs -> Just (con, bs, rhs); _ -> Nothing) alts
caseOn _ _ = Nothing

unwrapLocalCallbackLets :: CoreExpr -> CoreExpr
unwrapLocalCallbackLets expr
  | hasNativeDependentExpr expr || hasExistentialExpr expr = expr
  | otherwise = unwrapCallbackLetsGo expr

unwrapCallbackLetsGo :: CoreExpr -> CoreExpr
unwrapCallbackLetsGo (Core.Let (Core.NonRec b b_rhs) inner)
  | isLocalId b, isValueVar b, VanillaId <- idDetails b, null (idCoreRules b)
  , not (b `elemVarSet` exprFreeVars b_rhs)
  = let sub = mkOpenSubst (mkInScopeSet (exprFreeVars inner `unionVarSet` exprFreeVars b_rhs)) [(b, b_rhs)]
    in unwrapCallbackLetsGo (substExpr sub inner)
unwrapCallbackLetsGo (Core.Lam b body)   = Core.Lam b (unwrapCallbackLetsGo body)
unwrapCallbackLetsGo (Core.App f a)      = Core.App (unwrapCallbackLetsGo f) (unwrapCallbackLetsGo a)
unwrapCallbackLetsGo (Core.Cast body co) = Core.Cast (unwrapCallbackLetsGo body) co
unwrapCallbackLetsGo expr                = expr

betaReduceTypeApps :: CoreExpr -> CoreExpr
betaReduceTypeApps expr
  | hasNativeDependentExpr expr || hasExistentialExpr expr = expr
  | otherwise = reduceUnwrapped (unwrapCallbackLetsGo expr)
  where
    reduceUnwrapped unwrapped
      | (Core.Lam b body, Core.Type ty : rest) <- collect [] unwrapped, isTyVar b
      = let sub = extendTvSubst (mkEmptySubst (mkInScopeSet (exprFreeVars body `unionVarSet` exprFreeVars (Core.Type ty)))) b ty
        in reduceUnwrapped (unwrapCallbackLetsGo (foldl' Core.App (substExpr sub body) rest))
      | Core.Lam b body <- unwrapped   = Core.Lam b (reduceUnwrapped body)
      | Core.Cast body co <- unwrapped = Core.Cast (reduceUnwrapped body) co
      | otherwise                      = unwrapped
    collect args (Core.App f a) = collect (a : args) f
    collect args f              = (f, args)

peelEtaCall :: CoreExpr -> CoreExpr
peelEtaCall raw_e
  | Just e <- weakeningBody raw_e
  , (ebndrs@(_ : _), raw_ebody) <- collectMixedBinders (unwrapLocalCallbackLets e)
  , Just ebody <- weakeningBody raw_ebody
  , (raw_fn, all_args) <- Core.collectArgs ebody
  , Just fn <- weakeningBody raw_fn
  , length all_args >= length ebndrs
  , let (prefix_args, suffix_args) = splitAt (length all_args - length ebndrs) all_args
        prefix_expr = foldl' Core.App fn prefix_args
  , and (zipWith matchesEta ebndrs suffix_args)
  , all (not . (`elemVarSet` exprFreeVars prefix_expr)) ebndrs
  = peelEtaCall prefix_expr
  | otherwise = raw_e
  where
    matchesEta b (Core.Type (TyVarTy tv)) = isTyVar b && tv == b
    matchesEta b arg | isValueVar b, Just (Core.Var v) <- weakeningBody arg = v == b
    matchesEta _ _ = False

peelEtaTarget :: CoreExpr -> Maybe Id
peelEtaTarget raw_e = case weakeningBody (peelEtaCall raw_e) of
  Just (Core.Var fn) -> Just fn
  _                  -> Nothing

resolveForwardCseAlias :: BindEnv -> Id -> CoreExpr -> (Maybe Id, CoreExpr)
resolveForwardCseAlias bind_env actual rhs
  | Just av <- peelEtaTarget rhs, idName av /= idName actual
  , varType av `eqType` varType actual, Just ar <- lookupVarEnv bind_env av = (Just av, ar)
  | otherwise = (Nothing, rhs)

validConstructorAliasBody :: CoreExpr -> Maybe DC.DataCon
validConstructorAliasBody raw = do
    expr <- weakeningBody raw
    let (bndrs, raw_body) = collectMixedBinders (betaReduceTypeApps expr)
        val_bndrs = filter isValueVar bndrs
    body <- weakeningBody raw_body
    guard (length bndrs == length (filter isTyVar bndrs) + length val_bndrs && length val_bndrs <= 1)
    (con, raw_values) <- constructorCall body
    values <- traverse weakeningBody raw_values
    guard (lazyConstructor con && length val_bndrs == length values)
    zipWithM_ (\i v -> case v of { Core.Var y -> guard (i == y); _ -> Nothing }) val_bndrs values
    pure con

isInvisiblePiFlag :: ForAllTyFlag -> Bool
isInvisiblePiFlag Inferred  = True
isInvisiblePiFlag Specified = True
isInvisiblePiFlag _         = False

splitMixedPiTys :: Type -> Maybe ([MixedPiSpec], Type)
splitMixedPiTys raw_ty = case splitForAllForAllTyBinders raw_ty of
    ((match, Bndr tv flag) : rest_bndrs, inner)
      | isTyVar tv, isInvisiblePiFlag flag, match `eqType` unmatchableDataConTy -> do
          (more, res) <- splitMixedPiTys (foldr (\(m, b) acc -> ForAllTy m b acc) inner rest_bndrs)
          pure (Left (flag, tv) : more, res)
    (_ : _, _) -> Nothing
    ([], tau)
      -- See Note [Visible foreach owners of indexed tables].
      | Just (tv, body) <- splitRequiredForeach tau -> do
          (more, res) <- splitMixedPiTys body
          pure (Left (Required, tv) : more, res)
      | Just (af, match, mult, dom, cod) <- splitFunTy_maybe tau
      , isFUNArg af, match `eqType` unmatchableDataConTy, isManyTy mult -> do
          (more, res) <- splitMixedPiTys cod
          pure (Right dom : more, res)
      | Just _ <- splitFunTy_maybe tau -> Nothing
      | otherwise -> Just ([], coreFullView tau)

hasTypeDataTyCon :: TyCon -> Bool
hasTypeDataTyCon tc
  | isTypeDataTyCon tc = True
  | Just (_, rhs, _) <- unwrapNewTyConEtad_maybe tc
  , Just (tc', _) <- splitTyConApp_maybe rhs
  = hasTypeDataTyCon tc'
  | otherwise = False

isRuntimeAlgTyCon :: TyCon -> Bool
isRuntimeAlgTyCon tc = isAlgTyCon tc && not (isNewTyCon tc) && not (hasTypeDataTyCon tc)

isIndexedAlgDomain :: Type -> Bool
isIndexedAlgDomain ty
  | Just (tc, args@(_ : _)) <- splitTyConApp_maybe ty
  = isRuntimeAlgTyCon tc &&
    (any (not . DC.isVanillaDataCon) (tyConDataCons tc)
     || any (\a -> not (isLiftedTypeKind (typeKind a)) || isIndexedAlgDomain a) args)
  | otherwise = False

isIndexedCallbackTy :: Type -> Bool
isIndexedCallbackTy ty
  | Just (pis, cod) <- splitMixedPiTys ty, isIndexedAlgDomain cod = case pis of
      [Right dom] -> isIndexedAlgDomain dom
      [Left (flag, _), Right dom] | isInvisiblePiFlag flag -> isIndexedAlgDomain dom
      _ -> False
  | otherwise = False

-- | Select functions whose signatures can head an early indexed lookup,
-- GADT structural traversal, or scope-indexed closure chain.
earlyClosureCandidateType :: Type -> Bool
earlyClosureCandidateType ty
  | Just (pis, out_ty) <- splitMixedPiTys ty
  , let val_doms = [d | Right d <- pis]
  , Right first_dom : _ <- [Right d | Right d <- pis]
  , isLiftedTypeKind (typeKind out_ty)
  = any (\d -> isIndexedAlgDomain d || isRetainedConDomain d ||
               isStrictConDomain d || isDataFamilyDomain d) val_doms ||
    isIndexedCallbackTy first_dom ||
    any isForeachPi pis || isRetainedConDomain out_ty
  | otherwise = False

-- | A visible foreach binder of the signature.
-- See Note [Visible foreach owners of indexed tables].
isForeachPi :: MixedPiSpec -> Bool
isForeachPi (Left (Required, _)) = True
isForeachPi _                    = False

companionTyConLookup :: [TyCon] -> Id -> [TyCon]
companionTyConLookup tcs =
    let !by_occ = mkOccEnv_C (++) [(nameOccName (tyConName tc), [(nameModule_maybe (tyConName tc), tc)]) | tc <- tcs]
    in \fun ->
      let mod_mb = nameModule_maybe (idName fun)
          occ_str = occNameString (nameOccName (idName fun))
          pick p = lookupOccEnv by_occ (mkTcOcc (p ++ occ_str)) >>= lookup mod_mb
      in mapMaybe pick ["$closure:", "$apply:", "$lookup:", "$weaken:", "$substMap:", "$case:"]

mkClosureTableAxiom :: Bool -> Name -> TcM Name
mkClosureTableAxiom False root = newImplicitBinder root mkInstTyCoOcc
mkClosureTableAxiom True root  = newImplicitBinder root (mkInstTyCoOcc . mkTcOcc . ("early:" ++) . occNameString)

isEarlyClosureTable :: TyCon -> Bool
isEarlyClosureTable = maybe False (("D:early:" `isPrefixOf`) . occNameString . nameOccName . coAxiomName)
                    . closedFamilyTyConCoAxiom_maybe

freshVar :: String -> Kind -> TcM TyVar
freshVar str kind = flip mkTyVar kind <$> newSysName (mkTyVarOcc str)

freshLocalId :: String -> Type -> TcM Id
freshLocalId str ty = (\nm -> mkLocalId nm manyDataConTy ty) <$> newSysName (mkVarOcc str)

mkFamily :: Name -> Name -> [TyConBinder] -> Kind -> [CoAxBranch] -> TyCon
mkFamily name axname binders result branches =
    let family = mkFamilyTyCon name (mkTyConKindWithMatchability unmatchableDataConTy binders result)
                    binders 0 result Nothing (ClosedTypeFamilyTyCon (CTF (Just axiom))) Nothing NotInjective
        axiom = mkBranchedCoAxiom Nominal axname family (map tidySourceAxBranch branches)
    in family

mkBranchWithCvs :: [TyVar] -> [CoVar] -> [Type] -> Type -> CoAxBranch
mkBranchWithCvs tvs cvs lhs rhs = mkCoAxBranch tvs [] cvs lhs rhs (map (const Nominal) tvs) noSrcSpan

mkBranch :: [TyVar] -> [Type] -> Type -> CoAxBranch
mkBranch vars = mkBranchWithCvs vars []

renamingBranch :: [Type] -> Type -> CoAxBranch
renamingBranch lhs = mkBranch (tyCoVarsOfTypesWellScoped lhs) lhs

validBranch :: CoAxBranch -> Bool
validBranch branch =
    all isTyFamFree lhs &&
    all (`elemVarSet` lhs_fvs) all_vars &&
    tyCoVarsOfTypes (map varType tvs) `subVarSet` mkVarSet tvs &&
    tyCoVarsOfTypes (coAxBranchRHS branch : lhs ++ map varType all_vars) `subVarSet` mkVarSet all_vars
  where
    lhs = coAxBranchLHS branch
    tvs = coAxBranchTyVars branch
    cvs = coAxBranchCoVars branch
    all_vars = tvs ++ cvs
    lhs_fvs = tyCoVarsOfTypes lhs

normaliseClosedTables :: Type -> Type
normaliseClosedTables = go . coreFullView
  where
    go (AppTy a b) = AppTy (normaliseClosedTables a) (normaliseClosedTables b)
    go (TyConApp tc tys) =
      let tys' = map normaliseClosedTables tys
      in if isJust (closedFamilyTyConCoAxiom_maybe tc)
           then let red = reductionReducedType (normaliseTcAppWithFuel 2000 emptyFamInstEnvs Nominal tc tys')
                in if red `eqType` TyConApp tc tys' then TyConApp tc tys' else normaliseClosedTables red
           else TyConApp tc tys'
    go (FunTy af ma mult arg res) =
      FunTy af (normaliseClosedTables ma) (normaliseClosedTables mult)
        (normaliseClosedTables arg) (normaliseClosedTables res)
    go (ForAllTy ma bndr body) = ForAllTy (normaliseClosedTables ma) bndr (normaliseClosedTables body)
    go (CastTy inner co) = mkCastTy (normaliseClosedTables inner) co
    go ty = ty

-- | Are two types equal after GHC reduces the closed tables in them? If the
-- answer depends on the equations, record the tables.
-- See Note [Functions whose bodies GHC reads] in GHC.Tc.Gen.SourceTable.
sameAfterTables :: Type -> Type -> TcM Bool
sameAfterTables left right
  | left `eqType` right = pure True
  | otherwise = do
      hsc_env <- getTopEnv
      let tables = [tc | tc <- nonDetEltsUniqSet (tyConsOfTypes [left, right]), isJust (closedFamilyTyConCoAxiom_maybe tc)]
      recordReadBodies (map tyConName (reachedFamilies (followsTable hsc_env) tables))
      pure (normaliseClosedTables left `eqType` normaliseClosedTables right)

sameIndexedRow :: CoAxBranch -> CoAxBranch -> MaybeT TcM ()
sameIndexedRow left right = do
    subst <- MaybeT (pure (tcMatchTys (coAxBranchLHS left) (coAxBranchLHS right)))
    let extractVars v = do
          img <- lookupTyVar subst v
          case getTyVar_maybe img of
            Just tv -> Just [tv]
            Nothing -> do
              (tc, tc_args) <- splitTyConApp_maybe (varType v)
              guard (isRuntimeAlgTyCon tc)
              [only_dc] <- Just [c | c <- tyConDataCons tc, not (DC.dataConCannotMatch tc_args c)]
              (prom_tc, p_args) <- splitTyConApp_maybe img
              let tele = DC.dataConTeleBndrs only_dc
                  n_vals = DC.dataConSourceArity only_dc
                  n_mid = n_vals + length tele
              guard (prom_tc == DC.promoteDataCon only_dc && length p_args >= n_mid)
              (fld_tys, _) <- splitConTele tele n_vals (drop (length p_args - n_mid) p_args)
              traverse getTyVar_maybe fld_tys
    renamed_lists <- MaybeT (pure (traverse extractVars (coAxBranchTyVars left)))
    renamed_cvs <- MaybeT (pure (traverse (\cv -> case lookupCoVar subst cv of
      Just (CoVarCo cv') -> Just cv'
      _                  -> Nothing) (coAxBranchCoVars left)))
    let renamed = concat renamed_lists
    guard (length renamed == length (coAxBranchTyVars right) &&
           mkVarSet renamed == mkVarSet (coAxBranchTyVars right) &&
           length renamed_cvs == length (coAxBranchCoVars right) &&
           mkVarSet renamed_cvs == mkVarSet (coAxBranchCoVars right))
    guard =<< lift (sameAfterTables (substTyUnchecked subst (coAxBranchRHS left)) (coAxBranchRHS right))

conAt :: DC.DataCon -> Type -> [Type] -> Maybe Type
conAt con result fields = do
    let promoted = DC.promoteDataCon con
        (annotated, telescope) = splitForAllTyVars (tyConKind promoted)
        (_, inputs, output) = splitFunTys telescope
    guard (length inputs == length fields)
    subst <- tcMatchTys (output : map scaledThing inputs) (result : map typeKind fields)
    args <- traverse (lookupTyVar subst . snd) annotated
    let value = mkTyConApp promoted (args ++ fields)
    value <$ guard (typeKind value `eqType` result)

mkClosureOwnerDetails :: Id -> TyCon -> [Id] -> IdDetails
mkClosureOwnerDetails owner table helpers =
    case nameSetElemsStable $ mkNameSet
           [ idName h
           | h <- helpers
           , idName h /= idName owner
           , nameModule_maybe (idName h) == nameModule_maybe (idName owner) || h `hasKey` buildIdKey ] of
      []  -> SourceTableId (idName owner) table NominalSourceTable
      nms -> CheckedClosureSourceTableId (idName owner) table nms

publishRenamingTable :: Bool -> (TyCon -> Bool) -> Id -> [Id] -> [TyConBinder] -> Kind
                     -> (TyCon -> Maybe [CoAxBranch]) -> MaybeT TcM (Id, [TyCon])
publishRenamingTable is_early public owner helpers binders result rows = do
    root <- lift (newImplicitBinder (idName owner) mkSourceTableOcc)
    axiom <- lift (mkClosureTableAxiom is_early root)
    let equations = rows table
        table = mkFamily root axiom binders result (fromMaybe [] equations)
    guard (tyConKind table `eqType` sourceTableKind (varType owner))
    branches <- MaybeT (pure equations)
    guard (all validBranch branches && all public (sourceEquationDatatypes [table]))
    pure (setIdDetails owner (mkClosureOwnerDetails owner table helpers), [table])

-- ---------------------------------------------------------------------------
-- Unified indexed GADT decision-tree & continuation compiler (SC2 + SC5)
-- ---------------------------------------------------------------------------

data IndexedPattern
  = IndexedVariable Id
  | IndexedConstructor Type DC.DataCon [Type] [CoVar] [(Int, CoVar)] [IndexedPattern]

data IndexedResultCase = IndexedResultCase [(CoreExpr, Id, IndexedPattern, [Var])] CoreExpr
data IndexedEquation = IndexedEquation [TyVar] [CoVar] [Type] (TyCon -> Type)

applyRow :: IndexedEquation -> TyCon -> CoAxBranch
applyRow (IndexedEquation tvs cvs lhs rhs) family = mkBranchWithCvs tvs cvs lhs (rhs family)

data CompiledIndexed = CompiledIndexed
  { ci_binders       :: [TyConBinder]
  , ci_res_kind      :: Kind
  , ci_rows          :: [(IndexedEquation, Maybe (TyCon -> (TyCon, CoAxBranch)))]
    -- ^ Each row, with its result-case continuation for a given owner family.
  , ci_case_names    :: Maybe (Name, Name)
  , ci_mb_worker     :: Maybe Id
  , ci_table_callees :: [Id]
  }

indexedFields :: IndexedPattern -> [Id]
indexedFields pat = go pat []
  where
    go (IndexedVariable v) acc             = v : acc
    go (IndexedConstructor _ _ _ _ _ fs) acc = foldr go acc fs

{- Note [Retained constructor fields in indexed tables]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A table equation can match a constructor with a retained field:

  data Tm (n :: Nat) where
    Var :: Nat -> Tm n
    Con :: foreach (k :: Nat) -> Args (arity k) n -> Tm n

  sizeTm (Con _ as) = S (sizeArgs as)

gives T:sizeTm ('Con k as) = 'S (T:sizeArgs @(T:arity k) as). A later
field type can mention the retained field, as `Args (arity k) n` mentions
`k`. So the fields are a Pico telescope, where later binders can depend
on earlier ones (Eisenberg, 2016, §5). A plain type-variable substitution
does not instantiate them:

  * indexedAlt and freshAltBinders replace the retained binder of the
    constructor by the field Id of the case alternative.
  * indexedPatternTypes gives each field a type variable in order, and
    replaces each earlier field Id by its type variable in the kind.
  * The equation sides replace each retained field Id by its type
    variable (retainedFieldSpec). Without this, a type argument such as
    @(arity k) keeps the runtime Id and the row checks fail.
  * checkedPromoted checks the arguments against the promoted telescope.
    See Note [Promoting retained constructors] in GHC.Core.DataCon.

The ordinary builder in GHC.Tc.Gen.SourceTable matches a constructor with
a retained field only when every constructor of the type is a retained
native index package (isRetainedCaseRoot). Otherwise it needs
openDataConFieldTypes, which refuses a constructor with a retained field.
So a type that mixes plain and retained constructors gets no table there:

  data RU where { RULeaf :: RU; RUNode :: foreach (k :: Nat) -> RU -> RU }

indexedSigHeader and earlyClosureCandidateType therefore also accept an
argument type with a retained constructor and no index
(isRetainedConDomain). They also accept such a result type, as in

  mkD :: Bool -> D
  mkD True = MkD Z VNil

The ordinary builder cannot build this right-hand side, because
openDataConFieldTypes refuses MkD. The indexed builder builds it with
checkedPromoted. A function that already has a table from the ordinary
builder is not a candidate here, so the two builders do not both publish
a table.

Only a constructor with a promoted telescope can appear in a type, so
retainedTableConstructor requires one. A retained field can be a
function, as in FNode :: foreach (g :: Nat -> Nat) -> F n -> F n. Its
type variable has a function kind. A later field type that applies the
field, such as V (g Z), becomes an application of the type variable,
because replaceTermVarInType turns a TermAppTy with the field as its head
into an AppTy.

A constructor can have several retained fields, in any position, as in
PNode :: foreach (a :: Nat) -> foreach (b :: Nat) -> V a -> V b -> P n -> P n.
Each retained field becomes a type variable of the table, and
retainedFieldSpec replaces all of them (see Note [Promoting retained
constructors] in GHC.Core.DataCon).

An equation can match a constructor on the retained field itself, as in
`pickR (RNode Z _)`. See Note [Native index proofs in indexed tables].

A retained field can be the result index:

  Var :: foreach (s :: Sort) -> Nat -> Tm s

  shiftTm c (Var s x) = Var s (shiftVar c x)

The worker takes the EqSpec proof after the fields (Note [Retained
constructor result equality] in GHC.Core.DataCon). So the alternative is
Var s1 x co, with co :: s ~# s1, and the construction is
Var @s1 s1 e @~<s1>. When dataConHasLateEvidence holds, indexedAlt and
freshAltBinders take the proofs from the end of the binders, and
indexedConstructor takes them from the end of the arguments. The EqSpec
of the constructor mentions its own retained field binders, so the
proof check first replaces them by the field Ids of the alternative.

The row unifies the proofs, which binds the header variable s to
TermVarTy s1. buildRowLhs therefore builds the constructor patterns
first. Then it uses their field types for the other parameters and the
result kind, so the runtime Id does not stay in the equation:

  T:shiftTm @s1' c ('Var s1' x') = 'Var s1' (T:shiftVar c x')

This changes nothing for a row without such a proof, because a runtime
Id on the left side fails the check that all its variables are type
variables.

The desugarer binds a variable of a later equation to the variable of the
first equation:

  let c' = c in case ds of { Var s x co -> ...; All co b -> ... c' ... }

simplifyTreeExpr does not change an expression with native dependent
parts, but it still removes such a let. Otherwise the case is not at the
head of the tree, and the owner gets no table. The substitution also
replaces an occurrence of the variable in a type (TermVarTy).

simplifyTreeExpr removes only a let of a local value that is not a
dictionary. A ClassAppMethod coercion names the local dictionary Id of
its class application (Note [Reduction rules for scoped class
applications] in GHC.Builtin.CoercionRules). If the substitution puts a
DFun Id or another dictionary in its place, the coercion is not valid,
and exprType of the cast fails.
-}

{- Note [Native index proofs in indexed tables]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
An equation that matches a constructor on a retained field

  pick (QNode Z _) = S Z

gives a case on the retained field whose alternatives end with a virtual
proof: Z co, where co :: TermVarTy retained_field ~# 'Z. See Note [Native
indexed branch evidence] in GHC.Core. indexedAlt drops this last CoVar
before it matches the binders against the constructor. The table
equation comes from the pattern, so it does not need the proof. A cast
in the branch body that uses the proof does not pass caseCoercion, and
the table check then fails. It does not succeed wrongly.

A match on a visible foreach parameter keeps the proof as a Given. See
Note [Visible foreach owners of indexed tables].
-}

{- Note [Visible foreach owners of indexed tables]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
An owner can take a visible foreach argument that a later type uses:

  pick :: foreach (s :: Sort) -> Repl -> Tm s
  pick STy (Repl a _) = a
  pick SE (Repl _ e) = e

Its table has a required binder for that argument:

  T:pick :: forall (s :: Sort) -> Repl -> Tm s
  T:pick 'STy ('Repl a e) = a
  T:pick 'SE ('Repl a e) = e

The builder treats the argument as follows:

  1. splitRequiredForeach (in GHC.Tc.Gen.SourceTable) turns the DepFunTy
     binder into a type variable. It puts that type variable in place of
     the runtime index of the binder in the later types. splitMixedPiTys
     gives it the Required flag, so the header has a required binder.
     sourceTableKind gives the same kind for the guards that compare a
     table kind with the type of its owner. splitRequiredForeach accepts
     only a binder that a later type uses. The U: family of the owner
     has a required binder for exactly such a binder (Note [Synthesizing
     uninterpreted families with DepFunTy] in GHC.Iface.Load), so the
     T: and U: families have the same kind.
  2. peelMixedBinders expects a value lambda for the binder. The Core
     binder is a value parameter of the rows, so a case can match on it.
  3. A row puts the left-side type of the parameter in place of its
     runtime index, as retainedFieldSpec does for a retained field.
  4. A match on the parameter, case s of STy co, binds the native proof
     co :: s ~# 'STy, with the runtime index s on the left (see Note
     [Native index proofs in indexed tables]). The row keeps the proof as
     a Given, so a cast that uses it can pass caseCoercion. The row does
     not unify the proof (unifiedProofs), because its left side is not a
     type variable. A cast passes only when the row makes its two kinds
     equal, as in item 3.
  5. A call such as pick s r gives the table a value argument at the
     required binder. compileTableCall compiles that argument as an
     expression.

A variable-only row can forward to a saturated call of a checked source
function. A value argument can be a row variable, another such call, or
a closed tree of saturated lazy constructors in scope. Check the kind of
each constructor. Do not follow bindings inside the tree.

buildRowLhs substitutes each foreach operand into the kinds of later
operands. appliedKind checks the nominal kind at each application of the
owner and each callee. The row records every callee for the usual source
closure and rule checks.

A structurally decreasing self call can return a value indexed by its
actual foreach operand. For example, the result of `replicateVec n x` in
the successor branch has kind `Vec a n`. Applying the declaration's
family kind to the checked recursive operands gives the result kind for
that call. The branch's result kind refers to the original operand.

The case proof for a retained scrutinee can mention an ordinary
constructor field. For example, the successor proof equates the
scrutinee with `'Succ n`, where `n` is the predecessor field. Use the
field's row variable where the kind mentions this exact Id. The row
still checks the cast against the in-scope proof and requires its
specialized endpoints to agree. The field keeps its original demand.

The forwarding walk accepts only these forms.
Keep it out of cases, local helper expansion, casts that change a kind,
and callback recovery. An opaque callee does not qualify. Only the outer
call can use a nullary table. A bare variable must be a row variable.

An indexed owner can have no ordinary arrows when its later retained
operand kind uses an earlier retained operand. A sole retained operand
can instead occur in a parameter of the data result. In either case the
row checks the nominal kind of the application. The roles of the result
parameters affect representational coercions.

For these telescopes the builder checks only a forwarding body. It does
not unwrap workers or split cases. An empty axiom is an SCC placeholder,
so the forwarding row requires a callee axiom with an equation.

Other rows do not put the left-side type in a later parameter kind. A
visible foreach binder that no later type uses becomes an ordinary
arrow.
-}

{- Note [Inlined helper case on a computed index]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The scrutinee of an inlined helper case can have a computed index:

  Con _ as -> S (case as of { ANil co -> Z; ACons _ co _ _ -> lvl })

Here as :: Args (arity k) n, and the ANil alternative has the Given
co :: T:arity k ~# 'Z. tcUnifyTys binds only type variables, so it cannot
use this Given. compileInlinedHelperCase first replaces each type-family
application on the left of a Given by a fresh type variable
(abstractNativeIndices), and then unifies as before. The alternative then
sees 'Z where the expected type has T:arity k. This is sound, because the
Given proves the two types equal in the alternative. If the replacement
fails for a type, that type keeps T:arity k, and the checks of the
alternative fail. They do not succeed wrongly.

Only a type-family application is replaced. A constructor application
such as 'S n must stay, so that unification relates its arguments.
-}

{- Note [Expected fields of a constructor in final Core]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
At -O1 the simplifier can inline a helper call in a constructor field:

  sizeTm (Con _ as) = S (sizeArgs as)

becomes, in final Core,

  Con _ as -> S (case as of { ANil -> Z; ACons _ _ -> lvl })

The expected branch from the original Core is
T:sizeTm ('Con k as) = 'S (T:sizeArgs as). compileInlinedHelperCase checks
a case against an expected helper family application. So compileCon gives
each field the matching argument of the expected promoted constructor
application, here T:sizeArgs as for the field of 'S. Without an expected
type a field compiles as before.
-}

{- Note [Telescope proofs in indexed tables]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A retained constructor can carry a nominal equality binder between its fields
(see Note [Constructor telescope after the fields] in GHC.Core.DataCon):

  data Tm (s :: Sort) where
    Var :: foreach (s :: Sort) -> Nat -> Tm s
    Con :: foreach (o :: Op) -> (s ~ sortOf o) => Args (arity o) -> Tm s

Its promoted constructor takes an inferred CoVar at that telescope position:

  'Con :: forall {s :: Sort} (o :: Op) ->
          forall {cv :: s ~# T:sortOf o}. Args (T:arity o) -> Tm s

See Note [Promoting constructor telescopes with equalities] in GHC.Core.DataCon.
For a case alternative `Con o co as`, a closed type-family equation cannot
unify `s` with `T:sortOf o`, because `cab_lhs` must stay free of type-family
applications. Instead, the equation quantifies a pattern coercion variable
`cv :: s ~# T:sortOf o` in `CoAxBranch.cab_cvs`:

  T:sizeTm @s ('Con @s o @~cv as) = 'S (T:sizeArgs @(T:arity o) as)

The builder handles telescope equality binders as follows:

  1. `retainedTableConstructor` accepts a retained constructor whose post-field
     telescope (`dcTeleBndrs`) promotes and contains only `CoVar` binders.
     Post-field type variables and class constraints remain declined.
  2. `indexedAlt` and `freshAltBinders` split and interleave the telescope
     coercions at their `ctb_after` positions (`splitConTele` and
     `interleaveAt`), before any late `EqSpec` proofs. `indexedAlt` checks each
     telescope `CoVar` against its instantiated predicate and stores the
     binders in `IndexedConstructor`, leaving `unifiedProofs` with only
     `EqSpec` proofs.
  3. `indexedPatternTypes` allocates a fresh pattern `CoVar` for each telescope
     proof after substituting the row and retained fields, interleaves
     `CoercionTy (CoVarCo cv)` into the promoted application, and records the
     mapping from the Core alternative `CoVar` to the pattern `CoVar`.
  4. `indexedConstructor` splits telescope coercion arguments from value
     arguments for both the wrapper and the worker. `dropAliasLets` and
     `compileExpr` inline local coercion bindings (`let co' = Sym co in ...`)
     emitted by desugaring before `compileCon` checks proof dependencies.
     `compileCon` checks each constructor coercion argument with
     `conProofCoercion`, which allows a nominal zapped `UnivCo` only when it
     has no coercion holes and every listed `CoVar` is an alternative proof
     binder of the row. `compileTeleProof` then replaces each nominal proof
     argument by `Refl` when its substituted endpoints satisfy `eqType`, or by
     a matching pattern `CoVar` (or its symmetry). Any other proof (such as
     rebuilding a different operator whose endpoints do not match the pattern
     `CoVar`) declines, and no `UnivCo` ever enters a published branch.
-}

{- Note [Computed result equalities in indexed tables]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A retained constructor can return a type-family result index:

  data Tm (s :: Sort) where
    Var :: foreach (s :: Sort) -> Nat -> Tm s
    Con :: foreach (o :: Op) -> Args (arity o) -> Tm (sortOf o)

Here `Con` has an empty `dcTeleBndrs` and a homogeneous late `EqSpec`
`s ~# T:sortOf o`. Unifying `s` with `T:sortOf o` would place a type family
application in `cab_lhs`, which fails `validBranch` and prevents matching a
normalised concrete index such as `STy`.

Instead, `indexedAlt` partitions `EqSpec` proofs on retained constructors:
family-free equalities (such as `Var`'s `s ~# s1`) stay in the unified proof
list, while family-headed equalities (`not (isTyFamFree (eqSpecType spec))`)
stay as `cast_proofs :: [(Int, CoVar)]` keyed by the universal argument index.
`indexedPatternTypes` allocates a fresh pattern `CoVar` `cv :: s ~# T:sortOf o`
for each cast proof, constructs the promoted pattern at its native result kind
`Tm (T:sortOf o)`, and wraps it in `CastTy ... (TyConAppCo Nominal Tm
[SymCo (CoVarCo cv)])`, placing `cv` in `cab_cvs` and recording `(co, cv)` in
`co_env`. `compileExpr` translates runtime casts whose nominal proof comes from
`co_env` (including zapped `UnivCo`s reconstructed strictly from `co_env` and
`Refl`) into matching type-level `CastTy`s on the RHS. See Note [Matching
cast-bound coercion variables] in GHC.Core.Unify.
-}

-- | Can a table pattern or a table right-hand side use this retained constructor?
-- See Note [Retained constructor fields in indexed tables],
-- Note [Telescope proofs in indexed tables], and
-- Note [Computed result equalities in indexed tables].
retainedTableConstructor :: DC.DataCon -> Bool
retainedTableConstructor con =
    DC.dataConHasPromotedRetainedCon con ||
    (DC.dataConHasPromotedRetainedTele con &&
     null (DC.dataConRetainedResultProofs con) &&
     all (isCoVar . DC.ctb_var) (DC.dataConTeleBndrs con))

-- | A lazy constructor that an indexed table can match or build.
-- See Note [Retained constructor fields in indexed tables].
tableConstructor :: DC.DataCon -> Bool
tableConstructor con =
    not (any DC.isBanged (DC.dataConImplBangs con)) && null (DC.dataConStupidTheta con) &&
    (null (DC.dataConRepArgBinders con) || retainedTableConstructor con)

-- | The retained field Ids that a pattern binds.
indexedRetainedFields :: IndexedPattern -> [Id]
indexedRetainedFields (IndexedVariable _) = []
indexedRetainedFields (IndexedConstructor _ con _ _ _ fs) =
    [v | (Just _, IndexedVariable v) <- zip (DC.dataConRepArgBinders con) fs] ++
    concatMap indexedRetainedFields fs

-- | Replace the retained field Ids of the patterns by their table types.
-- See Note [Retained constructor fields in indexed tables].
retainedFieldSpec :: [IndexedPattern] -> [(Id, Type)] -> (Type -> Type) -> Type -> Type
retainedFieldSpec pats env specialize
  | null pairs = specialize
  | otherwise  = DC.instRetainedFieldType pairs . specialize
  where
    pairs = [(v, t) | v <- concatMap indexedRetainedFields pats, Just t <- [lookup v env]]

-- | Instantiate the field types of a constructor at the given field Ids.
-- A retained field binder of the constructor scopes over the later field
-- types, so each one becomes the corresponding field Id.
-- See Note [Retained constructor fields in indexed tables].
retainedFieldTypes :: DC.DataCon -> [Id] -> [Scaled Type] -> [Type]
retainedFieldTypes con values fields =
    map (DC.instRetainedFieldType witnesses . scaledThing) fields
  where
    witnesses = [(b, TermVarTy v) | (Just b, v) <- zip (DC.dataConRepArgBinders con) values]

-- | Split the interleaved fields and telescope binders of a constructor into
-- the field entries and the telescope entries, preserving the order of each.
-- See Note [Telescope proofs in indexed tables].
splitConTele :: [DC.ConTeleBndr] -> Int -> [a] -> Maybe ([a], [a])
splitConTele tele n_fields = go 0 tele [] []
  where
    go n [] fs ts [] = (reverse fs, reverse ts) <$ guard (n == n_fields)
    go n (b : bs) fs ts (x : xs)
      | DC.ctb_after b <= n = go n bs fs (x : ts) xs
    go n bs fs ts (x : xs)
      | n < n_fields = go (n + 1) bs (x : fs) ts xs
    go _ _ _ _ _ = Nothing

indexedAlt :: Id -> DC.DataCon -> [Var] -> Maybe (IndexedPattern, [Var])
indexedAlt scrutinee = indexedAltAt (varType scrutinee) scrutinee

-- | Read an alternative at the source kind of its scrutinee.
indexedAltAt :: Kind -> Id -> DC.DataCon -> [Var] -> Maybe (IndexedPattern, [Var])
indexedAltAt kind scrutinee con all_binders = do
    -- See Note [Native index proofs in indexed tables].
    binders <- case all_binders of
      _ | isNativeIndexDataAlt con all_binders || isNativeIndexedDataAlt con all_binders
        , proof : rev_ordinary <- reverse all_binders -> reverse rev_ordinary <$ guard (isCoVar proof)
      _ -> pure all_binders
    (tc, args) <- splitTyConApp_maybe (varType scrutinee)
    (universals, exs, specs, [], fields, _) <- pure (DC.dataConFullSig con)
    -- See Note [Retained constructor fields in indexed tables] and
    -- Note [Telescope proofs in indexed tables].
    let tele = DC.dataConTeleBndrs con
    guard (all (isCoVar . DC.ctb_var) tele)
    let (locals, remaining) = splitAt (length exs) binders
    guard (length remaining == length fields + length tele + length specs)
    let (eq_proofs, mid)
          | DC.dataConHasLateEvidence con
          , let (late_mid, late_eqs) = splitAt (length fields + length tele) remaining
          = (late_eqs, late_mid)
          | otherwise = splitAt (length specs) remaining
    (values, tele_proofs) <- splitConTele tele (length fields) mid
    let inst_sub = zipTvSubst (universals ++ exs) (args ++ mkTyVarTys locals)
        instantiate = substTyUnchecked inst_sub
        witnesses = [(b, TermVarTy v) | (Just b, v) <- zip (DC.dataConRepArgBinders con) values]
    guard (tc == DC.dataConTyCon con && length args == length universals &&
           length locals == length exs && all isTyVar locals &&
           eqTypes (map (instantiate . varType) exs) (map varType locals) &&
           length eq_proofs == length specs && all isCoVar eq_proofs &&
           length tele_proofs == length tele && all isCoVar tele_proofs &&
           all isValueVar values && length values == length fields &&
           eqTypes (map instantiate (retainedFieldTypes con values fields)) (map varType values) &&
           tableMatchConstructor con)
    zipWithM_ (\spec b -> let (tv, ty) = DC.eqSpecPair spec; co = CoVarCo b in
      guard (coercionRole co == Nominal && coercionLKind co `eqType` instantiate (mkTyVarTy tv) &&
             coercionRKind co `eqType` instantiate (DC.instRetainedFieldType witnesses ty))) specs eq_proofs
    zipWithM_ (\tb b -> let co = CoVarCo b in
      guard (coercionRole co == Nominal &&
             varType b `eqType` instantiate (DC.instRetainedFieldType witnesses (varType (DC.ctb_var tb))))) tele tele_proofs
    -- See Note [Computed result equalities in indexed tables].
    let is_cast_spec spec = not (null (DC.dataConRepArgBinders con))
                            && not (isTyFamFree (DC.eqSpecType spec))
        (cast_pairs, unif_pairs) = partition (is_cast_spec . fst) (zip specs eq_proofs)
    cast_proofs <- traverse (\(spec, b) -> do
      idx <- elemIndex (DC.eqSpecTyVar spec) universals
      pure (idx, b)) cast_pairs
    pure (IndexedConstructor kind con (map (instantiate . mkTyVarTy) (DC.dataConUserTyVars con))
            tele_proofs cast_proofs (map IndexedVariable values), map snd unif_pairs)

-- | Check a constructor in a table pattern. A strict constructor can
-- appear here after the decision tree has forced its strict fields.
-- See Note [Strict fields in indexed tables].
tableMatchConstructor :: DC.DataCon -> Bool
tableMatchConstructor con =
    tableConstructor con ||
    (null (DC.dataConStupidTheta con) && null (DC.dataConRepArgBinders con) &&
     null (DC.dataConTeleBndrs con) && not (any DC.isUnpacked (DC.dataConImplBangs con)))

{- Note [Data family instances in indexed term tables]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A case on a data family argument uses the representation type of its
instance. The indexed table reads a cast by that instance's axiom, with
reflexive arguments. It checks case alternatives and field types at the
representation type. The table still binds the argument at the source
family type. Check the promoted constructor and its result kind when
building a row at that type.

The representation case binder must be dead. The original variable has
the source family type. The refutation check compares result kinds at the
family type too. If it used the representation type, every constructor
of the instance would appear inaccessible. A function over an unresolved
family application has no instance cast to match.
-}

-- | Check the promoted type of a table pattern.
-- See Note [Strict fields in indexed tables] and
-- Note [Data family instances in indexed term tables].
checkedPromotedPattern :: DC.DataCon -> Kind -> [Type] -> [Type] -> Maybe Type
checkedPromotedPattern con kind source fields
  | any DC.isBanged (DC.dataConImplBangs con) || isDataFamInstTyCon (DC.dataConTyCon con) = do
      guard (tableMatchConstructor con)
      let args = source ++ fields
      _ <- appliedKind (tyConKind (DC.promoteDataCon con))
                       (DC.promotedDataConMatchabilityArgs con ++ args)
      let result = DC.mkPromotedDataConApp con args
      result <$ guard (typeKind result `eqType` kind)
  | otherwise = checkedPromoted con kind source fields

{- Note [Strict fields in indexed tables]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A match on a constructor also forces its strict fields. For example, a
match on (K x) for data K = K !Bool evaluates x even if the body ignores
it. A row with pattern (K x) would reduce when x is rigid.

Before the decision tree visits the body of an alternative, add a case
on each strict field. The DEFAULT branch expands into one branch per
constructor of the field type. This applies to explicit alternatives
and to alternatives made from a DEFAULT branch on the outer constructor.

The expansion has a budget per decision tree. A split consumes the
product of the strict fields' constructor counts. Nested splits consume
the same budget. The table declines when a field type reaches itself
through strict fields, when GHC cannot enumerate the constructors of a
strict field type, or when a field is unpacked. Constructor applications
in right-hand sides still use 'tableConstructor'.
-}

indexedPatternTypes :: (Type -> Type) -> IndexedPattern -> MaybeT TcM (Type, [(Id, Type)], [(CoVar, CoVar)])
indexedPatternTypes specialize pat = do
    -- The fields form a telescope. See Note [Retained constructor fields in indexed tables],
    -- Note [Telescope proofs in indexed tables], and
    -- Note [Computed result equalities in indexed tables].
    let field_spec = retainedFieldSpec [pat]
        fresh acc v = do
          tv <- freshVar "field" (field_spec acc specialize (varType v))
          pure (acc ++ [(v, mkTyVarTy tv)])
    fields <- lift $ foldM fresh [] (indexedFields pat)
    let spec = field_spec fields specialize
        write_pat (IndexedVariable v) = do
          ty <- MaybeT (pure (lookup v fields))
          pure (ty, [])
        write_pat (IndexedConstructor kind con source tele_proofs cast_proofs cs) = do
          child_res <- traverse write_pat cs
          let (child_tys, child_cos) = unzip child_res
          tele_cos <- lift $ traverse (\co -> do
            nm <- newSysName (mkVarOcc "co")
            pure (co, mkLocalCoVar nm (spec (varType co)))) tele_proofs
          cast_cos <- lift $ traverse (\(idx, co) -> do
            nm <- newSysName (mkVarOcc "co")
            pure (idx, co, mkLocalCoVar nm (spec (varType co)))) cast_proofs
          let tele_args = DC.interleaveAt
                [(DC.ctb_after b, CoercionTy (CoVarCo cv)) | (b, (_, cv)) <- zip (DC.dataConTeleBndrs con) tele_cos]
                child_tys
              spec_kind = spec kind
          packed <- if null cast_cos
            then MaybeT (pure (checkedPromotedPattern con spec_kind (map spec source) tele_args))
            else do
              (tc, kind_args) <- MaybeT (pure (splitTyConApp_maybe spec_kind))
              let cast_by_idx = [(j, cv) | (j, _, cv) <- cast_cos]
                  native_args = [ maybe arg (coercionRKind . CoVarCo) (lookup i cast_by_idx)
                                | (i, arg) <- zip [0..] kind_args ]
                  cast_arg_cos = [ maybe (mkNomReflCo arg) (mkSymCo . CoVarCo) (lookup i cast_by_idx)
                                 | (i, arg) <- zip [0..] kind_args ]
              raw_packed <- MaybeT (pure (checkedPromoted con (mkTyConApp tc native_args) (map spec source) tele_args))
              pure (mkCastTy raw_packed (mkTyConAppCo Nominal tc cast_arg_cos))
          let cast_co_env = [(co, cv) | (_, co, cv) <- cast_cos]
          pure (packed, tele_cos ++ cast_co_env ++ concat child_cos)
    (packed, co_env) <- write_pat pat
    pure (packed, fields, co_env)

indexedConstructor :: (Type -> Type) -> Id -> [CoreExpr] -> Maybe (DC.DataCon, [Type], [CoreExpr], [Coercion])
indexedConstructor specialize callee args = do
    let (erased, rest) = span Core.isTyCoArg args
        (tys, early_proofs) = span (isJust . indexedTypeArg) erased
    types <- traverse (fmap specialize . indexedTypeArg) tys
    (con, supplied, mid, eq_proofs, extra_proofs) <- case isDataConWrapId_maybe callee of
      Just con -> pure (con, types, rest, [], early_proofs)
      Nothing -> do
        con <- isDataConWorkId_maybe callee
        let variables = DC.dataConUnivTyVars con ++ DC.dataConExTyCoVars con
            (_, _, specs, _, fields, _) = DC.dataConFullSig con
            tele = DC.dataConTeleBndrs con
            -- A late proof follows the fields and telescope binders.
            -- See Note [Retained constructor fields in indexed tables] and
            -- Note [Telescope proofs in indexed tables].
            (mid_args, eqs, extra)
              | DC.dataConHasLateEvidence con
              , let (m, late) = splitAt (length fields + length tele) rest
              = (m, late, early_proofs)
              | otherwise = (rest, early_proofs, [])
        guard (length variables == length types && length specs == length eqs &&
               all (isReflexiveNominalProof specialize) eqs)
        supplied <- traverse (`lookup` zip variables types) (DC.dataConUserTyVars con)
        pure (con, supplied, mid_args, eqs, extra)
    let (_, _, specs, theta, fields, _) = DC.dataConFullSig con
        tele = DC.dataConTeleBndrs con
    guard (null theta && null extra_proofs && all (isCoVar . DC.ctb_var) tele &&
           length supplied == length (DC.dataConUserTyVars con) &&
           (isJust (isDataConWrapId_maybe callee) || length eq_proofs == length specs))
    (values, tele_exprs) <- splitConTele tele (length fields) mid
    guard (all (not . Core.isTyCoArg) values)
    tele_cos <- traverse (\case { Core.Coercion co -> Just co; _ -> Nothing }) tele_exprs
    pure (con, supplied, values, tele_cos)

-- | Recognise a case on the result of a recursive call. The first argument
-- tests for a pattern-match failure. A @DEFAULT@ branch that only fails is
-- unreachable when no other constructor can match, so it is dropped.
indexedResultCase :: (CoreExpr -> Bool) -> CoreExpr -> Maybe IndexedResultCase
indexedResultCase is_failure expr = go [] expr
  where
    go acc (Core.Case call binder kind alts)
      | [Core.Alt (Core.DataAlt con) binders body] <- filter (not . failing) alts
      , Just (tc, args) <- splitTyConApp_maybe (varType binder)
      , isRuntimeAlgTyCon tc
      , [only_con] <- [c | c <- tyConDataCons tc, not (DC.dataConCannotMatch args c)]
      , only_con == con
      , varType binder `eqType` exprType call
      , kind `eqType` exprType body
      , Just (res_pat, eq_vars) <- indexedAlt binder con binders
      = let acc' = acc ++ [(call, binder, res_pat, eq_vars)]
        in go acc' body <|> Just (IndexedResultCase acc' body)
    go acc@(_ : _) body = Just (IndexedResultCase acc body)
    go [] _ = Nothing

    failing (Core.Alt Core.DEFAULT [] rhs) = is_failure rhs
    failing _ = False

{- Note [Inlined helper as a result case]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The Simplifier can change the recursive clause

  anyToWitness (There r) = weakenWitness (anyToWitness r)

into a case on the recursive call. An independently compiled result case
introduces a continuation family. The original equation has a call to the
helper family in that position, so the two rows fail sameCompiledIndexed.

Try to check the case against the original helper application before
building a continuation. A match on the constructor fields alone does
not prove that the helper demands its argument. Only accept a saturated
helper with one value argument and one row. The row must match the same
lazy constructor, and each field pattern must be a variable. This preserves
demand to weak head normal form. An outer variable could accept bottom.
A nested match could evaluate a field. The case must scrutinize a call to
the owner. The final-Core helper-case check verifies the operand and
compares the two results with fresh variables for the fields.

If this optional check fails, restore the previous mismatch flag and
try the continuation. This keeps the usual fallback available when the
hint cannot establish agreement. The ordinary row and rule checks still apply.

See Note [Inlined helper case on a computed index] for the branch check
and Note [Certifying a checked source closure] for the rule checks.
-}

-- | Check the demand shape of a helper inlined around a recursive result.
strictUnaryHelperCase :: Id -> IndexedResultCase -> Type -> Bool
strictUnaryHelperCase owner
    (IndexedResultCase [(call, _, IndexedConstructor _ con _ _ _ _, _)] _)
    (TyConApp tc args) = isJust $ do
      (Core.Var callee, _) <- pure (Core.collectArgs call)
      guard (callee == owner)
      _ <- sourceTableTermOcc (nameOccName (tyConName tc))
      let isErased (Bndr _ (NamedTCB flag)) = isInvisiblePiFlag flag
          isErased _ = False
          (erased, runtime) = span isErased (tyConBinders tc)
      [Bndr _ AnonTCB] <- pure runtime
      let (erased_args, operands) = splitAt (length erased) args
      [operand] <- pure operands
      guard (all (not . eqType operand) erased_args && lazyConstructor con)
      ax <- closedFamilyTyConCoAxiom_maybe tc
      [row] <- pure (fromBranches (coAxiomBranches ax))
      [pat] <- pure (drop (length erased) (coAxBranchLHS row))
      (pat_con, pat_args) <- DC.splitPromotedDataConApp pat
      let fields = drop (length (DC.dataConUserTyVars con)) pat_args
      guard (pat_con == con && length fields == DC.dataConSourceArity con &&
             all (isJust . getTyVar_maybe) fields)
strictUnaryHelperCase _ _ _ = False

{- Note [The TERMINATING pragma in the closure certifier]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
For an owner with {-# TERMINATING f #-}, compileIndexedCore drops its two
termination conditions. See Note [The TERMINATING pragma] in
GHC.Tc.Gen.SourceTable for the pragma and the soundness argument.

  * compileSelf accepts a recursive call with any argument that has no
    recursive call itself. Otherwise each recursive call must make one
    argument structurally smaller.
  * The body of a result-case continuation (item 4 of Note [Indexed GADT
    decision-tree and continuation compilation]) can call the owner again.

The second rule needs the continuation family to refer to the owner family,
and the owner family refers to the continuation. So a row stores its
continuation as a function of the owner family. The row checks apply it to
the placeholder header, and publishCompiledIndexedM applies it to the
published family. For example, the thesis evaluator for a typed lambda
calculus

  {-# TERMINATING eval #-}
  eval (App e1 e2) = case eval e1 of LamVal body -> eval (subst e2 body)

gives T:eval (App e1 e2) = $case (T:eval e1) e2 and
$case (LamVal body) e2 = T:eval (subst e2 body).
-}

{- Note [Orienting a result-case substitution]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A result case matches a constructor on the result of a recursive call. Its
continuation needs one substitution that solves the proofs of the row and of
the match. A most general unifier can map in either direction. For a GADT
constructor such as

  LamVal :: Expr [arg] res -> Val (Arr arg res)

on a result of type Val (Arr a t), the match gives a ~ arg and t ~ res,
where arg and res belong to the alternative. If the unifier maps the row
variables a and t to arg and res, the continuation and the call of it do
not agree on their types, and the row fails its checks.

So first try the unifier of all proofs, as before. If the row then fails,
apply the row substitution and unify the proofs of the match so that the
variables of the alternative map to the types of the row.
-}

{- Note [Row variables in a result-case continuation]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The body of a result-case continuation can use a field of the matched row,
as e2 in

  eval (App e1 e2) = case eval e1 of LamVal body -> eval (subst e2 body)

The continuation family then needs that variable as an argument. Its
equation passes the variables of the body that are not already in its
left-hand side as more arguments, after the results of the recursive calls.
The call in the owner's equation passes the same variables. The validity
check of the owner's equation (validBranch) makes sure that they are bound
there.
-}

{- Note [Ordinary callers of late indexed tables]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
An ordinary exported function can call a late indexed table without having an
indexed or retained domain of its own, for example:

  shiftRepl :: Nat -> Repl -> Repl
  shiftRepl c (Repl a e) = Repl (shiftTm c a) (shiftTm c e)

When no type in the defining module demands `shiftTm`, typechecking does not
certify `shiftTm` early, so `shiftRepl` cannot get a `T:` table during
typechecking and may receive `UninterpTableId _ U:shiftRepl False`.

In `publishCheckedSourceClosures`, once `runIndexedPasses` certifies a batch
of late indexed tables (including mutual SCCs), later passes also try
ordinary exported callers whose reachable Ids intersect the newly certified
batch and whose `IdDetails` is `VanillaId` or an unreferenced, non-withheld
`UninterpTableId`. Checking that the `U:` family does not appear in any
exported interface type or existing `T:` table ensures the upgrade does not
conflict with any type already published by the module. Certifying `shiftRepl`
then unblocks downstream indexed groups such as `substTm` in the next pass.
-}

-- | Signature header for an ordinary top-level function that calls a late
-- indexed table.
-- See Note [Ordinary callers of late indexed tables].
ordinaryCallerSigHeader :: Id -> Maybe ([MixedPiSpec], Type)
ordinaryCallerSigHeader owner = do
    (pis, sig_out_ty) <- splitMixedPiTys (varType owner)
    let val_sig_doms = [d | Right d <- pis]
    guard (not (null val_sig_doms) &&
           all (isLiftedTypeKind . typeKind) (sig_out_ty : val_sig_doms))
    pure (pis, sig_out_ty)

indexedSigHeader :: Id -> Maybe ([MixedPiSpec], Type)
indexedSigHeader owner = do
    (pis, sig_out_ty) <- splitMixedPiTys (varType owner)
    guard (isLiftedTypeKind (typeKind sig_out_ty))
    case [d | Right d <- pis] of
      [] -> checkRetainedOnlyIndexedHeader pis sig_out_ty
      val_sig_doms -> do
        guard (all (isLiftedTypeKind . typeKind) val_sig_doms &&
               (hasIndexedShape pis sig_out_ty ||
                any (\d -> isStrictConDomain d || isDataFamilyDomain d) val_sig_doms))
    pure (pis, sig_out_ty)

-- | A signature for the retained-only part of the indexed checker.
retainedOnlyIndexedType :: Type -> Bool
retainedOnlyIndexedType ty = isJust $ do
    (pis, result) <- splitMixedPiTys ty
    guard (isLiftedTypeKind (typeKind result))
    checkRetainedOnlyIndexedHeader pis result

-- See Note [Visible foreach owners of indexed tables].
checkRetainedOnlyIndexedHeader :: [MixedPiSpec] -> Type -> Maybe ()
checkRetainedOnlyIndexedHeader pis result = do
    let (_, visible) = span (\case { Left (flag, _) -> isInvisiblePiFlag flag; _ -> False }) pis
    retained <- traverse (\case { Left (Required, tv) -> Just tv; _ -> Nothing }) visible
    case retained of
      [tv] -> do
        (tc, args) <- splitTyConApp_maybe result
        guard (isRuntimeAlgTyCon tc && length args == tyConArity tc &&
               tv `elemVarSet` tyCoVarsOfTypes args)
      _ -> do
        let retained_set = mkVarSet retained
        guard (any (intersectsVarSet retained_set . tyCoVarsOfType . varType) retained)

-- | Does the owner qualify for an indexed table without a strict constructor?
hasIndexedShape :: [MixedPiSpec] -> Type -> Bool
hasIndexedShape pis result =
    any (\d -> isIndexedAlgDomain d || isIndexedCallbackTy d || isRetainedConDomain d)
        [d | Right d <- pis] ||
    any isForeachPi pis || isRetainedConDomain result

-- | A datatype with a retained constructor field, with or without an index.
-- See Note [Retained constructor fields in indexed tables].
isRetainedConDomain :: Type -> Bool
isRetainedConDomain ty
  | Just (tc, _) <- splitTyConApp_maybe ty
  = isRuntimeAlgTyCon tc && any (not . null . DC.dataConRepArgBinders) (tyConDataCons tc)
  | otherwise = False

-- | A saturated data family application can have a case on its instance.
isDataFamilyDomain :: Type -> Bool
isDataFamilyDomain ty
  | Just (tc, args) <- splitTyConApp_maybe ty
  = isDataFamilyTyCon tc && length args == tyConArity tc
  | otherwise = False

-- | Check that the datatype is available for use in a published table.
-- The representation TyCon of a data instance has no source name in scope.
-- A constructor establishes that the module of the instance is available.
publicIndexedDatatype :: (Name -> Bool) -> TyCon -> Bool
publicIndexedDatatype available tc =
    available (tyConName tc) ||
    (isDataFamInstTyCon tc && any (available . DC.dataConName) (tyConDataCons tc))

-- | A datatype whose constructor match can force a field.
-- See Note [Strict fields in indexed tables].
isStrictConDomain :: Type -> Bool
isStrictConDomain ty
  | Just (tc, _) <- splitTyConApp_maybe ty
  = isBoxedDataTyCon tc && isRuntimeAlgTyCon tc &&
    any (\con -> tableMatchConstructor con && any DC.isBanged (DC.dataConImplBangs con))
        (tyConDataCons tc)
  | otherwise = False

buildIndexedHeaderTelescope :: Id -> [MixedPiSpec] -> Type -> TcM ([TyConBinder], Kind)
buildIndexedHeaderTelescope owner pis out_ty =
    go (mkEmptySubst (mkInScopeSet (tyCoVarsOfTypes [varType owner]))) [] pis
  where
    go sub acc [] = pure (reverse acc, substTy sub out_ty)
    go sub acc (Left (flag, tv) : rest) = do
      tv' <- freshVar (occNameString (nameOccName (getName tv))) (substTy sub (varType tv))
      go (extendTvSubst sub tv (mkTyVarTy tv')) (mkNamedTyConBinder flag tv' : acc) rest
    go sub acc (Right dom : rest) = do
      v' <- freshVar "arg" (substTy sub dom)
      go sub (mkAnonTyConBinder v' : acc) rest

-- | Compile a mixed-telescope indexed Core definition into closed-family equations.
-- When @allow_ordinary@ is True, accept an ordinary caller of a late indexed table.
-- See Note [Indexed GADT decision-tree and continuation compilation] and
-- Note [Ordinary callers of late indexed tables].
compileIndexedCore :: Bool -> BindEnv -> (Id -> Maybe TyCon) -> Maybe (Name, Name)
                   -> Maybe (Maybe (TcRef Bool), [CoAxBranch])
                   -> Id -> CoreExpr -> MaybeT TcM CompiledIndexed
compileIndexedCore allow_ordinary bindings resolveTable mb_case_names mb_expected owner rhs = do
    let sig_header = if allow_ordinary then ordinaryCallerSigHeader else indexedSigHeader
    (pis, sig_out_ty) <- MaybeT (pure (sig_header owner))
    (hdr_binders, hdr_res) <- lift (buildIndexedHeaderTelescope owner pis sig_out_ty)
    dummy_name <- lift (newImplicitBinder (idName owner) mkSourceTableOcc)
    dummy_ax <- lift (newImplicitBinder dummy_name mkInstTyCoOcc)
    -- See Note [The TERMINATING pragma in the closure certifier].
    terminating <- lift (getGblEnv >>= readTcRef . tcg_terminating)
    let header = mkFamily dummy_name dummy_ax hdr_binders hdr_res []
        init_in_scope = mkInScopeSet (tyCoVarsOfTypes [varType owner, exprType rhs])
        asserted = idName owner `elemNameSet` terminating
    compileConAlias pis hdr_binders hdr_res header <|>
      compileFullTree asserted pis sig_out_ty init_in_scope hdr_binders hdr_res header
  where
    mb_mismatch = mb_expected >>= fst
    compileConAlias pis hdr_binders hdr_res header = do
      let (left_pis, rest_pis) = span (\case { Left _ -> True; _ -> False }) pis
      [Right _] <- pure rest_pis
      dc <- MaybeT (pure (validConstructorAliasBody rhs))
      let hdr_tvs = [tv | Bndr tv (NamedTCB _) <- hdr_binders]
      [Bndr arg_tv AnonTCB] <- pure [b | b@(Bndr _ AnonTCB) <- hdr_binders]
      guard (length hdr_tvs == length left_pis && not (null hdr_tvs) && length hdr_tvs <= 3 &&
             mkVarSet hdr_tvs `subVarSet` tyCoVarsOfTypes [varType arg_tv, hdr_res])
      out <- MaybeT (pure (conAt dc hdr_res [mkTyVarTy arg_tv]))
      let lhs_tys = mkTyVarTys (hdr_tvs ++ [arg_tv])
          eq = IndexedEquation (tyCoVarsOfTypesWellScoped lhs_tys) [] lhs_tys (const out)
      guard (isScopeConAlias (varType arg_tv) hdr_res eq header && validBranch (applyRow eq header))
      pure (CompiledIndexed hdr_binders hdr_res [(eq, Nothing)] Nothing Nothing [])

    compileFullTree asserted pis sig_out_ty init_in_scope hdr_binders hdr_res header = do
      guard (exprType rhs `eqType` varType owner)
      (bndrs, inst_out_ty, body0) <- peelMixedBinders pis sig_out_ty (mkEmptySubst init_in_scope) (betaReduceTypeApps rhs)
      guard (exprType body0 `eqType` inst_out_ty)
      let val_params = [v | Right v <- bndrs]
          prenex_tvs = [tv | Left (_, tv) <- takeWhile (\case { Left _ -> True; _ -> False }) bndrs]
          is_prenex = length prenex_tvs + length val_params == length bndrs
          -- The value parameters at visible foreach binders.
          -- See Note [Visible foreach owners of indexed tables].
          foreach_params = [v | (pi, Right v) <- zip pis bndrs, isForeachPi pi]
          retained_only = length foreach_params == length val_params
      (mb_pack, mb_worker, pats0, tree0) <-
        if retained_only
        then pure (Nothing, Nothing, [(v, IndexedVariable v) | v <- val_params], body0)
        else unwrapPackWorker is_prenex prenex_tvs val_params body0
      let max_strict_splits = 256 :: Int
      strict_budget <- lift (newTcRef max_strict_splits)
      let -- See Note [Strict fields in indexed tables].
          forceStrictFields dc binders body
            | not (any DC.isBanged bangs) = pure body
            | otherwise = do
                let fields = filter isValueVar binders
                    strict_fields = [v | (v, bang) <- zip fields bangs, DC.isBanged bang]
                guard (length fields == length bangs)
                remaining <- lift (readTcRef strict_budget)
                cost <- MaybeT (pure (foldM (strictFieldCost remaining) 1 strict_fields))
                lift (writeTcRef strict_budget (remaining - cost))
                let force v inner =
                      Core.Case (Core.Var v) (mkWildValBinder (idMult v) (varType v))
                                (exprType body) [Core.Alt Core.DEFAULT [] inner]
                pure (foldr force body strict_fields)
            where
              bangs = DC.dataConImplBangs dc

              strictFieldCost remaining count field = do
                (tc, args) <- splitTyConApp_maybe (varType field)
                guard (isBoxedDataTyCon tc && isRuntimeAlgTyCon tc)
                let cons = tyConDataCons tc
                    n = length cons
                guard (n > 0 && n <= remaining `div` count &&
                       strictFieldsAcyclic emptyFamInstEnvs (varType field))
                guard (all (\con ->
                    maybe False (all (isLiftedTypeKind . typeKind))
                      (strictTableConFieldTypes con args)) cons)
                pure (count * n)

          unwrapScrutCast eq_scope = go_scrut
            where
              go_scrut (Core.Var v) = Just v
              go_scrut (Core.Cast e co)
                | isSafeMultOrReflCo co || caseCoercion eq_scope co = go_scrut e
              go_scrut _ = Nothing

          -- See Note [Data family instances in indexed term tables].
          familyScrut (Core.Cast (Core.Var v) co)
            | v `elem` val_params
            , isDataFamilyDomain (varType v)
            , Just ax <- familyAxiom co
            , coercionLKind co `eqType` varType v
            , Just (rep_tc, _) <- splitTyConApp_maybe (coercionRKind co)
            , Just rep_ax <- tyConDataFamCoercion_maybe rep_tc
            , ax == rep_ax
            = Just v
          familyScrut _ = Nothing

          -- A data instance axiom can bind fewer parameters than the family.
          familyAxiom (AppCo inner arg) | isReflCo arg = familyAxiom inner
          familyAxiom (AxiomCo (UnbranchedAxiom ax) args)
            | all isReflCo args = Just ax
          familyAxiom _ = Nothing

          unwrapCaseScrut proofs e = unwrapScrutCast proofs e <|> familyScrut e

          freshAltBinders scrut_ty dc = do
            (tc, args) <- MaybeT (pure (splitTyConApp_maybe scrut_ty))
            let (univs, exs, specs, thetas, fields, _) = DC.dataConFullSig dc
                tele = DC.dataConTeleBndrs dc
            guard (tc == DC.dataConTyCon dc && null thetas && length args == length univs &&
                   all isTyVar exs && all (isCoVar . DC.ctb_var) tele && tableMatchConstructor dc)
            let base_sub = zip univs args
            locals <- lift $ foldM (\acc tv -> do
              let k = substTyWith (map fst (base_sub ++ acc)) (map snd (base_sub ++ acc)) (varType tv)
              tv' <- freshVar "ex" k
              pure (acc ++ [(tv, mkTyVarTy tv')])) [] exs
            let inst = substTyWith (univs ++ exs) (args ++ map snd locals)
            -- See Note [Retained constructor fields in indexed tables] and
            -- Note [Telescope proofs in indexed tables].
            let fresh acc (mb_b, Scaled _ fty) = do
                  let witnesses = [(b, TermVarTy v) | (Just b, v) <- acc]
                  v <- freshLocalId "fld" (inst (DC.instRetainedFieldType witnesses fty))
                  pure (acc ++ [(mb_b, v)])
            val_pairs <- lift $ foldM fresh [] (zip (DC.dataConRepArgBinders dc ++ repeat Nothing) fields)
            let val_vars = map snd val_pairs
                witnesses = [(b, TermVarTy v) | (Just b, v) <- val_pairs]
            tele_vars <- lift $ traverse (\tb -> do
              nm <- newSysName (mkVarOcc "co")
              pure (mkLocalCoVar nm (inst (DC.instRetainedFieldType witnesses (varType (DC.ctb_var tb)))))) tele
            eq_vars <- lift $ traverse (\spec -> do
              let (tv, rty) = DC.eqSpecPair spec
              nm <- newSysName (mkVarOcc "co")
              pure (mkLocalCoVar nm (mkNomEqPred (inst (mkTyVarTy tv)) (inst (DC.instRetainedFieldType witnesses rty))))) specs
            -- A late proof follows the fields and telescope binders.
            let mid_vars = DC.interleaveAt [(DC.ctb_after b, v) | (b, v) <- zip tele tele_vars] val_vars
                evidence_and_values
                  | DC.dataConHasLateEvidence dc = mid_vars ++ eq_vars
                  | otherwise                    = eq_vars ++ mid_vars
            pure ([tv | Just tv <- map (getTyVar_maybe . snd) locals] ++ evidence_and_values)

          simplifyTreeExpr known_alts eq_scope raw_e =
            let peeled = dropAliasLets raw_e
            in case peeled of
              -- Fast path: expressions that 'go_simp' cannot transform skip
              -- the full-subtree native/existential scan.
              Core.Var{}      -> peeled
              Core.Lit{}      -> peeled
              Core.Type{}     -> peeled
              Core.Coercion{} -> peeled
              Core.Lam{}      -> peeled
              Core.Case s_e _ _ _
                | isSimpleCaseScrut s_e
                , maybe True (isNothing . (`lookup` known_alts)) (unwrapScrutCast eq_scope s_e)
                -> peeled
              _ | hasNativeDependentExpr peeled || hasExistentialExpr peeled -> peeled
                | otherwise -> go_simp peeled
            where
              isSimpleCaseScrut (Core.Var{})    = True
              isSimpleCaseScrut (Core.Cast e _) = isSimpleCaseScrut e
              isSimpleCaseScrut _               = False
              -- Peel all consecutive leading coercion and local-variable alias
              -- lets and apply them in one substitution pass over the body.
              -- See Note [Retained constructor fields in indexed tables] and
              -- Note [Telescope proofs in indexed tables].
              dropAliasLets expr0 = case peelAliases [] expr0 of
                ([], _)        -> expr0
                (chain, inner) ->
                  let applied = applyAliasChain (reverse chain) inner
                  in case applied of
                    Core.Let (Core.NonRec _ (Core.Coercion _)) _ -> dropAliasLets applied
                    Core.Let (Core.NonRec _ (Core.Var _)) _      -> dropAliasLets applied
                    _                                            -> applied

              peelAliases acc (Core.Let (Core.NonRec cv (Core.Coercion co)) inner)
                | isCoVar cv
                = peelAliases ((cv, Core.Coercion co) : acc) inner
              peelAliases acc (Core.Let (Core.NonRec b (Core.Var v)) inner)
                | isLocalId b, isLocalId v, isValueVar b, isValueVar v
                , not (isDictId b), not (isDictId v)
                , varType b `eqType` varType v, idMult b `eqType` idMult v
                , null (idCoreRules b), VanillaId <- idDetails b
                = peelAliases ((b, Core.Var v) : acc) inner
              peelAliases acc e = (acc, e)

              applyAliasChain chain target =
                let free = foldl' (\s (_, r) -> s `unionVarSet` exprFreeVars r) (exprFreeVars target) chain
                    step sub (b, Core.Coercion co) = extendCvSubst sub b (substCo sub co)
                    step sub (b, r)                = extendIdSubst sub b (substExpr sub r)
                    sub = foldl' step (mkEmptySubst (mkInScopeSet free)) chain
                in substExpr sub target

              substPairs prs target
                | null prs  = target
                | otherwise =
                    let free = foldl' unionVarSet (exprFreeVars target) [exprFreeVars r | (_, r) <- prs]
                    in substExpr (mkOpenSubst (mkInScopeSet free) prs) target

              go_simp (Core.Let (Core.NonRec cv (Core.Coercion co)) inner)
                | isCoVar cv
                = go_simp (substPairs [(cv, Core.Coercion co)] inner)
              go_simp (Core.Let (Core.NonRec b b_rhs) inner)
                | isLocalId b, isValueVar b
                , (case idDetails b of { VanillaId -> True; _ -> isJoinId b })
                , null (idCoreRules b), not (b `elemVarSet` exprFreeVars b_rhs)
                = go_simp (substPairs [(b, b_rhs)] inner)
              go_simp (Core.App f a) =
                case go_simp f of
                  Core.Lam p body
                    | isValueVar p, not (Core.isTyCoArg a)
                    , not (p `elemVarSet` exprFreeVars body) || (case a of { Core.Var _ -> True; _ -> False })
                    -> go_simp (substPairs [(p, go_simp a)] body)
                  Core.Lam tv body
                    | isTyVar tv, Core.Type ty <- a
                    -> go_simp (substPairs [(tv, Core.Type ty)] body)
                  f' -> Core.App f' (go_simp a)
              go_simp (Core.Cast inner co) = Core.Cast (go_simp inner) co
              go_simp (Core.Case s_e inner_bndr r_ty inner_alts)
                | Just s_v <- unwrapScrutCast eq_scope (go_simp s_e)
                , Just (known_dc, outer_bs) <- lookup s_v known_alts =
                    case find (\case { Core.Alt (Core.DataAlt dc) bs _ -> dc == known_dc && length bs == length outer_bs; _ -> False }) inner_alts of
                      Just (Core.Alt _ inner_bs inner_rhs) ->
                        let prs = [(inner_bndr, Core.Var s_v) | inner_bndr /= s_v] ++
                                  zip inner_bs (map Core.varToCoreExpr outer_bs)
                        in go_simp (substPairs prs inner_rhs)
                      Nothing
                        | not (any (\case { Core.Alt (Core.DataAlt dc) _ _ -> dc == known_dc; _ -> False }) inner_alts)
                        , Just (Core.Alt Core.DEFAULT [] def_rhs) <- find (\case { Core.Alt Core.DEFAULT [] _ -> True; _ -> False }) inner_alts ->
                            go_simp (substPairs [(inner_bndr, Core.Var s_v) | inner_bndr /= s_v] def_rhs)
                      _ -> Core.Case (go_simp s_e) inner_bndr r_ty inner_alts
              go_simp other = other

          emptyAliasEnv = (emptyVarEnv, emptyVarEnv, emptyVarEnv, emptyVarSet)

          lookupIdAlias (_, is, _, _) v = fromMaybe v (lookupVarEnv is v)

          extendIdAlias (cs, is, ies, fvs) b v =
            (cs, extendVarEnv is b v, extendVarEnv ies b (Core.Var v), extendVarSet fvs v)

          extendCoAlias ae@(cs, is, ies, fvs) cv co =
            let co' = applyCoAlias ae co
                fvs' = case co' of
                  CoVarCo cv' -> extendVarSet fvs cv'
                  _           -> fvs `unionVarSet` tyCoVarsOfCo co'
            in (extendVarEnv cs cv co', is, ies, fvs')

          dropAliasBinders ae@(cs, is, ies, fvs) bs
            | isEmptyVarEnv cs && isEmptyVarEnv is = ae
            | otherwise = (delVarEnvList cs bs, delVarEnvList is bs, delVarEnvList ies bs, fvs)

          applyCoAlias (cs, _, _, fvs) co
            | isEmptyVarEnv cs = co
            | otherwise        = go co
            where
              go c@(CoVarCo cv)       = fromMaybe c (lookupVarEnv cs cv)
              go (TyConAppCo r tc as) = TyConAppCo r tc (map go as)
              go (AppCo c1 c2)        = AppCo (go c1) (go c2)
              go (TransCo c1 c2)      = TransCo (go c1) (go c2)
              go (SubCo c)            = SubCo (go c)
              go (SymCo c)            = SymCo (go c)
              go (SelCo i c)          = SelCo i (go c)
              go c@(Refl ty)
                | not (typeMentionsCoVar cs ty) = c
              go c@(GRefl _ ty MRefl)
                | not (typeMentionsCoVar cs ty) = c
              go c =
                let co_fvs = tyCoVarsOfCo c
                in if isEmptyVarSet co_fvs || not (anyVarSet (`elemVarEnv` cs) co_fvs)
                     then c
                     else substCo (Subst (mkInScopeSet (co_fvs `unionVarSet` fvs)) emptyVarEnv emptyVarEnv cs) c

          typeMentionsCoVar cs = go
            where
              go (TyConApp _ args)          = any go args
              go (AppTy a b)                = go a || go b
              go (FunTy _ ma m a r)         = go ma || go m || go a || go r
              go (ForAllTy ma (Bndr v _) b) = go ma || go (varType v) || go b
              go (DepFunTy _ v b)           = go (varType v) || go b
              go (DepDictTy v b)            = go (varType v) || go b
              go (TermAppTy _ t)            = go t
              go (ExistsTy _ tv b)          = go (varType tv) || go b
              go (ClassAppTy _ as d m r)    = any go as || go d || go m || go r
              go (CastTy t co)              = go t || anyVarSet (`elemVarEnv` cs) (tyCoVarsOfCo co)
              go (CoercionTy co)            = anyVarSet (`elemVarEnv` cs) (tyCoVarsOfCo co)
              go (TyVarTy _)                = False
              go (TermVarTy _)              = False
              go (LitTy _)                  = False

          applyTyAlias (cs, _, _, fvs) ty
            | isEmptyVarEnv cs || not (typeMentionsCoVar cs ty) = ty
            | otherwise =
                let ty_fvs = tyCoVarsOfType ty
                in substTy (Subst (mkInScopeSet (ty_fvs `unionVarSet` fvs)) emptyVarEnv emptyVarEnv cs) ty

          applyExprAlias (cs, is, ies, fvs) e
            | isEmptyVarEnv cs && isEmptyVarEnv is = e
            | otherwise = substExpr (Subst (mkInScopeSet (exprFreeVars e `unionVarSet` fvs)) ies emptyVarEnv cs) e

          applyScrutAlias (_, is, _, _) (Core.Var v)
            | isEmptyVarEnv is = Core.Var v
            | otherwise        = Core.Var (fromMaybe v (lookupVarEnv is v))
          applyScrutAlias ae (Core.Cast e co) = Core.Cast (applyScrutAlias ae e) (applyCoAlias ae co)
          applyScrutAlias ae other            = applyExprAlias ae other

          updateBndrTy ae@(cs, _, _, _) b
            | isEmptyVarEnv cs = b
            | otherwise =
                let ty0 = varType b
                    ty1 = applyTyAlias ae ty0
                in if ty1 `eqType` ty0 then b else setVarType b ty1

          updateAltBinders ae@(cs, _, _, _) bs
            | isEmptyVarEnv cs = (bs, dropAliasBinders ae bs)
            | otherwise =
                let ae0 = dropAliasBinders ae bs
                    step (acc_bs, acc_ae) b =
                      let b' = updateBndrTy ae b
                          acc_ae'
                            | varType b' `eqType` varType b = acc_ae
                            | isCoVar b' = extendCoAlias acc_ae b (CoVarCo b')
                            | isId b'    = extendIdAlias acc_ae b b'
                            | otherwise  = acc_ae
                      in (b' : acc_bs, acc_ae')
                    (rev_bs, ae1) = foldl' step ([], ae0) bs
                in (reverse rev_bs, ae1)

          peelDirectTreeStep known_alts eq_scope !ae expr = case expr of
            Core.Let (Core.NonRec cv (Core.Coercion co)) inner | isCoVar cv ->
              peelDirectTreeStep known_alts eq_scope (extendCoAlias ae cv co) inner
            Core.Let (Core.NonRec b (Core.Var v)) inner
              | isLocalId b, isLocalId v, isValueVar b, isValueVar v
              , not (isDictId b), not (isDictId v)
              , let v' = lookupIdAlias ae v
              , applyTyAlias ae (varType b) `eqType` varType v'
              , applyTyAlias ae (idMult b) `eqType` idMult v'
              , null (idCoreRules b), VanillaId <- idDetails b ->
                peelDirectTreeStep known_alts eq_scope (extendIdAlias ae b v') inner
            Core.Case s_e bndr _ alts@(_ : _)
              | isSimpleScrut s_e
              , let s_e' = applyScrutAlias ae s_e
              , Just sv <- unwrapCaseScrut eq_scope s_e'
              , isNothing (lookup sv known_alts) -> Just (ae, s_e', sv, bndr, alts)
            _ -> Nothing
            where
              isSimpleScrut (Core.Var{})    = True
              isSimpleScrut (Core.Cast e _) = isSimpleScrut e
              isSimpleScrut _               = False

          fastDataConCannotMatch scrut_args dc
            | not (null (DC.dataConRepArgBinders dc)) = False
            | otherwise =
                let (univs, _, specs, _, _, _) = DC.dataConFullSig dc
                    univ_map = zip univs scrut_args
                    is_generative tc = isPromotedDataCon tc || (isAlgTyCon tc && not (isFamilyTyCon tc))
                in any (\spec ->
                     let (tv, rhs_ty) = DC.eqSpecPair spec
                     in case lookup tv univ_map of
                          Just arg_ty ->
                            case (splitTyConApp_maybe (coreFullView arg_ty), splitTyConApp_maybe (coreFullView rhs_ty)) of
                              (Just (tc1, _), Just (tc2, _))
                                | tc1 /= tc2, is_generative tc1, is_generative tc2 -> True
                              _ -> False
                          Nothing -> False) specs

          descendTree allow_rc known_alts pats proofs !ae raw_expr =
            let leaf_vars = concatMap (indexedFields . snd) pats
            in case raw_expr of
              -- Peel leading coercion and local-variable alias lets into the
              -- lazy alias environment without copying or walking the body.
              Core.Let (Core.NonRec cv (Core.Coercion co)) inner
                | isCoVar cv ->
                    descendTree allow_rc known_alts pats proofs (extendCoAlias ae cv co) inner
              Core.Let (Core.NonRec b (Core.Var v)) inner
                | isLocalId b, isLocalId v, isValueVar b, isValueVar v
                , not (isDictId b), not (isDictId v)
                , let v' = lookupIdAlias ae v
                , applyTyAlias ae (varType b) `eqType` varType v'
                , applyTyAlias ae (idMult b) `eqType` idMult v'
                , null (idCoreRules b), VanillaId <- idDetails b ->
                    descendTree allow_rc known_alts pats proofs (extendIdAlias ae b v') inner
              Core.Case scrut_e bndr _ alts
                | let scrut_e' = applyScrutAlias ae scrut_e
                , Just scrut <- unwrapCaseScrut proofs scrut_e'
                , isNothing (lookup scrut known_alts)
                , scrut `elem` leaf_vars ->
                    descendCase allow_rc known_alts pats proofs ae leaf_vars scrut scrut_e' (updateBndrTy ae bndr) alts
              _ ->
                let expr = simplifyTreeExpr known_alts proofs (applyExprAlias ae raw_expr)
                in case expr of
                  Core.Case scrut_e bndr res_ty alts
                    | Just scrut <- unwrapCaseScrut proofs scrut_e
                    , scrut `elem` leaf_vars -> do
                        guard (res_ty `eqType` exprType expr)
                        descendCase allow_rc known_alts pats proofs emptyAliasEnv leaf_vars scrut scrut_e bndr alts
                  _ | allow_rc, is_prenex, isNothing mb_pack
                    , any (\(_, pat) -> case pat of { IndexedConstructor{} -> True; _ -> False }) pats
                    , let leaf = unwrapLocalCallbackLets expr
                    , Just rc <- indexedResultCase (isPatErrorExpr bindings) leaf
                    -> pure [(pats, proofs, Right (leaf, rc))]
                  Core.Case{}
                    | isJust mb_expected -> pure [(pats, proofs, Left (unwrapLocalCallbackLets expr))]
                    | otherwise          -> MaybeT (pure Nothing)
                  _ -> pure [(pats, proofs, Left (unwrapLocalCallbackLets expr))]

          descendCase allow_rc known_alts pats proofs ae leaf_vars scrut scrut_e' bndr' alts = do
            guard (varType bndr' `eqType` exprType scrut_e')
            (tc, scrut_args) <- MaybeT (pure (splitTyConApp_maybe (varType bndr')))
            guard (isRuntimeAlgTyCon tc)
            let is_family_case = isJust (familyScrut scrut_e')
                pat_kind = if is_family_case then varType scrut else varType bndr'
                altAt = indexedAltAt pat_kind bndr'
            -- See Note [Data family instances in indexed term tables].
            guard (not is_family_case || isDeadBinder bndr' || bndr' `hasKey` wildCardKey)
            let cons = tyConDataCons tc
                mb_def = listToMaybe [def_e | Core.Alt Core.DEFAULT [] def_e <- alts]
                proof_res = case unifiedProofs proofs of
                  []        -> Right Nothing
                  proof_cos -> case tcUnifyTys alwaysBindTv (map coercionLKind proof_cos) (map coercionRKind proof_cos) of
                    Nothing  -> Left ()
                    Just sub -> Right (Just (map (substTyUnchecked sub) scrut_args))
                checkRefuted dc
                  | fastDataConCannotMatch scrut_args dc = pure True
                  | DC.dataConCannotMatch scrut_args dc  = pure True
                  | Left () <- proof_res                 = pure True
                  | Right (Just resolved) <- proof_res
                  , fastDataConCannotMatch resolved dc || DC.dataConCannotMatch resolved dc = pure True
                  | otherwise                            = lift (isRefutedBranch scrut pat_kind dc leaf_vars proofs)
                ae_bndr
                  | bndr' == scrut || bndr' `hasKey` wildCardKey || isDeadBinder bndr' = ae
                  | otherwise = extendIdAlias ae bndr' scrut
            parsed <- fmap catMaybes $ MaybeT $ pure $ traverse (\case
              Core.Alt (Core.DataAlt dc) bs rhs_e | dc `elem` cons -> Just (Just (dc, (bs, rhs_e)))
              Core.Alt Core.DEFAULT [] _ -> Just Nothing
              _ -> Nothing) alts
            guard (length parsed == length (nubBy (\a b -> fst a == fst b) parsed))
            fmap concat $ traverse (\dc -> case lookup dc parsed of
              Just (bs, rhs_e) -> do
                let (bs', ae_alt) = updateAltBinders ae_bndr bs
                    known' = (scrut, (dc, bs')) : known_alts
                if isPatErrorExpr bindings rhs_e
                  then do
                    refuted <- checkRefuted dc
                    [] <$ guard refuted
                  else do
                    (node, eqs) <- MaybeT (pure (altAt dc bs'))
                    -- See Note [Visible foreach owners of indexed tables].
                    let foreach_proofs
                          | scrut `elem` foreach_params, isNativeIndexDataAlt dc bs'
                          , proof : _ <- reverse bs', isCoVar proof = [proof]
                          | otherwise = []
                        proofs' = proofs ++ eqs ++ foreach_proofs
                        pats'   = [(p, replacePat scrut node pat) | (p, pat) <- pats]
                    forced <- forceStrictFields dc bs' rhs_e
                    case peelDirectTreeStep known' proofs' ae_alt forced of
                      Just (ae', s_e', sv, next_bndr, next_alts)
                        | let leaf_vars' = concatMap (indexedFields . snd) pats'
                        , sv `elem` leaf_vars' ->
                            descendCase allow_rc known' pats' proofs' ae' leaf_vars' sv s_e' (updateBndrTy ae' next_bndr) next_alts
                      _ -> do
                        let rhs_s = simplifyTreeExpr known' proofs (applyExprAlias ae_alt forced)
                        if isPatErrorExpr bindings rhs_s
                          then do
                            refuted <- checkRefuted dc
                            [] <$ guard refuted
                          else descendTree allow_rc known' pats' proofs' emptyAliasEnv rhs_s
              Nothing -> do
                refuted <- checkRefuted dc
                if refuted
                  then pure []
                  else case mb_def of
                    Just def_raw | not (isPatErrorExpr bindings def_raw) -> do
                      bs <- freshAltBinders (varType bndr') dc
                      (node, eqs) <- MaybeT (pure (altAt dc bs))
                      let known' = (scrut, (dc, bs)) : known_alts
                          rhs_s  = simplifyTreeExpr known' (proofs ++ eqs) (applyExprAlias ae_bndr def_raw)
                      guard (not (isPatErrorExpr bindings rhs_s))
                      forced <- forceStrictFields dc bs rhs_s
                      descendTree allow_rc known' [(p, replacePat scrut node pat) | (p, pat) <- pats] (proofs ++ eqs) emptyAliasEnv forced
                    _ -> MaybeT (pure Nothing)) cons

          checkedTableCall callee args = do
            guard (callee /= owner)
            table <- resolveTable callee
            ax <- closedFamilyTyConCoAxiom_maybe table
            guard (numBranches (coAxiomBranches ax) > 0 && coAxiomRole ax == Nominal &&
                   sourceTableKind (varType callee) `eqType` tyConKind table &&
                   length args == tyConArity table)
            pure table

          compileExpr = compileExprWith False
          compileExprWith checked_call allow_self row_pats param_lhs_env floats val_env co_env specialize proofs mb_exp_rhs = go floats
            where
              validCast co = isSafeMultOrReflCo co ||
                (caseCoercion proofs co && specialize (coercionLKind co) `eqType` specialize (coercionRKind co))
              unwrapCast (Core.Cast e co) | validCast co = unwrapCast e
              unwrapCast e = Just e

              -- See Note [Telescope proofs in indexed tables].
              compileTeleProof co = do
                guard (coercionRole co == Nominal && conProofCoercion proofs co)
                let lhs = specialize (coercionLKind co)
                    rhs = specialize (coercionRKind co)
                if lhs `eqType` rhs
                  then pure (mkNomReflCo lhs)
                  else asum
                    [ if coercionLKind (CoVarCo cv) `eqType` lhs && coercionRKind (CoVarCo cv) `eqType` rhs
                        then Just (CoVarCo cv)
                      else if coercionLKind (CoVarCo cv) `eqType` rhs && coercionRKind (CoVarCo cv) `eqType` lhs
                        then Just (mkSymCo (CoVarCo cv))
                      else Nothing
                    | (_, cv) <- co_env ]

              -- See Note [Computed result equalities in indexed tables].
              compileCastCo raw_co = do
                nom_co <- case coercionRole raw_co of
                  Nominal          -> Just raw_co
                  Representational -> setNominalRole_maybe Representational raw_co
                  _                -> Nothing
                guard (conProofCoercion proofs nom_co)
                let match_pair lhs rhs
                      | lhs `eqType` rhs = Just (mkNomReflCo lhs)
                      | otherwise = asum
                          [ if coercionLKind (CoVarCo cv) `eqType` lhs && coercionRKind (CoVarCo cv) `eqType` rhs
                              then Just (CoVarCo cv)
                            else if coercionLKind (CoVarCo cv) `eqType` rhs && coercionRKind (CoVarCo cv) `eqType` lhs
                              then Just (mkSymCo (CoVarCo cv))
                            else Nothing
                          | (_, cv) <- co_env ]
                    go_co co =
                      let lhs = specialize (coercionLKind co)
                          rhs = specialize (coercionRKind co)
                      in case match_pair lhs rhs of
                           Just matched -> Just matched
                           Nothing -> case co of
                             SymCo c                  -> mkSymCo <$> go_co c
                             TransCo c1 c2            -> mkTransCo <$> go_co c1 <*> go_co c2
                             TyConAppCo Nominal tc cs -> mkTyConAppCo Nominal tc <$> traverse go_co cs
                             UnivCo { uco_prov = ZappedProv, uco_role = Nominal }
                               | Just (tc1, l_as) <- splitTyConApp_maybe lhs
                               , Just (tc2, r_as) <- splitTyConApp_maybe rhs
                               , tc1 == tc2, length l_as == length r_as
                               -> mkTyConAppCo Nominal tc1 <$> zipWithM match_pair l_as r_as
                             _ -> Nothing
                out_co <- go_co nom_co
                guard (coercionRole out_co == Nominal &&
                       coercionLKind out_co `eqType` specialize (coercionLKind nom_co) &&
                       coercionRKind out_co `eqType` specialize (coercionRKind nom_co))
                pure out_co

              go fl outer_call expr | checked_call = do
                let (head_expr, args) = Core.collectArgs (stripNoise expr)
                Core.Var callee <- pure head_expr
                case (args, lookup callee val_env) of
                  ([], Just ty) -> pure (False, [], const ty)
                  ([], Nothing) | not outer_call -> MaybeT (pure Nothing)
                  _ -> compileTableCall fl callee expr args
              go fl uc (Core.Cast e co)
                | validCast co = go fl uc e
                | Just ty_co <- compileCastCo co = do
                    let inner_exp = case mb_exp_rhs of
                          Just (CastTy exp_inner _) -> Just exp_inner
                          _                         -> Nothing
                    (s_flag, tabs, fn) <-
                      compileExpr allow_self row_pats param_lhs_env fl val_env co_env specialize proofs inner_exp uc e
                    pure (s_flag, tabs, \fam -> mkCastTy (fn fam) ty_co)
                | otherwise = MaybeT (pure Nothing)
              go fl uc (Core.Let (Core.NonRec cv (Core.Coercion co)) inner)
                | isCoVar cv =
                    let free = exprFreeVars inner `unionVarSet` exprFreeVars (Core.Coercion co)
                    in go fl uc (substExpr (mkOpenSubst (mkInScopeSet free) [(cv, Core.Coercion co)]) inner)
              go fl _ expr@(Core.Case scrut_e bndr res_ty alts)
                | Just (TyConApp exp_tc exp_as) <- mb_exp_rhs
                , isJust (closedFamilyTyConCoAxiom_maybe exp_tc) =
                    compileInlinedHelperCase fl expr scrut_e bndr res_ty alts exp_tc exp_as
              go fl uc expr
                | Just eta_v <- peelEtaTarget expr, Just v_ty <- lookup eta_v val_env = pure (False, [], const v_ty)
                | otherwise = do
                    let (raw_fun, args) = Core.collectArgs expr
                    Core.Var callee <- MaybeT (pure (unwrapCast raw_fun))
                    if callee == owner || (isJust mb_pack && Just callee == mb_worker)
                      then guard allow_self *> compileSelf fl uc callee expr args
                      else compileVarOrCb fl callee expr args <|>
                           compileCon False fl callee expr args <|>
                           compileTableCall fl callee expr args <|>
                           (guard (isJust (lookupVarEnv fl callee)) *> go emptyVarEnv uc (expandTypeHelper fl expr))

              compileVarOrCb fl callee expr args = do
                v_ty <- MaybeT (pure (lookup callee val_env))
                if null args then pure (False, [], const v_ty) else do
                  arg_res <- traverse (\case
                    Core.Type t -> pure (False, [], const (specialize t))
                    a | not (Core.isTyCoArg a) -> go fl False (peelEtaCall a)
                    _ -> MaybeT (pure Nothing)) args
                  let (s_flags, t_lists, fns) = unzip3 arg_res
                      res fam = mkAppTys v_ty [f fam | f <- fns]
                  res_kind <- MaybeT (pure (appliedKind (typeKind v_ty) [f header | f <- fns]))
                  guard (res_kind `eqType` specialize (exprType expr))
                  pure (or s_flags, concat t_lists, res)

              compileCon ground fl callee expr args = do
                (con, supplied, val_args, tele_cos) <- MaybeT (pure (indexedConstructor specialize callee args))
                guard (tableConstructor con && all (conProofCoercion proofs) [co | Core.Coercion co <- args])
                when ground $ do
                  guard (lazyConstructor con)
                  rdr <- lift getGlobalRdrEnv
                  guard (ordinaryImport rdr (DC.dataConName con))
                compiled_tele <- MaybeT (pure (traverse compileTeleProof tele_cos))
                let tele = DC.dataConTeleBndrs con
                    n_mid = length val_args + length tele
                    interleaveTele xs = DC.interleaveAt
                      [(DC.ctb_after b, CoercionTy c) | (b, c) <- zip tele compiled_tele] xs
                -- See Note [Expected fields of a constructor in final Core].
                let exp_fields = case mb_exp_rhs of
                      Just (TyConApp exp_tc exp_as)
                        | exp_tc == DC.promoteDataCon con, length exp_as >= n_mid
                        , Just (exp_vals, _) <- splitConTele tele (length val_args)
                                                  (drop (length exp_as - n_mid) exp_as) ->
                            map Just exp_vals
                      _ -> map (const Nothing) val_args
                    child exp_field
                      | ground = compileGroundOperand fl
                      | isJust exp_field =
                          compileExpr allow_self row_pats param_lhs_env fl val_env co_env specialize proofs exp_field True
                      | otherwise = go fl True
                children <- zipWithM child exp_fields val_args
                let (s_flags, t_lists, fns) = unzip3 children
                _ <- MaybeT (pure (checkedPromoted con (specialize (exprType expr)) supplied (interleaveTele [f header | f <- fns])))
                pure (or s_flags, concat t_lists, \fam -> DC.mkPromotedDataConApp con (supplied ++ interleaveTele [f fam | f <- fns]))

              compileGroundOperand fl operand = do
                let expr = stripNoise operand
                let (head_expr, args) = Core.collectArgs expr
                Core.Var callee <- pure head_expr
                compileCon True fl callee expr args

              compileTableCall fl callee expr args = do
                guard (callee /= owner)
                callee_tc <- MaybeT $ pure $
                  if checked_call then checkedTableCall callee args else resolveTable callee
                let operand val_a
                      | checked_call = go fl False val_a <|>
                          (guard (isEmptyVarSet (exprFreeVars val_a)) *> compileGroundOperand fl val_a)
                      | otherwise = go fl False (peelEtaCall val_a)
                    mb_exp_args = case mb_exp_rhs of
                      Just (TyConApp exp_tc exp_as) | exp_tc == callee_tc -> Just exp_as
                      _ -> Nothing
                    step _ _ [] (_ : _) = MaybeT (pure Nothing)
                    step _ acc _ [] = pure (reverse acc)
                    step idx acc (Bndr _ (NamedTCB flag) : rbs) (Core.Type t : ras)
                      | isInvisiblePiFlag flag = step (idx + 1) ((False, [], const (specialize t)) : acc) rbs ras
                    step idx acc (Bndr _ AnonTCB : rbs) (val_a : ras) | not (Core.isTyCoArg val_a) = do
                      ca <- operand val_a <|> (guard (not checked_call) *> compileInlinedCb idx mb_exp_args fl val_a)
                      step (idx + 1) (ca : acc) rbs ras
                    -- See Note [Visible foreach owners of indexed tables].
                    step idx acc (Bndr _ (NamedTCB Required) : rbs) (val_a : ras) | not (Core.isTyCoArg val_a) = do
                      ca <- operand val_a
                      step (idx + 1) (ca : acc) rbs ras
                    step _ _ _ _ = MaybeT (pure Nothing)
                compiled_args <- step 0 [] (tyConBinders callee_tc) args
                let (s_flags, t_lists, fns) = unzip3 compiled_args
                    res fam = mkTyConApp callee_tc [f fam | f <- fns]
                result_kind <- if checked_call
                  then MaybeT (pure (appliedKind (tyConKind callee_tc) [f header | f <- fns]))
                  else pure (typeKind (res header))
                guard (result_kind `eqType` specialize (exprType expr))
                pure (or s_flags, callee : concat t_lists, res)

              compileInlinedCb idx (Just exp_args) fl val_a
                | TyConApp map_tc map_prefix : _ <- drop idx exp_args
                , isJust (closedFamilyTyConCoAxiom_maybe map_tc) = do
                    let (cb_raw_bs, cb_body) = collectMixedBinders (betaReduceTypeApps val_a)
                    cb_mixed <- MaybeT $ pure $ traverse (\b ->
                      if isTyVar b then Just (Left (Specified, b))
                      else if isValueVar b then Just (Right b) else Nothing) cb_raw_bs
                    let cb_vals = [v | Right v <- cb_mixed]
                    guard (not (null cb_vals))
                    cb_rows <- descendTree False [] [(v, IndexedVariable v) | v <- cb_vals] proofs emptyAliasEnv cb_body
                    guard (not (null cb_rows))
                    for_ cb_rows $ \case
                      (cb_row_pats, cb_all_proofs, Left cb_leaf) -> do
                        let cb_eqs = unifiedProofs cb_all_proofs
                        cb_sub <- MaybeT (pure (tcUnifyTys alwaysBindTv (map coercionLKind cb_eqs) (map coercionRKind cb_eqs)))
                        let cb_spec = substTyUnchecked cb_sub
                        (cb_suffix, cb_inner_env, cb_co_env) <- buildRowLhs [] cb_spec cb_mixed cb_row_pats
                        let merged_env = cb_inner_env ++ [(u, cb_spec t) | (u, t) <- val_env]
                        (_, _, c_fn) <- compileExpr False cb_row_pats [] fl merged_env (cb_co_env ++ co_env) cb_spec (cb_all_proofs ++ map fst cb_co_env) Nothing False cb_leaf
                        same <- lift (sameAfterTables (mkTyConApp map_tc (map cb_spec map_prefix ++ cb_suffix)) (c_fn header))
                        unless same $ do
                          lift (for_ mb_mismatch (\r -> writeTcRef r True))
                          MaybeT (pure Nothing)
                      _ -> MaybeT (pure Nothing)
                    pure (False, [], const (mkTyConApp map_tc map_prefix))
              compileInlinedCb _ _ _ _ = MaybeT (pure Nothing)

              -- Verify a post-Simplifier case expression that arose from
              -- inlining a certified helper (such as maybeFinFS) around a call.
              -- Each constructor alternative must match the expected helper
              -- family reduced on that constructor.
              compileInlinedHelperCase fl expr scrut_e bndr res_ty alts exp_tc exp_as = do
                guard (varType bndr `eqType` exprType scrut_e && res_ty `eqType` exprType expr)
                (tc, scrut_args) <- MaybeT (pure (splitTyConApp_maybe (varType bndr)))
                guard (isRuntimeAlgTyCon tc)
                (s_self, s_tabs, s_fn) <- go fl False scrut_e
                let self_tc = fromMaybe header $
                      find (\t -> tyConName t == idName owner) (nonDetEltsUniqSet (tyConsOfTypes exp_as))
                    scrut_ty = s_fn self_tc
                arg_idx <- MaybeT (pure (findIndex (`eqType` scrut_ty) exp_as))
                let cons = tyConDataCons tc
                    mb_def = listToMaybe [def_e | Core.Alt Core.DEFAULT [] def_e <- alts]
                    proof_res = case unifiedProofs proofs of
                      []        -> Right Nothing
                      proof_cos -> case tcUnifyTys alwaysBindTv (map coercionLKind proof_cos) (map coercionRKind proof_cos) of
                        Nothing  -> Left ()
                        Just sub -> Right (Just (map (substTyUnchecked sub) scrut_args))
                parsed <- fmap catMaybes $ MaybeT $ pure $ traverse (\case
                  Core.Alt (Core.DataAlt dc) bs rhs_e | dc `elem` cons -> Just (Just (dc, (bs, rhs_e)))
                  Core.Alt Core.DEFAULT [] _ -> Just Nothing
                  _ -> Nothing) alts
                guard (length parsed == length (nubBy (\a b -> fst a == fst b) parsed))
                let leaf_vars = concatMap (indexedFields . snd) row_pats
                    checkRefuted dc
                      | DC.dataConCannotMatch scrut_args dc = pure True
                      | Left () <- proof_res                = pure True
                      | Right (Just resolved) <- proof_res
                      , DC.dataConCannotMatch resolved dc   = pure True
                      | otherwise                           = lift (isRefutedBranch bndr (varType bndr) dc leaf_vars proofs)
                alt_tabs <- fmap concat $ traverse (\dc -> do
                  mb_branch <- case lookup dc parsed of
                    Just (bs, rhs_e) ->
                      if isPatErrorExpr bindings rhs_e
                        then do
                          refuted <- checkRefuted dc
                          Nothing <$ guard refuted
                        else pure (Just (bs, rhs_e))
                    Nothing -> do
                      refuted <- checkRefuted dc
                      if refuted then pure Nothing else case mb_def of
                        Just def_raw | not (isPatErrorExpr bindings def_raw) -> do
                          bs <- freshAltBinders (varType bndr) dc
                          pure (Just (bs, def_raw))
                        _ -> MaybeT (pure Nothing)
                  case mb_branch of
                    Nothing -> pure []
                    Just (bs, alt_rhs) -> do
                      (alt_pat, alt_eqs) <- MaybeT (pure (indexedAlt bndr dc bs))
                      alt_spec <- if null alt_eqs
                        then pure specialize
                        else do
                          let step_cos = map CoVarCo alt_eqs
                              -- See Note [Inlined helper case on a computed index].
                              computed = nubBy eqType
                                [ idx | co <- step_cos, let idx = specialize (coercionLKind co)
                                , Just (idx_tc, _) <- [splitTyConApp_maybe idx], isTypeFamilyTyCon idx_tc ]
                          idx_vars <- lift (traverse (freshVar "idx" . typeKind) computed)
                          let pairs = zip computed idx_vars
                              abstract ty
                                | null pairs = ty
                                | otherwise  = fromMaybe ty (abstractNativeIndices pairs ty)
                          step_sub <- MaybeT (pure (tcUnifyTys alwaysBindTv
                            (map (specialize . coercionRKind) step_cos)
                            (map (abstract . specialize . coercionLKind) step_cos)))
                          pure (substTyUnchecked step_sub . abstract . specialize)
                      (alt_pat_ty, alt_val_env, alt_co_env) <- indexedPatternTypes alt_spec alt_pat
                      let merged_env = (bndr, alt_pat_ty) : alt_val_env ++ [(u, alt_spec t) | (u, t) <- val_env]
                          -- See Note [Retained constructor fields in indexed tables].
                          alt_body_spec = retainedFieldSpec [alt_pat] alt_val_env alt_spec
                      (a_self, a_tabs, a_fn) <-
                        compileExpr False row_pats param_lhs_env fl merged_env (alt_co_env ++ co_env) alt_body_spec (proofs ++ alt_eqs ++ map fst alt_co_env) Nothing False
                                    (unwrapLocalCallbackLets alt_rhs)
                      guard (not a_self)
                      let exp_as_at_con = [if i == arg_idx then alt_pat_ty else alt_body_spec a | (i, a) <- zip [0 ..] exp_as]
                      same <- lift (sameAfterTables (mkTyConApp exp_tc exp_as_at_con) (a_fn header))
                      unless same $ do
                        lift (for_ mb_mismatch (\r -> writeTcRef r True))
                        MaybeT (pure Nothing)
                      pure a_tabs) cons
                let res fam = mkTyConApp exp_tc [if i == arg_idx then s_fn fam else a | (i, a) <- zip [0 ..] exp_as]
                guard (typeKind (res header) `eqType` specialize (exprType expr))
                pure (s_self, s_tabs ++ alt_tabs, res)

              compileSelf fl uc callee expr args = case mb_pack of
                Just (package, outer_pat) | input_v : _ <- val_params -> do
                  guard (uc && is_prenex)
                  IndexedConstructor _ _ _ _ _ original_fields <- pure outer_pat
                  [(_, IndexedConstructor _ _ _ _ _ cur_pat_fields)] <- pure row_pats
                  let (prefix, suffix) = splitAt (length prenex_tvs) args
                  tys <- MaybeT (pure (traverse (fmap specialize . indexedTypeArg) prefix))
                  guard (length tys == length prenex_tvs)
                  let kind = substTyWith prenex_tvs tys (varType input_v)
                      n_exs = length (DC.dataConExTyCoVars package)
                  (mb_supplied, actual_fields, worker_tys) <- if callee == owner
                    then do
                      [operand] <- pure suffix
                      guard (specialize (exprType operand) `eqType` kind)
                      (Core.Var builder, operands) <- pure (Core.collectArgs operand)
                      (con, supplied, values, []) <- MaybeT (pure (indexedConstructor specialize builder operands))
                      guard (con == package)
                      pure (Just supplied, values, [])
                    else do
                      let (locals, values) = splitAt n_exs suffix
                      erased <- MaybeT (pure (traverse (fmap specialize . indexedTypeArg) locals))
                      guard (length erased == n_exs)
                      pure (Nothing, values, erased)
                  actual_vs <- MaybeT (pure (traverse (\case { Core.Var v -> Just v; _ -> Nothing }) actual_fields))
                  guard (length original_fields == length cur_pat_fields && oneSmaller cur_pat_fields actual_vs)
                  values <- MaybeT (pure (traverse (`lookup` val_env) actual_vs))
                  source <- case mb_supplied of
                    Just written -> pure written
                    Nothing -> do
                      (_, univ_args) <- MaybeT (pure (splitTyConApp_maybe kind))
                      let univs = DC.dataConUnivTyVars package
                      guard (length univ_args == length univs)
                      MaybeT (pure (traverse (`lookup` zip (univs ++ DC.dataConExTyCoVars package) (univ_args ++ worker_tys))
                                             (DC.dataConUserTyVars package)))
                  packed <- MaybeT (pure (checkedPromoted package kind source values))
                  pure (True, [], \fam -> mkTyConApp fam (tys ++ [packed]))
                _ -> do
                  guard is_prenex
                  let (prefix, suffix) = splitAt (length prenex_tvs) args
                  tys <- MaybeT (pure (traverse (fmap specialize . indexedTypeArg) prefix))
                  guard (length tys == length prenex_tvs && length suffix == length val_params)
                  let checkSubterm pat arg_e
                        | Just (Core.Var actual_v) <- unwrapCast arg_e =
                            case pat of
                              IndexedVariable u -> (False,) <$> (guard (actual_v == u) *> lookup actual_v val_env)
                              IndexedConstructor{} -> (True,) <$> (guard (actual_v `elem` indexedFields pat) *> lookup actual_v val_env)
                        | IndexedConstructor _ pat_con pat_src _ _ pat_fs <- pat =
                            (do unwrapped <- unwrapCast arg_e
                                let (raw_b, ops) = Core.collectArgs unwrapped
                                Core.Var builder <- unwrapCast raw_b
                                (con, supplied, sub_es, tele_cos) <- indexedConstructor specialize builder ops
                                guard (con == pat_con && lazyConstructor con &&
                                       eqTypes supplied (map specialize pat_src) &&
                                       length sub_es == length pat_fs &&
                                       all (conProofCoercion proofs) [co | Core.Coercion co <- ops])
                                compiled_tele <- traverse compileTeleProof tele_cos
                                sub_res <- zipWithM checkSubterm pat_fs sub_es
                                let (sub_dec, sub_tys) = unzip sub_res
                                    tele_args = DC.interleaveAt
                                      [(DC.ctb_after b, CoercionTy c) | (b, c) <- zip (DC.dataConTeleBndrs con) compiled_tele]
                                      sub_tys
                                packed <- checkedPromoted con (specialize (exprType unwrapped)) supplied tele_args
                                pure (or sub_dec, packed))
                            -- Descend into a proper child sub-pattern (for example,
                            -- FS i under FS (FS i)). Because sub is strictly smaller
                            -- than pat and checkSubterm never increases size, the
                            -- argument strictly decreases.
                            <|> listToMaybe [ (True, ty) | sub <- pat_fs, Just (_, ty) <- [checkSubterm sub arg_e] ]
                        | otherwise = Nothing
                      checkParam (param_v, arg_e)
                        | Just (Core.Var actual_v) <- unwrapCast arg_e
                        , actual_v == param_v
                        , Just param_ty <- lookup param_v param_lhs_env
                        = pure (False, [], const param_ty)
                        | Just pat <- lookup param_v row_pats
                        , Just (decreased, arg_ty) <- checkSubterm pat arg_e
                        = pure (decreased, [], const arg_ty)
                        -- See item 7 of Note [Indexed GADT decision-tree and continuation compilation].
                        | Just IndexedVariable{} <- lookup param_v row_pats = do
                            (arg_self, arg_tables, arg_fn) <- go fl False arg_e
                            guard (not arg_self)
                            pure (False, arg_tables, arg_fn)
                        -- An asserted owner can pass any argument without a
                        -- self-call. See Note [The TERMINATING pragma in the
                        -- closure certifier].
                        | asserted = do
                            (arg_self, arg_tables, arg_fn) <- go fl False arg_e
                            guard (not arg_self)
                            pure (False, arg_tables, arg_fn)
                        | otherwise = MaybeT (pure Nothing)
                  checked_params <- traverse checkParam (zip val_params suffix)
                  let (decreased_flags, table_lists, arg_fns) = unzip3 checked_params
                      recursive_args = map ($ header) arg_fns
                  guard ((asserted || or decreased_flags) &&
                         eqTypes (map typeKind recursive_args) (map (substTyWith prenex_tvs tys . varType) val_params))
                  -- See Note [Visible foreach owners of indexed tables].
                  expected <- if null foreach_params
                    then pure (substTyWith prenex_tvs tys inst_out_ty)
                    else MaybeT (pure (appliedKind (tyConKind header) (tys ++ recursive_args)))
                  guard (specialize (exprType expr) `eqType` expected)
                  pure (True, concat table_lists, \fam -> mkTyConApp fam (tys ++ map ($ fam) arg_fns))

          -- See Note [Visible foreach owners of indexed tables].
          compileRow mb_cnames row@(_, (row_pats, proofs, leaf_or_rc))
            | Just direct <- checked_forward =
                compileRowWith True mb_cnames row <|> (guard (not direct) *> ordinary)
            | otherwise = ordinary
            where
              ordinary = guard (not retained_only) *> compileRowWith False mb_cnames row
              checked_forward = do
                guard (is_prenex && null proofs && not (null foreach_params) &&
                       all (\case { (_, IndexedVariable _) -> True; _ -> False }) row_pats &&
                       ((retained_only && length foreach_params == 1) ||
                        any (intersectsVarSet (mkVarSet foreach_params) . tyCoVarsOfType . varType) val_params))
                Left leaf <- pure leaf_or_rc
                let (head_expr, args) = Core.collectArgs (stripNoise leaf)
                Core.Var callee <- pure head_expr
                _ <- checkedTableCall callee args
                pure (all (\case { Core.Var{} -> True; Core.Type{} -> True; _ -> False }) args)

          compileRowWith checked_forward mb_cnames (mb_hint_br, (row_pats, proofs, leaf_or_rc)) = do
            let equalities = unifiedProofs proofs
            subst <- MaybeT (pure (tcUnifyTys alwaysBindTv (map coercionLKind equalities) (map coercionRKind equalities)))
            let base_spec = substTyUnchecked subst
                row_foreach = if checked_forward then foreach_params else []
            (lhs_tys, val_env0, co_env) <- buildRowLhs row_foreach base_spec bndrs row_pats
            let param_lhs_env = [(p, t) | (Right p, t) <- zip bndrs lhs_tys]
                -- See Note [Visible foreach owners of indexed tables].
                foreach_env = [(p, t) | (p, t) <- param_lhs_env, p `elem` foreach_params] ++ foreach_fields
                foreach_fields =
                  [ (v, t)
                  | not (null foreach_params)
                  , proof <- proofs
                  , let co = CoVarCo proof
                  , coercionRole co == Nominal
                  , TermVarTy p <- [coercionLKind co], p `elem` foreach_params
                  , Just (IndexedConstructor _ dc _ _ _ fields) <- [lookup p row_pats]
                  , let mentioned = tyCoVarsOfType (coercionRKind co)
                  , (Nothing, IndexedVariable v) <- zip (DC.dataConRepArgBinders dc ++ repeat Nothing) fields
                  , v `elemVarSet` mentioned
                  , Just t <- [lookup v val_env0] ]
                instForeach | null foreach_env = id
                            | otherwise        = DC.instRetainedFieldType foreach_env
                -- See Note [Retained constructor fields in indexed tables].
                row_retained spec = instForeach . retainedFieldSpec (map snd row_pats) val_env0 spec
                specialize = row_retained base_spec
                res_kind = specialize inst_out_ty
                val_env       = val_env0 ++ [(p, t) | (p, t) <- param_lhs_env, isNothing (lookup p val_env0)]
                row_proofs    = proofs ++ map fst co_env
                match_exp exp_br = do
                  m_sub <- tcMatchTys (coAxBranchLHS exp_br) lhs_tys
                  pure (substTyUnchecked m_sub (coAxBranchRHS exp_br))
                mb_exp_rhs = case mb_expected of
                  Just (_, exp_brs) -> (mb_hint_br >>= match_exp) <|> asum (map match_exp exp_brs)
                  Nothing -> Nothing
                compileLeaf leaf_expr = do
                  (b_self, b_tabs, b_fn) <- compileExpr True row_pats param_lhs_env bindings val_env co_env specialize row_proofs mb_exp_rhs False leaf_expr
                  pure (b_fn, Nothing, b_self, b_tabs)
                tryNamedHelper leaf_expr rc = do
                  -- See Note [Inlined helper as a result case].
                  -- The check reads the row of the helper.
                  lift $ recordReadBodies [ tyConName tc | Just tc <- [mb_exp_rhs >>= tyConAppTyCon_maybe]
                                                         , isJust (closedFamilyTyConCoAxiom_maybe tc) ]
                  guard (maybe False (strictUnaryHelperCase owner rc) mb_exp_rhs)
                  case mb_mismatch of
                    Nothing -> compileLeaf leaf_expr
                    Just ref -> do
                      previous <- lift (readTcRef ref)
                      compileLeaf leaf_expr <|> do
                        lift (writeTcRef ref previous)
                        MaybeT (pure Nothing)
            (rhs_fn, mb_helper, used_self, used_callees) <- case leaf_or_rc of
              Right (leaf_expr, rc@(IndexedResultCase steps c_body)) -> tryNamedHelper leaf_expr rc <|> do
                (c_name, c_ax) <- MaybeT (pure mb_cnames)
                let all_rc_proofs = proofs ++ concat [eqs | (_, _, _, eqs) <- steps]
                    rc_eqs = unifiedProofs all_rc_proofs
                -- Try the substitution of all proofs first. Then bind the
                -- variables of the matched alternatives to the row's types.
                -- See Note [Orienting a result-case substitution].
                let step_eqs = map CoVarCo (concat [eqs | (_, _, _, eqs) <- steps])
                    whole_spec = row_retained . substTyUnchecked <$>
                      tcUnifyTys alwaysBindTv (map coercionLKind rc_eqs) (map coercionRKind rc_eqs)
                    step_spec = (\sub -> substTyUnchecked sub . specialize) <$>
                      tcUnifyTys alwaysBindTv (map (specialize . coercionRKind) step_eqs)
                                              (map (specialize . coercionLKind) step_eqs)
                    build_rc rc_spec = do
                      let rc_res_kind = rc_spec inst_out_ty
                      step_compiled <- traverse (\(call_e, bndr, c_pat, _) -> do
                        (s_self, s_tabs, s_fn) <- compileExpr True row_pats param_lhs_env bindings val_env co_env specialize row_proofs Nothing False (unwrapLocalCallbackLets call_e)
                        let case_kind = rc_spec (varType bndr)
                        (c_packed, c_fields, c_cos) <- indexedPatternTypes rc_spec c_pat
                        guard (typeKind (s_fn header) `eqType` case_kind && typeKind c_packed `eqType` case_kind)
                        op_tv <- lift (freshVar "case" case_kind)
                        pure (s_self, s_tabs, s_fn, op_tv, c_packed, c_fields, c_cos)) steps
                      let (s_selfs, s_tab_lists, s_fns, op_tvs, c_packeds, c_field_lists, c_co_lists) = unzip7 step_compiled
                          case_kinds = map varType op_tvs
                          locals = tyCoVarsOfTypesWellScoped (case_kinds ++ [rc_res_kind])
                          local_tys = mkTyVarTys locals
                          merged_fields = concat c_field_lists ++ [(u, rc_spec t) | (u, t) <- val_env]
                          rc_co_env = concat c_co_lists ++ co_env
                          -- See Note [Retained constructor fields in indexed tables].
                          body_spec = retainedFieldSpec [c_pat | (_, _, c_pat, _) <- steps] (concat c_field_lists) rc_spec
                      guard (or s_selfs && all isTyVar locals)
                      -- The body of an asserted owner can call the owner again.
                      -- See Note [The TERMINATING pragma in the closure certifier].
                      (b_self, b_tabs, b_fn) <- compileExpr asserted [] [] bindings merged_fields rc_co_env body_spec (all_rc_proofs ++ map fst rc_co_env) Nothing False (unwrapLocalCallbackLets c_body)
                      guard (asserted || not b_self)
                      -- The body can use variables of the row. Pass them to
                      -- the continuation as more arguments.
                      -- See Note [Row variables in a result-case continuation].
                      let base_lhs = local_tys ++ c_packeds
                          base_set = mkVarSet (tyCoVarsOfTypesWellScoped base_lhs)
                          captured = filter (\v -> isTyVar v && not (v `elemVarSet` base_set))
                                            (tyCoVarsOfTypesWellScoped [b_fn header])
                          c_lhs = base_lhs ++ mkTyVarTys captured
                          c_vars = tyCoVarsOfTypesWellScoped c_lhs
                          (c_tvs, c_cvs) = partition isTyVar c_vars
                          c_binders = mkNamedTyConBinders Specified locals ++ map mkAnonTyConBinder (op_tvs ++ captured)
                          continuation fam =
                            let c_br = mkBranchWithCvs c_tvs c_cvs c_lhs (b_fn fam)
                            in (mkFamily c_name c_ax c_binders rc_res_kind [c_br], c_br)
                          (_, header_br) = continuation header
                      guard (all (\v -> isTyVar v || isCoVar v) c_vars &&
                             typeKind (coAxBranchRHS header_br) `eqType` rc_res_kind &&
                             validBranch header_br && rc_res_kind `eqType` res_kind)
                      pure (\fam -> mkTyConApp (fst (continuation fam))
                                       (local_tys ++ [fn fam | fn <- s_fns] ++ mkTyVarTys captured),
                            Just continuation, True, concat s_tab_lists ++ b_tabs)
                asum [build_rc spec | Just spec <- [whole_spec, step_spec]]
                where
                  unzip7 xs = ( [a | (a, _, _, _, _, _, _) <- xs]
                              , [b | (_, b, _, _, _, _, _) <- xs]
                              , [c | (_, _, c, _, _, _, _) <- xs]
                              , [d | (_, _, _, d, _, _, _) <- xs]
                              , [e | (_, _, _, _, e, _, _) <- xs]
                              , [f | (_, _, _, _, _, f, _) <- xs]
                              , [g | (_, _, _, _, _, _, g) <- xs] )
              Left leaf_expr
                | checked_forward -> do
                    lhs_kind <- MaybeT (pure (appliedKind (tyConKind header) lhs_tys))
                    guard (lhs_kind `eqType` res_kind)
                    (_, callees, rhs_fn) <-
                      compileExprWith True False row_pats param_lhs_env emptyVarEnv val_env co_env specialize [] Nothing True leaf_expr
                    pure (rhs_fn, Nothing, False, callees)
                | otherwise -> compileLeaf leaf_expr
            let vars = tyCoVarsOfTypesWellScoped lhs_tys
                (tvs, cvs) = partition isTyVar vars
                eq = IndexedEquation tvs cvs lhs_tys rhs_fn
            guard (all (\v -> isTyVar v || isCoVar v) vars &&
                   typeKind (rhs_fn header) `eqType` res_kind && validBranch (applyRow eq header))
            pure ((eq, mb_helper), used_self, used_callees)

      raw_rows <- if retained_only
                  then pure [(pats0, [], Left tree0)]
                  else descendTree True [] pats0 [] emptyAliasEnv tree0
      unless (allow_ordinary || hasIndexedShape pis sig_out_ty) $ do
        remaining <- lift (readTcRef strict_budget)
        let family_pat (_, IndexedConstructor _ dc _ _ _ _) = isDataFamInstTyCon (DC.dataConTyCon dc)
            family_pat _ = False
        guard (remaining < max_strict_splits ||
               any (\(pats, _, _) -> any family_pat pats) raw_rows)
      guard (not (null raw_rows) && (isNothing mb_pack || length raw_rows > 1))
      case_names <- case [() | (_, _, Right _) <- raw_rows] of
        [] -> pure Nothing
        [_] | isNothing mb_pack -> maybe (Just <$> lift (allocateCaseNames owner)) (pure . Just) mb_case_names
        _ -> MaybeT (pure Nothing)
      let row_hints = case mb_expected of
            Just (_, exp_brs) -> map Just exp_brs ++ repeat Nothing
            Nothing           -> repeat Nothing
      compiled <- traverse (compileRow case_names) (zip row_hints raw_rows)
      let (eq_pairs, self_flags, callee_lists) = unzip3 compiled
          all_callees = nubBy (\a b -> idName a == idName b) (concat callee_lists)
      guard (certifiedShape (or self_flags) val_params inst_out_ty)
      pure (CompiledIndexed hdr_binders hdr_res eq_pairs case_names mb_worker all_callees)

    allocateCaseNames fn = do
      nm <- newImplicitBinder (idName fn) (mkTcOcc . ("$case:" ++) . occNameString)
      (nm,) <$> newImplicitBinder nm mkInstTyCoOcc

    stripNoise (Core.Let (Core.NonRec b _) e) | isDeadLocalLet b e = stripNoise e
    stripNoise (Core.Cast e co) | isSafeMultOrReflCo co = stripNoise e
    stripNoise e = e

    pointFreeCon e = do
      inner <- weakeningBody e
      let (raw_hd, args) = Core.collectArgs inner
      Core.Var make <- weakeningBody raw_hd
      dc <- isDataConWorkId_maybe make <|> isDataConWrapId_maybe make
      inner <$ guard (lazyConstructor dc && all Core.isTyCoArg args)

    peelMixedBinders [] sig_out sub expr = pure ([], substTy sub sig_out, stripNoise expr)
    -- See Note [Visible foreach owners of indexed tables].
    peelMixedBinders (Left (Required, sig_tv) : rest) sig_out sub expr = do
      Core.Lam b body <- pure (stripNoise expr)
      guard (isValueVar b && varType b `eqType` substTy sub (varType sig_tv))
      (more, out, final_b) <- peelMixedBinders rest sig_out (extendTvSubst sub sig_tv (TermVarTy b)) body
      pure (Right b : more, out, final_b)
    peelMixedBinders (Left (flag, sig_tv) : rest) sig_out sub expr = do
      let exp_k = substTy sub (varType sig_tv)
          e' = stripNoise expr
      case e' of
        Core.Lam b body | isTyVar b, varType b `eqType` exp_k -> do
          (more, out, final_b) <- peelMixedBinders rest sig_out (extendTvSubst sub sig_tv (mkTyVarTy b)) body
          pure (Left (flag, b) : more, out, final_b)
        _ | Just con_fn <- pointFreeCon e' -> do
          b <- lift (freshVar "tv" exp_k)
          (more, out, final_b) <- peelMixedBinders rest sig_out (extendTvSubst sub sig_tv (mkTyVarTy b))
                                    (Core.App con_fn (Core.Type (mkTyVarTy b)))
          pure (Left (flag, b) : more, out, final_b)
        _ -> MaybeT (pure Nothing)
    peelMixedBinders (Right sig_dom : rest) sig_out sub expr = do
      let inst_dom = substTy sub sig_dom
          e' = stripNoise expr
      case e' of
        Core.Lam v body | isValueVar v, varType v `eqType` inst_dom -> do
          (more, out, final_b) <- peelMixedBinders rest sig_out sub body
          pure (Right v : more, out, final_b)
        _ | null rest, Just con_fn <- pointFreeCon e' -> do
          v <- lift (freshLocalId "eta" inst_dom)
          (more, out, final_b) <- peelMixedBinders [] sig_out sub (Core.App con_fn (Core.Var v))
          pure (Right v : more, out, final_b)
        _ -> MaybeT (pure Nothing)

    unwrapPackWorker True prenex_tvs [input] body
      | Just (in_tc, _) <- splitTyConApp_maybe (varType input)
      , [pack] <- tyConDataCons in_tc
      , (_, exs@(_ : _), [], [], _, _) <- DC.dataConFullSig pack
      , Just [(pack', alt_bs, nested)] <- caseOn input body, pack' == pack
      -- A direct constructor belongs to the ordinary decision tree.
      -- Its result kind can mention type parameters absent from the input.
      , isNothing (constructorCall nested) = do
          (outer_pat, []) <- MaybeT (pure (indexedAlt input pack alt_bs))
          let (existentials, fields) = splitAt (length exs) alt_bs
              tys = prenex_tvs ++ existentials
          (mb_w, tree) <- case nested of
            Core.Case{} -> pure (Nothing, nested)
            _ -> do
              let (raw_fn, args) = Core.collectArgs nested
              Core.Var worker <- pure raw_fn
              guard (worker /= owner && (not (isExternalName (idName worker)) ||
                                         nameModule_maybe (idName worker) == nameModule_maybe (idName owner)))
              let (passed_tys, passed_fs) = splitAt (length tys) args
              supplied <- MaybeT (pure (traverse indexedTypeArg passed_tys))
              guard (eqTypes supplied (mkTyVarTys tys) && length passed_fs == length fields &&
                     and (zipWith (\a e -> case a of { Core.Var u -> u == e; _ -> False }) passed_fs fields))
              decl <- MaybeT (pure (lookupVarEnv bindings worker))
              (w_tys, w_fs, w_tree) <- MaybeT (pure (function decl))
              let wbndrs = w_tys ++ w_fs
                  free = foldl' unionVarSet (exprFreeVars w_tree) (map exprFreeVars args)
                  expanded = substExpr (mkOpenSubst (mkInScopeSet free) (zip wbndrs args)) w_tree
              guard (length w_tys == length tys && length w_fs == length fields &&
                     exprType decl `eqType` varType worker && exprType expanded `eqType` exprType nested)
              pure (Just worker, expanded)
          pure (Just (pack, outer_pat), mb_w, [(input, outer_pat)], tree)
    unwrapPackWorker True prenex_tvs val_params body
      | Just (worker, expanded) <- unwrapStrictGadtWorker prenex_tvs val_params body
      = pure (Nothing, Just worker, [(v, IndexedVariable v) | v <- val_params], expanded)
    unwrapPackWorker _ _ val_params body = pure (Nothing, Nothing, [(v, IndexedVariable v) | v <- val_params], body)

    unwrapStrictGadtWorker prenex_tvs val_params body = do
      let peelCases acc (Core.Case (Core.Var v) bndr res_ty [Core.Alt (Core.DataAlt dc) bs inner])
            | v `elem` val_params, not (any (\(u, _, _, _, _) -> u == v) acc)
            , lazyConstructor dc
            = peelCases (acc ++ [(v, bndr, res_ty, dc, bs)]) inner
          peelCases acc inner = (acc, inner)
          (unpacked, call_e) = peelCases [] body
      guard (not (null unpacked))
      (Core.Var worker, call_args) <- pure (Core.collectArgs call_e)
      guard (worker /= owner && (not (isExternalName (idName worker)) ||
                                 nameModule_maybe (idName worker) == nameModule_maybe (idName owner)))
      w_decl <- lookupVarEnv bindings worker
      let collectAllLams acc (Core.Lam b e) = collectAllLams (b : acc) e
          collectAllLams acc (Core.Let (Core.NonRec b _) e) | isDeadLocalLet b e = collectAllLams acc e
          collectAllLams acc e = (reverse acc, e)
          (w_bndrs, w_body) = collectAllLams [] w_decl
      guard (length w_bndrs == length call_args && exprType w_decl `eqType` varType worker)
      let argVar (Core.Type (TyVarTy tv)) = Just tv
          argVar (Core.Coercion (CoVarCo cv)) = Just cv
          argVar (Core.Var v) = Just v
          argVar _ = Nothing
      call_vars <- traverse argVar call_args
      let pos_map = zip call_vars [0 :: Int ..]
          rebuildParam p = case find (\(u, _, _, _, _) -> u == p) unpacked of
            Nothing -> do
              idx <- lookup p pos_map
              pure (\rargs -> rargs !! idx)
            Just (_, bndr, _, dc, bs) -> do
              (tc, tc_args) <- splitTyConApp_maybe (varType bndr)
              guard (tc == DC.dataConTyCon dc)
              bs_idxs <- traverse (`lookup` pos_map) bs
              pure (\rargs ->
                let supplied_bs = [rargs !! i | i <- bs_idxs]
                in foldl' Core.App (Core.Var (DC.dataConWorkId dc)) (map Core.Type tc_args ++ supplied_bs))
      param_rebuilders <- traverse rebuildParam val_params
      tys_rebuilders <- traverse (\tv -> do
        idx <- lookup tv pos_map
        pure (\rargs -> rargs !! idx)) prenex_tvs
      let rewriteRec (Core.App f a)
            | (Core.Var fn, rargs) <- Core.collectArgs (Core.App f a)
            , fn == worker, length rargs == length w_bndrs =
                let rargs' = map rewriteRec rargs
                    ty_es  = [rb rargs' | rb <- tys_rebuilders]
                    val_es = [rb rargs' | rb <- param_rebuilders]
                in foldl' Core.App (Core.Var owner) (ty_es ++ val_es)
            | otherwise = Core.App (rewriteRec f) (rewriteRec a)
          rewriteRec (Core.Lam b e) = Core.Lam b (rewriteRec e)
          rewriteRec (Core.Let b e) = Core.Let (rewriteBind b) (rewriteRec e)
          rewriteRec (Core.Case s b t alts) =
            Core.Case (rewriteRec s) b t [Core.Alt c bs (rewriteRec r) | Core.Alt c bs r <- alts]
          rewriteRec (Core.Cast e co) = Core.Cast (rewriteRec e) co
          rewriteRec (Core.Tick tk e) = Core.Tick tk (rewriteRec e)
          rewriteRec e = e
          rewriteBind (Core.NonRec b r) = Core.NonRec b (rewriteRec r)
          rewriteBind (Core.Rec prs) = Core.Rec [(b, rewriteRec r) | (b, r) <- prs]
          w_body' = rewriteRec w_body
          free = foldl' unionVarSet (exprFreeVars w_body') (map exprFreeVars call_args)
          inlined = substExpr (mkOpenSubst (mkInScopeSet free) (zip w_bndrs call_args)) w_body'
          rebuilt = foldr (\(v, bndr, res_ty, dc, bs) inner ->
                      Core.Case (Core.Var v) bndr res_ty [Core.Alt (Core.DataAlt dc) bs inner]) inlined unpacked
      guard (exprType rebuilt `eqType` exprType body)
      pure (worker, rebuilt)

    replacePat v node (IndexedVariable u) | v == u = node
    replacePat v node (IndexedConstructor ty con src tps cps fs) = IndexedConstructor ty con src tps cps (map (replacePat v node) fs)
    replacePat _ _ pat = pat

    isRefutedBranch scrut scrut_ty dc leaf_vars proofs = do
      let (univs, exs, specs, _, fields, orig_res) = DC.dataConFullSig dc
      (ren, _) <- freshenTyVarBndrs (univs ++ exs)
      let inst = substTyUnchecked ren
          proof_cos = unifiedProofs proofs
          lhs_tys = map coercionLKind proof_cos ++ [inst (mkTyVarTy tv) | s <- specs, let (tv, _) = DC.eqSpecPair s] ++ [scrut_ty]
          rhs_tys = map coercionRKind proof_cos ++ [inst rhs_t | s <- specs, let (_, rhs_t) = DC.eqSpecPair s] ++ [inst orig_res]
      pure $ case tcUnifyTys alwaysBindTv lhs_tys rhs_tys of
        Nothing -> True
        Just subst ->
          let isUninhabited ty = case splitTyConApp_maybe (coreFullView ty) of
                Just (otc, oargs) -> isRuntimeAlgTyCon otc && all (DC.dataConCannotMatch oargs) (tyConDataCons otc)
                Nothing -> False
              field_tys
                | null (DC.dataConRepArgBinders dc) = [substTyUnchecked subst (inst (scaledThing f)) | f <- fields]
                | otherwise                         = []
              other_tys = [substTyUnchecked subst (varType v) | v <- leaf_vars, v /= scrut]
          in any isUninhabited (field_tys ++ other_tys)

    -- Build the constructor patterns first. A proof can bind a header
    -- variable to a retained field of a pattern, so the other parameters
    -- use the field types of the patterns.
    -- See Note [Retained constructor fields in indexed tables].
    buildRowLhs foreach_args specialize mixed_bndrs row_pats = do
      let packPattern v = do
            pat <- MaybeT (pure (lookup v row_pats))
            case pat of
              IndexedVariable{} -> pure Nothing
              IndexedConstructor{} -> Just . (v,) <$> indexedPatternTypes specialize pat
      packed <- catMaybes <$> traverse packPattern [v | Right v <- mixed_bndrs]
      let pat_fields = concat [p_fields | (_, (_, p_fields, _)) <- packed]
          pat_cos    = concat [p_cos    | (_, (_, _, p_cos))    <- packed]
          spec = retainedFieldSpec (map snd row_pats) pat_fields specialize
          go lhs_acc env_acc [] = pure (reverse lhs_acc, env_acc, pat_cos)
          go lhs_acc env_acc (Left (_, tv) : rest) = go (spec (mkTyVarTy tv) : lhs_acc) env_acc rest
          go lhs_acc env_acc (Right v : rest) = case lookup v packed of
            Just (packed_ty, p_fields, _) -> go (packed_ty : lhs_acc) (p_fields ++ env_acc) rest
            Nothing -> do
              IndexedVariable u <- MaybeT (pure (lookup v row_pats))
              let kind = spec (varType u)
                  kind' | null foreach_args = kind
                        | otherwise = DC.instRetainedFieldType
                                        [(p, t) | (p, t) <- env_acc, p `elem` foreach_args] kind
              fv <- lift (freshVar "arg" kind')
              go (mkTyVarTy fv : lhs_acc) ((u, mkTyVarTy fv) : env_acc) rest
      go [] [] mixed_bndrs

    oneSmaller pat_fs actual_vs =
      length pat_fs == length actual_vs && maybe False ((== 1) . length . filter id) (zipWithM cmpField pat_fs actual_vs)
    cmpField (IndexedVariable old) new = False <$ guard (old == new)
    cmpField tree@IndexedConstructor{} new = True <$ guard (new `elem` indexedFields tree)

    -- See item 6 of Note [Indexed GADT decision-tree and continuation compilation].
    certifiedShape has_self val_params out_ty
      | has_self = True
      | any (isIndexedCallbackTy . varType) val_params =
          maybe False (\(_, args) -> case args of { TyVarTy _ : _ -> True; _ -> False }) (splitTyConApp_maybe out_ty)
      | otherwise = True

    hasSingleVarConstructorRhs cod_tc eq header = isJust $ do
      (prom_tc, rhs_args@(_ : _)) <- splitTyConApp_maybe (coAxBranchRHS (applyRow eq header))
      dc <- isPromotedDataCon_maybe prom_tc
      guard (DC.dataConTyCon dc == cod_tc && DC.dataConSourceArity dc == 1 &&
             isJust (getTyVar_maybe (last rhs_args)))

    isScopeConAlias dom_ty cod_ty eq header = isJust $ do
      guard (isIndexedAlgDomain dom_ty && isIndexedAlgDomain cod_ty)
      (dom_tc, dom_args) <- splitTyConApp_maybe dom_ty
      (cod_tc, cod_args) <- splitTyConApp_maybe cod_ty
      guard (length dom_args == length cod_args && length dom_args <= 2)
      let valid_weaken = dom_tc == cod_tc && case (dom_args, cod_args) of
            ([d0], [c0]) | Just (ext_tc, [inner]) <- splitTyConApp_maybe c0 ->
              isPromotedDataCon ext_tc && inner `eqType` d0
            ([d0, s0], [c0, s1]) | Just (ext_tc, [inner, _]) <- splitTyConApp_maybe c0 ->
              isPromotedDataCon ext_tc && inner `eqType` d0 && s0 `eqType` s1
            _ -> False
      guard ((valid_weaken || (dom_tc /= cod_tc && eqTypes dom_args cod_args)) &&
             hasSingleVarConstructorRhs cod_tc eq header)

    isScopeSubstMap val_params out_ty raw_rows eq_pairs header = isJust $ do
      let (cap_vars, rest_params) = splitAt (length val_params - 1) val_params
          k = length cap_vars
      [idx_var] <- pure rest_params
      guard (k >= 1 && length raw_rows == k + 1 && length eq_pairs == k + 1)
      (term_tc, out_ctx : out_rest) <- splitTyConApp_maybe out_ty
      (idx_tc, idx_ctx : idx_rest) <- splitTyConApp_maybe (varType idx_var)
      guard (isAlgTyCon term_tc && isAlgTyCon idx_tc && length out_rest <= 1 && eqTypes idx_rest out_rest)
      base_ctx <- peelCtxSteps k idx_ctx
      guard (base_ctx `eqType` out_ctx)
      for_ cap_vars $ \cv -> do
        (ct, c_ctx : _) <- splitTyConApp_maybe (varType cv)
        guard (ct == term_tc && c_ctx `eqType` out_ctx)
      let (hit_raw, _) = splitAt k raw_rows
      sel_vs <- traverse (\(_, pfs, l_or_r) -> case l_or_r of
        Left e | Just (Core.Var sv) <- branchBody pfs e -> Just sv
        _ -> Nothing) hit_raw
      (_, [(miss_eq, Nothing)]) <- pure (splitAt k eq_pairs)
      guard (mkVarSet sel_vs == mkVarSet cap_vars && hasSingleVarConstructorRhs term_tc miss_eq header)

    peelCtxSteps 0 ctx = Just ctx
    peelCtxSteps d ctx = do
      (ext_tc, inner : _) <- splitTyConApp_maybe ctx
      guard (isPromotedDataCon ext_tc)
      peelCtxSteps (d - 1) inner

sameCompiledIndexed :: TyCon -> CompiledIndexed -> CompiledIndexed -> MaybeT TcM ()
sameCompiledIndexed header orig fin
  | length (ci_rows orig) == length (ci_rows fin) =
      zipWithM_ (\(o_eq, o_c) (f_eq, f_c) -> do
        sameIndexedRow (applyRow o_eq header) (applyRow f_eq header)
        case (o_c, f_c) of
          (Nothing, Nothing) -> pure ()
          (Just l_cont, Just r_cont)
            | (ltc, lbr) <- l_cont header, (rtc, rbr) <- r_cont header
            -> guard (tyConKind ltc `eqType` tyConKind rtc) *> sameIndexedRow lbr rbr
          _ -> MaybeT (pure Nothing)) (ci_rows orig) (ci_rows fin)
  | all (isNothing . snd) (ci_rows orig ++ ci_rows fin) = do
      let mkTemp rows =
            let fam = mkFamily (tyConName header) (tyConName header) (ci_binders orig) (ci_res_kind orig)
                        [applyRow eq fam | (eq, _) <- rows]
            in fam
          orig_fam = mkTemp (ci_rows orig)
          fin_fam  = mkTemp (ci_rows fin)
          agreesOn fam = allM (\br -> sameAfterTables (TyConApp fam (coAxBranchLHS br)) (coAxBranchRHS br))
          orig_brs = [applyRow eq orig_fam | (eq, _) <- ci_rows orig]
          fin_brs  = [applyRow eq fin_fam  | (eq, _) <- ci_rows fin]
      guard (not (null orig_brs) && not (null fin_brs))
      guard =<< lift (orM (agreesOn orig_fam fin_brs) (agreesOn fin_fam orig_brs))
  | otherwise = MaybeT (pure Nothing)

publishCompiledIndexedM :: Bool -> (TyCon -> Bool) -> Id -> CompiledIndexed -> Maybe CompiledIndexed -> [Id]
                        -> TcM (Maybe (Id, [TyCon]))
publishCompiledIndexedM is_early public owner orig mb_fin helpers = runMaybeT $ do
    root_name <- lift (newImplicitBinder (idName owner) mkSourceTableOcc)
    axiom <- lift (mkClosureTableAxiom is_early root_name)
    let make = mkFamily root_name axiom (ci_binders orig) (ci_res_kind orig)
    for_ mb_fin (sameCompiledIndexed (make []) orig)
    let (chosen, chosen_helpers) = case mb_fin of
          Just fin | null (ci_table_callees fin), not (null (ci_table_callees orig))
                   , length (ci_rows fin) == length (ci_rows orig)
                   , all (isNothing . snd) (ci_rows fin)
                   , let fin_tcs = tyConsOfTypes [coAxBranchRHS (applyRow eq (make [])) | (eq, _) <- ci_rows fin]
                   , not (any (\tc -> tyConName tc /= root_name && isJust (closedFamilyTyConCoAxiom_maybe tc))
                              (nonDetEltsUniqSet fin_tcs))
                   -> (fin, [h | h <- helpers, any (\c -> idName c == idName h) (ci_table_callees fin)])
          _        -> (orig, helpers)
        branches = [applyRow eq table | (eq, _) <- ci_rows chosen]
        table = make branches
        families = table : [fst (cont table) | (_, Just cont) <- ci_rows chosen]
    guard (all validBranch branches &&
           all (\tc -> tc `elem` families || public tc) (sourceEquationDatatypes families))
    pure (setIdDetails owner (mkClosureOwnerDetails owner table chosen_helpers), families)

-- ---------------------------------------------------------------------------
-- Unified unary & binary scope-indexed closures (SC3 + SC4)
-- ---------------------------------------------------------------------------

data CallbackLift = NamedLift Id | InlinedRename | InlinedSubst Id

data ScopeShape = ScopeShape
  { ss_owner     :: Id
  , ss_arity     :: Int
  , ss_context   :: Kind
  , ss_sort      :: Maybe Kind
  , ss_term      :: TyCon
  , ss_ext       :: TyCon
  , ss_index     :: TyCon
  , ss_ren_ops   :: (Id, Id)
  , ss_subst_ops :: Maybe (Id, Id, Maybe Id)
  , ss_var       :: DC.DataCon
  , ss_hit       :: DC.DataCon
  , ss_miss      :: DC.DataCon
  , ss_recipes   :: [(DC.DataCon, [Int])]
  }

sameScopeShape :: ScopeShape -> ScopeShape -> Bool
sameScopeShape a b =
    ss_arity a == ss_arity b && ss_context a `eqType` ss_context b &&
    maybe (isNothing (ss_sort b)) (\x -> maybe False (eqType x) (ss_sort b)) (ss_sort a) &&
    ss_term a == ss_term b && ss_ext a == ss_ext b && ss_index a == ss_index b &&
    ss_var a == ss_var b && ss_hit a == ss_hit b && ss_miss a == ss_miss b &&
    ss_recipes a == ss_recipes b

scopeFamilyInputs :: BindEnv -> Id -> CoreExpr -> Maybe ScopeShape
scopeFamilyInputs bindings owner rhs = do
    let (sig_tvs, sig_tau) = splitForAllTyVars (varType owner)
    (_, Scaled _ sig_body_ty : _ : _, _) <- pure (splitFunTys sig_tau)
    (sig_term, sig_ctx : sig_rest) <- splitTyConApp_maybe sig_body_ty
    (sig_ext, sig_ext_args) <- splitTyConApp_maybe sig_ctx
    is_typed <- case (sig_rest, length sig_ext_args) of
      ([_], 2) -> True  <$ guard (length sig_tvs >= 3)
      ([],  1) -> False <$ guard (length sig_tvs == 1 && exprType rhs `eqType` varType owner)
      _        -> Nothing
    guard (isAlgTyCon sig_term && isPromotedDataCon sig_ext)
    (context : rest_tvs, body : captures, raw_call) <- function rhs
    let call = unwrapLocalCallbackLets raw_call
    guard (not (null captures))
    (Core.Var traversal, [raw_callback, Core.Var operand]) <- application call
    guard (operand == body)
    (cb_tvs, [argument], lookup_body) <- function (betaReduceTypeApps raw_callback)
    let context_kind = varType context
        ctx_ty = mkTyVarTy context
    (context_tc, []) <- splitTyConApp_maybe context_kind
    guard (isAlgTyCon context_tc)
    (t_tc, body_ctx : body_sorts) <- splitTyConApp_maybe (varType body)
    (e_tc, ext_args) <- splitTyConApp_maybe body_ctx
    (i_tc, index_ctx : index_sorts) <- splitTyConApp_maybe (varType argument)
    guard (isPromotedDataCon e_tc && all isAlgTyCon [t_tc, i_tc] && index_ctx `eqType` body_ctx)
    mb_sort <- if is_typed
      then do
        result : rev_sorts <- pure (reverse rest_tvs)
        [callback_sort] <- pure cb_tvs
        let sorts = reverse rev_sorts
            sort_kind = varType result
        (sort_tc, []) <- splitTyConApp_maybe sort_kind
        guard (isAlgTyCon sort_tc && length ext_args == 2 && length captures == length sorts &&
               all (eqType sort_kind . varType) (callback_sort : sorts) &&
               eqTypes body_sorts [mkTyVarTy result] && eqTypes index_sorts [mkTyVarTy callback_sort] &&
               foldl' (\k s -> mkTyConApp e_tc [k, mkTyVarTy s]) ctx_ty sorts `eqType` body_ctx &&
               and (zipWith (\cap s -> varType cap `eqType` mkTyConApp t_tc [ctx_ty, mkTyVarTy s]) captures sorts))
        pure (Just sort_kind)
      else do
        guard (null rest_tvs && null cb_tvs && null body_sorts && null index_sorts && length ext_args == 1 &&
               foldl' (\k _ -> mkTyConApp e_tc [k]) ctx_ty captures `eqType` body_ctx &&
               all (\cap -> varType cap `eqType` mkTyConApp t_tc [ctx_ty]) captures &&
               exprType call `eqType` mkTyConApp t_tc [ctx_ty])
        pure Nothing
    [(first, _, _), (second, _, _)] <- caseOn argument lookup_body
    let index_cons = tyConDataCons i_tc
    guard (first /= second && length index_cons == 2 && first `elem` index_cons && second `elem` index_cons &&
           all lazyConstructor index_cons)
    (hit, miss, var) <- outcomes first second [] argument (reverse captures) lookup_body <|>
                        outcomes second first [] argument (reverse captures) lookup_body
    guard (DC.dataConTyCon var == t_tc)
    traversal_rhs <- lookupVarEnv bindings traversal
    (trav_tvs, [sigma, scrutinee], traversal_case) <- function traversal_rhs
    guard (length trav_tvs == (if is_typed then 3 else 2))
    rows <- caseOn scrutinee traversal_case
    _ <- findTraversalVarCon True sigma rows [var]
    (ren_ops, subst_ops, recipes) <- checkedScopeTraversals is_typed bindings traversal sigma var hit miss rows
    pure (ScopeShape owner (length captures) context_kind mb_sort t_tc e_tc i_tc ren_ops (Just subst_ops) var hit miss recipes)

outcomes :: DC.DataCon -> DC.DataCon -> [Var] -> Id -> [Id] -> CoreExpr -> Maybe (DC.DataCon, DC.DataCon, DC.DataCon)
outcomes hit miss scope argument captures expr = do
    body <- branchBody scope expr
    case captures of
      [] -> do
        (con, [field]) <- constructorCall body
        Core.Var x <- branchBody scope field
        (hit, miss, con) <$ guard (x == argument)
      capture : rest -> do
        rows <- caseOn argument body
        [(hit_bs, hit_rhs)] <- pure [(bs, e) | (dc, bs, e) <- rows, dc == hit]
        [(miss_bs, miss_rhs)] <- pure [(bs, e) | (dc, bs, e) <- rows, dc == miss]
        guard (length rows == 2 && all (not . isValueVar) hit_bs)
        Core.Var selected <- branchBody (scope ++ hit_bs) hit_rhs
        guard (selected == capture)
        [older] <- pure (filter isValueVar miss_bs)
        outcomes hit miss (scope ++ miss_bs) older rest miss_rhs

findPromotedExtTyCon :: Int -> TyCon -> Maybe TyCon
findPromotedExtTyCon arity term =
    listToMaybe [ ext_tc | con <- tyConDataCons term, let (_, _, _, _, fs, _) = DC.dataConFullSig con, f <- fs
                         , Just (t, ctx : rest_t) <- [splitTyConApp_maybe (scaledThing f)]
                         , t == term && length rest_t + 1 == arity
                         , Just (ext_tc, ext_args) <- [splitTyConApp_maybe ctx]
                         , length ext_args == arity && isPromotedDataCon ext_tc ]
  where
    listToMaybe (x : _) = Just x
    listToMaybe []      = Nothing

findTraversalVarCon :: Bool -> Id -> [(DC.DataCon, [Var], CoreExpr)] -> [DC.DataCon] -> Maybe DC.DataCon
findTraversalVarCon is_subst cb rows =
    find $ \con -> case [(bs, e) | (dc, bs, e) <- rows, dc == con] of
      [(bs, e)] | [field] <- filter isValueVar bs, Just checked <- branchBody bs e ->
        if is_subst
          then case application checked of
                 Just (Core.Var use, [arg]) | Just (Core.Var x) <- branchBody bs arg -> use == cb && x == field
                 _ -> False
          else case constructorCall checked of
                 Just (vh, [renamed0])
                   | vh == con
                   , Just renamed <- branchBody bs renamed0
                   , Just (Core.Var use, [arg]) <- application renamed
                   , Just (Core.Var x) <- branchBody bs arg ->
                     use == cb && x == field
                 _ -> False
      _ -> False

directScopeShapes :: BindEnv -> [Id] -> [ScopeShape]
directScopeShapes bindings candidates =
    concatMap (\is_t -> mapMaybe (fromSubst is_t) candidates ++ mapMaybe (fromRename is_t) candidates) [True, False]
  where
    scopeHeader is_typed op_id = do
      rhs <- lookupVarEnv bindings op_id
      (tvs, [cb, operand], body) <- function rhs
      mb_sort <- if is_typed
        then do [g_tv, _, a_tv] <- pure tvs
                (c_tc, []) <- splitTyConApp_maybe (varType g_tv)
                (s_tc, []) <- splitTyConApp_maybe (varType a_tv)
                Just (varType a_tv) <$ guard (all isAlgTyCon [c_tc, s_tc])
        else do [g_tv, _] <- pure tvs
                (c_tc, []) <- splitTyConApp_maybe (varType g_tv)
                Nothing <$ guard (isAlgTyCon c_tc)
      g_tv : _ <- pure tvs
      let arity = if is_typed then 2 else 1
      (term, t_args) <- splitTyConApp_maybe (varType operand)
      (_, [Scaled _ idx_ty], _) <- pure (splitFunTys (snd (splitForAllTyVars (varType cb))))
      (index, i_args) <- splitTyConApp_maybe idx_ty
      guard (length t_args == arity && length i_args == arity && all isAlgTyCon [term, index])
      [c1, c2] <- pure (tyConDataCons index)
      rows <- caseOn operand body
      ext_con <- findPromotedExtTyCon arity term
      pure (varType g_tv, mb_sort, term, ext_con, index, cb, rows, c1, c2)

    fromSubst is_typed subst_id = do
      (ctx_k, mb_sort, term, ext_con, index, sigma, rows, c1, c2) <- scopeHeader is_typed subst_id
      var <- findTraversalVarCon True sigma rows (tyConDataCons term)
      let tryPair hit miss = do
            (ren_ops, subst_ops, recipes) <- checkedScopeTraversals is_typed bindings subst_id sigma var hit miss rows
            pure (ScopeShape subst_id 1 ctx_k mb_sort term ext_con index ren_ops (Just subst_ops) var hit miss recipes)
      tryPair c1 c2 <|> tryPair c2 c1

    fromRename is_typed rename_id = do
      (ctx_k, mb_sort, term, ext_con, index, rho, rows, c1, c2) <- scopeHeader is_typed rename_id
      let constructors = tyConDataCons term
      guard (length rows == length constructors && all lazyConstructor constructors)
      var <- findTraversalVarCon False rho rows constructors
      let tryRen hit miss = do
            (recipes, ext_id) <- checkedRenameOnlyRows is_typed bindings var hit miss rename_id rho rows
            let subst_ops = if is_typed then Just (rename_id, ext_id, Nothing) else Nothing
            pure (ScopeShape rename_id 1 ctx_k mb_sort term ext_con index (rename_id, ext_id) subst_ops var hit miss recipes)
      tryRen c1 c2 <|> tryRen c2 c1

checkedRenameOnlyRows :: Bool -> BindEnv -> DC.DataCon -> DC.DataCon -> DC.DataCon
                      -> Id -> Id -> [(DC.DataCon, [Var], CoreExpr)] -> Maybe ([(DC.DataCon, [Int])], Id)
checkedRenameOnlyRows is_typed bindings var hit miss rename_id rho rows = do
    lifted <- traverse (checkedScopeRow is_typed bindings var hit miss rename_id rho) [r | r@(con, _, _) <- rows, con /= var]
    let (recipes, exts) = unzip lifted
        steps = concatMap concat exts
    guard (all (\case { InlinedSubst{} -> False; _ -> True }) steps)
    ext_id <- case [v | NamedLift v <- steps] of { v : vs | all (== v) vs -> Just v; _ -> Nothing }
    ext_rhs <- lookupVarEnv bindings ext_id
    checkScopeRenameExtension is_typed bindings hit miss ext_rhs
    pure (recipes, ext_id)

checkedScopeTraversals :: Bool -> BindEnv -> Id -> Id -> DC.DataCon -> DC.DataCon -> DC.DataCon
                       -> [(DC.DataCon, [Var], CoreExpr)]
                       -> Maybe ((Id, Id), (Id, Id, Maybe Id), [(DC.DataCon, [Int])])
checkedScopeTraversals is_typed bindings subst sigma var hit miss rows = do
    let constructors = tyConDataCons (DC.dataConTyCon var)
        complete alts = let hs = [c | (c, _, _) <- alts]
                        in length hs == length constructors && all (`elem` hs) constructors && all lazyConstructor constructors
    guard (complete rows)
    lifted <- traverse (checkedScopeRow is_typed bindings var hit miss subst sigma) [r | r@(con, _, _) <- rows, con /= var]
    let (recipes, used_extenders) = unzip lifted
        subst_steps = concatMap concat used_extenders
    extender <- case [v | NamedLift v <- subst_steps] of { v : vs | all (== v) vs -> Just v; _ -> Nothing }
    extender_rhs <- lookupVarEnv bindings extender
    (rename, weakening) <- checkedScopeExtension is_typed bindings var hit miss extender_rhs
    guard (all (\case { NamedLift _ -> True; InlinedSubst v -> rename == v; InlinedRename -> False }) subst_steps)
    rename_rhs <- lookupVarEnv bindings rename
    (tvs, [rho, operand], renaming) <- function rename_rhs
    guard (length tvs == (if is_typed then 3 else 2))
    rename_rows <- caseOn operand renaming
    guard (complete rename_rows)
    _ <- findTraversalVarCon False rho rename_rows [var]
    (rename_recipes, extend_rename) <- checkedRenameOnlyRows is_typed bindings var hit miss rename rho rename_rows
    let canonical = sortOn (nameStableString . DC.dataConName . fst)
    guard (canonical recipes == canonical rename_recipes)
    pure ((rename, extend_rename), (subst, extender, weakening), recipes)

checkedScopeRow :: Bool -> BindEnv -> DC.DataCon -> DC.DataCon -> DC.DataCon -> Id -> Id
                -> (DC.DataCon, [Var], CoreExpr) -> Maybe ((DC.DataCon, [Int]), [[CallbackLift]])
checkedScopeRow is_typed bindings var hit miss traversal callback (con, binders, rhs) = do
    (rebuilt, fields) <- branchBody binders rhs >>= constructorCall
    let originals = filter isValueVar binders
    guard (rebuilt == con && length fields == length originals)
    owners <- zipWithM recursiveField originals fields
    pure ((con, map length owners), owners)
  where
    recursiveField original field = do
      field' <- branchBody binders field
      (Core.Var owner, [captured, sub_expr]) <- application field'
      Core.Var subterm <- branchBody binders sub_expr
      guard (traversal == owner && original == subterm && isLiftedTypeKind (typeKind (varType original)))
      lifts captured

    lifts (Core.Var original) | callback == original = Just []
    lifts captured = named captured <|> inlined captured

    named captured
      | is_typed = eta_lifted <|> case Core.collectArgs captured of
          (Core.Var ext, [Core.Type _, Core.Type _, Core.Type _, orig]) -> (NamedLift ext :) <$> lifts orig
          _ -> Nothing
      | otherwise = case Core.collectArgs captured of
          (Core.Var ext, [Core.Type _, Core.Type _, inner]) -> (NamedLift ext :) <$> lifts inner
          _ -> Nothing
      where
        eta_lifted = do
          ([index], [], closure) <- function captured
          case Core.collectArgs closure of
            (Core.Var orig, [Core.Type (TyVarTy rest)]) | callback == orig && index == rest -> pure []
            (Core.Var ext, [Core.Type _, Core.Type _, Core.Type _, orig, Core.Type (TyVarTy rest)])
              | index == rest -> (NamedLift ext :) <$> lifts orig
            (Core.Var ext, [Core.Type _, Core.Type _, Core.Type _, Core.Type (TyVarTy rest), orig])
              | index == rest -> (NamedLift ext :) <$> lifts orig
            _ -> Nothing

    inlined captured = do
      (tvs, [argument], body) <- function captured
      guard (length tvs == (if is_typed then 1 else 0))
      rows <- caseOn argument body
      [(hit_bs, hit_rhs)] <- pure [(bs, e) | (dc, bs, e) <- rows, dc == hit]
      [(miss_bs, miss_rhs)] <- pure [(bs, e) | (dc, bs, e) <- rows, dc == miss]
      guard (length rows == 2 && all (not . isValueVar) hit_bs)
      fresh <- expandTypeHelper bindings <$> branchBody hit_bs hit_rhs
      forwarded <- branchBody miss_bs miss_rhs
      (lift_step, see_older) <- inlineStep hit_bs miss_bs fresh forwarded
      [older] <- pure (filter isValueVar miss_bs)
      if is_typed
        then do
          [index] <- pure tvs
          let (head_expr, args) = Core.collectArgs see_older
          arg : preceding <- pure (reverse args)
          Core.Var input <- branchBody miss_bs arg
          guard (input == older)
          (lift_step :) <$> lifts (Core.Lam index (foldl' Core.App head_expr (reverse preceding)))
        else do
          (Core.Var fn, [arg]) <- application see_older
          Core.Var input <- branchBody miss_bs arg
          guard (input == older)
          (lift_step :) <$> lifts (Core.Var fn)

    inlineStep hit_bs miss_bs fresh forwarded = do
      (fresh_con, fields) <- constructorCall fresh
      case fields of
        [] -> do
          (forward_con, [lo0]) <- constructorCall forwarded
          lookup_older <- branchBody miss_bs lo0
          (InlinedRename, lookup_older) <$ guard (fresh_con == hit && forward_con == miss)
        [v] -> do
          v' <- branchBody hit_bs v
          (fresh_index, []) <- constructorCall v'
          guard (fresh_con == var && fresh_index == hit)
          (Core.Var rename, [weakening, lookup_older]) <- application forwarded
          _ <- checkedScopeWeakening is_typed bindings miss weakening
          pure (InlinedSubst rename, lookup_older)
        _ -> Nothing

peelScopeExtensionBinders :: Bool -> CoreExpr -> Maybe (Id, Id, CoreExpr)
peelScopeExtensionBinders True rhs = do
    let collect acc (Core.Lam b e) = collect (b : acc) e
        collect acc (Core.Let (Core.NonRec b _) e) | isDeadLocalLet b e = collect acc e
        collect acc e = (reverse acc, e)
        (binders, body) = collect [] rhs
    case binders of
      [t1, t2, t3, capture, t4, argument] | all isTyVar [t1, t2, t3, t4] && all isValueVar [capture, argument] ->
        pure (capture, argument, body)
      [t1, t2, t3, t4, capture, argument] | all isTyVar [t1, t2, t3, t4] && all isValueVar [capture, argument] ->
        pure (capture, argument, body)
      _ -> Nothing
peelScopeExtensionBinders False rhs = do
    ([m, n], [capture, argument], body) <- function rhs
    (capture, argument, body) <$ guard (all isTyVar [m, n] && all isValueVar [capture, argument])

checkScopeExt :: Bool -> BindEnv -> Maybe DC.DataCon -> DC.DataCon -> DC.DataCon -> CoreExpr
              -> Maybe (Maybe (Id, Maybe Id))
checkScopeExt is_typed bindings mb_var hit miss rhs = do
    (capture, argument, body) <- peelScopeExtensionBinders is_typed rhs
    rows <- caseOn argument body
    [(hit_bs, hit_rhs)] <- pure [(bs, e) | (dc, bs, e) <- rows, dc == hit]
    [(miss_bs, miss_rhs)] <- pure [(bs, e) | (dc, bs, e) <- rows, dc == miss]
    guard (length rows == 2 && all (not . isValueVar) hit_bs &&
           (isJust mb_var || (lazyConstructor hit && lazyConstructor miss)))
    raw_hit <- branchBody hit_bs hit_rhs
    let hit_body = if is_typed && isNothing mb_var then raw_hit else expandTypeHelper bindings raw_hit
    [older] <- pure (filter isValueVar miss_bs)
    miss_body <- branchBody miss_bs miss_rhs
    (res, lookup_older) <- case mb_var of
      Nothing -> do
        (fresh, []) <- constructorCall hit_body
        (successor, [lo0]) <- constructorCall miss_body
        lo <- branchBody miss_bs lo0
        guard (fresh == hit && successor == miss)
        pure (Nothing, lo)
      Just var -> do
        (term, [v]) <- constructorCall hit_body
        v' <- branchBody hit_bs v
        (fresh, []) <- constructorCall v'
        guard (term == var && fresh == hit)
        (Core.Var rename, [weakening, lo]) <- application miss_body
        _ <- lookupVarEnv bindings rename
        chosen <- checkedScopeWeakening is_typed bindings miss weakening
        pure (Just (rename, chosen), lo)
    (Core.Var lookup_capture, [arg]) <- application lookup_older
    Core.Var input <- branchBody miss_bs arg
    res <$ guard (lookup_capture == capture && input == older)

checkScopeRenameExtension :: Bool -> BindEnv -> DC.DataCon -> DC.DataCon -> CoreExpr -> Maybe ()
checkScopeRenameExtension is_typed bindings hit miss rhs = () <$ checkScopeExt is_typed bindings Nothing hit miss rhs

checkedScopeExtension :: Bool -> BindEnv -> DC.DataCon -> DC.DataCon -> DC.DataCon -> CoreExpr -> Maybe (Id, Maybe Id)
checkedScopeExtension is_typed bindings var hit miss rhs = checkScopeExt is_typed bindings (Just var) hit miss rhs >>= id

checkedScopeWeakening :: Bool -> BindEnv -> DC.DataCon -> CoreExpr -> Maybe (Maybe Id)
checkedScopeWeakening is_typed bindings miss raw = do
    unwrapped <- weakeningBody raw
    let direct = do
          (tvs, inputs, body) <- function unwrapped
          (shift, values) <- constructorCall body
          guard (length tvs <= (if is_typed then 1 else 0) && length inputs <= 1 &&
                 shift == miss && length inputs == length values)
          zipWithM_ (\i val -> case val of { Core.Var y -> guard (y == i); _ -> Nothing }) inputs values
          pure Nothing
        named = do
          (tvs, [], partial) <- function unwrapped
          (Core.Var helper, args) <- pure (Core.collectArgs (if null tvs && not is_typed then unwrapped else partial))
          tys <- traverse indexedTypeArg args
          con <- lookupVarEnv bindings helper >>= validConstructorAliasBody
          let (htvs, _) = splitForAllTyVars (varType helper)
          guard (length tvs <= 1 && con == miss)
          if is_typed
            then Just helper <$ guard (length tys == 2 + length tvs && length htvs == 3)
            else (if isExternalName (idName helper) && length htvs == 1 then Just helper else Nothing)
                   <$ guard (length htvs == length tys)
    direct <|> named

-- ---------------------------------------------------------------------------
-- Closure family & traversal publication (unary & binary)
-- ---------------------------------------------------------------------------

closureCallbackKind :: TyCon -> TyCon -> Maybe TyVar -> Type -> Type -> Kind
closureCallbackKind index out (Just rank) g d =
    mkSpecForAllTys [(unmatchableDataConTy, rank)] $
      mkVisFunTyManyU (mkTyConApp index [g, mkTyVarTy rank]) (mkTyConApp out [d, mkTyVarTy rank])
closureCallbackKind index out Nothing g d =
    mkVisFunTyManyU (mkTyConApp index [g]) (mkTyConApp out [d])

buildWeakeningParts :: Kind -> Maybe Kind -> TyCon -> TyCon -> DC.DataCon
                    -> TcM ([TyConBinder], Kind, Maybe [CoAxBranch])
buildWeakeningParts context mb_sort index ext miss = do
    g <- freshVar "g" context
    (b_vars, a_vars) <- maybe (pure ([], [])) (\s -> (,) <$> (pure <$> freshVar "b" s) <*> (pure <$> freshVar "a" s)) mb_sort
    let gk = mkTyVarTy g
        b_tys = mkTyVarTys b_vars
        a_tys = mkTyVarTys a_vars
        result = mkTyConApp index (mkTyConApp ext (gk : b_tys) : a_tys)
        named_vars = g : b_vars ++ a_vars
    x <- freshVar "x" (mkTyConApp index (gk : a_tys))
    let binders = mkNamedTyConBinders Specified named_vars ++ [mkAnonTyConBinder x]
        branches = pure . renamingBranch (mkTyVarTys named_vars ++ [mkTyVarTy x]) <$> conAt miss result [mkTyVarTy x]
    pure (binders, result, branches)

publishWeakeningFamily :: Bool -> (TyCon -> Bool) -> (Id, ScopeShape) -> TcM (Maybe (Id, [TyCon]))
publishWeakeningFamily is_early public (owner, shape) = runMaybeT $ do
    (binders, result, branches) <- lift $
      buildWeakeningParts (ss_context shape) (ss_sort shape) (ss_index shape) (ss_ext shape) (ss_miss shape)
    publishRenamingTable is_early public owner [] binders result (const branches)

publishScopeLookupExtension :: Bool -> (TyCon -> Bool) -> Id -> [Id] -> ScopeShape
                            -> Maybe (TyCon, Maybe TyCon) -> TcM (Maybe (Id, [TyCon]))
publishScopeLookupExtension is_early public owner helpers shape mb_subst = runMaybeT $ do
    let context = ss_context shape; mb_sort = ss_sort shape; term = ss_term shape
        ext = ss_ext shape; index = ss_index shape; var = ss_var shape
        hit = ss_hit shape; miss = ss_miss shape; output = if isJust mb_subst then term else index
    (mb_ren_weak, extra_tcs) <- case mb_subst of
      Nothing -> pure (Nothing, [])
      Just (ren_tc, Just w_tc) -> pure (Just (ren_tc, w_tc), [])
      Just (ren_tc, Nothing) | isNothing mb_sort -> do
        w_name <- lift (newImplicitBinder (idName owner) (mkTcOcc . ("$weaken:" ++) . occNameString))
        w_axiom <- lift (newImplicitBinder w_name mkInstTyCoOcc)
        (w_binders, w_out, mb_w_brs) <- lift (buildWeakeningParts context Nothing index ext miss)
        w_brs <- MaybeT (pure mb_w_brs)
        let w_tc = mkFamily w_name w_axiom w_binders w_out w_brs
        guard (all validBranch w_brs && all public (sourceEquationDatatypes [w_tc]))
        pure (Just (ren_tc, w_tc), [w_tc])
      Just _ -> MaybeT (pure Nothing)
    g <- lift (freshVar "g" context)
    d <- lift (freshVar "d" context)
    (b_vars, a_vars, mb_rank, cb_occ) <- case mb_sort of
      Just sort -> (\b a rk -> ([b], [a], Just rk, "rho"))
                     <$> lift (freshVar "binder" sort) <*> lift (freshVar "a" sort) <*> lift (freshVar "sort" sort)
      Nothing -> pure ([], [], Nothing, "r")
    let gk = mkTyVarTy g; dk = mkTyVarTy d
        b_tys = mkTyVarTys b_vars; a_tys = mkTyVarTys a_vars
        lookupAt c ks = mkTyConApp index (c : ks)
        outputAt c ks = mkTyConApp output (c : ks)
        extend c = mkTyConApp ext (c : b_tys)
        domain = lookupAt (extend gk) a_tys
        result = outputAt (extend dk) a_tys
    rho <- lift (freshVar cb_occ (closureCallbackKind index output mb_rank gk dk))
    input <- lift (freshVar "input" domain)
    old <- lift (freshVar "index" (lookupAt gk a_tys))
    let r = mkTyVarTy rho; x = mkTyVarTy old
        binders = mkNamedTyConBinders Specified ([g, d] ++ b_vars) ++ [mkAnonTyConBinder rho] ++
                  mkNamedTyConBinders Specified a_vars ++ [mkAnonTyConBinder input]
        lhsFor ks pat = [gk, dk] ++ b_tys ++ [r] ++ ks ++ [pat]
        branches = do
          fresh <- conAt hit (lookupAt (extend gk) b_tys) []
          new_index <- conAt hit (lookupAt (extend dk) b_tys) []
          previous <- conAt miss domain [x]
          let mapped = mkAppTys r (a_tys ++ [x])
          (fresh', previous') <- case mb_ren_weak of
            Nothing -> (new_index,) <$> conAt miss result [mapped]
            Just (rename_tc, weak_tc) -> do
              v <- conAt var (outputAt (extend dk) b_tys) [new_index]
              let shift = mkTyConApp weak_tc (dk : b_tys)
              guard (typeKind shift `eqType` closureCallbackKind index index mb_rank dk (extend dk))
              pure (v, mkTyConApp rename_tc ([dk, extend dk] ++ a_tys ++ [shift, mapped]))
          guard (typeKind fresh' `eqType` outputAt (extend dk) b_tys && typeKind previous' `eqType` result)
          pure [renamingBranch (lhsFor b_tys fresh) fresh', renamingBranch (lhsFor a_tys previous) previous']
    (new_owner, [table]) <- publishRenamingTable is_early public owner helpers binders result (const branches)
    pure (new_owner, table : extra_tcs)

publishTraversalFamily :: Bool -> Bool -> (TyCon -> Bool) -> [(Name, TyCon)]
                       -> (Id, (Id, ScopeShape), [Id]) -> TcM (Maybe (Id, [TyCon]))
publishTraversalFamily is_subst is_early public extensions (owner, (extension, shape), helpers) = runMaybeT $ do
    extend <- MaybeT (pure (lookup (idName extension) extensions))
    let context = ss_context shape; mb_sort = ss_sort shape; term = ss_term shape
        ext = ss_ext shape; index = ss_index shape; var = ss_var shape
        output = if is_subst then term else index
    g <- lift (freshVar "g" context)
    d <- lift (freshVar "d" context)
    (a_vars, mb_rank, cb_occ) <- case mb_sort of
      Just sort -> (\a rk -> ([a], Just rk, "rho")) <$> lift (freshVar "a" sort) <*> lift (freshVar "sort" sort)
      Nothing   -> pure ([], Nothing, "r")
    let cbKind = closureCallbackKind index output mb_rank
        gk = mkTyVarTy g; dk = mkTyVarTy d; a_tys = mkTyVarTys a_vars
        termAt c ks = mkTyConApp term (c : ks)
        result = termAt dk a_tys
    rho <- lift (freshVar cb_occ (cbKind gk dk))
    input <- lift (freshVar "input" (termAt gk a_tys))
    let binders = mkNamedTyConBinders Specified ([g, d] ++ a_vars) ++ map mkAnonTyConBinder [rho, input]
        prepare (con, depths) = do
          let (con_vars, telescope) = splitForAllTyVars (tyConKind (DC.promoteDataCon con))
              (_, fields, codomain) = splitFunTys telescope
          (subst, vars) <- lift (freshenTyVarBndrs (map snd con_vars))
          let kind = substTyUnchecked subst codomain
          args <- lift (traverse (freshVar "field" . substTyUnchecked subst . scaledThing) fields)
          (tc, source : sort_ks) <- MaybeT (pure (splitTyConApp_maybe kind))
          guard (tc == term && length sort_ks == length a_vars)
          local <- lift (freshVar cb_occ (cbKind source dk))
          let r = mkTyVarTy local; field_tys = mkTyVarTys args
              lhs = mkTyConApp (DC.promoteDataCon con) (mkTyVarTys vars ++ field_tys)
              liftField 0 ctx = (dk, r) <$ guard (ctx `eqType` source)
              liftField depth ctx = do
                (cl, outer : intro_ks) <- splitTyConApp_maybe ctx
                guard (cl == ext && length intro_ks == length a_vars)
                (target, inherited) <- liftField (depth - 1) outer
                pure (mkTyConApp ext (target : intro_ks), mkTyConApp extend ([outer, target] ++ intro_ks ++ [inherited]))
              rewrite family depth arg = do
                (t, ctx : at_ks) <- splitTyConApp_maybe (typeKind arg)
                guard (t == term && length at_ks == length a_vars)
                (target, captured) <- liftField depth ctx
                guard (typeKind captured `eqType` cbKind ctx target)
                pure (mkTyConApp family ([ctx, target] ++ at_ks ++ [captured, arg]))
          pure $ \family -> do
            guard (typeKind lhs `eqType` kind)
            out <- if con == var
              then do [x] <- pure field_tys
                      guard (typeKind x `eqType` mkTyConApp index (source : sort_ks))
                      let mapped = mkAppTys r (sort_ks ++ [x])
                      if is_subst then mapped <$ guard (typeKind mapped `eqType` termAt dk sort_ks)
                                  else conAt con (termAt dk sort_ks) [mapped]
              else zipWithM (rewrite family) depths field_tys >>= conAt con (termAt dk sort_ks)
            pure (renamingBranch ([source, dk] ++ sort_ks ++ [r, lhs]) out)
    rows <- traverse prepare ((var, []) : ss_recipes shape)
    publishRenamingTable is_early public owner helpers binders result (\family -> traverse ($ family) rows)

allocateClosureFamilies :: Bool -> ScopeShape -> TcM (Maybe (TyCon, [TyCon]))
allocateClosureFamilies is_early shape = do
    let owner = ss_owner shape; arity = ss_arity shape; context = ss_context shape
        mb_sort = ss_sort shape; term = ss_term shape; ext = ss_ext shape
        lookup_tycon = ss_index shape; var = ss_var shape; hit = ss_hit shape
        miss = ss_miss shape; recipes = ss_recipes shape
        localName p = newImplicitBinder (idName owner) (mkTcOcc . (p ++) . occNameString)
    (closure, constructors) <- allocateClosureData owner context mb_sort term ext
    case constructors of
      [replace, shift, lift_con, replace_next] -> do
        apply_name <- localName "$apply:"
        lookup_name <- localName "$lookup:"
        apply_axiom <- newImplicitBinder apply_name mkInstTyCoOcc
        lookup_axiom <- newImplicitBinder lookup_name mkInstTyCoOcc
        root_name <- newImplicitBinder (idName owner) mkSourceTableOcc
        root_axiom <- mkClosureTableAxiom is_early root_name
        g <- freshVar "g" context
        d <- freshVar "d" context
        (a_vars, b_vars, capture_kinds) <- case mb_sort of
          Just sort -> (\a b cks -> ([a], [b], cks))
                         <$> freshVar "a" sort <*> freshVar "b" sort
                         <*> traverse (\_ -> freshVar "captureKind" sort) [1 .. arity]
          Nothing -> pure ([], [], [])
        let gk = mkTyVarTy g; dk = mkTyVarTy d
            a_tys = mkTyVarTys a_vars; b_tys = mkTyVarTys b_vars
            termAt p ks = mkTyConApp term (p : ks)
            ctxAt p ks = mkTyConApp ext (p : ks)
            lookupAt p ks = mkTyConApp lookup_tycon (p : ks)
            closureAt p q = mkTyConApp closure [p, q]
            ctx_g = ctxAt gk a_tys; ctx_d = ctxAt dk a_tys
            capture_steps = maybe (map (const []) [1 .. arity]) (const (map pure (mkTyVarTys capture_kinds))) mb_sort
            body_context = foldl' ctxAt gk capture_steps
        cv <- freshVar "c" (closureAt gk dk)
        tree <- freshVar "t" (termAt gk b_tys)
        field <- freshVar "x" (lookupAt gk b_tys)
        carried <- freshVar "w" (termAt dk a_tys)
        body <- freshVar "n" (termAt body_context b_tys)
        args <- traverse (freshVar "v" . termAt gk) capture_steps
        x_d <- freshVar "older" (lookupAt dk b_tys)
        let prepare (ctor, exten) = do
              let (ctor_tvs, tel) = splitForAllTyVars (tyConKind (DC.promoteDataCon ctor))
                  (_, arg_kinds, res) = splitFunTys tel
              (renaming, tvs) <- freshenTyVarBndrs (map snd ctor_tvs)
              vars <- traverse (freshVar "arg" . substTyUnchecked renaming . scaledThing) arg_kinds
              let result = substTyUnchecked renaming res
              env <- freshVar "env" $ case splitTyConApp_maybe result of
                Just (_, src : rest_args) | length rest_args == length b_vars -> closureAt src dk
                _ -> liftedTypeKind
              pure (ctor, exten, tvs, vars, result, env)
        apply_inputs <- traverse prepare ((var, []) : recipes)
        let c = mkTyVarTy cv; x = mkTyVarTy field; w = mkTyVarTy carried
            outputs = termAt dk b_tys
            prefix = mkNamedTyConBinders Specified (g : d : b_vars)
            applyAt s t ks env val = mkTyConApp apply ([s, t] ++ ks ++ [env, val])
            lookupFn s t ks env val = mkTyConApp lookup_fam ([s, t] ++ ks ++ [env, val])
            apply = mkFamily apply_name apply_axiom (prefix ++ map mkAnonTyConBinder [cv, tree]) outputs (fromMaybe [] apply_branches)
            lookup_fam = mkFamily lookup_name lookup_axiom (prefix ++ map mkAnonTyConBinder [cv, field]) outputs (fromMaybe [] lookup_branches)
            applyBranch (ctor, exten, tvs, vars, res, env_var) = do
              (actual_term, src : sort_ks) <- splitTyConApp_maybe res
              guard (actual_term == term && length sort_ks == length b_vars && (ctor == var || length exten == length vars))
              let fields = mkTyVarTys vars; env = mkTyVarTy env_var
                  lhs = mkTyConApp (DC.promoteDataCon ctor) (mkTyVarTys tvs ++ fields)
                  liftField 0 source = (dk, env) <$ guard (source `eqType` src)
                  liftField depth source = do
                    (scope, outer : intro_ks) <- splitTyConApp_maybe source
                    guard (scope == ext && length intro_ks == length b_vars)
                    (target, inner) <- liftField (depth - 1) outer
                    let extended = ctxAt target intro_ks
                    (extended,) <$> conAt lift_con (closureAt source extended) [inner]
                  use depth value = do
                    (same, source : ks) <- splitTyConApp_maybe (typeKind value)
                    guard (same == term && length ks == length b_vars)
                    (target, closure_val) <- liftField depth source
                    pure (applyAt source target ks closure_val value)
              out <- if ctor == var
                then do [lookup_var] <- pure fields; pure (lookupFn src dk sort_ks env lookup_var)
                else zipWithM use exten fields >>= conAt ctor (termAt dk sort_ks)
              guard (typeKind lhs `eqType` res && typeKind out `eqType` termAt dk sort_ks)
              let branch_lhs = [src, dk] ++ sort_ks ++ [env, lhs]
                  branch_vars = if isJust mb_sort then tvs ++ [d, env_var] ++ vars else tyCoVarsOfTypesWellScoped branch_lhs
              pure (mkBranch branch_vars branch_lhs out)
            apply_branches = traverse applyBranch apply_inputs
            lookup_branches = do
              r <- conAt replace (closureAt ctx_d dk) [w]
              z_in <- conAt hit (lookupAt ctx_d a_tys) []
              s_in <- conAt miss (lookupAt ctx_d b_tys) [mkTyVarTy x_d]
              v_d <- conAt var (termAt dk b_tys) [mkTyVarTy x_d]
              s <- conAt shift (closureAt gk ctx_g) []
              s_out <- conAt miss (lookupAt ctx_g b_tys) [x]
              v_out <- conAt var (termAt ctx_g b_tys) [s_out]
              l <- conAt lift_con (closureAt ctx_g ctx_d) [c]
              z_g <- conAt hit (lookupAt ctx_g a_tys) []
              z_d <- conAt hit (lookupAt ctx_d a_tys) []
              v0 <- conAt var (termAt ctx_d a_tys) [z_d]
              sx <- conAt miss (lookupAt ctx_g b_tys) [x]
              s_d <- conAt shift (closureAt dk ctx_d) []
              next <- conAt replace_next (closureAt ctx_g dk) [c, w]
              pure [ mkBranch ([d] ++ a_vars ++ [carried]) ([ctx_d, dk] ++ a_tys ++ [r, z_in]) w
                   , mkBranch ([d] ++ a_vars ++ b_vars ++ [carried, x_d]) ([ctx_d, dk] ++ b_tys ++ [r, s_in]) v_d
                   , mkBranch ([g] ++ a_vars ++ b_vars ++ [field]) ([gk, ctx_g] ++ b_tys ++ [s, x]) v_out
                   , mkBranch ([g, d] ++ a_vars ++ [cv]) ([ctx_g, ctx_d] ++ a_tys ++ [l, z_g]) v0
                   , mkBranch ([g, d] ++ a_vars ++ b_vars ++ [cv, field]) ([ctx_g, ctx_d] ++ b_tys ++ [l, sx])
                       (applyAt dk ctx_d b_tys s_d (lookupFn gk dk b_tys c x))
                   , mkBranch ([g, d] ++ a_vars ++ [cv, carried]) ([ctx_g, dk] ++ a_tys ++ [next, z_g]) w
                   , mkBranch ([g, d] ++ a_vars ++ b_vars ++ [cv, carried, field]) ([ctx_g, dk] ++ b_tys ++ [next, sx])
                       (lookupFn gk dk b_tys c x) ]
        pure $ do
          apply_eqs <- apply_branches
          lookup_eqs <- lookup_branches
          (first_ks, first_arg) : rest <- pure (zip capture_steps (mkTyVarTys args))
          let initial_ctx = ctxAt gk first_ks
              addRep (src, env) (ks, val) = let nc = ctxAt src ks in (nc,) <$> conAt replace_next (closureAt nc gk) [env, val]
          first <- conAt replace (closureAt initial_ctx gk) [first_arg]
          (_, replacements) <- foldM addRep (initial_ctx, first) rest
          let index_vars = g : capture_kinds ++ b_vars; value_vars = body : args; vars = index_vars ++ value_vars
              params = mkNamedTyConBinders Specified index_vars ++ map mkAnonTyConBinder value_vars
              root_eq = mkBranch vars (mkTyVarTys vars) (applyAt body_context gk b_tys replacements (mkTyVarTy body))
              root = mkFamily root_name root_axiom params (termAt gk b_tys) [root_eq]
          guard (all validBranch (root_eq : apply_eqs ++ lookup_eqs))
          pure (root, [root, closure, apply, lookup_fam])
      _ -> pure Nothing

allocateClosureData :: Id -> Kind -> Maybe Kind -> TyCon -> TyCon -> TcM (TyCon, [DC.DataCon])
allocateClosureData owner context_kind mb_sort_kind term ext = do
    let tag p occ = p ++ occNameString occ
        mkData p = newImplicitBinder (idName owner) (mkDataOcc . tag p)
    closure_name <- newImplicitBinder (idName owner) (mkTcOcc . tag "$closure:")
    closure_rep <- newTyConRepName closure_name
    replace_n <- mkData "$replace:"
    shift_n <- mkData "$shift:"
    lift_n <- mkData "$lift:"
    next_n <- mkData "$replaceNext:"
    let names = [replace_n, shift_n, lift_n, next_n]
        tags = mkNameEnv (zip names [1..])
        ordinary = DC.HsSrcBang NoSourceText DC.NoSrcUnpack DC.NoSrcStrict
    source <- freshVar "source" context_kind
    target <- freshVar "target" context_kind
    incoming <- freshVar "incoming" context_kind
    outgoing <- freshVar "outgoing" context_kind
    b_vars <- maybe (pure []) (fmap pure . freshVar "binder") mb_sort_kind
    let universals = [source, target]
        source_ty = mkTyVarTy source; target_ty = mkTyVarTy target
        incoming_ty = mkTyVarTy incoming; outgoing_ty = mkTyVarTy outgoing
        b_tys = mkTyVarTys b_vars
        extend ctx = mkTyConApp ext (ctx : b_tys)
        termAt ctx = mkTyConApp term (ctx : b_tys)
        binders = map mkAnonTyConBinder universals
    closure <- mfix $ \result -> do
      let applied a b = mkTyConApp result [a, b]
          ctor nm exs user_tvs eqs fields res = do
            rep <- newTyConRepName nm
            buildDataCon emptyFamInstEnvs (FixedBangOpts (map (const DC.HsLazy) fields))
              nm False rep (map (const ordinary) fields) [] universals exs
              (mkTyVarBinders Specified user_tvs) eqs [] (map (Scaled manyDataConTy) fields) res result tags
      replace <- ctor replace_n b_vars (target : b_vars) [DC.mkEqSpec source (extend target_ty)]
                   [termAt target_ty] (applied (extend target_ty) target_ty)
      shift <- ctor shift_n b_vars (source : b_vars) [DC.mkEqSpec target (extend source_ty)]
                 [] (applied source_ty (extend source_ty))
      lift_con <- ctor lift_n (incoming : outgoing : b_vars) (incoming : outgoing : b_vars)
                    [DC.mkEqSpec source (extend incoming_ty), DC.mkEqSpec target (extend outgoing_ty)]
                    [applied incoming_ty outgoing_ty] (applied (extend incoming_ty) (extend outgoing_ty))
      replace_next <- ctor next_n (incoming : b_vars) (incoming : target : b_vars)
                        [DC.mkEqSpec source (extend incoming_ty)]
                        [applied incoming_ty target_ty, termAt target_ty] (applied (extend incoming_ty) target_ty)
      pure (mkAlgTyCon closure_name (mkTyConKind binders liftedTypeKind) binders 0 liftedTypeKind [Nominal, Nominal]
              Nothing [] (mkLevPolyDataTyConRhs True True [replace, shift, lift_con, replace_next])
              (VanillaAlgTyCon closure_rep) True)
    pure (closure, tyConDataCons closure)

allocateUntypedSubstViaSubstU :: Bool -> TyCon -> ScopeShape -> TcM (Maybe (TyCon, [TyCon]))
allocateUntypedSubstViaSubstU is_early subst_tc shape = do
    let owner = ss_owner shape; arity = ss_arity shape; context = ss_context shape
        term = ss_term shape; ext = ss_ext shape; lookup_tycon = ss_index shape
        var = ss_var shape; hit = ss_hit shape; miss = ss_miss shape
    map_name <- newImplicitBinder (idName owner) (mkTcOcc . ("$substMap:" ++) . occNameString)
    map_axiom <- newImplicitBinder map_name mkInstTyCoOcc
    root_name <- newImplicitBinder (idName owner) mkSourceTableOcc
    root_axiom <- mkClosureTableAxiom is_early root_name
    g <- freshVar "g" context
    let gk = mkTyVarTy g
        termAt p = mkTyConApp term [p]; ctxAt p = mkTyConApp ext [p]; lookupAt p = mkTyConApp lookup_tycon [p]
        body_ctx = foldl' (\k _ -> ctxAt k) gk [1 .. arity]
    body <- freshVar "n" (termAt body_ctx)
    args <- traverse (\_ -> freshVar "v" (termAt gk)) [1 .. arity]
    map_input <- freshVar "input" (lookupAt body_ctx)
    older_x <- freshVar "x" (lookupAt gk)
    let arg_tys = mkTyVarTys args
        wrap_miss 0 ctx pat_fn = pat_fn ctx
        wrap_miss d ctx pat_fn = do
          (cl, [inner_ctx]) <- splitTyConApp_maybe ctx
          guard (cl == ext)
          wrap_miss (d - 1) inner_ctx pat_fn >>= conAt miss (lookupAt ctx) . pure
    pure $ do
      hit_brs <- traverse (\(d, r_ty) -> (\p -> renamingBranch (gk : arg_tys ++ [p]) r_ty)
                                           <$> wrap_miss d body_ctx (\ctx -> conAt hit (lookupAt ctx) []))
                          (zip [0 .. arity - 1] (reverse arg_tys))
      m_pat <- wrap_miss arity body_ctx (\_ -> Just (mkTyVarTy older_x))
      m_rhs <- conAt var (termAt gk) [mkTyVarTy older_x]
      let map_brs = hit_brs ++ [renamingBranch (gk : arg_tys ++ [m_pat]) m_rhs]
          map_fam = mkFamily map_name map_axiom (mkNamedTyConBinders Specified [g] ++ map mkAnonTyConBinder (args ++ [map_input]))
                      (termAt gk) map_brs
          partial_map = mkTyConApp map_fam (gk : arg_tys)
      guard (typeKind partial_map `eqType` closureCallbackKind lookup_tycon term Nothing body_ctx gk)
      let root_rhs = mkTyConApp subst_tc [body_ctx, gk, partial_map, mkTyVarTy body]
          value_vars = body : args; vars = g : value_vars
          root_eq = mkBranch vars (mkTyVarTys vars) root_rhs
          root = mkFamily root_name root_axiom (mkNamedTyConBinders Specified [g] ++ map mkAnonTyConBinder value_vars)
                   (termAt gk) [root_eq]
      guard (typeKind root_rhs `eqType` termAt gk && tyConKind root `eqType` sourceTableKind (varType owner) &&
             all validBranch (root_eq : map_brs))
      pure (root, [root, map_fam])

-- ---------------------------------------------------------------------------
-- Shared early & post-tidy stage orchestrator (SC1)
-- ---------------------------------------------------------------------------

-- | Refresh imported callees referenced in the given Core expressions so
-- on-demand source tables from modules without published tables are available.
-- See Note [Certifying imported callees during source-table construction] in
-- GHC.Tc.Gen.SourceTable.
refreshImportedCallees :: TcGblEnv -> (Name -> Bool) -> [CoreExpr] -> TcM (NameEnv Id)
refreshImportedCallees env is_imported exprs = do
    let imported_ids = nubBy (\a b -> idName a == idName b)
          [ v
          | e <- exprs
          , v <- exprSomeFreeVarsList isImpCallee e ]
    refreshed <- traverse (currentImportedId env) imported_ids
    pure $ mkNameEnv [(idName v, v) | v <- refreshed, isJust (sourceTableId_maybe v)]
  where
    isImpCallee v =
      isId v && isExternalName (idName v)
      && isNothing (sourceTableId_maybe v)
      && isNothing (isDataConWorkId_maybe v)
      && isNothing (isDataConWrapId_maybe v)
      && isNothing (isClassOpId_maybe v)
      && isNothing (isPrimOpId_maybe v)
      && not (isDFunId v)
      && not (isFCallId v)
      && not (v `hasKey` patErrorIdKey)
      && is_imported (idName v)

{- Note [Mutually recursive indexed source tables]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
`runIndexedPasses` first certifies indexed functions one at a time in an
acyclic fixpoint. A mutually recursive group of two or more indexed functions
(for example, `shiftIdx` over `Idxs n` and `shiftIdxs` over `List (Idxs n)`)
stalls that pass because each peer needs the other's family in `resolveTable`.

When the acyclic pass makes no progress, `runMutualIndexedPass` computes the
strongly connected components of the remaining indexed candidates and tries
each cyclic SCC with at least two members:
  1. Allocate one placeholder closed family per peer with its final table and
     axiom names, and add all peers to `resolveTable`.
  2. Compile each peer with `compileIndexedCore` (rejecting result-case
     continuations in mutual SCCs so each peer produces one family).
  3. Require either `{-# TERMINATING #-}` on every peer or size-change
     termination (`checkMutualIndexedSct` via `GHC.Tc.Gen.SizeChange`) across
     all self-calls and peer calls in the compiled branches.
  4. Tie the knot across the SCC with `rebuildSourceFamilyWith` so every peer
     equation points to the final closed families, and verify post-Simplifier
     agreement when `mb_fin_env` is present.

Certified cyclic SCCs feed back into `runIndexedPasses` so downstream acyclic
callers certify in the next pass.
-}

-- | Check size-change termination across a mutually recursive SCC of indexed
-- source-closure families. See Note [Mutually recursive indexed source tables].
checkMutualIndexedSct :: [TyCon] -> [[CoAxBranch]] -> Bool
checkMutualIndexedSct ph_tcs branch_lists =
    case traverse checkMember (zip [0 :: Int ..] (zip ph_tcs branch_lists)) of
      Nothing     -> False
      Just graphs -> checkSctGraphs (concat graphs)
  where
    peerIndex tc = findIndex (\ph -> tyConName ph == tyConName tc) ph_tcs
    splitConArgs dc args = do
      let tele = DC.dataConTeleBndrs dc
          n_vals = DC.dataConSourceArity dc
          n_mid = n_vals + length tele
      guard (length args >= n_mid)
      let (ty_args, mid) = splitAt (length args - n_mid) args
      (val_args, _) <- splitConTele tele n_vals mid
      pure (ty_args, val_args)

    typeToSizePat (CastTy ty _) = typeToSizePat ty
    typeToSizePat ty
      | Just tv <- getTyVar_maybe ty = Just (SizeVar tv)
      | Just (prom_tc, args) <- splitTyConApp_maybe ty
      , Just dc <- isPromotedDataCon_maybe prom_tc
      , Just (ty_args, val_args) <- splitConArgs dc args =
          SizeCon dc ty_args <$> traverse typeToSizePat val_args
      | otherwise = Nothing

    typeToSizeArg (CastTy ty _) = typeToSizeArg ty
    typeToSizeArg ty
      | Just tv <- getTyVar_maybe ty = ArgVar tv
      | Just (prom_tc, args) <- splitTyConApp_maybe ty
      , Just dc <- isPromotedDataCon_maybe prom_tc
      , Just (ty_args, val_args) <- splitConArgs dc args =
          ArgCon dc ty_args (map typeToSizeArg val_args)
      | otherwise = ArgOther

    collectPeerCalls (TyConApp tc args) =
      let here = case peerIndex tc of
            Just dst_idx ->
              let dst_tc = ph_tcs !! dst_idx
                  val_args = [typeToSizeArg a | (Bndr _ AnonTCB, a) <- zip (tyConBinders dst_tc) args]
              in [(dst_idx, val_args)]
            Nothing -> []
      in here ++ concatMap collectPeerCalls args
    collectPeerCalls (AppTy a b) = collectPeerCalls a ++ collectPeerCalls b
    collectPeerCalls (FunTy _ ma mult a r) = concatMap collectPeerCalls [ma, mult, a, r]
    collectPeerCalls (ForAllTy ma _ b) = collectPeerCalls ma ++ collectPeerCalls b
    collectPeerCalls (CastTy t _) = collectPeerCalls t
    collectPeerCalls _ = []

    checkMember (src_idx, (src_tc, brs)) = fmap concat $ flip traverse brs $ \br -> do
      pats <- traverse typeToSizePat
                [t | (Bndr _ AnonTCB, t) <- zip (tyConBinders src_tc) (coAxBranchLHS br)]
      pure [callGraph basicSct src_idx pats dst_idx args | (dst_idx, args) <- collectPeerCalls (coAxBranchRHS br)]

-- | Fast type-only check for whether a binder's signature can match
-- 'scopeFamilyInputs'.
-- See Note [Filtering source-closure candidates].
eligibleScopeClosureType :: Type -> Bool
eligibleScopeClosureType ty = isJust $ do
    let (sig_tvs, sig_tau) = splitForAllTyVars ty
    (_, Scaled _ sig_body_ty : _ : _, _) <- pure (splitFunTys sig_tau)
    (sig_term, sig_ctx : sig_rest) <- splitTyConApp_maybe sig_body_ty
    (sig_ext, sig_ext_args) <- splitTyConApp_maybe sig_ctx
    case (sig_rest, length sig_ext_args) of
      ([_], 2) -> guard (length sig_tvs >= 3)
      ([],  1) -> guard (length sig_tvs == 1)
      _        -> Nothing
    guard (isAlgTyCon sig_term && isPromotedDataCon sig_ext)

-- | Fast type-only check for whether a binder's signature can match
-- 'directScopeShapes'.
-- See Note [Filtering source-closure candidates].
eligibleDirectScopeType :: Type -> Bool
eligibleDirectScopeType ty = isJust $ do
    let (tvs, tau) = splitForAllTyVars ty
    (_, Scaled _ cb_ty : Scaled _ op_ty : _, _) <- pure (splitFunTys tau)
    let is_t_ok = case tvs of
          [(_, g_tv), _, (_, a_tv)] -> is_alg0 (varType g_tv) && is_alg0 (varType a_tv)
          [(_, g_tv), _]            -> is_alg0 (varType g_tv)
          _                         -> False
    guard is_t_ok
    let arity = if length tvs == 3 then 2 else 1
    (term, t_args) <- splitTyConApp_maybe op_ty
    (_, [Scaled _ idx_ty], _) <- pure (splitFunTys (snd (splitForAllTyVars cb_ty)))
    (index, i_args) <- splitTyConApp_maybe idx_ty
    guard (length t_args == arity && length i_args == arity && all isAlgTyCon [term, index])
    [_, _] <- pure (tyConDataCons index)
    pure ()
  where
    is_alg0 k = case splitTyConApp_maybe k of
      Just (tc, []) -> isAlgTyCon tc
      _             -> False

-- | Fast type-only check for whether any binding in 'binds' can enter
-- 'publishCheckedSourceClosures'.
-- See Note [Filtering source-closure candidates].
hasCheckedSourceClosureCandidates :: [AvailInfo] -> [CoreBind] -> Bool
hasCheckedSourceClosureCandidates avails binds =
    any is_cand (Core.bindersOfBinds binds)
  where
    exported = availsToNameSet avails
    is_root v =
      let owner = idName v
      in isExternalName owner && owner `elemNameSet` exported
         && case idDetails v of
              VanillaId                     -> True
              CheckedClosureSourceTableId{} -> True
              UninterpTableId _ _ False     -> True
              _                             -> False
    is_cand v =
      (is_root v && (eligibleScopeClosureType (varType v) || isJust (indexedSigHeader v)))
      || eligibleDirectScopeType (varType v)

{- Note [Filtering source-closure candidates]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
'publishCheckedSourceClosures' runs after tidying on every module with
'-fwrite-source-equations'. Previously it ran 'safeSimpleOptBind' (which scans
for native dependent and existential forms and runs 'simpleOptExpr') on every
top-level binding in the module, searched every binding in 'directScopeShapes'
and 'closure_cands', and retried every remaining binding on every fixpoint
iteration of 'runIndexedPasses'.

All three entry points constrain the candidate binder's type before inspecting
its RHS:
  * 'scopeFamilyInputs' checks 'eligibleScopeClosureType'.
  * 'directScopeShapes' checks 'eligibleDirectScopeType'.
  * 'compileIndexedCore' checks 'indexedSigHeader' on exported 'VanillaId's.

'hasCheckedSourceClosureCandidates' checks these pure type-only predicates up
front so modules without eligible roots skip 'publishCheckedSourceClosures'
(and '-O0' Gentle simplification when no mappers or instances exist). When
candidates exist, 'orig_env' applies 'safeSimpleOptBind' lazily per binding,
'runClosureStage' filters candidates by type before forcing 'orig_env', and
'runIndexedPasses' tracks certified tables in a 'NameEnv' and retries on pass
k+1 only candidates whose reachable 'Id' names intersect the tables certified
in pass k.
-}

publishCheckedSourceClosures :: [CoreBind] -> [CoreBind] -> TypeEnv -> TcM ([Id], [TyCon])
publishCheckedSourceClosures original_binds final_binds final_types = do
    env <- getGblEnv
    let here = Just (tcg_mod env)
        exported = availsToNameSet (tcg_exports env)
        -- See Note [Ordinary callers of late indexed tables].
        axBranchTypes ax =
          [ ty
          | br <- fromBranches (coAxiomBranches ax)
          , ty <- coAxBranchRHS br : coAxBranchLHS br
                  ++ map varType (coAxBranchTyVars br)
                  ++ map varType (coAxBranchCoVars br) ]
        patSynTypes ps =
          let (univs, req, exs, prov, args, res) = patSynSig ps
          in map varType (univs ++ exs) ++ req ++ prov ++ map scaledThing args ++ [res]
        referenced_uninterp = unionManyUniqSets $
          tyConsOfTypes (exportedInterfaceTypes exported final_types) :
          [ case thing of
              ACoAxiom ax -> tyConsOfTypes (axBranchTypes ax)
              ATyCon tc | Just ax <- closedFamilyTyConCoAxiom_maybe tc ->
                delOneFromUniqSet (tyConsOfTypes (axBranchTypes ax)) tc
              AConLike (PatSynCon ps) | getName ps `elemNameSet` exported ->
                tyConsOfTypes (patSynTypes ps)
              AnId v | Just tc <- sourceTableId_maybe v
                     , Just ax <- closedFamilyTyConCoAxiom_maybe tc ->
                delOneFromUniqSet (tyConsOfTypes (axBranchTypes ax)) tc
              _ -> emptyUniqSet
          | thing <- typeEnvElts final_types ]
        canUpgradeUninterp (UninterpTableId _ u_tc False) =
          not (u_tc `elementOfUniqSet` referenced_uninterp)
        canUpgradeUninterp _ = False
        lookupLocal name = case lookupTypeEnv final_types name of
          Just (AnId actual) | idName actual == name, nameModule_maybe name == here -> Just actual
          _ -> Nothing
        lookupOwner old = do
          let owner = idName old
          guard (isExternalName owner && owner `elemNameSet` exported)
          actual <- lookupLocal owner
          actual <$ case idDetails actual of
            VanillaId                     -> Just ()
            dets | canUpgradeUninterp dets -> Just ()
            _                             -> Nothing
        lookupClosureRoot old = do
          let owner = idName old
          guard (isExternalName owner && owner `elemNameSet` exported)
          actual <- lookupLocal owner
          actual <$ case idDetails actual of
            VanillaId                     -> Just ()
            CheckedClosureSourceTableId{} -> Just ()
            dets | canUpgradeUninterp dets -> Just ()
            _                             -> Nothing
        is_candidate v =
          (isJust (lookupClosureRoot v) && (eligibleScopeClosureType (varType v) || isJust (indexedSigHeader v)))
          || eligibleDirectScopeType (varType v)
    if not (any is_candidate (Core.bindersOfBinds original_binds))
      then pure ([], [])
      else do
        rdr_env <- getGlobalRdrEnv
        opts <- initSimpleOpts <$> getDynFlags
        visible <- visibleSourceMethodRules env
        rule_heads <- visibleClosureRuleHeads env
        let local_rules = sourceRuleOwners (tcg_rules env)
        build_clean <- buildListLiteralsClean visible rule_heads local_rules
        hpc <- goptM Opt_Hpc
        hsc <- getTopEnv
        th_plugins <- readTcRef (tcg_th_coreplugins env)
        let -- See Note [Export lists and published tables] in GHC.Tc.Gen.SourceTable.
            public = publicIndexedDatatype (\n ->
              nameModule_maybe n == here || isWiredInName n || ordinaryImport rdr_env n)
            (unoptimized, unopt_builds) = expandBuildBinds build_clean (stripBreakpointTicks original_binds)
            (final, fin_builds) = expandBuildBinds build_clean (stripBreakpointTicks final_binds)
            build_used = plusNameEnv_C (<|>) unopt_builds fin_builds
            unopt_env = mkBindEnv unoptimized
            -- Apply 'safeSimpleOptBind' lazily per binding so non-candidates never run it.
            -- See Note [Filtering source-closure candidates].
            orig_env = mkBindEnv [(v, snd (safeSimpleOptBind opts (v, rhs))) | (v, rhs) <- unoptimized]
            fin_env = mkBindEnv final
        imp_callees <- refreshImportedCallees env (ordinaryImport rdr_env) (map snd unoptimized)
        let floated v = isFloatedConstructorHelper ((`elemNameSet` exported) . idName) fin_env v || isPatErrorHelper fin_env v
            resolveDepId v
              | nameModule_maybe (idName v) == here =
                  lookupClosureRoot v <|> do
                    actual <- lookupLocal (idName v)
                    actual <$ guard (isExternalName (idName actual) && isJust (sourceTableId_maybe actual))
              | isJust (sourceTableId_maybe v) = Just v
              | Just cur <- lookupNameEnv imp_callees (idName v) = Just cur
              | otherwise = Nothing
            extDeps keep old actual = do
              let reach = reachable orig_env old ++ reachable fin_env actual
              locals <- traverse lookupLocal $ nameSetElemsStable $ mkNameSet $
                filter (\n -> n /= idName old && keep n) reach
              pure (locals ++ buildDepsOf build_used reach)
            onlyCalls allowed old actual = do
              old_rhs <- lookupVarEnv unopt_env old
              new_rhs <- lookupVarEnv fin_env actual
              guard (hasOnlyAllowedCalls (const False) allowed old_rhs && hasOnlyAllowedCalls floated allowed new_rhs)
            -- A tidied Id has no rules, so 'safe' also checks the local rules
            -- of this module from 'tcg_rules'.
            -- See Note [Certifying a checked source closure], item 1.
            safe owner hs = all (\v -> (isNominalStructuralSource v || not (hasSourceMethodRule visible v))
                                       && not (idName v `elemNameSet` rule_heads)
                                       && not (idName v `elemNameSet` local_rules)) (owner : hs)
            desugaredCheck
              | hpc || hasActiveCorePlugins hsc || not (null th_plugins) = Nothing
              | otherwise = Just $ \allowed old -> do
                  raw_rhs <- lookupVarEnv unopt_env old
                  opt_rhs <- lookupVarEnv orig_env old
                  guard (hasOnlyAllowedCalls (const False) allowed raw_rhs &&
                         hasOnlyAllowedCalls (const False) allowed opt_rhs)
            init_tables = [(v, tc) | v <- typeEnvIds final_types ++ nonDetNameEnvElts imp_callees
                                   , Just tc <- [sourceTableId_maybe v]]
        entries <- runClosureStage False public (map fst unoptimized) orig_env (Just fin_env) desugaredCheck
                     lookupLocal lookupOwner lookupClosureRoot resolveDepId extDeps onlyCalls safe init_tables
        pure ([v | (v, _, _) <- entries], [tc | (_, tcs, _) <- entries, tc <- tcs])

-- See Note [Plugin hooks and Dependent Haskell pipelines] in GHC.Driver.Plugins.
sourceEarlyClosureTables :: [Id] -> NameEnv (Id, CoreExpr) -> TcM ([(Id, TyCon)], [TyCon], [Id])
sourceEarlyClosureTables group_owners definitions = do
    env <- getGblEnv
    dflags <- getDynFlags
    rewriting <- goptM Opt_EnableRewriteRules
    build_clean <- if rewriting
      then do
        visible <- visibleSourceMethodRules env
        rule_heads <- visibleClosureRuleHeads env
        buildListLiteralsClean visible rule_heads (sourceRuleOwners (tcg_rules env))
      else pure False
    let here = Just (tcg_semantic_mod env)
        rdr_env = tcg_rdr_env env
        available name
          | nameModule_maybe name == here = maybe False isLocalGRE (lookupGRE_Name rdr_env name)
          | otherwise = isWiredInName name || ordinaryImport rdr_env name
        -- See Note [Export lists and published tables] in GHC.Tc.Gen.SourceTable.
        public = publicIndexedDatatype available
        (raw_pairs, build_used) = expandBuildBinds build_clean (nonDetNameEnvElts definitions)
        defs_expanded = mkNameEnv [(idName v, p) | p@(v, _) <- raw_pairs]
        orig_pairs = map (safeSimpleOptBind (initSimpleOpts dflags)) raw_pairs
        orig_env = mkBindEnv orig_pairs
    imp_callees <- refreshImportedCallees env (ordinaryImport rdr_env) (map snd orig_pairs)
    let in_group_set = mkNameSet (map idName group_owners)
        lookupDef name = fst <$> lookupNameEnv definitions name
        lookupOwner v = do
          actual <- lookupDef (idName v) <|> (v <$ guard (idName v `elemNameSet` in_group_set))
          actual <$ guard (idName actual `elemNameSet` in_group_set && isNothing (sourceTableId_maybe actual))
        lookupClosureRoot v = lookupDef (idName v) <|> (v <$ guard (idName v `elemNameSet` in_group_set))
        resolveDepId v
          | nameModule_maybe (idName v) == here =
              lookupDef (idName v) <|> case lookupTypeEnv (tcg_type_env env) (idName v) of
                Just (AnId actual) | isJust (sourceTableId_maybe actual) -> Just actual
                _ -> Nothing
          | isJust (sourceTableId_maybe v) = Just v
          | Just cur <- lookupNameEnv imp_callees (idName v) = Just cur
          | otherwise = Nothing
        extDeps keep old _ = do
          let reach = reachable orig_env old
          locals <- traverse lookupDef $ nameSetElemsStable $ mkNameSet $
            filter (\n -> n /= idName old && keep n && nameModule_maybe n == here) reach
          pure (locals ++ buildDepsOf build_used reach)
        onlyCalls allowed old _ = do
          raw_rhs <- snd <$> lookupNameEnv defs_expanded (idName old)
          opt_rhs <- lookupVarEnv orig_env old
          guard (hasOnlyAllowedCalls (const False) allowed raw_rhs && hasOnlyAllowedCalls (const False) allowed opt_rhs)
        lookupLocal name = lookupDef name <|> case lookupTypeEnv (tcg_type_env env) name of
          Just (AnId actual) -> Just actual
          _                  -> Nothing
        init_tables = [(v, tc) | v <- group_owners ++ typeEnvIds (tcg_type_env env) ++ nonDetNameEnvElts imp_callees
                               , Just tc <- [sourceTableId_maybe v]]
    entries <- runClosureStage True public group_owners orig_env Nothing Nothing
                 lookupLocal lookupOwner lookupClosureRoot resolveDepId extDeps onlyCalls (\_ _ -> True) init_tables
    pure ( [(v, tc) | (v, tc : _, _) <- entries]
         , [tc | (_, _ : rest, _) <- entries, tc <- rest]
         , nubBy (\a b -> idName a == idName b) [h | (_, _, hs) <- entries, h <- hs, nameModule_maybe (idName h) == here] )

runClosureStage
  :: Bool -> (TyCon -> Bool) -> [Id] -> BindEnv -> Maybe BindEnv
  -> Maybe ([Name] -> Id -> Maybe ())
  -> (Name -> Maybe Id) -> (Id -> Maybe Id) -> (Id -> Maybe Id) -> (Id -> Maybe Id)
  -> ((Name -> Bool) -> Id -> Id -> Maybe [Id]) -> ([Name] -> Id -> Id -> Maybe ())
  -> (Id -> [Id] -> Bool) -> [(Id, TyCon)] -> TcM [(Id, [TyCon], [Id])]
runClosureStage is_early public candidates orig_env mb_fin_env desugared_check
                lookupLocalName lookupOwner lookupClosureRoot resolveDepId extDeps onlyCalls safe init_tables = do
    let init_name_tables = [(idName v, tc) | (v, tc) <- init_tables]
        sameId a b = idName a == idName b
        checkModScope shape = isNothing mb_fin_env ||
          let req = [ss_term shape, ss_index shape] ++ [ss_ext shape | isJust (ss_sort shape)]
              owner_mod = nameModule_maybe (idName (ss_owner shape))
          in all ((== owner_mod) . nameModule_maybe . tyConName) req
        closure_cands = flip mapMaybe candidates $ \old -> do
          -- Check type and export eligibility before forcing 'orig_env'.
          -- See Note [Filtering source-closure candidates].
          guard (eligibleScopeClosureType (varType old))
          actual0 <- case mb_fin_env of
            Nothing -> lookupOwner old
            Just _  -> lookupClosureRoot old
          orig_s <- lookupVarEnv orig_env old >>= scopeFamilyInputs orig_env old
          guard (checkModScope orig_s)
          (actual, fin_s) <- case mb_fin_env of
            Nothing -> pure (actual0, orig_s)
            Just fin_env -> do
              raw_fin_rhs <- lookupVarEnv fin_env actual0
              let (_, eff_fin_rhs) = resolveForwardCseAlias fin_env actual0 raw_fin_rhs
              fs <- scopeFamilyInputs fin_env actual0 eff_fin_rhs
              (actual0, fs) <$ guard (sameScopeShape orig_s fs)
          hs <- extDeps isExternalName old actual
          (actual, (orig_s, fin_s), hs) <$ guard (not (null hs) && safe actual hs)

        direct_cands = [v | v <- candidates, eligibleDirectScopeType (varType v)]
        orig_direct = directScopeShapes orig_env direct_cands
        fin_direct = maybe [] (\fe -> directScopeShapes fe [v | v <- direct_cands, isJust (lookupVarEnv fe v)]) mb_fin_env
        direct_pairs = maybe [(s, s) | s <- orig_direct] (const
          [ (o_s, f_s) | o_s <- orig_direct, checkModScope o_s
                       , Just f_s <- [find (\fs -> sameId (ss_owner o_s) (ss_owner fs)) fin_direct]
                       , sameScopeShape o_s f_s ]) mb_fin_env
        all_shape_pairs = [(o, f) | (_, (o, f), _) <- closure_cands] ++ direct_pairs

        ren_cands = nubBy (\(a, _, _) (b, _, _) -> sameId a b) $ flip mapMaybe all_shape_pairs $ \(o_s, f_s) -> do
          let (o_ren, o_ext) = ss_ren_ops o_s; (f_ren, f_ext) = ss_ren_ops f_s
          guard (sameId o_ren f_ren && sameId o_ext f_ext)
          act_ren <- lookupClosureRoot f_ren
          act_ext <- lookupClosureRoot f_ext
          onlyCalls [] o_ext act_ext
          hs <- extDeps isExternalName o_ren act_ren
          (act_ren, (act_ext, f_s), hs) <$ guard (any (sameId act_ext) hs && safe act_ren hs)

        ext_cands = nubBy (\(a, _, _) (b, _, _) -> sameId a b)
          [(act_ext, f_s, []) | (_, (act_ext, f_s), _) <- ren_cands, isJust (lookupOwner act_ext), safe act_ext []]

    pub_exts <- fmap catMaybes $ for_list ext_cands $ \(act_ext, s, _) ->
      fmap (\(v, tcs) -> (v, tcs, [])) <$> publishScopeLookupExtension is_early public act_ext [] s Nothing
    let ext_tables = [(idName v, tc) | (v, tc : _, _) <- pub_exts] ++ init_name_tables

    pub_rens <- fmap catMaybes $ for_list [c | c@(act_ren, _, _) <- ren_cands, isJust (lookupOwner act_ren)] $
      \cand@(_, _, hs) -> fmap (\(v, tcs) -> (v, tcs, hs)) <$> publishTraversalFamily False is_early public ext_tables cand
    let ren_tables = [(idName v, tc) | (v, tc : _, _) <- pub_rens] ++ ext_tables

        sext_cands = nubBy (\(a, _, _) (b, _, _) -> sameId a b) $ flip mapMaybe all_shape_pairs $ \(o_s, f_s) -> do
          let (o_ren, _) = ss_ren_ops o_s; (f_ren, _) = ss_ren_ops f_s
          (_, o_sext, mb_o_weak) <- ss_subst_ops o_s
          (_, f_sext, mb_f_weak) <- ss_subst_ops f_s
          guard (sameId o_ren f_ren && sameId o_sext f_sext && (isNothing (ss_sort o_s) || isJust mb_o_weak) &&
                 maybe True (\fw -> fmap idName mb_o_weak == Just (idName fw)) mb_f_weak)
          act_ren <- lookupClosureRoot f_ren
          act_sext <- lookupOwner f_sext
          mb_act_weak <- case mb_o_weak of
            Nothing -> pure Nothing
            Just ow -> do
              aw <- lookupClosureRoot ow
              guard (maybe False (isJust . validConstructorAliasBody) (lookupVarEnv orig_env ow))
              for_ mb_fin_env (\fe -> guard (maybe False (isJust . validConstructorAliasBody) (lookupVarEnv fe aw)))
              Just aw <$ onlyCalls [] ow aw
          onlyCalls (idName f_ren : maybe [] (pure . idName) mb_o_weak) o_sext act_sext
          hs <- nubBy sameId . (maybeToList mb_act_weak ++) <$> extDeps isExternalName o_sext act_sext
          (act_sext, (act_ren, mb_act_weak, f_s), hs) <$ guard (any (sameId act_ren) hs && safe act_sext hs)

        weak_cands = nubBy (\a b -> sameId (fst a) (fst b))
          [(aw, f_s) | (_, (_, Just aw, f_s), _) <- sext_cands, isJust (lookupOwner aw), safe aw []]

    pub_weaks <- fmap catMaybes $ for_list weak_cands $ \pair ->
      fmap (\(v, tcs) -> (v, tcs, [])) <$> publishWeakeningFamily is_early public pair
    let weak_tables = [(idName v, tc) | (v, tc : _, _) <- pub_weaks] ++ ext_tables

    pub_sexts <- fmap catMaybes $ for_list sext_cands $ \(act_sext, (act_ren, mb_aw, f_s), hs) -> runMaybeT $ do
      ren_tc <- MaybeT (pure (lookup (idName act_ren) ren_tables))
      w_tc_opt <- MaybeT (pure (maybe (Just Nothing) (\aw -> Just <$> lookup (idName aw) weak_tables) mb_aw))
      (v, tcs) <- MaybeT (publishScopeLookupExtension is_early public act_sext hs f_s (Just (ren_tc, w_tc_opt)))
      pure (v, tcs, hs)
    let sext_tables = [(idName v, tc) | (v, tc : _, _) <- pub_sexts] ++ ext_tables

        subst_cands = nubBy (\(a, _, _) (b, _, _) -> sameId a b) $ flip mapMaybe all_shape_pairs $ \(o_s, f_s) -> do
          let (o_ren, _) = ss_ren_ops o_s; (f_ren, _) = ss_ren_ops f_s
          (o_sub, o_sext, mb_o_weak) <- ss_subst_ops o_s
          (f_sub, f_sext, mb_f_weak) <- ss_subst_ops f_s
          guard (map idName [o_sub, o_ren, o_sext] == map idName [f_sub, f_ren, f_sext] &&
                 (isNothing (ss_sort o_s) || isJust mb_o_weak) &&
                 maybe True (\fw -> fmap idName mb_o_weak == Just (idName fw)) mb_f_weak)
          act_sub <- lookupOwner f_sub
          act_sext <- lookupClosureRoot f_sext
          mb_act_weak <- traverse lookupClosureRoot mb_o_weak
          onlyCalls ([idName f_sub, idName f_ren, idName f_sext] ++ maybe [] (pure . idName) mb_o_weak) o_sub act_sub
          hs <- nubBy sameId . (maybeToList mb_act_weak ++) <$> extDeps isExternalName o_sub act_sub
          (act_sub, (act_sext, f_s), hs) <$ guard (any (sameId act_sext) hs && safe act_sub hs)

    pub_substs <- fmap catMaybes $ for_list subst_cands $ \cand@(_, _, hs) ->
      fmap (\(v, tcs) -> (v, tcs, hs)) <$> publishTraversalFamily True is_early public sext_tables cand
    let subst_tables = [(idName v, tc) | (v, tc : _, _) <- pub_substs] ++ sext_tables

    pub_closures <- fmap catMaybes $ for_list closure_cands $ \(owner, (_, shape), hs) -> runMaybeT $ do
      _ <- MaybeT (pure (lookupOwner owner))
      let mb_subst_u_tc = do
            guard (isNothing (ss_sort shape))
            (sub_u, _, _) <- ss_subst_ops shape
            lookup (idName sub_u) subst_tables <|> sourceTableId_maybe sub_u
      (root, families) <- MaybeT $ maybe (allocateClosureFamilies is_early shape)
                                         (\su_tc -> allocateUntypedSubstViaSubstU is_early su_tc shape) mb_subst_u_tc
      guard (all (\tc -> tc `elem` families || public tc) (sourceEquationDatatypes families))
      pure (setIdDetails owner (CheckedClosureSourceTableId (idName owner) root (map idName hs)), families, hs)

    let phase1 = pub_exts ++ pub_rens ++ pub_weaks ++ pub_sexts ++ pub_substs ++ pub_closures
        done1 = mkNameSet [idName v | (v, _, _) <- phase1]
        tables1_env = mkNameEnv (reverse init_name_tables)
                      `extendNameEnvList` [(idName v, tc) | (v, tc : _, _) <- phase1]
        owners1_env = mkNameEnv [(tyConName tc, v) | (v, tc) <- reverse init_tables]
                      `extendNameEnvList` [(tyConName tc, v) | (v, tc : _, _) <- phase1]
    (phase1 ++) <$> runIndexedPasses Nothing done1 tables1_env owners1_env
  where
    for_list = flip traverse
    sameId a b = idName a == idName b

    isCompanionFam tc =
      let s = occNameString (nameOccName (tyConName tc))
      in any (`isPrefixOf` s) ["$case:", "$apply:", "$lookup:", "$weaken:", "$substMap:"]

    tableEdges tc = case famTyConFlav_maybe tc of
      Just (ClosedTypeFamilyTyCon (CTF Nothing)) -> Just ([], [])
      Just (ClosedTypeFamilyTyCon (CTF (Just ax))) ->
        let rhs_tcs = nonDetEltsUniqSet $ tyConsOfTypes
                        (map coAxBranchRHS (fromBranches (coAxiomBranches ax)))
            src_tcs = sortBy (\a b -> stableNameCmp (tyConName a) (tyConName b))
                        [t | t <- rhs_tcs, tyConName t /= tyConName tc
                           , isJust (sourceTableTermOcc (nameOccName (tyConName t)))]
            comp_tcs = sortBy (\a b -> stableNameCmp (tyConName a) (tyConName b))
                         [t | t <- rhs_tcs, tyConName t /= tyConName tc, isCompanionFam t]
        in Just (src_tcs, comp_tcs)
      _ -> Nothing

    -- Transitively collect all callees reachable through certified source
    -- tables and companion families so rule checks cover indirect callees.
    -- See Note [Certifying a checked source closure], item 1.
    closeRuleCallees tbl_env owner_env seeds
      | is_early  = pure seeds
      | otherwise = go emptyNameSet emptyNameSet [] seeds []
      where
        resolve_tc v = lookupNameEnv tbl_env (idName v) <|> sourceTableId_maybe v
        lookup_id nm = maybe (MaybeT (tcLookupIdMaybe nm)) pure (lookupLocalName nm)
        lookup_owner tc = maybe (MaybeT (sourceTableOwner tc)) pure (lookupNameEnv owner_env (tyConName tc))

        go _ _ acc [] [] = pure (reverse acc)
        go seen_ids seen_tcs acc (v : vs) tcs
          | idName v `elemNameSet` seen_ids = go seen_ids seen_tcs acc vs tcs
          | otherwise = do
              ch_ids <- case idDetails v of
                CheckedClosureSourceTableId _ _ chs -> traverse lookup_id chs
                _                                   -> pure []
              let tcs' = maybe tcs (: tcs) (resolve_tc v)
              go (extendNameSet seen_ids (idName v)) seen_tcs (v : acc) (ch_ids ++ vs) tcs'
        go seen_ids seen_tcs acc [] (tc : tcs)
          | tyConName tc `elemNameSet` seen_tcs = go seen_ids seen_tcs acc [] tcs
          | otherwise = do
              (src_tcs, comp_tcs) <- MaybeT (pure (tableEdges tc))
              callee_ids <- traverse lookup_owner src_tcs
              go seen_ids (extendNameSet seen_tcs (tyConName tc)) acc callee_ids (src_tcs ++ comp_tcs ++ tcs)

    -- Compile the final RHS of an owner. When it does not compile without a
    -- hint mismatch, the desugared rows stand in for it, and the result
    -- carries the check of the desugared calls.
    -- See Note [Certifying a checked source closure], item 1.
    finalRows compile_final = do
      mismatch_ref <- lift (newTcRef False)
      fin_res <- lift (runMaybeT (compile_final mismatch_ref))
      case fin_res of
        Just (mb_fin_ci, mb_alias) -> pure (mb_fin_ci, mb_alias, Nothing)
        Nothing -> do
          mismatched <- lift (readTcRef mismatch_ref)
          guard (not mismatched)
          (\check -> (Nothing, Nothing, Just check)) <$> MaybeT (pure desugared_check)

    checkCalls mb_check base_allowed full_allowed mb_alias old actual = case mb_check of
      Nothing -> do
        onlyCalls full_allowed old actual
        for_ mb_alias (onlyCalls base_allowed old)
      Just check -> check full_allowed old

    -- Memoize direct Id free-variable scans lazily per binding so transitive
    -- reachability and SCC construction walk each binding body at most once.
    -- See Note [Filtering source-closure candidates].
    mkDirectFvs bind_env = mapVarEnv (\body ->
      let fvs = exprSomeFreeVarsList isId body
          names = mkNameSet (map idName fvs)
          locals = [u | u <- fvs, u `elemVarEnv` bind_env]
      in (fvs, names, locals)) bind_env

    orig_fvs = mkDirectFvs orig_env
    mb_fin_fvs = mkDirectFvs <$> mb_fin_env

    -- Build transitive reachable Id name sets in O(V+E) over the SCC DAG
    -- of bindings reachable from the candidate roots.
    buildReachableNameSets fv_env roots =
      let visited = collect emptyVarSet [] roots
          collect !_ acc [] = acc
          collect !seen acc (v : rest)
            | v `elemVarSet` seen = collect seen acc rest
            | Just (_, _, locals) <- lookupVarEnv fv_env v =
                collect (extendVarSet seen v) (v : acc) (locals ++ rest)
            | otherwise = collect seen acc rest
          sccs = stronglyConnCompFromEdgedVerticesUniq
            [ DigraphNode v (idName v) [idName u | u <- locals]
            | v <- visited
            , Just (_, _, locals) <- [lookupVarEnv fv_env v] ]
          step env scc =
            let ms = flattenSCC scc
                scc_names = unionNameSets
                  [ extendNameSet names (idName v) `unionNameSet`
                    unionNameSets [fromMaybe emptyNameSet (lookupVarEnv env u) | u <- locals]
                  | v <- ms
                  , Just (_, names, locals) <- [lookupVarEnv fv_env v] ]
            in extendVarEnvList env [(v, scc_names) | v <- ms]
      in foldl' step emptyVarEnv sccs

    -- Pre-filter indexed candidates once by export status and signature header.
    -- See Note [Filtering source-closure candidates] and
    -- Note [Ordinary callers of late indexed tables].
    indexed_base =
      [ (old, actual, orig_rhs)
      | old <- candidates
      , Just actual <- [lookupOwner old]
      , isJust (indexedSigHeader old)
      , Just orig_rhs <- [lookupVarEnv orig_env old] ]

    ordinary_base =
      [ (old, actual, orig_rhs)
      | not is_early
      , old <- candidates
      , Just actual <- [lookupOwner old]
      , isNothing (indexedSigHeader old)
      , isJust (ordinaryCallerSigHeader old)
      , Just orig_rhs <- [lookupVarEnv orig_env old] ]

    all_orig_roots = [old | (old, _, _) <- indexed_base] ++ [old | (old, _, _) <- ordinary_base]
    all_fin_roots  = [actual | (_, actual, _) <- indexed_base] ++ [actual | (_, actual, _) <- ordinary_base]
    orig_reach = buildReachableNameSets orig_fvs all_orig_roots
    mb_fin_reach = (\fe -> buildReachableNameSets fe all_fin_roots) <$> mb_fin_fvs
    deps_of old actual =
      fromMaybe emptyNameSet (lookupVarEnv orig_reach old)
      `unionNameSet` fromMaybe emptyNameSet (mb_fin_reach >>= (`lookupVarEnv` actual))

    indexed_cands =
      [ (old, actual, orig_rhs, deps_of old actual)
      | (old, actual, orig_rhs) <- indexed_base ]

    ordinary_cands =
      [ (old, actual, orig_rhs, deps_of old actual)
      | (old, actual, orig_rhs) <- ordinary_base ]

    -- Identify local top-level value functions that cannot be inlined by
    -- 'expandTypeHelper' or 'isPatErrorExpr', so single-pass indexed
    -- certification skips candidates that directly call them before they
    -- have a source table.
    orig_must_have_table = mapVarEnv (\body ->
      not (isPatErrorExpr orig_env body)
      && isNothing (validConstructorAliasBody body)
      && case function body of { Just (_, [], _) -> False; _ -> True }) orig_env

    hasUnresolvedLocalCallee resolveTable old orig_rhs =
      not (mayInlineWorkerOrDeadLet orig_rhs)
      && any (\u -> u /= old
                    && isValueVar u
                    && isExternalName (idName u)
                    && isNothing (resolveTable u)
                    && fromMaybe False (lookupVarEnv orig_must_have_table u))
             (maybe [] (\(_, _, locals) -> locals) (lookupVarEnv orig_fvs old))
      where
        mayInlineWorkerOrDeadLet (Core.Lam _ e)  = mayInlineWorkerOrDeadLet e
        mayInlineWorkerOrDeadLet (Core.Cast e _) = mayInlineWorkerOrDeadLet e
        mayInlineWorkerOrDeadLet Core.Let{}      = True
        mayInlineWorkerOrDeadLet (Core.Case (Core.Var _) _ _ [Core.Alt (Core.DataAlt _) _ _]) = True
        mayInlineWorkerOrDeadLet _               = False

    runIndexedPasses mb_new_names done known_tables known_owners = do
      let resolveTable v = lookupNameEnv known_tables (idName v) <|> sourceTableId_maybe v
          pass_cands = [(False, c) | c <- indexed_cands] ++
                       [(True, c) | isJust mb_new_names, c <- ordinary_cands]
      pass_entries <- fmap catMaybes $ for_list pass_cands $ \(allow_ord, (old, actual, orig_rhs, deps)) -> runMaybeT $ do
        guard (not (idName old `elemNameSet` done))
        guard (maybe True (intersectsNameSet deps) mb_new_names)
        guard (not (hasUnresolvedLocalCallee resolveTable old orig_rhs))
        orig_ci <- compileIndexedCore allow_ord orig_env resolveTable Nothing Nothing old orig_rhs
        sem_callees <- MaybeT (pure (traverse resolveDepId (ci_table_callees orig_ci)))
        guard (not allow_ord || not (null sem_callees))
        (mb_fin_ci, mb_alias, mb_check) <- finalRows $ \mismatch_ref -> case mb_fin_env of
          Nothing -> pure (Nothing, Nothing)
          Just fin_env -> do
            raw_fin_rhs <- MaybeT (pure (lookupVarEnv fin_env actual))
            let (mb_alias, eff_fin_rhs) = resolveForwardCseAlias fin_env actual raw_fin_rhs
                d_tc = mkFamily (idName actual) (idName actual) (ci_binders orig_ci) (ci_res_kind orig_ci) []
                exp_brs = [applyRow eq d_tc | (eq, _) <- ci_rows orig_ci]
            f_ci <- compileIndexedCore allow_ord fin_env resolveTable (ci_case_names orig_ci) (Just (Just mismatch_ref, exp_brs)) actual eff_fin_rhs
            pure (Just f_ci, mb_alias)
        fin_callees <- MaybeT (pure (traverse resolveDepId (maybe [] ci_table_callees mb_fin_ci)))
        let all_sem_callees = nubBy sameId (sem_callees ++ fin_callees)
            fin_w = mb_fin_ci >>= ci_mb_worker; orig_w = ci_mb_worker orig_ci
            workers = maybeToList orig_w ++ maybeToList fin_w
            base_allowed = idName old : map idName (workers ++ all_sem_callees)
            full_allowed = base_allowed ++ maybe [] (pure . idName) mb_alias
        hs <- MaybeT $ pure $ do
          local_hs <- extDeps isExternalName old actual
          let hs = [h | h <- nubBy sameId (all_sem_callees ++ local_hs), not (any (sameId h) workers)]
          checkCalls mb_check base_allowed full_allowed mb_alias old actual
          pure hs
        rule_hs <- closeRuleCallees known_tables known_owners hs
        guard (safe actual rule_hs)
        (v, tcs) <- MaybeT (publishCompiledIndexedM is_early public actual orig_ci mb_fin_ci hs)
        pure (v, tcs, hs)
      if not (null pass_entries)
        then do
          let added_names = [idName v | (v, _, _) <- pass_entries]
              done' = done `extendNameSetList` added_names
              tables' = known_tables `extendNameEnvList` [(idName v, tc) | (v, tc : _, _) <- pass_entries]
              owners' = known_owners `extendNameEnvList` [(tyConName tc, v) | (v, tc : _, _) <- pass_entries]
          (pass_entries ++) <$> runIndexedPasses (Just (mkNameSet added_names)) done' tables' owners'
        else do
          scc_entries <- runMutualIndexedPass done known_tables known_owners
          if null scc_entries then pure [] else do
            let added_names = [idName v | (v, _, _) <- scc_entries]
                done' = done `extendNameSetList` added_names
                tables' = known_tables `extendNameEnvList` [(idName v, tc) | (v, tc : _, _) <- scc_entries]
                owners' = known_owners `extendNameEnvList` [(tyConName tc, v) | (v, tc : _, _) <- scc_entries]
            (scc_entries ++) <$> runIndexedPasses (Just (mkNameSet added_names)) done' tables' owners'

    -- See Note [Mutually recursive indexed source tables].
    runMutualIndexedPass done known_tables known_owners = do
      let rem_cands =
            [ (old, actual, orig_rhs)
            | (old, actual, orig_rhs, _) <- indexed_cands
            , not (idName old `elemNameSet` done) ]
          rem_set = mkNameSet [idName old | (old, _, _) <- rem_cands]
          sccs = stronglyConnCompFromEdgedVerticesUniq
            [ DigraphNode entry (idName old)
                [idName v | v <- maybe [] (\(fvs, _, _) -> fvs) (lookupVarEnv orig_fvs old)
                          , idName v `elemNameSet` rem_set]
            | entry@(old, _, _) <- rem_cands ]
          stepScc (tbls, ownrs, acc) (CyclicSCC group) | length group >= 2 = do
            new_entries <- fromMaybe [] <$> runMaybeT (certifyMutualScc tbls ownrs group)
            let tbls' = tbls `extendNameEnvList` [(idName v, tc) | (v, tc : _, _) <- new_entries]
                ownrs' = ownrs `extendNameEnvList` [(tyConName tc, v) | (v, tc : _, _) <- new_entries]
            pure (tbls', ownrs', acc ++ new_entries)
          stepScc st _ = pure st
      (\(_, _, acc) -> acc) <$> foldM stepScc (known_tables, known_owners, []) sccs

    certifyMutualScc known_tables known_owners group = do
      let mkPlaceholder (old, actual, _) = do
            (pis, sig_out_ty) <- MaybeT (pure (indexedSigHeader old))
            (hdr_binders, hdr_res) <- lift (buildIndexedHeaderTelescope old pis sig_out_ty)
            root_name <- lift (newImplicitBinder (idName actual) mkSourceTableOcc)
            ax_name <- lift (mkClosureTableAxiom is_early root_name)
            pure (mkFamily root_name ax_name hdr_binders hdr_res [], ax_name)
      phs <- traverse mkPlaceholder group
      let ph_tcs = map fst phs
          scc_table_env = mkNameEnv [(idName old, ph) | ((old, _, _), ph) <- zip group ph_tcs]
          scc_tbls = known_tables `extendNameEnvList` [(idName old, ph) | ((old, _, _), ph) <- zip group ph_tcs]
          scc_owners = known_owners `extendNameEnvList` [(tyConName ph, actual) | ((_, actual, _), ph) <- zip group ph_tcs]
          resolveTable' v = lookupNameEnv scc_table_env (idName v)
                        <|> lookupNameEnv known_tables (idName v)
                        <|> sourceTableId_maybe v
      compiled <- flip traverse (zip group ph_tcs) $ \((old, actual, orig_rhs), ph_tc) -> do
        orig_ci <- compileIndexedCore False orig_env resolveTable' Nothing Nothing old orig_rhs
        guard (all (isNothing . snd) (ci_rows orig_ci))
        sem_callees <- MaybeT (pure (traverse resolveDepId (ci_table_callees orig_ci)))
        (mb_fin_ci, mb_alias, mb_check) <- finalRows $ \mismatch_ref -> case mb_fin_env of
          Nothing -> pure (Nothing, Nothing)
          Just fin_env -> do
            raw_fin_rhs <- MaybeT (pure (lookupVarEnv fin_env actual))
            let (mb_alias, eff_fin_rhs) = resolveForwardCseAlias fin_env actual raw_fin_rhs
                exp_brs = [applyRow eq ph_tc | (eq, _) <- ci_rows orig_ci]
            f_ci <- compileIndexedCore False fin_env resolveTable' Nothing (Just (Just mismatch_ref, exp_brs)) actual eff_fin_rhs
            guard (all (isNothing . snd) (ci_rows f_ci))
            pure (Just f_ci, mb_alias)
        fin_callees <- MaybeT (pure (traverse resolveDepId (maybe [] ci_table_callees mb_fin_ci)))
        let all_sem_callees = nubBy sameId (sem_callees ++ fin_callees)
        pure (orig_ci, (mb_fin_ci, mb_alias, mb_check), all_sem_callees, ph_tc)
      let peer_names = [idName old | (old, _, _) <- group]
          scc_callees = nubBy sameId (concat [cs | (_, _, cs, _) <- compiled])
      hs_list <- flip traverse (zip group compiled) $ \((old, actual, _), (orig_ci, (mb_fin_ci, mb_alias, mb_check), sem_callees, _)) -> do
        let fin_w = mb_fin_ci >>= ci_mb_worker; orig_w = ci_mb_worker orig_ci
            workers = maybeToList orig_w ++ maybeToList fin_w
            base_allowed = peer_names ++ map idName (workers ++ scc_callees)
            full_allowed = base_allowed ++ maybe [] (pure . idName) mb_alias
        hs <- MaybeT $ pure $ do
          local_hs <- extDeps isExternalName old actual
          let hs = [h | h <- nubBy sameId (sem_callees ++ local_hs), not (any (sameId h) workers)]
          checkCalls mb_check base_allowed full_allowed mb_alias old actual
          pure hs
        rule_hs <- closeRuleCallees scc_tbls scc_owners (nubBy sameId (hs ++ scc_callees))
        hs <$ guard (safe actual rule_hs)
      terminating <- lift (getGblEnv >>= readTcRef . tcg_terminating)
      let orig_brs_list = [[applyRow eq ph | (eq, _) <- ci_rows orig_ci] | (orig_ci, _, _, ph) <- compiled]
          all_asserted  = all (\(old, _, _) -> idName old `elemNameSet` terminating) group
      guard (all (all validBranch) orig_brs_list)
      guard (all_asserted || checkMutualIndexedSct ph_tcs orig_brs_list)
      let tieFamilies cis =
            let raw_tcs = [ mkFamily (tyConName ph) ax_nm (ci_binders ci) (ci_res_kind ci)
                              [applyRow eq ph | (eq, _) <- ci_rows ci]
                          | ((ph, ax_nm), ci) <- zip phs cis ]
                subst_env = mkNameEnv (zip (map tyConName ph_tcs) tied_tcs)
                subst_tc tc = fromMaybe tc (lookupNameEnv subst_env (tyConName tc))
                tied_tcs = map (rebuildSourceFamilyWith subst_tc) raw_tcs
            in tied_tcs
          tied_orig = tieFamilies [orig_ci | (orig_ci, _, _, _) <- compiled]
          sameTiedMutual orig_tc fin_tc = do
            orig_ax <- MaybeT (pure (closedFamilyTyConCoAxiom_maybe orig_tc))
            fin_ax  <- MaybeT (pure (closedFamilyTyConCoAxiom_maybe fin_tc))
            let orig_brs = fromBranches (coAxiomBranches orig_ax)
                fin_brs  = fromBranches (coAxiomBranches fin_ax)
                agreesOn fam = allM (\br -> sameAfterTables (TyConApp fam (coAxBranchLHS br)) (coAxBranchRHS br))
                norm_ok = do
                  guard (not (null orig_brs) && not (null fin_brs))
                  guard =<< lift (orM (agreesOn orig_tc fin_brs) (agreesOn fin_tc orig_brs))
            if length orig_brs == length fin_brs
              then zipWithM_ sameIndexedRow orig_brs fin_brs <|> norm_ok
              else norm_ok
      -- A member whose final RHS does not compile uses its desugared rows.
      -- The other members must still agree.
      -- See Note [Certifying a checked source closure], item 1.
      when (any (\(_, (mb_fin_ci, _, _), _, _) -> isJust mb_fin_ci) compiled) $
        zipWithM_ sameTiedMutual tied_orig
          (tieFamilies [fromMaybe orig_ci mb_fin_ci | (orig_ci, (mb_fin_ci, _, _), _, _) <- compiled])
      guard (all (\tc -> tc `elem` tied_orig || public tc) (sourceEquationDatatypes tied_orig))
      pure [ (setIdDetails actual (mkClosureOwnerDetails actual tc hs), [tc], hs)
           | ((_, actual, _), hs, tc) <- zip3 group hs_list tied_orig ]

-- ---------------------------------------------------------------------------
-- Early closure pruning, export validation, Core agreement, and finalization
-- ---------------------------------------------------------------------------

earlySourceClosureEntries :: TcGblEnv -> [(Id, TyCon, [Name], [TyCon])]
earlySourceClosureEntries env =
    sortBy (\(a, _, _, _) (b, _, _, _) -> stableNameCmp (idName a) (idName b))
      [(fun, table, helpers, companions fun) | fun <- typeEnvIds (tcg_type_env env), Just (table, helpers) <- [classify fun]]
  where
    companions = companionTyConLookup (tcg_tcs env)
    classify fun = case idDetails fun of
      CheckedClosureSourceTableId name table hs | name == idName fun, isEarlyClosureTable table -> Just (table, hs)
      SourceTableId name table NominalSourceTable | name == idName fun, isEarlyClosureTable table -> Just (table, [])
      _ -> Nothing

earlyIndexedLookups :: TcGblEnv -> [(Id, TyCon)]
earlyIndexedLookups env = [(fun, table) | (fun, table, _, _) <- earlySourceClosureEntries env]

pruneUnusedIndexedLookups :: TcGblEnv -> TcM TcGblEnv
pruneUnusedIndexedLookups env = do
    direct_used <- scs_table_uses <$> readTcRef (tcg_source_check env)
    let entries = earlySourceClosureEntries env
        table_map = mkNameEnv [(tyConName table, table) | (_, table, _, _) <- entries]
        -- A used table of any kind keeps the tables that it calls.
        -- See Note [Ordinary callers of indexed tables] in GHC.Tc.Module.
        local_table nm = case lookupTypeEnv (tcg_type_env env) nm of
          Just (ATyCon tc) -> Just tc
          _                -> Nothing
        close_uses seen [] = seen
        close_uses seen (nm : rest)
          | Just tc <- lookupNameEnv table_map nm <|> local_table nm, Just callees <- sourceTableCallees tc
          , let next = [tyConName c | c <- callees, not (tyConName c `elemNameSet` seen)]
          = close_uses (extendNameSetList seen next) (next ++ rest)
          | otherwise = close_uses seen rest
        used = close_uses direct_used (nameSetElemsStable direct_used)
        unused = [entry | entry@(_, table, _, _) <- entries, not (tyConName table `elemNameSet` used)]
    if null unused then pure env else do
      let owners = mkNameSet [idName fun | (fun, _, _, _) <- unused]
          removed_tcs = [tc | (_, table, _, comps) <- unused, tc <- table : comps]
          rep_names = mapMaybe tyConRepName_maybe $
            removed_tcs ++ [DC.promoteDataCon dc | tc <- removed_tcs, dc <- tyConDataCons tc]
          rep_set = mkNameSet rep_names
          removed_names = mkNameSet $
            map tyConName removed_tcs ++ map getName (concatMap implicitTyConThings removed_tcs) ++ rep_names
          removed_tc_names = mkNameSet (map tyConName removed_tcs)
          clearThing (AnId v) | idName v `elemNameSet` owners = AnId (setIdDetails v VanillaId)
          clearThing thing = thing
          keepBind bind = not (any ((`elemNameSet` rep_set) . idName) (collectHsBindBinders CollNoDictBinders (unLoc bind)))
      pure env
        { tcg_tcs = filter (not . (`elemNameSet` removed_tc_names) . tyConName) (tcg_tcs env)
        , tcg_binds = filter keepBind (tcg_binds env)
        , tcg_type_env = mapNameEnv clearThing (filterNameEnv (not . (`elemNameSet` removed_names) . getName) (tcg_type_env env)) }

visibleClosureRuleHeads :: TcGblEnv -> TcM NameSet
visibleClosureRuleHeads env = do
    hsc <- getTopEnv
    scope <- loadRuleScope env
    liftIO $ visibleSourceRuleHeads hsc (countsForModule scope) (tcg_mod env) (tcg_src env) (tcVisibleOrphanMods env)

rewriteEarlyClosureApps :: TyConSet -> Type -> Type
rewriteEarlyClosureApps early_set = go
  where
    go (AppTy a b) = AppTy (go a) (go b)
    go (TyConApp tc tys) =
      let tys' = map go tys
      in if tc `elementOfUniqSet` early_set
           then reductionReducedType (normaliseTcAppWithFuel 2000 emptyFamInstEnvs Nominal tc tys')
           else TyConApp tc tys'
    go (FunTy af ma mult arg res) = FunTy af (go ma) (go mult) (go arg) (go res)
    go ty = ty

data TyConScan = TyConScan !TyConSet !VarSet

survivingEarlyExportedTyCons :: [TyCon] -> [Type] -> TyConSet
survivingEarlyExportedTyCons [] tys = tyConsOfTypes tys
survivingEarlyExportedTyCons early_fams tys =
    case foldl' collect (TyConScan emptyUniqSet emptyVarSet) tys of { TyConScan tcs _ -> tcs }
  where
    !early_set = mkUniqSet early_fams
    collectVar acc@(TyConScan tcs seen_vs) v
      | v `elemVarSet` seen_vs = acc
      | otherwise = collect (TyConScan tcs (extendVarSet seen_vs v)) (varType v)
    collect (TyConScan tcs seen_vs) ty@(TyConApp tc args)
      | tc `elementOfUniqSet` early_set =
          TyConScan (tcs `unionUniqSets` tyConsOfType (rewriteEarlyClosureApps early_set ty)) seen_vs
      | otherwise = foldl' collect (TyConScan (addOneToUniqSet tcs tc) seen_vs) args
    collect acc (TyVarTy v)                = collectVar acc v
    collect acc (TermAppTy f a)            = collect (collectVar acc f) a
    collect acc (TermVarTy v)              = collectVar acc v
    collect acc (DepFunTy _ v b)           = collect (collectVar acc v) b
    collect acc (AppTy a b)                = collect (collect acc a) b
    collect acc (ForAllTy ma (Bndr v _) b) = collect (collectVar (collect acc ma) v) b
    collect acc (FunTy _ ma mult a r)      = foldl' collect acc [ma, mult, a, r]
    collect acc (CastTy t _)               = collect acc t
    collect acc (ExistsTy _ v b)           = collect (collectVar acc v) b
    collect acc (DepDictTy d b)            = collect (collectVar acc d) b
    collect acc (ClassAppTy _ ts t2 t3 t4) = foldl' collect acc (ts ++ [t2, t3, t4])
    collect acc _                          = acc

checkLocalIndexedLookupExports :: TcGblEnv -> TcM ()
checkLocalIndexedLookupExports env = do
    let candidates = earlySourceClosureEntries env
    unless (null candidates) $ do
      visible <- visibleSourceMethodRules env
      rule_heads <- visibleClosureRuleHeads env
      let exported = availsToNameSet (tcg_exports env)
          type_env = tcg_type_env env
          all_early_fams = [tc | (_, table, _, comps) <- candidates, tc <- table : comps]
          exported_tycons = survivingEarlyExportedTyCons all_early_fams (exportedInterfaceTypes exported type_env)
          lookupId nm = case lookupTypeEnv type_env nm of { Just (AnId v) -> Just v; _ -> Nothing }
      for_ candidates $ \(owner, table, helpers, companions) -> do
        let name = idName owner; all_families = table : companions
            in_iface = any (`elementOfUniqSet` exported_tycons) all_families
            _ = lookupId
            local_hs = filter (\h -> nameModule_maybe h == Just (tcg_semantic_mod env)) helpers
            unexported_vals = filter (not . (`elemNameSet` exported)) (name : local_hs)
            emitErr detail = setSrcSpan (nameSrcSpan name) $
              addErr (TcRnOpenTypeEval name Nothing ("The dependent type needs this equation. " ++ detail ++ " to make it available."))
        -- See Note [Export lists and published tables] in GHC.Tc.Gen.SourceTable.
        case unexported_vals of
          missing : _ | in_iface -> emitErr ("Export " ++ occNameString (nameOccName missing))
          _ -> pure ()
        callee_owners <- traverse sourceTableOwner (fromMaybe [] (sourceTableCallees table))
        let imported_callees = [v | Just v <- callee_owners, nameModule_maybe (idName v) /= nameModule_maybe name]
        helper_ids <- catMaybes <$> traverse (\nm -> maybe (tcLookupIdMaybe nm) (pure . Just) (lookupId nm)) helpers
        for_ (find (\v -> (not (isNominalStructuralSource v) && hasSourceMethodRule visible v) || idName v `elemNameSet` rule_heads) (owner : helper_ids ++ imported_callees)) $
          \bad -> setSrcSpan (nameSrcSpan name) (addErr (TcRnRetainedQuantificationError (RetainedSourceRule (idName bad))))

exportedInterfaceTypes :: NameSet -> TypeEnv -> [Type]
exportedInterfaceTypes exported = concatMap entity_types . typeEnvElts
  where
    dcTypes dc = [varType (DC.dataConWrapId dc), varType (DC.dataConWorkId dc)]
    entity_types (AnId v) | idName v `elemNameSet` exported = [varType v]
    entity_types (AConLike (RealDataCon dc)) | DC.dataConName dc `elemNameSet` exported = dcTypes dc
    entity_types (ATyCon tc)
      | tyConName tc `elemNameSet` exported =
          tyConKind tc : maybeToList (synTyConRhs_maybe tc) ++ concatMap dcTypes (tyConDataCons tc) ++
          [ty | ax <- maybeToList (closedFamilyTyConCoAxiom_maybe tc), br <- fromBranches (coAxiomBranches ax)
              , ty <- coAxBranchRHS br : coAxBranchLHS br ++ map varType (coAxBranchTyVars br)]
      | otherwise = [ty | dc <- tyConDataCons tc, DC.dataConName dc `elemNameSet` exported, ty <- dcTypes dc]
    entity_types _ = []

finalizeEarlyClosureTypes :: Maybe [CoreBind] -> NameSet -> TypeEnv -> TypeEnv
finalizeEarlyClosureTypes mb_tidy exported type_env =
    mapNameEnv (mark_nocode_helper . update) type_env
  where
    elts = typeEnvElts type_env
    tidy_list = maybe [] stripBreakpointTicks mb_tidy
    tidy_env = mkBindEnv tidy_list
    tidy_by_name = mkNameEnv [(idName v, v) | (v, _) <- tidy_list]
    companions_of = companionTyConLookup [tc | ATyCon tc <- elts]
    early_fams = [tc | AnId v <- elts, CheckedClosureSourceTableId o t _ <- [idDetails v]
                     , o == idName v, isEarlyClosureTable t, tc <- t : companions_of v]
    iface_tys = exportedInterfaceTypes exported type_env
    iface_tycons = tyConsOfTypes iface_tys
    exported_tycons = if null early_fams then iface_tycons else survivingEarlyExportedTyCons early_fams iface_tys
    root_tables = [t | AnId v <- elts, idName v `elemNameSet` exported, Just t <- [sourceTableId_maybe v]] ++
                  [tc | ATyCon tc <- elts, tc `elementOfUniqSet` iface_tycons]
    close_callees seen [] = seen
    close_callees seen (tc : rest)
      | tyConName tc `elemNameSet` seen = close_callees seen rest
      | otherwise = close_callees (extendNameSetList seen [tyConName tc]) (fromMaybe [] (sourceTableCallees tc) ++ rest)
    reachable_tables = close_callees emptyNameSet root_tables
    closure_helper_ids = mkNameSet
      [h | AnId v <- elts, CheckedClosureSourceTableId o t hs <- [idDetails v], o == idName v
         , idName v `elemNameSet` exported || any (`elementOfUniqSet` exported_tycons) (t : companions_of v), h <- hs]
    mark_nocode_helper (AnId v)
      | isNothing mb_tidy
      , idName v `elemNameSet` closure_helper_ids || maybe False ((`elemNameSet` reachable_tables) . tyConName) (sourceTableId_maybe v)
      = AnId (setIdExported v)
    mark_nocode_helper thing = thing
    update (AnId v)
      | CheckedClosureSourceTableId owner table helpers <- idDetails v
      , owner == idName v, isEarlyClosureTable table =
          let local_hs = filter (\h -> nameModule_maybe h == nameModule_maybe owner) helpers
          in if not (any (`elementOfUniqSet` exported_tycons) (table : companions_of v)) &&
                any (not . (`elemNameSet` exported)) (owner : local_hs)
               then AnId (setIdDetails v VanillaId)
               else
                 let floated = case lookupNameEnv tidy_by_name owner of
                       Just actual -> [nm | nm <- reachable tidy_env actual, nm /= owner, isExternalName nm
                                          , nameModule_maybe nm == nameModule_maybe owner, isJust (lookupTypeEnv type_env nm)]
                       Nothing -> []
                     merged = nameSetElemsStable $ mkNameSet $
                       filter (\nm -> nm /= owner && (nameModule_maybe nm == nameModule_maybe owner || nm `hasKey` buildIdKey)) (helpers ++ floated)
                 in AnId (setIdDetails v (if null merged then SourceTableId owner table NominalSourceTable
                                                         else CheckedClosureSourceTableId owner table merged))
    update thing = thing

data StageBinds = StageBinds { sb_env :: BindEnv, sb_by_name :: NameEnv (Id, CoreExpr), sb_scope_ops :: NameSet }

mkStageBinds :: [(Id, CoreExpr)] -> StageBinds
mkStageBinds pairs = StageBinds bind_env (mkNameEnv [(idName v, p) | p@(v, _) <- reverse pairs]) $ mkNameSet
    [ idName op | s <- directScopeShapes bind_env (map fst pairs)
                , let (ren, ext) = ss_ren_ops s
                      sub_ops = maybe [] (\(sub, sext, mb_w) -> [sub, sext] ++ maybeToList mb_w) (ss_subst_ops s)
                , op <- [ren, ext] ++ sub_ops ]
  where
    bind_env = mkBindEnv pairs

validateEarlyIndexedLookups :: Bool -> [CoreRule] -> [CoreBind] -> Maybe [CoreBind] -> Maybe [CoreBind] -> TcM ()
validateEarlyIndexedLookups plugins_free rules desugared_binds mb_simplified mb_tidy = do
    env <- getGblEnv
    let candidates = earlySourceClosureEntries env
    unless (null candidates) $ do
      opts <- initSimpleOpts <$> getDynFlags
      hpc <- goptM Opt_Hpc
      let exported = availsToNameSet (tcg_exports env)
          known_tables = [(idName v, tc) | v <- typeEnvIds (tcg_type_env env), Just tc <- [sourceTableId_maybe v]]
          resolveTable v = lookup (idName v) known_tables <|> sourceTableId_maybe v
          active_rule_owners = mkNameSet
            [fn | Core.Rule{Core.ru_fn = fn, Core.ru_auto = auto, Core.ru_act = act} <- rules, not (auto || isNeverActive act)]
      visible <- visibleSourceMethodRules env
      rule_heads <- visibleClosureRuleHeads env
      build_clean <- buildListLiteralsClean visible rule_heads active_rule_owners
      let expand_stage = fst . expandBuildBinds build_clean . stripBreakpointTicks
          raw_desugared = expand_stage desugared_binds
          raw_desug_sb = mkStageBinds raw_desugared
          desug_sb = mkStageBinds (map (safeSimpleOptBind opts) raw_desugared)
          mb_simp_sb = mkStageBinds . expand_stage <$> mb_simplified
          mb_tidy_sb = mkStageBinds . expand_stage <$> mb_tidy
      for_ candidates $ \(owner, table, helpers, companions) -> do
        callee_owners <- traverse sourceTableOwner (fromMaybe [] (sourceTableCallees table))
        let name = idName owner
            imported_callees = [idName v | Just v <- callee_owners, nameModule_maybe (idName v) /= nameModule_maybe name]
            all_helpers = nameSetElemsStable (mkNameSet (helpers ++ imported_callees))
            -- The early table and its continuations name their callee tables.
            -- A local callee need not carry its table in the type environment
            -- yet, so also find the table by the callee's name.
            callee_tables = concatMap (fromMaybe [] . sourceTableCallees) (table : companions)
            named_table v = find (\tc -> sourceTableTermOcc (nameOccName (tyConName tc)) == Just (nameOccName (idName v))
                                       && nameModule_maybe (tyConName tc) == nameModule_maybe (idName v)) callee_tables
            entry_resolve v = resolveTable v <|> named_table v
        case find (`elemNameSet` active_rule_owners) (name : all_helpers) of
          Just ruled -> setSrcSpan (nameSrcSpan name) (addErr (TcRnRetainedQuantificationError (RetainedSourceRule ruled)))
          Nothing -> do
            ok <- fmap isJust $ runMaybeT $ do
              guard (plugins_free && not hpc)
              expected <- MaybeT (pure (fromBranches . coAxiomBranches <$> closedFamilyTyConCoAxiom_maybe table))
              guard (not (null expected))
              simp_sb <- MaybeT (pure mb_simp_sb)
              checkEntry exported entry_resolve expected table owner all_helpers companions raw_desug_sb desug_sb simp_sb mb_tidy_sb
            unless ok $ setSrcSpan (nameSrcSpan name) (addErr (TcRnNoSourceTable name))
      failIfErrsM
  where
    noUserIdRules v = all (\case Core.BuiltinRule{} -> True; r -> Core.isAutoRule r || isNeverActive (Core.ruleActivation r))
                          (idCoreRules v)

    lookupStage owner check_rules helpers sb = do
      (actual, rhs) <- MaybeT (pure (lookupNameEnv (sb_by_name sb) (idName owner)))
      guard (varType actual `eqType` varType owner)
      when check_rules $ do
        guard (noUserIdRules actual)
        for_ helpers $ \h -> when (nameModule_maybe h == nameModule_maybe (idName owner)) $ do
          (hv, _) <- MaybeT (pure (lookupNameEnv (sb_by_name sb) h))
          guard (noUserIdRules hv)
      pure (actual, rhs)

    checkOnlyCalls exported allow_floated allowed sb =
      let extra v = isPatErrorHelper (sb_env sb) v ||
                    (allow_floated && isFloatedConstructorHelper ((`elemNameSet` exported) . idName) (sb_env sb) v)
      in guard . hasOnlyAllowedCalls extra allowed

    hasPrefix p = any (isPrefixOf p . occNameString . nameOccName . tyConName)

    checkEntry exported resolveTable expected table owner helpers companions raw_desug desug simplified mb_tidy
      | hasPrefix "$closure:" companions || hasPrefix "$substMap:" companions = do
          let is_subst_map = hasPrefix "$substMap:" companions
          guard (length expected == 1 && length companions == (if is_subst_map then 1 else 3))
          (d_actual, d_rhs) <- lookupStage owner False helpers desug
          early_s <- MaybeT (pure (scopeFamilyInputs (sb_env desug) d_actual d_rhs))
          let exp_arity = if isJust (ss_sort early_s) then 2 * ss_arity early_s + 3 else ss_arity early_s + 2
              checkClosure sb = do
                (actual, raw_rhs) <- lookupStage owner True helpers sb
                let (mb_alias, rhs) = resolveForwardCseAlias (sb_env sb) actual raw_rhs
                for_ mb_alias (guard . noUserIdRules)
                shape <- MaybeT (pure (scopeFamilyInputs (sb_env sb) actual rhs))
                guard (sameScopeShape early_s shape)
          guard ((not is_subst_map || isNothing (ss_sort early_s)) && tyConArity table == exp_arity)
          checkClosure simplified
          for_ mb_tidy (\tidy -> when (idName owner `elemNameSet` exported) (checkClosure tidy))
      | otherwise = do
          (d_actual, d_rhs) <- lookupStage owner False helpers desug
          (_, raw_rhs) <- lookupStage owner False helpers raw_desug
          let mb_cnames = case [tc | tc <- companions, "$case:" `isPrefixOf` occNameString (nameOccName (tyConName tc))] of
                [tc] | Just ax <- closedFamilyTyConCoAxiom_maybe tc -> Just (tyConName tc, coAxiomName ax)
                _ -> Nothing
              checkIndexed check_rules allow_floated sb = do
                (actual, raw_s_rhs) <- lookupStage owner check_rules helpers sb
                let (mb_alias, rhs) = if allow_floated then resolveForwardCseAlias (sb_env sb) actual raw_s_rhs else (Nothing, raw_s_rhs)
                for_ mb_alias (guard . noUserIdRules)
                ci <- compileIndexedCore False (sb_env sb) resolveTable mb_cnames (Just (Nothing, expected)) actual rhs
                let w_names = maybe [] (pure . idName) (ci_mb_worker ci)
                checkOnlyCalls exported allow_floated (idName actual : w_names ++ maybe [] (pure . idName) mb_alias ++ helpers) sb rhs
                guard (length (ci_rows ci) == length expected)
                zipWithM_ sameIndexedRow expected [applyRow eq table | (eq, _) <- ci_rows ci]
                pure (ci_mb_worker ci)
              whenTidy act = for_ mb_tidy (\tidy -> when (idName owner `elemNameSet` exported) (act tidy))
          (do guard (null companions || (length companions == 1 && hasPrefix "$case:" companions))
              d_w <- checkIndexed False False desug
              checkOnlyCalls exported False (idName owner : maybeToList (idName <$> d_w) ++ helpers) raw_desug raw_rhs
              -- After the Simplifier only the rule checks apply.
              -- See Note [Certifying a checked source closure], item 1.
              let checkRules sb = do
                    (actual, raw_s_rhs) <- lookupStage owner True helpers sb
                    for_ (fst (resolveForwardCseAlias (sb_env sb) actual raw_s_rhs)) (guard . noUserIdRules)
              checkRules simplified
              whenTidy checkRules) <|>
            (do guard (null companions || (length companions == 1 && hasPrefix "$weaken:" companions))
                checkOnlyCalls exported False (idName owner : helpers) raw_desug raw_rhs
                checkScopeOp exported False d_actual helpers desug d_rhs
                (s_act, s_rhs) <- lookupStage owner True helpers simplified
                checkScopeOp exported True s_act helpers simplified s_rhs
                whenTidy (\t -> lookupStage owner True helpers t >>= \(t_act, t_rhs) -> checkScopeOp exported True t_act helpers t t_rhs))

    checkScopeOp exported allow_floated actual helpers sb rhs = do
      checkOnlyCalls exported allow_floated (idName actual : helpers) sb rhs
      guard (idName actual `elemNameSet` sb_scope_ops sb ||
             isJust (validStandaloneExt True sb actual rhs <|> validStandaloneExt False sb actual rhs))

    validStandaloneExt is_typed sb actual rhs = do
      (_, arg, _) <- peelScopeExtensionBinders is_typed rhs
      (idx, i_args) <- splitTyConApp_maybe (varType arg)
      let arity = if is_typed then 2 else 1
      guard (length i_args == arity)
      [c1, c2] <- pure (tyConDataCons idx)
      let (_, _, cod_raw) = splitFunTys (snd (splitForAllTyVars (varType actual)))
          (_, _, out_ty) = splitFunTys (snd (splitForAllTyVars cod_raw))
      (res_tc, r_args) <- splitTyConApp_maybe out_ty
      guard (length r_args == arity)
      let env = sb_env sb
          check_sext vc = () <$ (checkedScopeExtension is_typed env vc c1 c2 rhs <|>
                                 checkedScopeExtension is_typed env vc c2 c1 rhs)
      checkScopeRenameExtension is_typed env c1 c2 rhs <|>
        checkScopeRenameExtension is_typed env c2 c1 rhs <|>
        foldr (<|>) Nothing (map check_sext (tyConDataCons res_tc))
