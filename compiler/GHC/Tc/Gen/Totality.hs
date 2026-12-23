-- | Totality and strict positivity checks for top-level bindings and
-- algebraic datatypes.
-- See Note [Advisory totality report].
module GHC.Tc.Gen.Totality
  ( TotalityStatus (..)
  , TotalityReason (..)
  , SharedDesugar (..)
  , enableSharedPmcFlags
  , filterUserDsMessages
  , checkModuleTotality
  , checkStoredCoverage
  , ordinaryTotalityRequested
  , setTotalityVerdicts
  , copyTotalityVerdicts
  ) where

import GHC.Prelude

import GHC.Core (Alt (..), Bind (..), CoreExpr, CoreProgram, CoreRule (..), Expr (..), bindersOfBinds, maybeUnfoldingTemplate, notOrphan)
import GHC.Core.Coercion.Axiom (ClosedTyFam (..))
import GHC.Core.FamInstEnv (FamInstEnvs, filterFamInstEnvs)
import GHC.Core.FVs (exprSomeFreeVarsList)
import GHC.Core.Utils (exprIsTrivial, exprType)
import GHC.Core.Type (isNativeClosedIndexType)
import GHC.Core.Positivity
  ( DeclPositivity (..), PosFamEnv (..), assumedTrustedDepsFn, collectAllFams, compareSpanAndName
  , computeDatatypeSccs, dictReachesOpaque, findNonPositiveDatatypes, isAlgOrClassTyCon, isProjectingFamily, mkFamReachCache
  , nonPositiveEquation
  , tyConPositivity )
import GHC.Core.Predicate (isDictTy)
import GHC.Core.Rules (RuleBase, RuleEnv (..), emptyRuleEnv, getRules)
import GHC.Core.Rules.Trust (bootRuleUnit, ruleReach, trustedClosedRule)
import GHC.Core.TyCon (TyCon, closedTypeFamily_maybe, isClassTyCon, tyConName)
import GHC.Data.Graph.Directed (Node (..), SCC (..), flattenSCC, stronglyConnCompFromEdgedVerticesUniq)
import GHC.Data.Maybe (MaybeErr (..))
import GHC.Driver.Config (initSimpleOpts)
import GHC.Driver.Config.Diagnostic (initDiagOpts)
import GHC.Driver.DynFlags
  ( DumpFlag (Opt_D_dump_totality), GeneralFlag (Opt_LogicalTotalityScope, Opt_WriteTotality), WarningFlag (..)
  , ghcMode, gopt, initPromotionTickContext, isOneShot, targetPlatform, wopt )
import GHC.Driver.Env
  ( HscEnv (..), hscEPS, hscUpdateFlags, hsc_HUG, hsc_all_home_unit_ids
  , hsc_home_unit, hsc_unit_env, hsc_units, hugRuleInterfacesBelow, hugRulesBelow, lookupType )
import GHC.Driver.Plugins (mapPlugins, totalityCheckPlugin)
import GHC.Hs (ForeignDecl (ForeignImport, fd_name), locA)
import GHC.HsToCore.Errors.Types (DsMessage (..), TrustedSubject (..))
import GHC.Iface.Env (lookupNameCache)
import GHC.Iface.Load (findAndReadIface, importDecl)
import GHC.Iface.RuleScope (countedRules, loadRuleScopeIO)
import GHC.Iface.Syntax (IfaceDecl (IfaceId, ifIdTotality, ifName))
import GHC.Platform (platformWordSizeInBits)
import GHC.Tc.Gen.SourceTable (sourceRuleOwners)
import GHC.Tc.Reuse.State (addCoreForm, countedFamInsts, isStorableCheck)
import GHC.Tc.Gen.Totality.Dict
  ( acyclicDictEnv, buildLocalDFunSummary, computeModuleDictFootprints
  , defaultMethodSelections, dfunPositivityReason, extractLocalDFun, extractLocalDefault
  , extractLocalScWrapper, resolveLocalDictOps )
import GHC.Tc.Gen.Totality.Scan
  ( SharedDesugar (..), bindingCallees, collectTopBindings, compareTopBinding
  , completeMatchNames, desugarBinding, desugarEvBinds, enablePmcFlags
  , enableSharedPmcFlags, filterUserDsMessages, needsPrivateDesugar, occurrenceSpan
  , prepareSharedDesugar, scanBindForTotality )
import GHC.Tc.Gen.Totality.SizeSummary (inferSccSizeSummaries)
import GHC.Tc.Gen.Totality.Subterm (sameInductiveScc)
import GHC.Tc.Gen.Totality.Types
import GHC.Tc.Gen.Totality.Walk (analyseUnit, isLocalNode)
import GHC.Tc.Types
  ( TcGblEnv (..), TotalityCheckCtx (..), TotalityCheckPlugin (..)
  , TotalityPluginResult (..), tcVisibleOrphanMods )
import qualified GHC.Tc.Types as TcTypes (TotalityBinding (..))
import GHC.Tc.Utils.Monad (initIfaceLoad)
import GHC.Types.Basic (SourceTableOrigin (NominalSourceTable))
import GHC.Types.Error (Messages, addMessage, emptyMessages)
import GHC.Types.Id
  ( Id, globaliseId, idCoreRules, idDetails, idInfo, idName, idType
  , isDFunId, isDataConId_maybe, isWithheldBodyId, modifyIdInfo, realIdUnfolding )
import GHC.Types.Id.Info (IdDetails (..), setTotalityInfo, totalityInfo)
import GHC.Types.InlinePragma (isNeverActive)
import GHC.Types.Name
  ( Name, getName, getOccName, isDefaultMethodOcc, isDerivedOccName, isExternalName
  , isWiredInName, nameModule_maybe, nameSrcSpan, nameUnique, sourceTableTermOcc
  , uninterpretedTermOcc, wiredInNameTyThing_maybe )
import GHC.Types.Name.Cache (NameCache (..), lookupOrigNameCache)
import GHC.Types.Name.Env
  ( NameEnv, elemNameEnv, emptyNameEnv, extendNameEnv, extendNameEnvList
  , isEmptyNameEnv, lookupNameEnv, mkNameEnv, nonDetNameEnvElts )
import GHC.Types.Name.Ppr (mkNamePprCtx)
import GHC.Types.Name.Set
  ( NameSet, elemNameSet, emptyNameSet, extendNameSet, extendNameSetList
  , isEmptyNameSet, mkNameSet, unionNameSet, unitNameSet )
import GHC.Types.SourceFile (isHsBootOrSig)
import GHC.Types.SrcLoc (GenLocated (..), SrcSpan (..), isGeneratedSrcSpan, srcSpanStartCol, srcSpanStartLine)
import GHC.Types.Totality
  ( DFunFieldTotality (..), ReasonKind (..), SizeSummary
  , TotalityAssumptions (..), TotalityInfo (..), TotalityProvenance (..)
  , TotalityVerdict (..), dfunFieldWholeVerdict, emptyTotalityAssumptions
  , fillStrippedAssumptions, isEmptyTotalityAssumptions
  , mergeTotalityAssumptions, mergeTotalityProv, mkPluginTotalityProv
  , pprTotalityAssumptions, totalityFunWithSummaries
  , totalityInfoHasPendingBoot, trustedAssumptions )
import GHC.Types.TyThing (TyThing (..))
import GHC.Types.TypeEnv (TypeEnv, extendTypeEnv, lookupTypeEnv)
import GHC.Types.Unique.FM (lookupUFM, nonDetEltsUFM)
import GHC.Types.Unique.Set (emptyUniqSet, nonDetEltsUniqSet)
import GHC.Types.Var (TerminationMode (..), Var, isCoVar, isId, varTermMode)
import GHC.Types.Var.Env (VarEnv, emptyVarEnv, extendVarEnv, extendVarEnvList, lookupVarEnv)
import GHC.Types.Var.Set (VarSet, elemVarSet, emptyVarSet, extendVarSet, extendVarSetList, mkVarSet, unitVarSet)
import GHC.Unit.External (ExternalPackageState (..), PackageIfaceTable)
import GHC.Unit.Home (homeUnitId)
import qualified GHC.Unit.Home.Graph as HUG
import GHC.Unit.Home.ModInfo (hm_details, hm_iface)
import GHC.Unit.Module (Module, getModuleInstantiation, isHoleModule, isInteractiveModule, mkModule, moduleName, moduleUnit, moduleUnitId, toUnitId)
import GHC.Unit.Module.Deps (ImportAvails (..), dep_finsts)
import GHC.Unit.Module.Env
  ( ModuleEnv, ModuleSet, elemModuleSet, emptyModuleEnv, extendModuleEnv, extendModuleEnvList
  , lookupInstalledModuleEnv, lookupModuleEnv, mapModuleEnv, mkModuleSet )
import GHC.Unit.Module.ModDetails (md_types)
import GHC.Unit.Module.ModIface (ModIface, mi_decls, mi_deps, mi_hsc_src, mi_module)
import GHC.Unit.State (UnitState)
import GHC.Unit.Types (GenWithIsBoot (..), IsBootInterface (..))
import GHC.Utils.Error (mkMsgEnvelope)
import GHC.Utils.Logger (DumpFormat (FormatText), logHasDumpFlag, putDumpFileMaybe')
import GHC.Utils.Outputable
import GHC.Utils.Panic (GhcException (Signal))

import Control.Concurrent.MVar (readMVar)
import Control.DeepSeq (rnf)
import Control.Exception (bracket, catch, evaluate, throwIO)
import Control.Monad (foldM, forM_, unless, void, when)
import Data.Char (isSpace)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (sortBy)
import qualified Data.List as List
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing)
import Data.Ord (comparing)
import qualified Data.Set as Set

{- Note [Advisory totality report]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
GHC Proposal #378 (Section 4.10) keeps Haskell partial by default. Type
conversion, proof erasure, and module interfaces do not assume termination.
At the same time, authors of proofs and indexed programs want local feedback
on strict positivity and whether a function is total; see GHC Proposal #378
(§4.13) and Casinghino, Sjöberg and Weirich (POPL 2014).

These opt-in controls drive checkModuleTotality (none enabled by -Wall or
-XDependentTypes):
  1. -ddump-totality dumps one line per user binding (plus any non-positive
     local datatypes) through GHC's standard dump logger. It never fails
     compilation, even under -Werror.
  2. -Wnon-positive-datatypes emits DsNonPositiveDatatype warnings on user
     data, newtype and class declarations that contain a non-strictly-positive
     recursive occurrence (including mutual recursion, type families and
     expanded synonyms).
  3. -Wnon-total-bindings emits DsNonTotalBinding warnings on user top-level
     bindings that are classified as unknown (not verified as total, not
     total assuming TERMINATING, and not annotated with a PARTIAL pragma).
  4. -Wterminating-pragmas is a standalone opt-in audit flag that emits
     DsAssumedTermination warnings on user top-level bindings that carry a
     TERMINATING pragma or rely transitively on one.
  5. The warning group -Wnon-total (formerly -Wtotality, now deprecated)
     enables -Wnon-positive-datatypes and -Wnon-total-bindings, so
     -Werror=non-total rejects non-positive datatypes and unannotated
     non-total bindings while respecting explicit PARTIAL and TERMINATING
     pragmas.
  6. Per-binding {-# TOTAL f #-} and {-# PARTIAL f #-} pragmas; see
     Note [The TOTAL and PARTIAL pragmas].

With -ftotality-scope=logical, the global binding verdict flags do not
request this analysis. Datatype positivity warnings still run. An explicit
TOTAL pragma or a transitive assumption audit still uses the whole-module
analysis. Dictionary, rewrite rule and boot-interface dependencies are
resolved before classification. A scoped build records ordinary verdicts
only for the explicit TOTAL targets.

The logical declaration check runs separately. Its result evidence describes
the premises declared by the signature and is independent of this scan.

None of these flags alter Core conversion, simplifier rules, or .hi files.
-fwrite-totality records the verdicts in the interface; see
Note [Totality verdicts in interfaces].

A binding is total when, for all finite total arguments, its evaluation to
weak head normal form terminates without an exception and gives a total
value. A function argument is total when it maps total inputs to total
outputs (Danielsson, Hughes, Jansson and Gibbons, "Fast and Loose Reasoning
is Morally Correct", POPL 2006). So `apply f x = f x` is total relative to
`f`. The check does not check productivity: `ones = 1 : ones` is not total.

A binding is `total` when it is covered, its desugared Core meets the
obligations of Note [Totality of desugared Core] in GHC.Tc.Gen.Totality.Walk, and its recursion passes
the size-change test. A binding that has no other failure but relies on one
or more TERMINATING pragmas (directly or transitively) is
`total assuming TERMINATING`, listing the assumed functions deterministically.
Otherwise it is `unknown`, with one primary reason ('TotalityReason'). The
reasons have a fixed precedence ('reasonRank'), and among reasons of the
same rank the first one in Core order wins, so the report is deterministic.

The checker classifies every binding of the module, including generated
ones such as record selectors, because user bindings call them. It reports
only user-written bindings.

Why recompute the call graph?
Type inference breaks binding cycles at explicit type signatures (see
Note [Polymorphic recursion] in GHC.Hs.Binds). A signed function in the
zonked AST therefore sits in its own singleton AbsBinds even when it calls
or is called by another top-level function. checkModuleTotality takes the
callees of each binding from the free variables of its desugared Core and
recomputes strongly connected components across all top-level bindings.

Why run pattern-match coverage privately?
In default compilations without -Wincomplete-patterns, the desugarer skips
exhaustiveness warnings in GHC.HsToCore.Pmc.reportWarnings. Conversely,
enabling -Wincomplete-patterns globally would fail under -Werror. Function
desugarBinding runs GHC's pattern-match checker on each binding in a private
DsM state with incomplete-pattern flags enabled and inspects the resulting
DsMessages in memory without emitting warnings. The same run gives the Core
that the classifier inspects.

The private check enables every exhaustiveness flag that GHC has for a match
context ('exhaustiveWarningFlag' in GHC.HsToCore.Pmc.Utils), including
-Wincomplete-patterns-rec-upd for record updates. It also removes the
COMPLETE sets of the module and of its imports ('ds_complete_matches'). GHC
does not verify a COMPLETE pragma, so the pragma is not evidence: with
`{-# COMPLETE A #-}` on `data T = A | B`, `f A = Zero` fails on `B`. The
check still knows the constructors of every data type
('vanillaCompleteMatchTC' in GHC.HsToCore.Pmc.Solver). A match on a pattern
synonym is then always incomplete.

When the check covers a binding, the `patError` calls in its Core are
unreachable, but only if the checker ran on every match of the binding
('allMatchesChecked'): it skips generated matches and some contexts.
Otherwise `patError` is an ordinary bottoming call.
-}

{- Note [The TOTAL and PARTIAL pragmas]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Under DependentTypes, two per-binding pragmas complement {-# TERMINATING f #-}:

  * {-# TOTAL f #-} requires GHC to verify that f is total without relying on
    any TERMINATING pragma (directly or transitively). If f is classified as
    unknown or total assuming TERMINATING, GHC emits a compile error
    ('DsTotalPragmaFailed'), even when -Wnon-total and -Wnon-total-bindings
    are off.
  * {-# PARTIAL f #-} declares that f is intentionally partial. It suppresses
    -Wnon-total-bindings on f itself, while keeping f's actual verdict
    unchanged (not certified for type-level reduction, and recorded as
    non-total for callers and under -fwrite-totality). A caller annotated
    with {-# TOTAL g #-} that calls f still fails totality checking.

The renamer accepts both pragmas only at top level and records their names in
'tcg_total' and 'tcg_partial'. The interface always has the verdict of a function with a TOTAL
pragma. So an importer can use it without -fwrite-totality. A PARTIAL pragma alters no interface.
-}

{- Note [The TRUSTED pragma]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Under DependentTypes, @{-# TRUSTED ... #-}@ marks an explicit totality or
positivity trust boundary without proving totality or strict positivity. It
has three forms:

  1. Per-binding (@{-# TRUSTED f #-}@): lets a top-level function or foreign
     import @f@ whose body cannot be verified (for example FFI, unsafe
     operations, or external primitives) be treated as total assuming
     @TRUSTED ('f')@, unless @f@ also carries @{-# PARTIAL f #-}@.
  2. Per-datatype (@{-# TRUSTED T #-}@): lets a local algebraic datatype @T@
     bypass strict positivity rejection while recording @T@ in
     'tcg_trusted_tcs' (and @ifAssumedTrusted = True@ in 'IfaceData'). Any
     datatype or function that depends on @T@ (directly, through a datatype
     field, through pattern matching or construction, or through a coercion
     cast) inherits @TRUSTED ('T')@.
  3. Whole-module (@module M {-# TRUSTED #-} (...) where@): recorded in
     'tcg_module_trusted'. Uniformly marks every top-level value binding,
     foreign import, default method, and local dictionary function in @M@
     (except bindings explicitly marked @{-# PARTIAL f #-}@) as total assuming
     @TRUSTED@. For datatypes, it uses a hybrid rule: any algebraic datatype
     in @M@ that fails strict positivity bypasses @-Wnon-positive-datatypes@
     and is added to 'tcg_trusted_tcs' (and serialized with
     @ifAssumedTrusted = True@), while genuinely strictly-positive datatypes
     remain clean and do not taint callers.

Because 'checkModuleTotality' discovers non-positive datatypes in a
@{-# TRUSTED #-}@ module after 'tcDataDefn' ties the 'TyCon'/'DataCon' knot,
local trusted datatypes are tracked in 'tcg_trusted_tcs' rather than by
mutating 'TyCon' after the knot. 'GHC.Iface.Make' reads 'tcg_trusted_tcs' when
setting 'ifAssumedTrusted', and 'GHC.IfaceToCore' sets 'algTcAssumedTrusted'
inside its knot when loading imported interfaces.

All @TRUSTED@ assumptions are strictly tracked: @{-# TOTAL f #-}@ fails when
@f@ or any transitive callee or datatype relies on @TERMINATING@ or @TRUSTED@,
and @GHC.CoreToStg@ never erases proof calls with 'VerdictTotalAssuming'.
@-Wtrusted-pragmas@ ('DsAssumedTrusted', @GHC-92845@) reports @TRUSTED@
modules, datatypes, bindings, and downstream callers; the standalone opt-in
group @-Wtotality-pragmas@ enables @-Wterminating-pragmas@ and
@-Wtrusted-pragmas@ together so @-Werror=totality-pragmas@ enforces zero
unchecked pragmas.
-}

{- Note [Sharing desugaring with totality checking]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Running 'desugarBinding' on every top-level binding repeats desugaring and
pattern-match coverage checking (PMC) across the whole module, more than
doubling compile time on pattern-heavy proof modules when totality checking
or -fwrite-totality is enabled.

When 'GHC.HsToCore.deSugar' knows that binding totality checking will run, it
enables the four exhaustiveness warning flags ('enableSharedPmcFlags') during
the single main 'initDs' pass (leaving rewrite rules and HPC flags untouched
so module Core is unchanged), filters out any newly enabled exhaustiveness
warnings from the user-facing messages ('filterUserDsMessages'), and passes
the resulting Core pairs and raw desugarer messages to 'checkModuleTotality'
in 'SharedDesugar'.

For each top-level binding @tb@, 'checkModuleTotality' reuses the shared Core
pair directly without calling 'initDs' when all six conditions hold:
  1. The shared desugar pass had no intrinsic desugaring errors and no
     incomplete-pattern diagnostic (including inside generated @SkipPmc@
     matches, checked in-place by 'pmcMatchesTotalityOnly' or discharged
     syntactically by 'isSyntacticallyExhaustiveMatches'). No COMPLETE
     pragma ruled out a possible input.
     See Note [COMPLETE dependencies in shared coverage] in GHC.HsToCore.Pmc.Solver.
  2. @-fhpc@ is off.
  3. Either @-fenable-rewrite-rules@ is off, or @tb@ contains no list literal
     or list comprehension ('bs_list_rewrite' in 'scanBindForTotality').
  4. No incomplete-pattern diagnostic overlaps @tb@'s source span.
  5. @tb@'s patterns match no pattern synonym and no constructor/TyCon covered
     by any local or imported @COMPLETE@ pragma ('bs_uses_complete' in
     'scanBindForTotality').
  6. @tb@'s shared Core RHS does not reference any non-top-level helper binder
     emitted by the shared desugar pass (such as a @PatBind@ tuple scrutinee
     or shared monomorphic worker).

Any binding that fails one of these conditions falls back to private
'desugarBinding' (which clears 'ds_complete_matches', disables rewrite rules,
and unsets overlap and redundant-bang warnings), preserving exact verdicts and
diagnostics while skipping duplicate desugaring and PMC for the common case.
-}

-- | Whether ordinary binding analysis is needed for flags alone. Explicit
-- TOTAL pragmas can also require the analysis. See Note [Advisory totality report].
ordinaryTotalityRequested :: HscEnv -> Bool
ordinaryTotalityRequested hsc =
  wopt Opt_WarnTerminatingPragmas dflags
  || wopt Opt_WarnTrustedPragmas dflags
  || (not (gopt Opt_LogicalTotalityScope dflags)
      && (logHasDumpFlag (hsc_logger hsc) Opt_D_dump_totality
          || wopt Opt_WarnNonTotalBindings dflags
          || gopt Opt_WriteTotality dflags))
  where
    dflags = hsc_dflags hsc

-- | Check candidates that a later totality check could not get from the
-- shared desugaring. See Note [Coverage of stored definitions] in GHC.Tc.Reuse.Store.
checkStoredCoverage :: HscEnv -> TcGblEnv -> IO ()
checkStoredCoverage hsc_env tcg_env = forM_ (tcg_reuse tcg_env) $ \st -> do
  eps <- hscEPS hsc_env
  let this_mod = tcg_semantic_mod tcg_env
      pmc_env = hscUpdateFlags enablePmcFlags hsc_env
      local_complete = tcg_complete_match_env tcg_env
      names = completeMatchNames (local_complete ++ eps_complete_matches eps)
      needs_check bind = not (null local_complete)
                      || needsPrivateDesugar (hsc_dflags hsc_env)
                           (scanBindForTotality True (hsc_dflags pmc_env) names bind)
  forM_ (collectTopBindings this_mod (tcg_binds tcg_env)) $ \tb ->
    when (maybe False needs_check (tbOuterBind tb)) $ do
      wanted <- isStorableCheck st this_mod (tbName tb)
      when wanted $ void (privateBindingCore pmc_env tcg_env tb)

-- | A private check also tests whether GHC can store this definition.
-- See Note [Coverage of stored definitions] in GHC.Tc.Reuse.Store.
privateBindingCore :: HscEnv -> TcGblEnv -> TopBinding -> IO BindingCore
privateBindingCore pmc_env tcg_env tb = do
  bc <- desugarBinding pmc_env tcg_env tb
  forM_ (tcg_reuse tcg_env) $ \st ->
    unless (bc_checked bc) $
      addCoreForm st (tbName tb) (Left "the private coverage check failed")
  pure bc

-- | Analyze local datatypes and zonked top-level bindings, dumping totality
-- output when @-ddump-totality@ is set, and return any requested
-- @-Wnon-positive-datatypes@, @-Wnon-total-bindings@, or
-- @-Wterminating-pragmas@ warnings, any @TOTAL@ pragma failures, and, under
-- @-fwrite-totality@, the verdicts to record.
-- See Note [Advisory totality report], Note [The TOTAL and PARTIAL pragmas],
-- Note [Sharing desugaring with totality checking], and
-- Note [Totality verdicts in interfaces].
checkModuleTotality
  :: HscEnv -> TcGblEnv -> Maybe SharedDesugar
  -> IO (Messages DsMessage, NameEnv TotalityInfo)
checkModuleTotality hsc_env tcg_env mb_shared = do
  let dflags           = hsc_dflags hsc_env
      logger           = hsc_logger hsc_env
      this_mod         = tcg_semantic_mod tcg_env
      ptc              = initPromotionTickContext dflags
      name_ppr_ctx     = mkNamePprCtx ptc (hsc_unit_env hsc_env) (tcg_rdr_env tcg_env)
      diag_opts        = initDiagOpts dflags
      all_scope        = not (gopt Opt_LogicalTotalityScope dflags)
      want_dump        = all_scope && logHasDumpFlag logger Opt_D_dump_totality
      want_non_pos     = wopt Opt_WarnNonPositiveDatatypes dflags
      want_non_total   = all_scope && wopt Opt_WarnNonTotalBindings dflags
      want_terminating = wopt Opt_WarnTerminatingPragmas dflags
      want_trusted     = wopt Opt_WarnTrustedPragmas dflags
      record_all       = all_scope && gopt Opt_WriteTotality dflags
      mod_trusted_span = tcg_module_trusted tcg_env
      mod_trusted      = isJust mod_trusted_span

  eps <- hscEPS hsc_env
  asserted <- readIORef (tcg_terminating tcg_env)
  required_total <- readIORef (tcg_total tcg_env)
  declared_partial <- readIORef (tcg_partial tcg_env)
  trusted <- readIORef (tcg_trusted tcg_env)
  explicit_trusted_tcs <- readIORef (tcg_trusted_tcs tcg_env)
  funext_proofs <- map snd . reverse <$> readIORef (tcg_funext_proofs tcg_env)
  -- See Note [Family instances that count for a reused definition] in GHC.Tc.Reuse.State.
  pkg_fam_insts <- countedFamInsts (tcg_reuse tcg_env) (eps_fam_inst_env eps)
  let want_total_pragmas = not (isEmptyNameSet required_total)
  let units         = hsc_units hsc_env
      fam_envs      = (pkg_fam_insts, tcg_fam_inst_env tcg_env)
      is_source_imp = sourceImported tcg_env
  local_pos_env <- mkPosFamEnv hsc_env tcg_env fam_envs is_source_imp (tcg_tcs tcg_env)
  let raw_local_non_pos = findNonPositiveDatatypes local_pos_env fam_envs this_mod explicit_trusted_tcs (tcg_tcs tcg_env)
      trusted_tcs
        | mod_trusted = explicit_trusted_tcs `unionNameSet` mkNameSet (map tyConName raw_local_non_pos)
        | otherwise   = explicit_trusted_tcs
      local_non_pos
        | mod_trusted = []
        | otherwise   = raw_local_non_pos
      non_pos_tcs   = filter isUserTyCon local_non_pos
  when (mod_trusted && not (null raw_local_non_pos)) $
    writeIORef (tcg_trusted_tcs tcg_env) trusted_tcs
  let local_tc_fam_cache = mkFamReachCache local_pos_env fam_envs (tcg_tcs tcg_env)
      local_tc_assumed_trusted = assumedTrustedDepsFn local_tc_fam_cache fam_envs trusted_tcs (tcg_tcs tcg_env)
      assumed_trusted_tcs =
        [ (tc, deps)
        | tc <- sortBy (\a b -> compareSpanAndName (nameSrcSpan (tyConName a)) (tyConName a)
                                                   (nameSrcSpan (tyConName b)) (tyConName b))
                       (filter (\tc -> isUserTyCon tc && isAlgOrClassTyCon tc) (tcg_tcs tcg_env))
        , let deps = local_tc_assumed_trusted tc
        , not (null deps)
        ]

  (all_results, verdicts, funext_failures) <-
    if ordinaryTotalityRequested hsc_env || want_total_pragmas || not (null funext_proofs)
      then do
        let home_uid = homeUnitId (hsc_home_unit hsc_env)
            this_key = GWIB (moduleName (tcg_mod tcg_env)) NotBoot
        home_rules <- hugRulesBelow hsc_env home_uid this_key
        home_ifaces <- hugRuleInterfacesBelow hsc_env home_uid this_key
        let tops           = sortBy compareTopBinding (collectTopBindings this_mod (tcg_binds tcg_env))
            pmc_hsc_env    = hscUpdateFlags enablePmcFlags hsc_env
            pmc_dflags     = hsc_dflags pmc_hsc_env
            opts           = initSimpleOpts pmc_dflags
            complete_names     = completeMatchNames (tcg_complete_match_env tcg_env ++ eps_complete_matches eps)
            has_local_complete = not (null (tcg_complete_match_env tcg_env))
        ev_binds <- desugarEvBinds pmc_hsc_env tcg_env
        let base_top_set   = mkNameSet (map tbName tops ++ map (idName . fst . fst) ev_binds)
            shared_ctx     = prepareSharedDesugar dflags pmc_dflags opts base_top_set has_local_complete complete_names <$> mb_shared
            get_core tb    = case shared_ctx >>= (\f -> f tb) of
              Just bc -> pure bc
              Nothing -> privateBindingCore pmc_hsc_env tcg_env tb
        cores <- mapM get_core tops
        rule_scope <- loadRuleScopeIO hsc_env tcg_env
        eps_now <- hscEPS hsc_env
        let rule_env = emptyRuleEnv
              { re_home_rules    = home_rules
              , re_eps_rules     = countedRules rule_scope (eps_rule_base eps_now)
              , re_visible_orphs = tcVisibleOrphanMods tcg_env
              }
            ev_entries =
              [ ( TopBinding
                    { tbPolyId    = b
                    , tbName      = idName b
                    , tbSpan      = nameSrcSpan (idName b)
                    , tbOuterBind = Nothing
                    , tbUser      = False
                    }
                , BindingCore
                    { bc_coverage = Nothing
                    , bc_checked  = True
                    , bc_pairs    = [(b, rhs)]
                    , bc_large_step = large
                    }
                )
              | ((b, rhs), large) <- ev_binds
              ]
            raw_entries  = zip tops cores ++ ev_entries
            rule_heads   = untrustedRuleHeads hsc_env tcg_env
            is_rewritten = mkUntrustedRulePredicate units this_mod rule_heads rule_env raw_entries
            is_rule_head v = idName v `elemNameSet` rule_heads || is_rewritten v
            raw_universe = nonDetEltsUniqSet $
              foldl' (\acc (_, bc) -> foldl' (\a (_, rhs) -> coreTyConsInto a rhs) acc (bc_pairs bc))
                     emptyUniqSet raw_entries
        pos_env <- mkPosFamEnv hsc_env tcg_env fam_envs is_source_imp (tcg_tcs tcg_env ++ raw_universe)
        let fam_cache    = mkFamReachCache pos_env fam_envs raw_universe
            scc_env      = computeDatatypeSccs pos_env fam_cache fam_envs raw_universe
            home_envs    = declaringFamEnvs this_mod fam_envs home_ifaces (eps_PIT eps_now)
            positivity_fn = tyConPositivity pos_env fam_cache fam_envs (home_envs . tyConName) this_mod
                              trusted_tcs (mkNameSet (map tyConName local_non_pos)) scc_env raw_universe
            non_pos_fn tc = positivity_fn tc == NonPositiveDecl
            dfun_reasons  = mkNameEnv
              [ (idName b, r)
              | (_, bc) <- raw_entries
              , (b, _) <- bc_pairs bc
              , isDFunId b
              , Just r <- [dfunPositivityReason positivity_fn (dictReachesOpaque pos_env fam_cache fam_envs (home_envs . tyConName)) b]
              ]
            assumed_trusted_fn = assumedTrustedDepsFn fam_cache fam_envs trusted_tcs raw_universe
            same_scc_fn  = sameInductiveScc pos_env fam_cache fam_envs non_pos_fn scc_env
            cast_reason   = mkCastReason fam_cache fam_envs non_pos_fn
                              (nonPositiveEquation pos_env fam_cache fam_envs home_envs non_pos_fn raw_universe) raw_universe
            cast_assumed_trusted = mkCastAssumedTrusted fam_cache fam_envs assumed_trusted_fn raw_universe
            is_bad_co     = isJust . cast_reason
            raw_dfuns   = mkNameEnv
              [ (idName b, ldf)
              | (_, bc) <- raw_entries
              , (b, rhs) <- bc_pairs bc
              , not (is_rule_head b), not (bc_large_step bc)
              , Just ldf <- [extractLocalDFun is_bad_co b rhs]
              ]
            local_dms   = mkNameEnv
              [ (idName b, ldm)
              | (_, bc) <- raw_entries
              , isNothing (bc_coverage bc)
              , bc_checked bc
              , (b, rhs) <- bc_pairs bc
              , not (is_rule_head b), not (bc_large_step bc)
              , Just ldm <- [extractLocalDefault is_bad_co b rhs]
              ]
            ev_env      = acyclicDictEnv
              ([ pair | (pair, False) <- ev_binds ] ++
               [ (b, rhs)
               | (tb, bc) <- zip tops cores
               , not (tbUser tb), not (bc_large_step bc)
               , (b, rhs) <- bc_pairs bc
               , not (isDFunId b)
               , isDictTy (idType b)
               ])
            resolve_bc bc = bc
              { bc_pairs =
                  [ (b, resolveLocalDictOps is_bad_co is_rule_head ev_env raw_dfuns local_dms rhs)
                  | (b, rhs) <- bc_pairs bc
                  ]
              }
            entries     = [ (tb, resolve_bc bc) | (tb, bc) <- raw_entries ]
            local_dfuns = mkNameEnv
              [ (idName b, ldf)
              | (_, bc) <- entries
              , (b, rhs) <- bc_pairs bc
              , not (is_rule_head b), not (bc_large_step bc)
              , Just ldf <- [extractLocalDFun is_bad_co b rhs]
              ]
            top_set  = mkNameSet (map (tbName . fst) entries)
            nodes    = [ DigraphNode e (tbName tb) (bindingCallees top_set bc)
                       | e@(tb, bc) <- entries ]
            sccs     = stronglyConnCompFromEdgedVerticesUniq nodes
            local_sc_wrappers = mkNameEnv
              [ (idName b, lsw)
              | AcyclicSCC (_, bc) <- sccs
              , isNothing (bc_coverage bc)
              , bc_checked bc
              , (b, rhs) <- bc_pairs bc
              , not (isDFunId b)
              , not (is_rule_head b), not (bc_large_step bc)
              , Just lsw <- [extractLocalScWrapper is_bad_co b rhs]
              ]
        resolved_boot_infos <-
          resolveBootVerdicts hsc_env tcg_env eps_now units rule_heads rule_env is_source_imp ev_env entries
        let imported_totality v =
              fromMaybe (totalityInfo (idInfo v)) (lookupNameEnv resolved_boot_infos (idName v))
            dict_footprints = computeModuleDictFootprints this_mod is_rule_head is_source_imp imported_totality sccs
            effective_trusted
              | mod_trusted =
                  trusted `unionNameSet`
                    mkNameSet
                      [ tbName tb
                      | (tb, _) <- raw_entries
                      , not (tbName tb `elemNameSet` declared_partial)
                      ]
              | otherwise = trusted
            ctx      = ClassifyCtx
              { cc_this_mod  = this_mod
              , cc_word_bits = platformWordSizeInBits (targetPlatform dflags)
              , cc_fam_envs  = fam_envs
              , cc_non_pos   = non_pos_fn
              , cc_dfun_reason = lookupNameEnv dfun_reasons . idName
              , cc_assumed_trusted_deps = assumed_trusted_fn
              , cc_same_scc  = same_scc_fn
              , cc_cast_reason = cast_reason
              , cc_cast_assumed_trusted = cast_assumed_trusted
              , cc_rule_heads = rule_heads
              , cc_rewritten  = is_rewritten
              , cc_source_import = is_source_imp
              , cc_imported_totality = imported_totality
              , cc_asserted   = asserted
              , cc_trusted    = effective_trusted
              , cc_declared_partial = declared_partial
              , cc_certified  = \n -> case lookupTypeEnv (tcg_type_env tcg_env) n of
                  Just (AnId v) | SourceTableId {} <- idDetails v -> True
                  _                                               -> False
              , cc_ev_env      = ev_env
              , cc_local_dfuns = local_dfuns
              , cc_local_sc_wrappers = local_sc_wrappers
              , cc_dict_footprints = dict_footprints
              , cc_funext_proofs = mkNameSet (map fst funext_proofs)
              }
            raw_plugins = catMaybes (mapPlugins (hsc_plugins hsc_env) totalityCheckPlugin)
            trusted_fords =
              [ ( TopBinding
                    { tbPolyId    = f_id
                    , tbName      = idName f_id
                    , tbSpan      = locA loc
                    , tbOuterBind = Nothing
                    , tbUser      = True
                    }
                , if idName f_id `elemNameSet` declared_partial
                    then NotTotal DeclaredPartial
                    else TotalAssuming (trustedAssumptions [idName f_id])
                )
              | L loc (ForeignImport { fd_name = L _ f_id }) <- tcg_fords tcg_env
              , mod_trusted || idName f_id `elemNameSet` trusted
              ]
            init_status_env = mkNameEnv [ (tbName tb, st) | (tb, st) <- trusted_fords ]
        (status_env, dfun_summaries, size_summaries) <-
          if null raw_plugins
            then pure (foldl' (classifyUnit ctx) (init_status_env, emptyNameEnv, emptyNameEnv) sccs)
            else
              let imported_verdicts = collectImportedVerdicts imported_totality entries
              in withTotalityPlugins hsc_env raw_plugins $ \started ->
                   foldM (classifyUnitWithPlugins hsc_env tcg_env eps imported_verdicts ctx started)
                         (init_status_env, emptyNameEnv, emptyNameEnv) sccs
        let results  =
              sortBy (\(a, _) (b, _) -> compareTopBinding a b) $
                trusted_fords ++
                [ (tb, fromMaybe (UnknownTotality UnsupportedBinding) (lookupNameEnv status_env (tbName tb)))
                | tb <- tops
                ]
            dm_rhss  = mkNameEnv
              [ (idName b, rhs)
              | (_, bc) <- entries
              , (b, rhs) <- bc_pairs bc
              , isDefaultMethodOcc (getOccName (idName b))
              ]
        -- Attach verified verdicts in memory only when requested by
        -- -fwrite-totality or TOTAL pragmas (never for warning flags such as
        -- -Wnon-total-bindings or -Wterminating-pragmas, or dump flags such as
        -- -ddump-totality), so warning and dump flags never alter code
        -- generation. Attach only the verdicts requested by a TOTAL pragma
        -- when -fwrite-totality is off or the scope is logical. Interface files only
        -- serialize verdicts when -fwrite-totality is enabled.
        -- An internal failure must not stop the compilation: the module then
        -- records no verdicts. See Note [Totality verdicts in interfaces] and
        -- Note [Erasing proven-total zero-payload proofs] in GHC.CoreToStg.
        let attach_verdicts = record_all || want_total_pragmas
            should_attach tb =
              recordsVerdict (tbPolyId tb)
              && (record_all || tbName tb `elemNameSet` required_total)
        verdicts' <-
          if attach_verdicts && not (null results)
            then evaluate (forceVerdicts (mkNameEnv
                   [ (tbName tb, totalityInfoForBind ctx dfun_summaries size_summaries dm_rhss (tbPolyId tb) status)
                   | (tb, status) <- results, should_attach tb ]))
                 `catch` \e -> case e of
                   Signal {} -> throwIO e
                   _         -> pure emptyNameEnv
            else pure emptyNameEnv
        let funext_failures' =
              funExtFailures status_env funext_proofs
                (mkVarSet [ b | (_, bc) <- entries, (b, _) <- bc_pairs bc ])
                [ rhs | (_, bc) <- entries, (_, rhs) <- bc_pairs bc ]
        return (results, verdicts', funext_failures')
      else return ([], emptyNameEnv, [])

  let binding_results = filter (tbUser . fst) all_results

  let locate tb r = case (reasonCulprit r, tbOuterBind tb) of
        (Just n, Just outer) | Just (RealSrcSpan sp _) <- occurrenceSpan n outer ->
          text "at" <+> int (srcSpanStartLine sp) <> colon <> int (srcSpanStartCol sp)
        _ -> empty
      pprResult tb status = case status of
        Total CoreTotalityProv        -> text "total"
        Total (PluginTotalityProv ps) ->
          text "total" <+> parens (text "plugin" <+> brackets (pprWithCommas text ps))
        Productive CoreTotalityProv        -> text "productive"
        Productive (PluginTotalityProv ps) ->
          text "productive" <+> parens (text "plugin" <+> brackets (pprWithCommas text ps))
        TotalAssuming ta -> text "total assuming"
                              <+> pprTotalityAssumptions (quotes . ppr) ta
        TotalPendingBoot _ _ (n : _) ->
          let r = CallsSourceImport n
          in text "unknown" <+> parens (ppr r <+> locate tb r)
        TotalPendingBoot _ _ [] ->
          text "unknown" <+> parens (ppr UnsupportedBinding)
        NotTotal r        -> text "not total" <+> parens (ppr r <+> locate tb r)
        UnknownTotality r -> text "unknown" <+> parens (ppr r <+> locate tb r)

      tcLabel tc = text (if isClassTyCon tc then "class" else "datatype")
                     <+> ppr (getOccName (tyConName tc))

  if want_dump
    then do
      let tc_lines =
            [ tcLabel tc <> colon <+> text "non-positive"
            | tc <- non_pos_tcs
            ] ++
            [ tcLabel tc <> colon
                <+> text "positive assuming TRUSTED" <+> parens (pprWithCommas (quotes . ppr) deps)
            | (tc, deps) <- assumed_trusted_tcs
            ]
          bind_lines =
            [ ppr (getOccName (tbName tb)) <> colon <+> pprResult tb status
            | (tb, status) <- binding_results
            ]
      -- The user style prints the names as the warnings do.
      putDumpFileMaybe' logger name_ppr_ctx Opt_D_dump_totality "Totality" FormatText
                        (withPprStyle (mkUserStyle name_ppr_ctx AllTheWay)
                                      (vcat (tc_lines ++ bind_lines)))
    else return ()

  let funext_msgs =
        foldr
          (\(sp, reason) acc ->
            mkMsgEnvelope diag_opts sp name_ppr_ctx (DsFunExtProofFailed reason) `addMessage` acc)
          emptyMessages
          funext_failures

      non_pos_msgs
        | want_non_pos =
            foldr
              (\tc acc ->
                mkMsgEnvelope diag_opts (nameSrcSpan (tyConName tc)) name_ppr_ctx (DsNonPositiveDatatype tc)
                  `addMessage` acc)
              funext_msgs
              non_pos_tcs
        | otherwise = funext_msgs

      non_total_msgs
        | want_non_total =
            foldr
              (\(tb, status) acc -> case statusReason status of
                Just r
                  | not (tbName tb `elemNameSet` declared_partial)
                  , not (tbName tb `elemNameSet` required_total) ->
                      mkMsgEnvelope diag_opts (tbSpan tb) name_ppr_ctx
                        (DsNonTotalBinding (tbName tb) (ppr r <+> locate tb r))
                        `addMessage` acc
                _ -> acc)
              non_pos_msgs
              binding_results
        | otherwise = non_pos_msgs

      total_pragma_msgs
        | want_total_pragmas =
            foldr
              (\(tb, status) acc ->
                if tbName tb `elemNameSet` required_total
                  then case status of
                    _
                      | tbName tb `elemNameSet` declared_partial ->
                          mkMsgEnvelope diag_opts (tbSpan tb) name_ppr_ctx
                            (DsTotalPragmaFailed (tbName tb)
                              (text "also carries a PARTIAL pragma"))
                            `addMessage` acc
                    Total _      -> acc
                    Productive _ -> acc
                    TotalAssuming ta ->
                      mkMsgEnvelope diag_opts (tbSpan tb) name_ppr_ctx
                        (DsTotalPragmaFailed (tbName tb)
                          (text "relies on"
                            <+> pprTotalityAssumptions (quotes . ppr) ta))
                        `addMessage` acc
                    TotalPendingBoot _ _ (n : _) ->
                      let r = CallsSourceImport n
                      in mkMsgEnvelope diag_opts (tbSpan tb) name_ppr_ctx
                           (DsTotalPragmaFailed (tbName tb) (ppr r <+> locate tb r))
                           `addMessage` acc
                    TotalPendingBoot _ _ [] ->
                      mkMsgEnvelope diag_opts (tbSpan tb) name_ppr_ctx
                        (DsTotalPragmaFailed (tbName tb) (ppr UnsupportedBinding))
                        `addMessage` acc
                    NotTotal r ->
                      mkMsgEnvelope diag_opts (tbSpan tb) name_ppr_ctx
                        (DsTotalPragmaFailed (tbName tb) (ppr r <+> locate tb r))
                        `addMessage` acc
                    UnknownTotality r ->
                      mkMsgEnvelope diag_opts (tbSpan tb) name_ppr_ctx
                        (DsTotalPragmaFailed (tbName tb) (ppr r <+> locate tb r))
                        `addMessage` acc
                  else acc)
              non_total_msgs
              binding_results
        | otherwise = non_total_msgs

      term_pragma_msgs
        | want_terminating =
            foldr
              (\(tb, status) acc -> case status of
                TotalAssuming ta
                  | Just ns <- taTerminating ta ->
                      mkMsgEnvelope diag_opts (tbSpan tb) name_ppr_ctx
                        (DsAssumedTermination (tbName tb) ns Nothing)
                        `addMessage` acc
                _
                  | Just r <- statusReason status
                  , tbName tb `elemNameSet` asserted ->
                      mkMsgEnvelope diag_opts (tbSpan tb) name_ppr_ctx
                        (DsAssumedTermination (tbName tb) [tbName tb]
                          (Just (ppr r <+> locate tb r)))
                        `addMessage` acc
                _ -> acc)
              total_pragma_msgs
              binding_results
        | otherwise = total_pragma_msgs

      mod_trusted_msgs
        | want_trusted
        , Just sp <- mod_trusted_span =
            mkMsgEnvelope diag_opts sp name_ppr_ctx
              (DsAssumedTrusted (TrustedModule (moduleName this_mod)) [] Nothing)
              `addMessage` term_pragma_msgs
        | otherwise = term_pragma_msgs

      trusted_tc_msgs
        | want_trusted =
            foldr
              (\(tc, deps) acc ->
                let nm = tyConName tc
                in mkMsgEnvelope diag_opts (nameSrcSpan nm) name_ppr_ctx
                     (DsAssumedTrusted (TrustedTyCon nm) deps Nothing)
                     `addMessage` acc)
              mod_trusted_msgs
              assumed_trusted_tcs
        | otherwise = mod_trusted_msgs

      all_msgs
        | want_trusted =
            foldr
              (\(tb, status) acc -> case status of
                TotalAssuming ta
                  | Just ns <- taTrusted ta ->
                      mkMsgEnvelope diag_opts (tbSpan tb) name_ppr_ctx
                        (DsAssumedTrusted (TrustedBinding (tbName tb)) ns Nothing)
                        `addMessage` acc
                _
                  | Just r <- statusReason status
                  , tbName tb `elemNameSet` trusted ->
                      mkMsgEnvelope diag_opts (tbSpan tb) name_ppr_ctx
                        (DsAssumedTrusted (TrustedBinding (tbName tb)) [tbName tb]
                          (Just (ppr r <+> locate tb r)))
                        `addMessage` acc
                _ -> acc)
              trusted_tc_msgs
              binding_results
        | otherwise = trusted_tc_msgs

  return (all_msgs, verdicts)
  where
    isUserTyCon tc =
      let nm = tyConName tc
      in not (isDerivedOccName (getOccName nm)) && not (isGeneratedSrcSpan (nameSrcSpan nm))

{- Note [Totality verdicts in interfaces]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Under -fwrite-totality, a module records the verdict of each of its
top-level bindings in the interface, so that an importing module can use
it. The flag is off by default, also under -XDependentTypes: ordinary
modules do not pay for totality analysis or store extra interface entries
unless they opt in. When enabled, the pass shares the module's desugaring
and pattern-match check (see Note [Sharing desugaring with totality checking]).
hs-boot and hsig files record nothing.

The verdict is the 'TotalityInfo' field of the IdInfo of the binder
('totalityInfoForBind'). The desugarer sets it on the top-level binders, and
'trimId' and 'tidyTopIdInfo' in GHC.Iface.Tidy keep it, also at -O0. A
typecheck-only module copies it into its type environment
('copyTotalityVerdicts'). The interface stores it in the field
'ifIdTotality' of 'IfaceId'. Dictionary functions record per-field verdicts
('TotalityDFunInfo') and default methods record their verdict and dictionary
selections ('TotalityDefault'); see Note [Totality of class instances and methods] in GHC.Tc.Gen.Totality.Dict.

Stability:
  * A verdict contains either a reason kind with at most one external Name or
    a deterministically sorted list of external assumed TERMINATING Names. It
    contains no source span, no pattern and no Unique, so the interface is
    deterministic and a change of layout does not change it.
  * An 'IfaceId' with 'TotalityUnchecked' has the same bytes as before the
    field existed: the field changes the tag of the declaration only when
    it is present. So a module without -XDependentTypes and without
    -fwrite-totality keeps the same interface.
  * The field is part of the declaration, so its ABI hash includes it: a
    client of `f` recompiles when the verdict of `f` changes. The names in
    a verdict are free names of the declaration ('freeNamesIfDecl'), so the
    fingerprint of a function that its own verdict names, such as a
    recursion that does not decrease, is computed in a recursive group.
    The flag changes the flag hash (GHC.Iface.Recomp.Flags), because it
    changes the interface.

An internal failure of the check must not stop a compilation that did not
ask for the check: the module then records no verdicts.
-}

-- | The verdict to record for a classified external binding.
-- See Note [Totality verdicts in interfaces],
-- Note [Totality of class instances and methods] in GHC.Tc.Gen.Totality.Dict, and
-- Note [Per-method dictionary totality footprints] in GHC.Tc.Gen.Totality.Dict.
totalityInfoForBind
  :: ClassifyCtx
  -> NameEnv LocalDFunSummary
  -> NameEnv SizeSummary
  -> NameEnv CoreExpr
  -> Id
  -> TotalityStatus
  -> TotalityInfo
totalityInfoForBind ctx dfun_summaries size_summaries dm_rhss v status
  | isDFunId v = case lookupNameEnv dfun_summaries (idName v) of
      Just lds -> lds_info lds
      Nothing  -> TotalityFun (verdictOf status)
  | isDefaultMethodOcc (getOccName (idName v)) =
      let sels = lookupNameEnv dm_rhss (idName v) >>= defaultMethodSelections
      in TotalityDefault (verdictOf status) sels
  | otherwise =
      let size_summary = case status of
            Total CoreTotalityProv -> lookupNameEnv size_summaries (idName v)
            _                      -> Nothing
          dict_fp = fromMaybe [] (lookupNameEnv (cc_dict_footprints ctx) (idName v))
      in totalityFunWithSummaries (verdictOf status) size_summary dict_fp

-- | Does a binding record a verdict in the module interface?
recordsVerdict :: Id -> Bool
recordsVerdict v = isExternalName (idName v)

-- | Force the verdicts, so that a failure happens inside the check.
forceVerdicts :: NameEnv TotalityInfo -> NameEnv TotalityInfo
forceVerdicts env = rnf (nonDetNameEnvElts env) `seq` env

-- | Record the totality verdicts on the top-level binders of a program.
-- See Note [Totality verdicts in interfaces].
setTotalityVerdicts :: NameEnv TotalityInfo -> CoreProgram -> CoreProgram
setTotalityVerdicts verdicts binds
  | isEmptyNameEnv verdicts = binds
  | otherwise = map setBind binds
  where
    setBind (NonRec b e) = NonRec (set b) e
    setBind (Rec prs)    = Rec [ (set b, e) | (b, e) <- prs ]
    set b = case lookupNameEnv verdicts (idName b) of
      Just tot -> modifyIdInfo (`setTotalityInfo` tot) b
      Nothing  -> b

-- | Copy the totality verdicts of the desugared binders into the type
-- environment of a typecheck-only interface.
-- See Note [Totality verdicts in interfaces].
copyTotalityVerdicts :: CoreProgram -> TypeEnv -> TypeEnv
copyTotalityVerdicts binds env0 = foldl' add env0 (bindersOfBinds binds)
  where
    add env b = case totalityInfo (idInfo b) of
      TotalityUnchecked -> env
      tot -> case lookupTypeEnv env (idName b) of
        Just (AnId v) -> extendTypeEnv env (AnId (modifyIdInfo (`setTotalityInfo` tot) v))
        _             -> env

-- | Does a name come from a module that this module imports only through a
-- {-# SOURCE #-} import (directly or transitively)?
-- See Note [Totality of imported functions] and
-- Note [Deferred boot-import totality verdicts].
sourceImported :: TcGblEnv -> Name -> Bool
sourceImported tcg_env n = case nameModule_maybe n of
  Just m ->
    let im      = mkModule (moduleUnitId m) (moduleName m)
        imports = tcg_imports tcg_env
    in case lookupInstalledModuleEnv (imp_direct_dep_mods imports) im of
         Just (_, gwib) -> gwib_isBoot gwib == IsBoot
         Nothing -> case lookupInstalledModuleEnv (imp_boot_mods imports) im of
           Just gwib -> gwib_isBoot gwib == IsBoot
           Nothing   -> False
  Nothing -> False

-- | The functions of the module that a rewrite rule can replace, unless GHC
-- trusts the rules of this unit. See Note [Totality and rewrite rules].
untrustedRuleHeads :: HscEnv -> TcGblEnv -> NameSet
untrustedRuleHeads hsc_env tcg_env
  | bootRuleUnit (hsc_units hsc_env) (moduleUnitId (tcg_mod tcg_env)) = emptyNameSet
  | otherwise = sourceRuleOwners (tcg_rules tcg_env)

-- | Build a predicate telling whether a call of an identifier can be replaced
-- by an untrusted rewrite rule, directly or after inlining exposed unfoldings
-- and active rule right-hand sides ('ruleReach').
-- See Note [Totality and rewrite rules].
mkUntrustedRulePredicate
  :: UnitState
  -> Module
  -> NameSet
  -> RuleEnv
  -> [(TopBinding, BindingCore)]
  -> (Id -> Bool)
mkUntrustedRulePredicate units this_mod rule_heads rule_env entries
  | not has_env_rule = direct_core_rule
  | otherwise        = \v ->
      let nm = idName v
      in if is_ext_imported v
           then if nm `elemNameSet` reach_visited
                  then nm `elemNameSet` reach_tainted
                  else any direct_untrusted (ruleReach rule_env ext_unfolding ext_non_con [v])
           else direct_untrusted v
  where
    vis_orphs = re_visible_orphs rule_env
    has_env_rule =
      not (isEmptyNameSet rule_heads)
      || hasUntrustedVisibleRule units vis_orphs (re_home_rules rule_env)
      || hasUntrustedVisibleRule units vis_orphs (re_eps_rules rule_env)

    direct_core_rule v =
      any (not . trustedClosedRule units) (idCoreRules v)

    direct_untrusted v =
      idName v `elemNameSet` rule_heads
      || any (not . trustedClosedRule units) (getRules rule_env (globaliseId v))

    is_ext_imported v =
      isExternalName (idName v)
      && nameModule_maybe (idName v) /= Just this_mod

    ext_non_con u =
      isId u && isExternalName (idName u) && isNothing (isDataConId_maybe u)

    ext_unfolding u
      | is_ext_imported u = maybeUnfoldingTemplate (realIdUnfolding u)
      | otherwise         = Nothing

    seeds =
      [ u
      | (_, bc) <- entries
      , (_, rhs) <- bc_pairs bc
      , u <- exprSomeFreeVarsList (\x -> ext_non_con x && is_ext_imported x) rhs
      ]

    (reach_visited, reach_tainted) =
      untrustedRuleReachSets rule_env ext_unfolding ext_non_con direct_untrusted seeds

-- | Does a rule base contain at least one visible rewrite rule that GHC does
-- not trust? See Note [Totality and rewrite rules].
hasUntrustedVisibleRule :: UnitState -> ModuleSet -> RuleBase -> Bool
hasUntrustedVisibleRule units vis_orphs rb =
  any (any is_bad) (nonDetEltsUFM rb)
  where
    is_bad r@Rule{ru_orphan = orph, ru_origin = origin} =
      (notOrphan orph || origin `elemModuleSet` vis_orphs)
      && not (trustedClosedRule units r)
    is_bad BuiltinRule{} = False

-- | Precompute which external identifiers reachable through exposed unfoldings
-- and active rule right-hand sides can trigger an untrusted rewrite rule.
-- Returns @(visited, tainted)@.
-- See Note [Totality and rewrite rules].
untrustedRuleReachSets
  :: RuleEnv
  -> (Id -> Maybe CoreExpr)
  -> (Var -> Bool)
  -> (Id -> Bool)
  -> [Id]
  -> (NameSet, NameSet)
untrustedRuleReachSets env unfolding_of follow is_bad seeds = (visited, tainted)
  where
    callees v =
      maybe [] (exprSomeFreeVarsList follow) (unfolding_of v)
      ++ [ u
         | Rule{ru_bndrs = bndrs, ru_rhs = rhs, ru_act = act} <- getRules env (globaliseId v)
         , not (isNeverActive act)
         , let bound = mkVarSet bndrs
         , u <- exprSomeFreeVarsList follow rhs
         , not (u `elemVarSet` bound)
         ]

    (visited, edges) = go emptyNameSet [] seeds
    go !vis acc [] = (vis, acc)
    go !vis acc (v : vs)
      | nm `elemNameSet` vis = go vis acc vs
      | is_bad v             = go (extendNameSet vis nm) ((nm, True, []) : acc) vs
      | otherwise            =
          let nexts = callees v
          in go (extendNameSet vis nm) ((nm, False, map idName nexts) : acc) (nexts ++ vs)
      where
        nm = idName v

    nodes = [ DigraphNode e nm deps | e@(nm, _, deps) <- edges ]
    sccs  = stronglyConnCompFromEdgedVerticesUniq nodes
    tainted = foldl' step emptyNameSet sccs
    step acc scc =
      let ms = flattenSCC scc
      in if any (\(_, bad_here, deps) -> bad_here || any (`elemNameSet` acc) deps) ms
           then extendNameSetList acc [ nm | (nm, _, _) <- ms ]
           else acc

{- Note [Totality and rewrite rules]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A rewrite rule replaces a call of its head by its right-hand side when GHC
optimises. Nothing checks that the two sides are equal, so a rule can make
a total binding loop or fail:
    {-# RULES "loop" forall n. g n = f (Succ n) #-}
makes `f (Succ n) = g n` loop. So the head of a rule of the module is not
total, and neither are its callers. The verdict does not depend on
-fenable-rewrite-rules, because an importing module can optimise the calls.

The check trusts the rules that GHC trusts for closed calls: rules that
are never active, and the rules of the GHC boot libraries (see
Note [Rewrite rules and closed calls] in GHC.Tc.Gen.ClosedEval). A rule of
the module can also have an imported head, and an imported module can have
a rule on an imported function. A call of such a function is not total
either ('cc_rewritten').

An imported wrapper with an exposed unfolding (for example from INLINE or
optimised compilation) can also inline in the client and expose a call to an
underlying helper that a visible orphan or local rule rewrites. Therefore
'mkUntrustedRulePredicate' follows exposed external unfoldings and active
rule right-hand sides ('ruleReach' in GHC.Core.Rules.Trust) whenever the
current module has a local or visible untrusted rule. An OPAQUE wrapper with
no exposed unfolding cannot inline into the client and remains unaffected.
-}

{- Note [Totality of imported functions]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Without hs-boot files, imports are acyclic, so an imported function is
never in a unit of this module and its verdict is final. The checker uses
the verdict that the defining module recorded
(Note [Totality verdicts in interfaces]); it never analyses imported code.
Agda (`funTerminates`) and Idris 2 (`Totality`) use the same model.

  * A recorded total verdict allows the call.
  * A recorded verdict that is not total makes the caller unknown. The
    message gives the recorded reason, one level deep: the record names one
    function or TyCon, and the dump of the defining module has the rest.
  * A function without a verdict, from a module that did not record
    verdicts or from a {-# SOURCE #-} import, makes the caller unknown inside
    the defining module. A boot interface has no bodies, so it has no verdicts.
    When the only unresolved obligations on a binding are {-# SOURCE #-}
    dependencies, the defining module records a deferred pending-boot verdict
    ('VerdictTotalPendingBoot') so downstream modules with real interfaces can
    discharge acyclic module-level boot cycles.
    See Note [Deferred boot-import totality verdicts].
  * A rewrite rule that GHC does not trust can replace a call of an
    imported function (Note [Totality and rewrite rules]).
-}

{- Note [Deferred boot-import totality verdicts]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
An hs-boot file breaks a module-level import cycle (for example, module A
defines a type T and calls B.f through {-# SOURCE #-} B, while module B
imports T from A and defines B.f without calling back into A). At the moment A
compiles, B.hi-boot has no bodies and no totality verdicts, so A cannot verify
A.g as total locally.

When every other obligation on A.g (coverage, strict positivity, local SCT,
unsafe operations, rewrite rules, and non-boot callees) succeeds, A records
'VerdictTotalPendingBoot prov assumps [B.f]' in A.hi while still treating A.g
as unknown ('CallsSourceImport B.f') inside A itself. Any binding with a real
failure (missing cases, non-decreasing recursion, bottom, etc.) never produces
a pending-boot verdict.

When a downstream module C imports A.g, 'resolveBootVerdicts' discharges each
pending boot dependency against the real @.hi@ interface (never @.hi-boot@)
using a memoised DFS with a 'visiting' set:

  1. Acyclic total: if every pending dependency resolves to 'VerdictTotal' with
     zero cycles, no untrusted rewrite rules, and without hitting any binding
     in the current module C, A.g resolves to 'VerdictTotal'.
  2. Assumptions preserved: if any pending dependency resolves to
     'VerdictTotalAssuming' (from TERMINATING or TRUSTED pragmas),
     those assumptions merge faithfully into the discharged verdict.
  3. Sound cycle rejection: if the DFS encounters any name already on the
     active 'visiting' stack (including a double-SOURCE cycle A -> B.hs-boot
     and B -> A.hs-boot), or any dependency whose module is C itself (catching
     direct mutual recursion A -> B.hs-boot and B -> A), or any non-total,
     unknown, unchecked, or rewritten dependency, discharge fails cleanly to
     'VerdictUnknown' or 'VerdictNotTotal'.
  4. Still-boot propagation: if a pending dependency is still only imported
     through {-# SOURCE #-} in C, it remains pending in C's own interface so a
     later module after the boot cycle closes can still discharge it.
-}

-- | Discharge any 'VerdictTotalPendingBoot' verdicts on imported identifiers
-- referenced by this module against the real @.hi@ interfaces of their
-- pending boot dependencies, rejecting any cycle or self-module dependency.
-- See Note [Deferred boot-import totality verdicts].
resolveBootVerdicts
  :: HscEnv
  -> TcGblEnv
  -> ExternalPackageState
  -> UnitState
  -> NameSet
  -> RuleEnv
  -> (Name -> Bool)
  -> VarEnv CoreExpr
  -> [(TopBinding, BindingCore)]
  -> IO (NameEnv TotalityInfo)
resolveBootVerdicts hsc_env tcg_env eps units local_rule_heads rule_env is_source_imp ev_env entries
  | null pending_ids = pure emptyNameEnv
  | otherwise = do
      iface_cache_ref   <- newIORef emptyModuleEnv
      verdict_cache_ref <- newIORef emptyNameEnv
      let go_root acc v = do
            let nm = idName v
            if nm `elemNameEnv` acc
              then pure acc
              else do
                info' <- resolveInfo iface_cache_ref verdict_cache_ref (unitNameSet nm) nm (totalityInfo (idInfo v))
                pure (extendNameEnv acc nm info')
      foldM go_root emptyNameEnv pending_ids
  where
    this_mod  = tcg_semantic_mod tcg_env
    dflags    = hsc_dflags hsc_env
    vis_orphs = re_visible_orphs rule_env

    pending_ids :: [Id]
    pending_ids =
      [ v
      | rhs <- [ e | (_, bc) <- entries, (_, e) <- bc_pairs bc ]
               ++ nonDetEltsUFM ev_env
      , v <- exprSomeFreeVarsList isId rhs
      , isExternalName (idName v)
      , nameModule_maybe (idName v) /= Just this_mod
      , totalityInfoHasPendingBoot (totalityInfo (idInfo v))
      ]

    hasUntrustedRuleOn :: Name -> Maybe Id -> Bool
    hasUntrustedRuleOn nm mb_id =
      nm `elemNameSet` local_rule_heads
      || maybe False (any (not . trustedClosedRule units) . idCoreRules) mb_id
      || any is_bad_rule (fromMaybe [] (lookupUFM (re_home_rules rule_env) (nameUnique nm)))
      || any is_bad_rule (fromMaybe [] (lookupUFM (re_eps_rules rule_env) (nameUnique nm)))
      where
        is_bad_rule r@Rule{ru_orphan = orph, ru_origin = origin} =
          (notOrphan orph || origin `elemModuleSet` vis_orphs)
          && not (trustedClosedRule units r)
        is_bad_rule BuiltinRule{} = False

    resolveInfo
      :: IORef (ModuleEnv (Maybe (NameEnv TotalityInfo)))
      -> IORef (NameEnv TotalityVerdict)
      -> NameSet
      -> Name
      -> TotalityInfo
      -> IO TotalityInfo
    resolveInfo iface_ref ver_ref visiting owner info = case info of
      TotalityUnchecked       -> pure TotalityUnchecked
      TotalityFunInfo v cb fp -> do
        (v', _) <- resolveVerdict iface_ref ver_ref visiting owner v
        pure (totalityFunWithSummaries v' cb fp)
      TotalityDefault v sel   -> do
        (v', _) <- resolveVerdict iface_ref ver_ref visiting owner v
        pure (TotalityDefault v' sel)
      TotalityDFunInfo own fs -> do
        (own', _) <- resolveVerdict iface_ref ver_ref visiting owner own
        fs' <- traverse (resolveField iface_ref ver_ref visiting owner) fs
        pure (TotalityDFunInfo own' fs')

    resolveField iface_ref ver_ref visiting owner fld = case fld of
      DFunField v fp -> do
        (v', _) <- resolveVerdict iface_ref ver_ref visiting owner v
        pure (DFunField v' fp)
      DFunSuperField v sub_fs fp -> do
        (v', _) <- resolveVerdict iface_ref ver_ref visiting owner v
        sub_fs' <- traverse (resolveField iface_ref ver_ref visiting owner) sub_fs
        pure (DFunSuperField v' sub_fs' fp)
      DFunParamField slot path -> pure (DFunParamField slot path)

    resolveVerdict
      :: IORef (ModuleEnv (Maybe (NameEnv TotalityInfo)))
      -> IORef (NameEnv TotalityVerdict)
      -> NameSet
      -> Name
      -> TotalityVerdict
      -> IO (TotalityVerdict, Bool)
    resolveVerdict iface_ref ver_ref visiting owner v = case v of
      VerdictTotalPendingBoot prov0 ta0 boot_deps ->
        goDeps prov0 (fillStrippedAssumptions owner ta0) [] False boot_deps
      other -> pure (other, False)
      where
        goDeps prov ta rem_boot hit_cyc []
          | not (null rem_boot) =
              pure (VerdictTotalPendingBoot prov ta (nubSortNames rem_boot), hit_cyc)
          | not (isEmptyTotalityAssumptions ta) =
              pure (VerdictTotalAssuming ta, hit_cyc)
          | otherwise =
              pure (VerdictTotal prov, hit_cyc)
        goDeps prov ta rem_boot hit_cyc (dep : rest) = do
          (dep_v, dep_cyc) <- resolveBootDep iface_ref ver_ref visiting dep
          let hit_cyc' = hit_cyc || dep_cyc
          case dep_v of
            VerdictTotal p ->
              goDeps (mergeTotalityProv prov p) ta rem_boot hit_cyc' rest
            VerdictProductive p ->
              goDeps (mergeTotalityProv prov p) ta rem_boot hit_cyc' rest
            VerdictTotalAssuming ta2 ->
              goDeps prov (mergeTotalityAssumptions ta (fillStrippedAssumptions dep ta2)) rem_boot hit_cyc' rest
            VerdictTotalPendingBoot p ta2 more_bs ->
              goDeps (mergeTotalityProv prov p)
                     (mergeTotalityAssumptions ta (fillStrippedAssumptions dep ta2))
                     (more_bs ++ rem_boot) hit_cyc' rest
            VerdictNotTotal k c ->
              pure (VerdictNotTotal k c, hit_cyc')
            VerdictUnknown k c ->
              pure (VerdictUnknown k c, hit_cyc')

    resolveBootDep
      :: IORef (ModuleEnv (Maybe (NameEnv TotalityInfo)))
      -> IORef (NameEnv TotalityVerdict)
      -> NameSet
      -> Name
      -> IO (TotalityVerdict, Bool)
    resolveBootDep iface_ref ver_ref visiting dep
      | dep `elemNameSet` visiting =
          pure (VerdictUnknown ReasonSourceImport (Just dep), True)
      | nameModule_maybe dep == Just this_mod =
          pure (VerdictUnknown ReasonSourceImport (Just dep), True)
      | is_source_imp dep =
          pure (VerdictTotalPendingBoot CoreTotalityProv emptyTotalityAssumptions [dep], False)
      | otherwise = do
          cached <- readIORef ver_ref
          case lookupNameEnv cached dep of
            Just v  -> pure (v, False)
            Nothing -> do
              (mb_info, mb_id) <- lookupRealTotalityInfo iface_ref dep
              if hasUntrustedRuleOn dep mb_id
                then do
                  let res = VerdictUnknown ReasonRuleHead (Just dep)
                  modifyIORef' ver_ref (\m -> extendNameEnv m dep res)
                  pure (res, False)
                else case mb_info of
                  Nothing ->
                    pure (VerdictUnknown ReasonSourceImport (Just dep), False)
                  Just TotalityUnchecked ->
                    pure (VerdictUnknown ReasonCallsUnchecked (Just dep), False)
                  Just info -> do
                    let visiting' = extendNameSet visiting dep
                        raw_vs = case info of
                          TotalityFun v           -> [v]
                          TotalityDefault v _     -> [v]
                          TotalityDFunInfo own fs -> own : map dfunFieldWholeVerdict fs
                    (res, hit_cyc) <- resolveAndCombine iface_ref ver_ref visiting' dep raw_vs
                    unless hit_cyc $
                      modifyIORef' ver_ref (\m -> extendNameEnv m dep res)
                    pure (res, hit_cyc)

    resolveAndCombine iface_ref ver_ref visiting dep = go (VerdictTotal CoreTotalityProv) False
      where
        go acc cyc [] = pure (acc, cyc)
        go acc cyc (v : vs) = do
          (v', cyc') <- resolveVerdict iface_ref ver_ref visiting dep v
          let acc'  = combineTwoVerdicts acc v'
              cyc'' = cyc || cyc'
          case acc' of
            VerdictNotTotal {} -> pure (acc', cyc'')
            VerdictUnknown {}  -> pure (acc', cyc'')
            _                  -> go acc' cyc'' vs

    lookupRealTotalityInfo
      :: IORef (ModuleEnv (Maybe (NameEnv TotalityInfo)))
      -> Name
      -> IO (Maybe TotalityInfo, Maybe Id)
    lookupRealTotalityInfo iface_ref dep = case nameModule_maybe dep of
      Nothing -> pure (Nothing, Nothing)
      Just m  -> do
        mb_hmi <- HUG.lookupHugByModule m (hsc_HUG hsc_env)
        case mb_hmi of
          Just hmi
            | not (isHsBootOrSig (mi_hsc_src (hm_iface hmi))) ->
                case lookupTypeEnv (md_types (hm_details hmi)) dep of
                  Just (AnId v) -> pure (Just (totalityInfo (idInfo v)), Just v)
                  _             -> pure (lookupNameEnv (ifaceDeclTotalityEnv (hm_iface hmi)) dep, Nothing)
            | otherwise -> pure (Nothing, Nothing)
          Nothing -> do
            let pte_id = case lookupTypeEnv (eps_PTE eps) dep of
                           Just (AnId v) -> Just v
                           _             -> Nothing
            case pte_id of
              Just v
                | totalityInfo (idInfo v) /= TotalityUnchecked ->
                    pure (Just (totalityInfo (idInfo v)), Just v)
                | Just iface <- lookupModuleEnv (eps_PIT eps) m
                , not (isHsBootOrSig (mi_hsc_src iface)) ->
                    pure (Just TotalityUnchecked, Just v)
              _ ->
                if not (isOneShot (ghcMode dflags))
                   && toUnitId (moduleUnit m) `Set.member` hsc_all_home_unit_ids hsc_env
                  then pure (Nothing, pte_id)
                  else do
                    mb_tbl <- lookupCachedIface iface_ref m
                    pure (mb_tbl >>= (`lookupNameEnv` dep), pte_id)

    lookupCachedIface
      :: IORef (ModuleEnv (Maybe (NameEnv TotalityInfo)))
      -> Module
      -> IO (Maybe (NameEnv TotalityInfo))
    lookupCachedIface iface_ref m
      | isHoleModule m || isInteractiveModule m = pure Nothing
      | Just iface <- lookupModuleEnv (eps_PIT eps) m
      , not (isHsBootOrSig (mi_hsc_src iface)) =
          pure (Just (ifaceDeclTotalityEnv iface))
      | otherwise = do
          cache <- readIORef iface_ref
          case lookupModuleEnv cache m of
            Just res -> pure res
            Nothing  -> case getModuleInstantiation m of
              (installed, Nothing) -> do
                loaded <- findAndReadIface hsc_env (text "totality boot dependency") installed m NotBoot
                let res = case loaded of
                      Succeeded (iface, _)
                        | not (isHsBootOrSig (mi_hsc_src iface)) -> Just (ifaceDeclTotalityEnv iface)
                      _ -> Nothing
                modifyIORef' iface_ref (\c -> extendModuleEnv c m res)
                pure res
              _ -> do
                modifyIORef' iface_ref (\c -> extendModuleEnv c m Nothing)
                pure Nothing

    ifaceDeclTotalityEnv :: ModIface -> NameEnv TotalityInfo
    ifaceDeclTotalityEnv iface = mkNameEnv
      [ (nm, tot)
      | (_, IfaceId { ifName = nm, ifIdTotality = tot }) <- mi_decls iface
      ]

-- | The failed obligations of the funext proofs of this module, with the
-- spans of their calls. The proofs come in source order. A proof must be
-- total by the built-in checker, with no pragma or plugin assumption. Its
-- free term variables must obey the rule of Note [Function extensionality]
-- in GHC.Tc.Gen.App.
funExtFailures
  :: NameEnv TotalityStatus -> [(Name, SrcSpan)] -> VarSet -> [CoreExpr] -> [(SrcSpan, SDoc)]
funExtFailures status_env proofs tops rhss =
  [ (sp, reason) | (nm, sp) <- proofs, Just reason <- [failure nm] ]
  where
    names = mkNameSet (map fst proofs)
    found = mkNameEnv (concatMap (go emptyVarEnv emptyVarSet) rhss)

    failure nm = case lookupNameEnv found nm of
      Nothing -> Just (text "GHC did not find the proof in the checked bindings")
      Just (v : _)
        | top_level v ->
            Just (text "it depends on" <+> quotes (ppr v)
                  <+> text "without a checked logical proof")
        | otherwise ->
            Just (text "it uses" <+> quotes (ppr v)
                  <+> text "without a logical premise")
      Just [] -> case lookupNameEnv status_env nm of
        Just (Total CoreTotalityProv) -> Nothing
        Just (Total (PluginTotalityProv plugins)) ->
          Just (text "it relies on the totality plugin" <> plural plugins
                <+> pprWithCommas (quotes . text) plugins)
        Just (TotalAssuming ta) ->
          Just (text "it relies on" <+> pprTotalityAssumptions (quotes . ppr) ta)
        Just st | Just r <- statusReason st -> Just (text "it is not total" <+> parens (ppr r))
        _ -> Just (text "GHC could not verify that it is total")

    -- The let bindings and the logical case binders in scope.
    go :: VarEnv CoreExpr -> VarSet -> CoreExpr -> [(Name, [Var])]
    go lets oks e = case e of
      Let (NonRec b rhs) body ->
        proof lets oks b rhs ++ go lets oks rhs ++ go (extendVarEnv lets b rhs) oks body
      Let (Rec prs) body ->
        let lets' = extendVarEnvList lets prs
        in concat [ proof lets' oks b rhs ++ go lets' oks rhs | (b, rhs) <- prs ]
           ++ go lets' oks body
      App f a -> go lets oks f ++ go lets oks a
      Lam _ body -> go lets oks body
      Case scrut b _ alts ->
        let oks' | Just v <- scrutVar scrut
                 , varTermMode v == LogicalMode || v `elemVarSet` oks
                 , isNativeClosedIndexType (exprType scrut) =
                     extendVarSetList oks (b : concat [ bs | Alt _ bs _ <- alts ])
                 | otherwise = oks
        in go lets oks scrut ++ concat [ go lets oks' rhs | Alt _ _ rhs <- alts ]
      Cast x _ -> go lets oks x
      Tick _ x -> go lets oks x
      _ -> []

    proof lets oks b rhs
      | idName b `elemNameSet` names = [(idName b, badVars lets oks (unitVarSet b) rhs)]
      | otherwise = []

    badVars lets oks seen rhs = concatMap check (exprSomeFreeVarsList isId rhs)
      where
        check v
          | v `elemVarSet` seen = []
          | isJust (isDataConId_maybe v) = []
          | top_level v = [v]
          | leaf oks v = []
          | Just rhs' <- lookupVarEnv lets v
          , isLocalNode v rhs' || exprIsTrivial rhs' || isDictTy (idType v)
          = badVars lets oks (extendVarSet seen v) rhs'
          | otherwise = [v]

    -- An evaluation verdict for a separate declaration gives no premise
    -- for a pointwise proof. Inspect local terms and their free Ids instead.
    top_level v = isExternalName (idName v) || v `elemVarSet` tops
    leaf oks v = isCoVar v || varTermMode v == LogicalMode || v `elemVarSet` oks

    scrutVar (Var v) = Just v
    scrutVar (Cast x _) = scrutVar x
    scrutVar (Tick _ x) = scrutVar x
    scrutVar _ = Nothing

-- | Classify one SCC of top-level bindings (a unit), after the units it
-- depends on, and update local dictionary-function and size summaries.
-- See Note [Totality of desugared Core] in GHC.Tc.Gen.Totality.Walk,
-- Note [Internal size summaries] in GHC.Tc.Gen.Totality.SizeSummary, and
-- Note [Per-method dictionary totality footprints] in GHC.Tc.Gen.Totality.Dict.
classifyUnit
  :: ClassifyCtx
  -> (NameEnv TotalityStatus, NameEnv LocalDFunSummary, NameEnv SizeSummary)
  -> SCC (TopBinding, BindingCore)
  -> (NameEnv TotalityStatus, NameEnv LocalDFunSummary, NameEnv SizeSummary)
classifyUnit ctx (status_env, dfun_summaries, size_summaries) scc =
  let unit_pairs      = analyseUnit ctx status_env dfun_summaries size_summaries members
      status_env'     = extendNameEnvList status_env unit_pairs
      dfun_summaries' = extendDFunSummaries ctx status_env' dfun_summaries size_summaries members
      size_summaries' = extendSizeSummaries ctx size_summaries unit_pairs members
  in (status_env', dfun_summaries', size_summaries')
  where
    members = sortBy (\(a, _) (b, _) -> compareTopBinding a b) (flattenSCC scc)

-- | Phase 2: infer 'SizeSummary' entries for an SCC ONLY when every member of
-- the SCC achieved @Total CoreTotalityProv@ in Phase 1.
extendSizeSummaries
  :: ClassifyCtx
  -> NameEnv SizeSummary
  -> [(Name, TotalityStatus)]
  -> [(TopBinding, BindingCore)]
  -> NameEnv SizeSummary
extendSizeSummaries ctx size_summaries unit_pairs members
  | not (null unit_pairs)
  , all isCoreTotal unit_pairs =
      extendNameEnvList size_summaries (inferSccSizeSummaries ctx size_summaries members)
  | otherwise = size_summaries
  where
    isCoreTotal (_, Total CoreTotalityProv) = True
    isCoreTotal _                           = False

-- | Compute and store 'LocalDFunSummary' entries for any local dictionary
-- functions in a just-classified SCC.
extendDFunSummaries
  :: ClassifyCtx
  -> NameEnv TotalityStatus
  -> NameEnv LocalDFunSummary
  -> NameEnv SizeSummary
  -> [(TopBinding, BindingCore)]
  -> NameEnv LocalDFunSummary
extendDFunSummaries ctx status_env dfun_summaries size_summaries members =
  extendNameEnvList dfun_summaries
    [ (nm, buildLocalDFunSummary ctx status_env dfun_summaries size_summaries ldf st)
    | (tb, _) <- members
    , let nm = tbName tb
    , Just ldf <- [lookupNameEnv (cc_local_dfuns ctx) nm]
    , let st = fromMaybe (UnknownTotality UnsupportedBinding) (lookupNameEnv status_env nm)
    ]

{- Note [Totality-checking plugins]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A totality-checking plugin (installed via the 'totalityCheckPlugin' field of
'Plugin') provides a fallback for strongly connected components (SCCs) that
GHC's built-in totality checker classifies as 'UnknownTotality'.

Dispatch invariants:

1. Fallback-only: GHC always runs its built-in coverage, strict positivity,
   and size-change termination checks first. If every binding in an SCC is
   already 'Total', 'TotalAssuming', or 'NotTotal' (definite partiality from
   an explicit PARTIAL pragma or an unconditional bottom), GHC does not call
   any totality-checking plugin. A plugin never overrides a built-in total
   verdict or a definite partiality verdict.
2. Three-way outcome ('TotalityPluginResult'):
   - 'TotalityPluginTotal prov': certifies the SCC as total under a non-empty,
     trimmed provenance label @prov@ (parallel to @UnivCo (PluginProv prov)@)
     and stops the plugin chain. An empty or whitespace-only label is ignored
     so a plugin cannot forge 'CoreTotalityProv'.
   - 'TotalityPluginNotTotal prov doc': refutes the SCC as definitely partial
     ('NotTotal (PluginRefuted prov doc)') and stops the plugin chain.
   - 'TotalityPluginUnknown': defers to the next installed plugin, or keeps
     GHC's 'UnknownTotality' verdict if all plugins return unknown.
3. Transitive provenance and TERMINATING preservation: When a plugin certifies
   an SCC, GHC merges @mkPluginTotalityProv prov@ with the 'TotalityProvenance'
   of all upstream local and imported callees. If any upstream callee carries
   'VerdictTotalAssuming', GHC preserves 'TotalAssuming' so a plugin cannot
   silently erase an upstream TERMINATING assumption. Subsequent local and
   cross-module callers inherit 'PluginTotalityProv' transitively through
   'WalkOut.wo_prov' and interface verdicts ('VerdictTotal !TotalityProvenance').
4. Exception-safe lifecycle: 'withTotalityPlugins' wraps each plugin's
   'totalityPluginInit' and 'totalityPluginStop' in 'Control.Exception.bracket'
   so external solver resources are released even on exceptions.
5. Zero-cost fast path: When no 'totalityCheckPlugin' is installed, GHC runs
   the pure 'classifyUnit' fold directly without entering 'IO' per SCC.
-}

-- | Acquire and release per-module state for all active totality plugins.
-- See Note [Totality-checking plugins].
withTotalityPlugins
  :: HscEnv
  -> [TotalityCheckPlugin]
  -> ([TotalityCheckCtx -> [TcTypes.TotalityBinding] -> IO TotalityPluginResult] -> IO a)
  -> IO a
withTotalityPlugins _ [] k = k []
withTotalityPlugins hsc_env (TotalityCheckPlugin init_fn check_fn stop_fn : rest) k =
  bracket (init_fn hsc_env) stop_fn $ \st ->
    withTotalityPlugins hsc_env rest $ \rest_checks ->
      k (check_fn st : rest_checks)

-- | Extract a single 'TotalityVerdict' from an identifier's recorded
-- 'TotalityInfo', if present.
idRecordedVerdict :: Id -> Maybe TotalityVerdict
idRecordedVerdict = idRecordedVerdictWith (totalityInfo . idInfo)

idRecordedVerdictWith :: (Id -> TotalityInfo) -> Id -> Maybe TotalityVerdict
idRecordedVerdictWith get_info v = case get_info v of
  TotalityFun ver         -> Just ver
  TotalityDefault ver _   -> Just ver
  TotalityDFunInfo own fs -> Just (foldl' combineTwoVerdicts own (map dfunFieldWholeVerdict fs))
  TotalityUnchecked       -> Nothing

-- | Pre-collect recorded verdicts of all free imported identifiers appearing in
-- desugared module bindings (covering both home-unit and package imports).
collectImportedVerdicts :: (Id -> TotalityInfo) -> [(TopBinding, BindingCore)] -> NameEnv TotalityVerdict
collectImportedVerdicts get_info entries = mkNameEnv
  [ (idName v, ver)
  | (_, bc) <- entries
  , (_, rhs) <- bc_pairs bc
  , v <- exprSomeFreeVarsList isId rhs
  , Just ver <- [idRecordedVerdictWith get_info v]
  ]

-- | Trim leading and trailing whitespace from a plugin provenance label.
trimPluginProv :: String -> String
trimPluginProv = dropWhile isSpace . reverse . dropWhile isSpace . reverse

-- | Classify one SCC with fallback dispatch to installed totality plugins.
-- See Note [Totality-checking plugins].
classifyUnitWithPlugins
  :: HscEnv
  -> TcGblEnv
  -> ExternalPackageState
  -> NameEnv TotalityVerdict
  -> ClassifyCtx
  -> [TotalityCheckCtx -> [TcTypes.TotalityBinding] -> IO TotalityPluginResult]
  -> (NameEnv TotalityStatus, NameEnv LocalDFunSummary, NameEnv SizeSummary)
  -> SCC (TopBinding, BindingCore)
  -> IO (NameEnv TotalityStatus, NameEnv LocalDFunSummary, NameEnv SizeSummary)
classifyUnitWithPlugins hsc_env tcg_env eps imported_verdicts ctx plugins (status_env, dfun_summaries, size_summaries) scc = do
  let members       = sortBy (\(a, _) (b, _) -> compareTopBinding a b) (flattenSCC scc)
      builtin_pairs = analyseUnit ctx status_env dfun_summaries size_summaries members
      unknowns      = [ (nm, r) | (nm, UnknownTotality r) <- builtin_pairs ]
      has_not_total = any (\(_, st) -> case st of { NotTotal _ -> True; _ -> False }) builtin_pairs
  if null unknowns || has_not_total
    then do
      let status_env'     = extendNameEnvList status_env builtin_pairs
          dfun_summaries' = extendDFunSummaries ctx status_env' dfun_summaries size_summaries members
          size_summaries' = extendSizeSummaries ctx size_summaries builtin_pairs members
      pure (status_env', dfun_summaries', size_summaries')
    else do
      let (_, primary_r) = List.minimumBy (comparing (reasonRank . snd)) unknowns
          lookup_verdict nm
            | Just st <- lookupNameEnv status_env nm = Just (verdictOf st)
            | Just ver <- lookupNameEnv imported_verdicts nm = Just ver
            | Just (AnId v) <- lookupTypeEnv (eps_PTE eps) nm = idRecordedVerdict v
            | Just (AnId v) <- lookupTypeEnv (tcg_type_env tcg_env) nm = idRecordedVerdict v
            | otherwise = Nothing
          plugin_ctx = TotalityCheckCtx
            { tcc_hsc_env        = hsc_env
            , tcc_tcg_env        = tcg_env
            , tcc_lookup_verdict = lookup_verdict
            , tcc_builtin_reason = (reasonKind primary_r, ppr primary_r)
            }
          bindings = sccTotalityBindings members
      res <- runPlugins plugins plugin_ctx bindings
      let final_pairs     = applyPluginResult members lookup_verdict builtin_pairs res
          status_env'     = extendNameEnvList status_env final_pairs
          dfun_summaries' = extendDFunSummaries ctx status_env' dfun_summaries size_summaries members
      -- Plugin-certified SCCs never publish internal SizeSummary records.
      pure (status_env', dfun_summaries', size_summaries)
  where
    runPlugins [] _ _ = pure TotalityPluginUnknown
    runPlugins (check_fn : rest) pctx bs = do
      r <- check_fn pctx bs
      case r of
        TotalityPluginUnknown -> runPlugins rest pctx bs
        TotalityPluginTotal raw_prov
          | null (trimPluginProv raw_prov) -> runPlugins rest pctx bs
          | otherwise -> pure (TotalityPluginTotal (trimPluginProv raw_prov))
        TotalityPluginNotTotal raw_prov msg ->
          let prov = case trimPluginProv raw_prov of
                       "" -> "unnamed"
                       s  -> s
          in pure (TotalityPluginNotTotal prov msg)

    sccTotalityBindings members = go emptyNameSet members
      where
        go _ [] = []
        go seen ((tb, bc) : rest) =
          let (seen', here) = go_pairs seen tb (bc_pairs bc)
          in here ++ go seen' rest
        go_pairs seen _ [] = (seen, [])
        go_pairs seen tb ((b, rhs) : ps)
          | idName b `elemNameSet` seen = go_pairs seen tb ps
          | otherwise =
              let (seen', rest') = go_pairs (extendNameSet seen (idName b)) tb ps
                  binding = TcTypes.TotalityBinding
                    { TcTypes.tbId          = b
                    , TcTypes.tbExpr        = rhs
                    , TcTypes.tbSpan        = tbSpan tb
                    , TcTypes.tbUserBinding = tbUser tb
                    }
              in (seen', binding : rest')

    applyPluginResult _ _ builtin_pairs TotalityPluginUnknown = builtin_pairs
    applyPluginResult _ _ builtin_pairs (TotalityPluginNotTotal prov msg) =
      [ (nm, case st of
               UnknownTotality _ -> NotTotal (PluginRefuted prov msg)
               other             -> other)
      | (nm, st) <- builtin_pairs
      ]
    applyPluginResult members lookup_verdict builtin_pairs (TotalityPluginTotal prov) =
      let scc_names = mkNameSet (map (tbName . fst) members)
          callees =
            [ idName v
            | (_, bc) <- members
            , (_, rhs) <- bc_pairs bc
            , v <- exprSomeFreeVarsList isId rhs
            , not (idName v `elemNameSet` scc_names)
            ]
          (callee_prov, callee_assumed) = foldl' accum (CoreTotalityProv, emptyTotalityAssumptions) callees
          accum (p_acc, a_acc) nm = case lookup_verdict nm of
            Just (VerdictTotal p)          -> (mergeTotalityProv p_acc p, a_acc)
            Just (VerdictProductive p)     -> (mergeTotalityProv p_acc p, a_acc)
            Just (VerdictTotalAssuming ta) ->
              (p_acc, mergeTotalityAssumptions a_acc (fillStrippedAssumptions nm ta))
            _                              -> (p_acc, a_acc)
          new_status
            | not (isEmptyTotalityAssumptions callee_assumed) = TotalAssuming callee_assumed
            | otherwise = Total (mergeTotalityProv (mkPluginTotalityProv prov) callee_prov)
      in [ (nm, case st of
                  UnknownTotality _ -> new_status
                  other             -> other)
         | (nm, st) <- builtin_pairs
         ]

{- Note [Coinductive datatypes and future SizedTypes]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A datatype with {-# COINDUCTIVE T #-} requires the SizedTypes extension. GHC
records @algTcFixpoint = CoinductiveData@ on its 'AlgTyCon' and serializes it
in 'IfaceData'. Unlike inductive datatypes (@InductiveData@), values of @T@
denote potentially infinite greatest fixed points (nu) rather than finite
least fixed points (mu).

Three invariants govern every @CoinductiveData@ declaration:

  1. Strict positivity applies equally to inductive and coinductive
     datatypes (see Note [Positivity through type families and indices]).
  2. Recursive fields of a @CoinductiveData@ type must be lazy. Strict
     fields (@!@) force corecursion at construction time and break
     productivity.
  3. 'GHC.Tc.Gen.SizeChange' and 'GHC.Tc.Gen.Totality.SizeSummary' never emit
     inductive structural subterm or value-size edges through fields of a
     @CoinductiveData@ type. Mixing inductive elimination with coinductive
     introduction is unsound (Agda issue #1946).

Productivity is established through -XSizedTypes: 'AlgTyCon' and 'IfaceData'
carry polarized size variances (@algTcSizeVariances :: [SizeVariance]@,
contravariant '-' for coinductive size parameters), and sized corecursive SCCs
feed proven size-order edges (@<#@ -> 'SctStrict', @<=#@ -> 'SctEq') into
'GHC.Tc.Gen.SizeChange.sizeChange', producing 'VerdictProductive'.
-}

{- Note [Positivity through type families and indices]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The positivity check looks for the recursive TyCons in the field types of a
constructor. A syntactic search is not enough:

  * A type family can hide the occurrence. In
      type family Self where Self = T
      data T = MkT (Self -> Void)
    the field never names T, but it is `T -> Void`. So the check first
    normalises a field type with the visible family instances
    ('normaliseField'). Then it follows every closed type family
    application that is left: it takes the TyCons on the right-hand sides of
    all equations of the family ('reachableTyCons'). A source table of a
    large elimination, such as `dP u` on a retained field, is such a family.

  * The check cannot see the types that an application of an open family,
    an abstract closed family (@CTF_Abstract@ from an @hs-boot@ file), a
    withheld source table (@T:f@), a pair placeholder (@P1:@ / @P2:@), or an
    unverified uninterpreted family (@U:f@) stands for. Such an application
    counts as an occurrence of every TyCon ('isOpaqueFamilyWith'). An
    ordinary closed type family with zero equations (@type family Emp x
    where {}@) or a non-withheld uninterpreted family (@U:f@) cannot gain
    new equations elsewhere, so it is not opaque; any recursive TyCon or
    risky variable in its arguments is still rejected.
    See Note [Equationless closed and uninterpreted families in positivity].

  * Promoted data constructors (such as @y ': ys@ or @'(x, y)@) are
    generative and carry no negative arrows of their own, so in strictly
    positive positions the check recurses structurally over their arguments
    ('isPromotedDataCon'). Negative positions still require 'no_risk'.
    By contrast, index-only arguments of @(:~:)@ and kind-based shortcuts
    for phantom-parameter datatypes must stay checked: an equality witness
    @(x :~: c (c ()))@ or @(b :~: c (c ()))@ with higher-kinded existential
    @c :: Type -> Type@ encodes non-termination with zero recursion.

  * A GADT index can relate an existential type variable to the datatype
    itself. In
      data R a where
        MkR :: (c (c Unit) -> Void) -> R (c Unit)
    no field names R, but a match on `x :: R (R Unit)` gives `c ~ R` by the
    injectivity of type application, so the field is `R (R Unit) -> Void`
    and `w x = case x of MkR f -> f x` applies its own argument. Agda rejects
    such a constructor with a universe check, because it quantifies over
    `Set -> Set`; Haskell has `Type :: Type`, so this check rejects it
    instead. Other evidence can determine an existential variable too: a
    constraint (an equality, a superclass equality, or `Typeable` with
    `eqT`), and also a field, such as `b :~: S` or `TypeRep b` in
      data S = forall b. MkS (b :~: S) (b -> N)
    where `w s@(MkS Refl f) = f s` applies its own argument. So a test of
    the constraints is not enough. Every existential variable whose kind
    can hold the type of a value ('kindHoldsTypes') counts as a variable
    that carries the recursive TyCons in a position that is not strictly
    positive: to the left of an
    arrow, also inside another TyCon such as `Ap c` for
    `newtype Ap c = Ap (c (c Unit))`, whose field uses its parameter. In a
    strictly positive position, such as the field `p x` of
    `AllCons :: p x -> All p xs -> All p (x : xs)`, the variable is
    harmless. A universally quantified parameter is not affected: the type
    of the scrutinee fixes it, so it cannot make the type of a field equal
    to the type of the scrutinee. The containers check its uses. A
    variable of a data kind can hold a type too: with
    `data Box = B (Type -> Type)`, an existential `b :: Box` can be `B R`.

  * The universal variables of each constructor of a container TyCon are
    replaced by the TyCon's own type variables in its fields, so that the
    check sees the parameters that the container's arguments carry, also for
    an imported container. The constructor's existential variables stay.

  * A higher-order container such as @FieldStep lit red ord es es'@ can take
    a partially applied recursive TyCon (such as @RStep@ or
    @PrimFieldReduction sig@) as a parameter. The supplied prefix arguments
    must satisfy the recursive occurrence rules, and the container parameter
    becomes an active recursive variable. Inside the container's constructors,
    any application headed by an active recursive variable requires all
    arguments to carry no recursive or risky variables.

  * Container arguments that carry only a bare first-order risky existential
    variable (not tied to a recursive TyCon, constraint, or higher-kinded
    existential) stay in the risky set inside the container instead of being
    promoted to recursive variables. That keeps negative positions and
    compound arguments rejected while allowing strictly positive indexed
    fields such as @red x x'@ in non-recursive polymorphic GADTs.

  * A recursive occurrence of a datatype in a constructor field can pass a
    GADT existential index into a parameter that occurs negatively in another
    constructor (such as @HC a b -> HC (Maybe a) (Maybe b)@ alongside
    @HCFn :: (a -> b) -> HC a b@) when the argument is a family-free,
    first-order generative type that appears as a strict subterm of one of
    the constructor's GADT @eq_spec@ right-hand sides reached strictly through
    generative non-family, non-recursive constructors
    ('isStrictGenerativeEqSpecSubterm'). Because nominal equality decomposes
    generative constructors injectively, any ground instantiation of the
    scrutinee's universal index strictly bounds the type depth of that
    argument, preventing self-application cycles while continuing to reject
    unbounded existentials, higher-kinded applications such as @c (c ())@,
    and type-family indices.

The normalisation uses a fuel bound, so that a looping family cannot make
the check loop. Classes count as datatypes in all of these rules; see
Note [Class dictionaries in positivity].
-}

{- Note [Class dictionaries in positivity]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A class dictionary is a record of superclasses and methods, so it can hide a
negative occurrence as a datatype can:

  data T c = C (forall a. c a => a -> Void)
  class Into a where into :: a -> T Into
  instance Into (T Into) where into t = t

  f :: Into a => a -> Void
  f x = case into x of C h -> h x

  bad :: Void
  bad = f (C f)

T alone is strictly positive. But Into refers to @T Into@, which takes a
dictionary of Into to the left of an arrow. So Into is a record that contains a
function from itself, and @bad@ loops without a recursive function.

The check therefore treats a class as a datatype ('isAlgOrClassTyCon'):

  * A class is a node of the SCC graph, a container, and a declaration that
    the report can reject. Its superclasses are the constraints of its one data
    constructor and its methods are the fields. The constraint rule applies to
    superclasses: a superclass that mentions the SCC is an occurrence.

  * An associated type in a method is an application of an open family, so it
    counts as an occurrence. If such applications are the only reason for a
    failure, the check of each instance decides; see
    Note [Instances of classes with open families].

  * A dictionary of a non-positive class is not total. Every closed dictionary
    comes from a dictionary function, which applies the data constructor of the
    class. The walk rejects that application as it rejects any constructor of a
    non-positive type. A function with a class constraint stays total relative
    to its dictionary argument. 'dfunPositivityReason' also checks the class of
    each local dictionary function. Then a failure in one method, which has a
    better rank, cannot hide this one ('buildLocalDFunSummary').
    A direct call of a method at a known local instance does not use the
    dictionary: 'resolveLocalDictOps' replaces it by the method body, so the
    walk checks that body instead.

  * A class is not an inductive datatype with a size. 'isInductiveAlgTyCon',
    'sameInductiveScc' and the index-only and law-field rules of
    GHC.Core.Positivity use 'isAlgDataTyCon', which excludes classes. These
    rules accept programs, so they can leave classes out.

The check cannot see evidence that decides type equality at run time, such as
@Typeable@; see Note [Higher-order structural subterms and Acc] in
GHC.Tc.Gen.Totality.Subterm.
-}

{- Note [Instances of classes with open families]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A class can use an open family in its methods:

  class K a where { type R a; k :: R a -> Void }
  data Box = K () => Box
  instance K () where { type R () = Box; k b = case b of Box -> k @() b }

@k @() Box@ loops. The declarations do not show the cycle; only the equation of
the instance does. A rule that rejects every such class is sound, but it also
rejects Generic, Generic1 and IsList. At an instance the family reduces, so the
check can use the real type.

'declPositivity' defers a class ('DeferredClass') if the class is strictly
positive when applications of open families do not count as occurrences. GHC
does not report the class. A function that is polymorphic in the class stays
total relative to its dictionary.

'dfunPositivityReason' checks each local instance of a deferred class. It takes
the context of the instance, and the superclasses and methods of the class at
the instance head, and normalises these types. 'dictReachesOpaque' then follows
the constructors of every datatype and class that the types mention, in all
packages. The dictionary function is not total if the search finds one of these:

  * An application of an opaque family, in the types or in a declaration. Every
    deferred class has one, so this covers a cycle through the same or another
    deferred class. It also covers a datatype with a field @F Int@ when only a
    later module defines @F Int@, and two instances that each see the family of
    the other one as stuck.

  * An abstract declaration of an hs-boot file. It can hide a dictionary; see
    Note [Abstract types in positivity].

The search uses the actual types in two places, because the families are always
stuck at the variables of a declaration:

  * A superclass. The dictionary contains the dictionary of the superclass, so the
    search takes the superclasses and methods of that class at its arguments. This
    is only for a superclass in the head of the search. A class in a field of a
    datatype can be the other half of a cycle, as in Box, and stays opaque.

  * A type-level lambda. It is a family of its own, with the variables of its scope
    as arguments: @\e -> e :~: Unit w@ becomes @Lam w e = e :~: Unit w@, and a type
    mentions @Lam Nat@. The search reduces @Lam Nat e@ at a fresh variable e, and
    goes on with the result. A use of the lambda gives an instance of this result.

A coercion in a type holds no value, so the families in a coercion do not count.

An application of a data family stands for the TyCon of its instance. The
verdict of the dictionary function records the result, so only the module of the
instance computes it. A later family instance cannot change it, because no
application is stuck.

Why this is enough. The premise is that every datatype and class in use is
strictly positive in the module that declares it, and stays so in all others;
see Note [The verdict of the declaring module]. The instance check adds nothing
for a declaration that the check of declarations accepts wrongly. The search
sees the fields of an imported declaration as the declaring module does, because
a field that only a later equation completes does not meet this premise.

A dictionary type that passes the check is like a datatype whose parameters are
the type variables of the instance. It refers only to declarations that are
positive and that do not reach a deferred class. So a cycle must go through an
argument of the instance. The declaration of a datatype or a class has to name
that argument, as in @data Box = K (Id Box) => Box@. There the constraint
mentions the SCC, and the check of the declaration rejects it. If a family hides
the argument, the application is stuck in that declaration. Then the datatype is
non-positive, or the class is deferred and the search finds it.
This argument is on paper. It is not mechanized.
-}

{- Note [The verdict of the declaring module]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A field can use an open family that is stuck in the module of its declaration:

  module C where { type family F a; data D = D (F ()) }
  module N where { type instance F () = W; mkD :: W -> D; mkD = D }

D is non-positive in C. In N, the equation is visible, so a new check of D in N
could accept it. That is unsound. The datatype W can lead back to D in a module
that does not see the equation:

  module C where { class K a where k :: a -> D
                 ; data Box = Box (forall a. K a => a -> Void); data W = W Box }

The functions that use Box are total in C, and the functions that use D would be
total in N. No module uses a datatype that it knows to be non-positive, but a
proof of Void in a third module calls all of these functions and loops.

So an imported declaration keeps the verdict of its own module. The check runs
again, because the interface does not record the verdict, but it uses only the
family instances that the declaring module could see ('declaringFamEnvs'). These
are the instances of that module and of the modules in the 'dep_finsts' of its
interface. An equation from another module does not count, and the application
stays opaque. A module without an interface, such as a GHCi prompt, has an
unknown list, so every application of an open family in it is opaque.

The check of a local declaration sees all instances, so it finds a cycle that
the local module closes. The SCC graph also uses all instances. A later equation
can only add members to the SCC of an imported declaration.

With this rule, every constructor that a total function uses has fields that are
complete in the declaring module. Imports are not cyclic, so a cycle through
declarations only is inside one module, or it uses an hs-boot file.
-}

-- | The family instances that the module of a declaration or an equation could see.
-- See Note [The verdict of the declaring module].
declaringFamEnvs :: Module -> FamInstEnvs -> [ModIface] -> PackageIfaceTable -> Name -> FamInstEnvs
declaringFamEnvs this_mod fam_envs home_ifaces pit = \nm ->
  case nameModule_maybe nm of
    Just m | m /= this_mod -> fromMaybe (visibleFrom [m]) (lookupModuleEnv views m)
    _                      -> fam_envs
  where
    -- The views are lazy. Only a field that reaches an open family forces one.
    views = mapModuleEnv (\iface -> visibleFrom (mi_module iface : dep_finsts (mi_deps iface))) $
              extendModuleEnvList pit [ (mi_module iface, iface) | iface <- home_ifaces ]
    visibleFrom mods =
      let mod_set = mkModuleSet mods
      in filterFamInstEnvs (maybe False (`elemModuleSet` mod_set) . nameModule_maybe . getName) fam_envs

{- Note [Non-positive equations of type families]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A cycle does not need a declaration. Equations are enough:

  module C where { type family F a; type family G a }
  module A where { type instance F () = G () -> Void }
  module B where { type instance G () = F () }

F () is a function from itself to Void. GHC does not accept this cycle in one
module: the reduction of F () does not end. But A and B can export functions that
convert one step, and a third module uses only these functions. It loops and
needs no recursion, no datatype and no class.

So an equation is a declaration too. It is non-positive if its right side has an
application of an opaque family in a position that is not strictly positive. The
equation is seen as its own module sees it; see
Note [The verdict of the declaring module]. A cycle that is not strictly positive
contains such an equation. Take an equation of the cycle with the next application
in a bad position. In its own module, that application is stuck and the equation
is found, or it reduces, and the search continues with the next equation. If all
of them reduce, the cycle is in one module.

An application in a strictly positive position is harmless, as in

  type instance Elem (Maybe a) = Elem a

The arguments of a stuck application are not a strictly positive position, because
an equation from another module can use them to the left of an arrow.

A cast that can use a non-positive equation makes the binding not total. GHC gives
such a cast as a 'UnivCo' with the two end types only. So 'nonPositiveEquation'
repeats the reduction. For each application of a family in the end types, it checks
the equations that are not apart from the arguments, and continues with the result.
For an application that reduces, such as @Rep Shape@, this is the equation that GHC
used. Another equation of the same family does not matter. On the right side, a data
family with a visible instance is its representation type, so a field of type Char#,
with @URec Char@ in its Rep, is not an application of an opaque family.

An application that does not reduce, such as @Rep a@, can still use an equation,
because a local equality can determine the variable. The end types are then the
only sign. So the check is strict there: it takes every equation that can match,
and goes on with their right sides. A cast without a 'UnivCo' or an axiom has no
family step, and a function such as @to (from x)@ has no cast. GHC can also write a
cast that uses only a local equality as a 'UnivCo'. It has no family step if the
variable is an equality of the two end types.

The rule also covers closed families, because an equation of a closed family can
mention an open one.
-}

{- Note [The table of family equations]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
From each cast, 'nonPositiveEquation' follows the equations of type families. The
families of a module can call each other, as the tables of functions over a large
syntax do. Then a new search for each cast walks the whole group each time. That is
too slow: it can take most of the compile time of a module. So the search uses a
table for the module ('EquationTable'). The table has two parts:

  * For each family: can a search from this family find a non-positive equation? In
    most modules no family can, and a cast needs only a lookup for each family in its
    end types. The answer can be yes too often, but never no by mistake. It follows
    every family that occurs anywhere in a right side: in an argument, without all of
    its arguments, as a type-level lambda, or in a kind that the type contains. The
    search visits only applications in the end types, in their arguments and in right
    sides, so every family that it visits has a path in the table. Neither of them
    looks at the kind of a type variable.
    An equation that is harmless only at the kinds of some uses counts as
    non-positive here. The search decides again at the kinds of the use.

  * For each equation of the families that can: what does a search from its right
    side find? This does not depend on the cast, because the search takes the right
    side with the variables of the equation. The equations can use each other, so the
    table computes one answer for each strongly connected component.

What remains for a cast is to reduce its applications, and to find the equations that
an application can use if it does not reduce. The heads of the patterns exclude most
equations before the unification.

An application of an open family that reduces, such as @Rep (Maybe Int)@, does not use
the table. An open family can have an equation for each instance in the program, and
the table needs all of them. So the search decides such an application from the
equations that match it. A cast at a stuck @Rep a@ needs all equations, because a
local equality can select each of them.

The table starts from the TyCons that the module mentions. If a cast mentions another
family, the search makes a table for that cast. The limit for the number of reductions
holds for each cast and for each equation separately.
-}

{- Note [Abstract types in positivity]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
An hs-boot file can declare a datatype or a class without its definition:

  module KA where { data K }                                     -- hs-boot
  module KB where { import {-# SOURCE #-} KA; data T = C (K -> Int) }
  module KA where { import KB; data K = MkK T }

KB cannot see that K holds T. So an abstract type counts as an occurrence of
every TyCon, as an application of an opaque family does ('isOpaqueTyConWith').
T is non-positive in KB, and the functions of KB that use T are not total. A
class is not deferred for this reason, because its instances do not change it.

In a strictly positive position an abstract type is harmless, as in @data T = C K@.
The negative occurrence must then be in the definition of K. KA sees the fields
of T, so the check of K finds it. The arguments of an abstract type are not a
strictly positive position, because its definition can use them to the left of an
arrow.

The fields of T can still refer to the abstract TyCon when GHC compiles KA, with
the same name as the local K. 'pfe_resolve' finds the local TyCon. Without it,
the SCC graph loses the edge from T to K, and the check of K accepts
@data K = MkK (T -> Int)@.
-}

{- Note [Taking something large out of a type]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A program can loop without recursion when it gets a type constructor back from a
type. Here neither datatype is recursive:

  data R a = forall (t :: Type -> Type). MkR (a :~: t ()) (t a)
  data N a = MkN (R a -> Void)

  notR :: R (N ()) -> Void
  notR r = case r of MkR Refl (MkN n) -> n r

  bad :: Void
  bad = notR (MkR Refl (MkN notR))

The match on Refl gives @N () ~ t ()@, and GHC concludes @N ~ t@. So the field of
type @t a@ holds a function that accepts @r@. This is Russell's paradox: @R a@ says
that the predicate inside @a@ holds of @a@. It needs an injective map from type
constructors to types, and a way to invert it. No model with arbitrary predicates
has such a map (Sieczkowski, Stepanenko, Sterling and Birkedal, POPL 2024).

The positivity of R and N does not show it. So the checker rejects the step that
takes something large out of something small, and compares the order of kinds
('isLargerKind'):

  * @Type@ and @Constraint@ have order 0. The order of a function kind is one above
    the order of its argument, or the order of its result if that is higher.
  * A kind that holds no types, such as @Nat@, is below all others.
  * Data that holds only types of kind @Type@, such as @[Type]@, has order 0.
  * The order of a kind variable is unknown, and so is the order of data that
    stores a type constructor or hides something. It is not at most anything, also
    not at most itself. But @k -> Type@ has at least order 0, whatever k is.
  * A part is not larger if it has the same kind as the whole, and this kind ends
    in Type. Alt f ~ Alt g at @k -> Type@ gives f ~ g. This is harmless, because
    the model can store f x in the type Alt f x, separately for each x.

A step out of a promoted data constructor is always allowed, because data does not
store something larger than its own kind.

There are two ways to take such a step:

  * A coercion. 'SelCo' and 'LRCo' take an equality of type applications apart, and
    so does the axiom that replaces 'LRCo' at a matchable head. A binding with such
    a coercion is not total ('largeProjection'). Its callers follow through their
    verdicts. GHC binds the step to a coercion variable, and the simple optimiser can
    move it into a 'UnivCo', which keeps only the variables. So the check runs on the
    Core before the optimiser ('usesLargeProjection') and again in the walk. It also
    looks at the evidence bindings at the top level, where GHC puts the evidence of
    a quantified constraint. 'outer' and 'inner' of Data.Type.Equality take this step.

  * An equation of a closed family, as in @Arg (t x) b = t b@. Core shows the use of
    the equation only as a 'UnivCo' with the two end types. So the rule is in the
    positivity check: such a family is opaque ('isProjectingFamily'). A datatype or
    class that uses it to the left of an arrow is then non-positive, also behind
    another family. A program can also use the equation only in casts: with
    @Un (D g) = g@, it goes from @t x@ to @Un (D t) x@, rewrites under Un with
    @D t ~ D N@, and gets @N x@. So such an equation, of an open or closed family,
    also counts as non-positive for a cast; see
    Note [Non-positive equations of type families]. An equation that does not use
    the large part on its right side, such as @Unwrap (f a) = a@, is harmless. So is a
    part that another pattern gives without such a step, because then the equation
    only compares the two. An open family is opaque in any case.

The derived equation @Rep (Alt f a) = ... K1 (f a)@ uses f, which is larger than
@Alt f a@. But @f a@ is a field type of Alt, so the equation gives nothing that a
match on Alt does not give: from Alt t a ~ Alt s a and a value of type t a, the
constructor, a cast and a match give a value of type s a. So 'isProjectingEquation'
ignores the field types of a datatype in the patterns. Two conditions are necessary:

  * The subterm is exactly a field type. It is not sufficient that the right side is
    a type of order 0 and that all its variables come from one pattern:

      data Fix (f :: Type -> Type)
      type instance Diag (Fix f) = f (Fix f)

    With this equation, Fix encodes t as a type, and Diag applies t to its own code.

  * The datatype is positive, as its own module sees it. With a constructor
    @MkFix (f (Fix f))@ the match itself makes the paradox, and Fix is non-positive. A
    cast that mentions Fix is not total then. But the end types of a cast do not always
    mention Fix, because a local equality can hide it. So the condition is explicit.

A closed family does not use this exception in the positivity check, because the
positivity of the datatype can depend on the family.

The kinds of a use can make an equation harmless. A product pattern in a type-level
let uses this family of GHC.Internal.TupleProjection:

  type family ProductUnapply (witness :: a -> p) (product :: p) :: (a -> p, a) where
    ProductUnapply witness (f x) = '(f, x)

With p = Type and a = Type -> Type, it takes t out of D t. But in the pattern of
let (Grid a b) = g, the kind p is Grid, and both parts hold no types. So the check
of a cast replaces the kind variables of the equation by the kinds of the use. A
kind variable of the use stays unknown. This is the rule for a coercion, which also
looks at the actual kinds. The positivity check does not see a use, so there the
family is opaque for every kind.

The rule does not reject @Compose f g ~ Compose h k@ gives @f ~ h@, because both
sides have the order of the part. It rejects @Compose f g a ~ Compose h k a@ gives
@f ~ h@: the type has order 0. That the rule is sufficient is an argument on paper.
-}

{- Note [Equationless closed and uninterpreted families in positivity]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A closed type family with no equations ('CTF Nothing') arises in four ways:

  1. A user declaration @type family Emp x where {}@. No other module can
     add equations to a closed family. An @hs-boot@ abstract closed family
     uses 'CTF_Abstract' instead.
  2. A withheld source table @T:f@ whose equations were omitted because the
     owner body was withheld. Another module or runtime context can equate it
     to an arbitrary type, so imported empty @T:f@ families stay opaque. A
     local certified @T:f@ ('SourceTableId' with 'NominalSourceTable') is not
     withheld during 'checkModuleTotality' (withholding runs later during
     interface generation), so a local empty-equation table such as an
     empty-domain @absurd :: Empty -> a@ has genuinely zero equations and is
     not opaque.
  3. Private pair-field placeholders @P1:f@ and @P2:f@, which stand for
     unevaluated pair components and must stay opaque.
  4. An uninterpreted term family @U:f@ created for a function without
     checked equations (such as @absurd :: Void -> a@ or a function over an
     indexed argument). As long as @U:f@ is not from an @hs-boot@ import and
     its owner @f@ is not withheld ('isWithheldBodyId'), no equations can be
     added to @U:f@ outside its defining module. Local @TyCon@s are also
     refreshed through 'tcg_type_env' ('pfe_resolve') so equations published
     after datatype declarations are always visible.

Because any recursive 'TyCon' or risky variable inside an argument of an
equationless family is already caught by 'tyConsOfType', 'tyCoVarsOfType',
and the unreduced-family rejection in 'strictlyPositiveInSet', treating cases
(1) and non-withheld (4) as non-opaque preserves strict positivity while
accepting empty closed families and uninterpreted calls such as @absurd v@.
-}

-- | Build a 'PosFamEnv' covering all closed and uninterpreted families
-- reachable from @seeds@.
-- See Note [Equationless closed and uninterpreted families in positivity].
mkPosFamEnv :: HscEnv -> TcGblEnv -> FamInstEnvs -> (Name -> Bool) -> [TyCon] -> IO PosFamEnv
mkPosFamEnv hsc_env tcg_env fam_envs is_source_imp seeds = do
  let this_mod = tcg_semantic_mod tcg_env
      resolve tc = case lookupTypeEnv (tcg_type_env tcg_env) (tyConName tc) of
        Just (ATyCon tc') -> tc'
        _                 -> tc
      fams = collectAllFams resolve fam_envs seeds
      candidates =
        [ tc
        | tc0 <- fams
        , let tc = resolve tc0
              nm = tyConName tc
              occ = getOccName nm
        , Just (CTF Nothing) <- [closedTypeFamily_maybe tc]
        , isJust (uninterpretedTermOcc occ)
          || (nameModule_maybe nm == Just this_mod && isJust (sourceTableTermOcc occ))
        ]
  safe_names <- foldM (check_one this_mod) emptyNameSet candidates
  pure PosFamEnv
    { pfe_resolve       = resolve
    , pfe_is_source_imp = is_source_imp
    , pfe_safe_empty    = safe_names
    , pfe_projecting    = mkNameEnv [ (tyConName tc, isProjectingFamily tc) | tc <- map resolve fams ]
    , pfe_open_ok       = False
    , pfe_stuck_ok      = False
    }
  where
    check_one this_mod acc tc
      | nm `elemNameSet` acc = pure acc
      | is_source_imp nm     = pure acc
      | Just term_occ <- sourceTableTermOcc (getOccName nm)
      , Just mod_ <- nameModule_maybe nm
      , mod_ == this_mod
      = do
          orig_nc <- readMVar (nsNames (hsc_NC hsc_env))
          let safe = case lookupOrigNameCache orig_nc mod_ term_occ of
                Just owner_nm
                  | Just (AnId owner) <- lookupTypeEnv (tcg_type_env tcg_env) owner_nm
                  , not (isWithheldBodyId owner)
                  , SourceTableId _ tbl NominalSourceTable <- idDetails owner
                  -> tyConName tbl == nm
                _ -> False
          pure (if safe then extendNameSet acc nm else acc)
      | Just term_occ <- uninterpretedTermOcc (getOccName nm)
      , Just mod_ <- nameModule_maybe nm
      = do
          safe <- if mod_ == this_mod
            then do
              orig_nc <- readMVar (nsNames (hsc_NC hsc_env))
              pure $ case lookupOrigNameCache orig_nc mod_ term_occ of
                Just owner_nm
                  | Just (AnId owner) <- lookupTypeEnv (tcg_type_env tcg_env) owner_nm
                  -> not (isWithheldBodyId owner)
                _ -> False
            else if isInteractiveModule mod_
            then pure False
            else do
              owner_nm <- lookupNameCache (hsc_NC hsc_env) mod_ term_occ
              if is_source_imp owner_nm
                then pure False
                else case wiredInNameTyThing_maybe owner_nm of
                  Just (AnId owner) -> pure (not (isWithheldBodyId owner))
                  Just _            -> pure False
                  Nothing -> do
                    mb_thing <- lookupType hsc_env owner_nm
                    case mb_thing of
                      Just (AnId owner) -> pure (not (isWithheldBodyId owner))
                      Just _            -> pure False
                      Nothing
                        | isWiredInName owner_nm -> pure False
                        | otherwise -> do
                            res <- initIfaceLoad hsc_env (importDecl owner_nm)
                            pure $ case res of
                              Succeeded (AnId owner) -> not (isWithheldBodyId owner)
                              _                      -> False
          pure (if safe then extendNameSet acc nm else acc)
      | otherwise = pure acc
      where
        nm = tyConName tc
