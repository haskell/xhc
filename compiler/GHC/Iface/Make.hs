
{-# LANGUAGE NondecreasingIndentation #-}

{-
(c) The University of Glasgow 2006-2008
(c) The GRASP/AQUA Project, Glasgow University, 1993-1998
-}

-- | Module for constructing @ModIface@ values (interface files),
-- writing them to disk and comparing two versions to see if
-- recompilation is required.
module GHC.Iface.Make
   ( mkPartialIface
   , mkPartialIfaceWithRuleHeads
   , mkFullIface
   , mkIfaceTc
   , mkIfaceTcWithStamps
   , proofBodyNames
   , mkRecompUsageInfo
   , lateRecompUsageInfo
   , mkInstalledProofUnits
   , mkIfaceExports
   )
where

import GHC.Prelude

import GHC.Hs
import qualified GHC.LanguageExtensions as LangExt

import GHC.Stg.EnforceEpt.TagSig (StgCgInfos)
import GHC.StgToCmm.Types (CmmCgInfos (..))

import GHC.Tc.Utils.TcType
import GHC.Tc.Utils.Monad
import GHC.Tc.Gen.OpenTypeEval (openTypeConstantSignature, openTypeFunctionSignature)
import GHC.Tc.Gen.SourceTable (isImportedTableWithoutEquations, isStructuralSourceTable, sourceEquationOwnerOcc, sourceRuleOwners, withheldBodyUses, withholdSourceBodies)
import GHC.Tc.Errors.Types ( TcRnMessage(TcRnExportedBodyUsesWithheld) )
import GHC.Tc.Reuse.Key (pluginsPreventReuse)
import GHC.Driver.Errors ( printOrThrowDiagnostics )
import GHC.Driver.Errors.Types ( GhcMessage(GhcTcRnMessage) )
import GHC.Driver.Config.Diagnostic ( initDiagOpts, initPrintConfig )
import GHC.Iface.Env ( lookupNameCache )
import GHC.Core.Termination ( logicalConstructorFnSig_maybe, totalityInfoAssumesPragmas )
import GHC.Core.TyCon ( TyConBndrVis(..), closedFamilyTyConCoAxiom_maybe, synTyConRhs_maybe, tyConKind, tyConName, isAlgTyCon, isClassTyCon, isNewTyCon, tyConDataCons )
import GHC.Utils.Error ( mkMsgEnvelope )
import GHC.Types.Error ( mkMessages )
import GHC.Data.Bag ( listToBag )

import GHC.Iface.Warnings
import GHC.Iface.Decl
import GHC.Iface.Syntax
import GHC.Iface.DefinitionStamp (DefinitionStamps, noDefinitionStamps, writeDefinitionStamps)
import GHC.Iface.Recomp
import GHC.Iface.Recomp.Tables
import GHC.Iface.Load
import GHC.Iface.RuleScope (ruleModulesBelow, ruleModulesForInterface)
import GHC.Iface.Ext.Fields
import GHC.HsToCore.Breakpoints.Types (ModBreaks)

import GHC.CoreToIface

import GHC.Core
import GHC.Core.Class
import GHC.Core.Coercion (coercionSize)
import GHC.Core.Coercion.Axiom
import GHC.Core.ConLike (ConLike(PatSynCon, RealDataCon))
import GHC.Core.DataCon (classDataCon, dataConRepArgTys, dataConExTyCoVars, dataConWorkId)
import GHC.Core.Dependent (hasExistentialExpr, hasNativeDepFunType, hasNativeDependentProgram, hasRetainedRuleHead)
import GHC.Core.FVs (exprSomeFreeVars)
import GHC.Core.InstEnv
import GHC.Core.FamInstEnv
import GHC.Core.PatSyn (patSynBuilder, patSynMatcher, patSynSig)
import GHC.Core.Ppr
import GHC.Core.Predicate (classMethodInstTy, getClassPredTys_maybe, isCoVarType)
import GHC.Core.RoughMap ( RoughMatchTc(..) )
import GHC.Core.TyCo.Rep (Type(ForAllTy, FunTy, DepFunTy, DepDictTy), scaledThing)
import GHC.Core.TyCo.FVs (tyConsOfTypes)
import GHC.Core.Type (splitTyConApp_maybe)
import GHC.Core.Utils (exprWeightExceeds)

import GHC.Builtin.KnownKeys (ioTyConKey, trTyConTyConKey)
import GHC.Builtin.KnownOccs (kindRepTyConOcc, trModuleTyConOcc)
import GHC.Builtin.Modules (gHC_TYPES)

import GHC.Driver.Config.HsToCore.Usage
import GHC.Driver.Env
import GHC.Driver.DynFlags
import GHC.Driver.Plugins

import GHC.Types.Basic (DefMethSpec(GenericDM), isStableUserSource)
import GHC.Types.Id
import GHC.Types.Id.Info (IdDetails(CheckedClosureSourceTableId, UninterpTableId, WithheldBodyId), LogicalResultStatus(NoLogicalResult), vanillaIdInfo)
import GHC.Types.Unique (hasKey)
import GHC.Types.Unique.Set (nonDetEltsUniqSet)
import GHC.Types.Var ( TerminationMode(..), VarBndr(..), depFunTermMode, forAllTermMode, funTyTermMode, isCoVar )
import GHC.Types.Var.Env ( lookupVarEnv, mkVarEnv )
import GHC.Types.Var.Set ( elemVarSet, emptyVarSet
                           , isEmptyVarSet, minusVarSet
                           , unionVarSet, unionVarSets )
import GHC.Types.Fixity.Env
import GHC.Types.ForeignStubs (ForeignStubs (NoStubs))
import GHC.Types.InlinePragma (isNeverActive, isOpaquePragma)
import GHC.Types.SafeHaskell
import GHC.Types.Annotations
import GHC.Types.Name
import GHC.Types.Avail
import GHC.Types.Name.Reader
import GHC.Types.Name.Env
import GHC.Types.Name.Set
import GHC.Types.DefaultEnv ( ClassDefaults (..), DefaultEnv, defaultList )
import GHC.Types.Totality ( DFunFieldTotality(..), ReasonKind(ReasonSourceImport), TotalityInfo(..), TotalityVerdict(..), filterTotalityAssumptions )
import GHC.Types.Unique.DSet
import GHC.Types.TypeEnv
import GHC.Types.SourceFile
import GHC.Types.TyThing
import GHC.Types.CompleteMatch
import GHC.Types.Name.Cache

import GHC.Utils.Outputable
import GHC.Utils.Panic
import GHC.Utils.Logger
import GHC.Utils.Binary
import GHC.Utils.Fingerprint (Fingerprint, fingerprint0)
import GHC.Iface.Binary

import GHC.Data.FastString
import GHC.Data.Maybe

import GHC.HsToCore.Docs
import GHC.HsToCore.Usage

import GHC.Unit
import GHC.Unit.External ( eps_PTE )
import GHC.Unit.Module.Warnings
import GHC.Unit.Module.ModIface
import GHC.Unit.Module.ModDetails
import GHC.Unit.Module.ModGuts
import GHC.Unit.Module.ModSummary
import GHC.Unit.Module.Deps
import GHC.Unit.Module.WholeCoreBindings (encodeIfaceForeign, emptyIfaceForeign)

import qualified Data.Bits as Bits
import Data.Char ( isUpper )
import Data.Function
import Data.List ( sortBy )
import Data.Ord
import Data.IORef
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Traversable
import Data.Foldable ( for_ )
import Data.Word ( Word8 )

{-
************************************************************************
*                                                                      *
\subsection{Completing an interface}
*                                                                      *
************************************************************************
-}

mkPartialIface :: HscEnv
               -> CoreProgram
               -> ModDetails
               -> ModSummary
               -> [ImportUserSpec]
               -> ModGuts
               -> IO PartialModIface
mkPartialIface hsc_env core_prog mod_details mod_summary import_decls guts =
  mkPartialIfaceWithRuleHeads hsc_env core_prog mod_details mod_summary import_decls guts emptyNameSet Nothing emptyNameSet emptyNameSet noDefinitionStamps

-- | Variant of 'mkPartialIface' preserving typechecked source-rule heads even
-- when interface pragmas are omitted. The second 'NameSet' contains the
-- functions whose bodies the export list withholds ('tcg_withheld_bodies').
-- See Note [Exporting function bodies] in "GHC.Tc.Gen.SourceTable". The last
-- argument has the definitions that the stored proofs of the module use.
mkPartialIfaceWithRuleHeads
  :: HscEnv
  -> CoreProgram
  -> ModDetails
  -> ModSummary
  -> [ImportUserSpec]
  -> ModGuts
  -> NameSet
  -> Maybe NameSet
  -> NameSet
  -> NameSet
  -> DefinitionStamps
  -> IO PartialModIface
mkPartialIfaceWithRuleHeads hsc_env core_prog mod_details mod_summary import_decls
  ModGuts{ mg_module       = this_mod
         , mg_hsc_src      = hsc_src
         , mg_usages       = usages
         , mg_proof_units  = proof_units
         , mg_deps         = deps
         , mg_rdr_env      = rdr_env
         , mg_fix_env      = fix_env
         , mg_warns        = warns
         , mg_safe_haskell = safe_mode
         , mg_trust_pkg    = self_trust
         , mg_docs         = docs
         , mg_modBreaks    = modBreaks
         }
  source_rule_owners withheld_bodies trusted_tcs total_pragmas definition_stamps
  = do
      self_recomp <- traverse (mkSelfRecomp hsc_env this_mod (ms_hs_hash mod_summary)) usages
      mkIface_ hsc_env this_mod core_prog hsc_src deps rdr_env import_decls fix_env warns self_trust
                safe_mode self_recomp proof_units docs mod_details modBreaks source_rule_owners withheld_bodies trusted_tcs total_pragmas
                definition_stamps

-- | Warn about each published body that calls a function whose body the
-- interface withholds: -Wexported-body-uses-withheld.
-- See Note [Exporting function bodies] in "GHC.Tc.Gen.SourceTable".
warnWithheldBodyUses :: HscEnv -> Module -> NameSet -> TypeEnv -> IO ()
warnWithheldBodyUses hsc_env this_mod withheld type_env = do
    let uses = withheldBodyUses this_mod withheld type_env
        local_owners = mkNameEnv [ (tyConName t, idName v) | AnId v <- typeEnvElts type_env
                                                           , Just t <- [sourceTableId_maybe v] ]
        callee c = case lookupNameEnv local_owners (tyConName c) of
          Just g -> pure g
          Nothing | Just occ <- sourceEquationOwnerOcc (nameOccName (tyConName c))
                  -> lookupNameCache (hsc_NC hsc_env) (nameModule (tyConName c)) occ
          Nothing -> pure (tyConName c)
    table_uses <- for uses $ \(f, c) -> do
      g <- callee c
      pure (nameSrcSpan f, f, g)
    -- An instance method that reduces through the table of another function
    -- publishes that table. See Note [Checked dictionary methods] in
    -- GHC.Types.Id.
    alias_uses <- fmap concat $ for [ d | AnId d <- typeEnvElts type_env ] $ \d ->
      fmap concat $ for (sourceMethodAliases d) $ \(sel, target) -> do
        hidden <- withheld_target target
        pure [ (nameSrcSpan (idName d), sel, target) | hidden ]
    let msgs = [ mkMsgEnvelope diag_opts loc neverQualify
                   (GhcTcRnMessage (TcRnExportedBodyUsesWithheld f g))
               | (loc, f, g) <- table_uses ++ alias_uses ]
    printOrThrowDiagnostics (hsc_logger hsc_env) (initPrintConfig dflags) diag_opts
      (mkMessages (listToBag msgs))
  where
    dflags = hsc_dflags hsc_env
    diag_opts = initDiagOpts dflags
    withheld_target target
      | nameIsLocalOrFrom this_mod target = pure (target `elemNameSet` withheld)
      | otherwise = lookupType hsc_env target >>= \case
          Just (AnId v) | Just t <- sourceTableId_maybe v -> pure (isImportedTableWithoutEquations this_mod t)
          _ -> pure False

-- | Fully instantiate an interface. Adds fingerprints and potentially code
-- generator produced information.
--
-- CmmCgInfos is not available when not generating code (-fno-code), or when not
-- generating interface pragmas (-fomit-interface-pragmas). See also
-- Note [Conveying CAF-info and LFInfo between modules] in GHC.StgToCmm.Types.
mkFullIface :: HscEnv -> PartialModIface -> Maybe StgCgInfos -> Maybe CmmCgInfos -> ForeignStubs -> [(ForeignSrcLang, FilePath)] -> IO ModIface
mkFullIface hsc_env partial_iface mb_stg_infos mb_cmm_infos stubs foreign_files = do
    let decls
          | gopt Opt_OmitInterfacePragmas (hsc_dflags hsc_env)
          = mi_decls partial_iface
          | otherwise
          = updateDecl (mi_decls partial_iface) mb_stg_infos mb_cmm_infos

    -- See Note [Foreign stubs and TH bytecode linking]
    mi_simplified_core <- for (mi_simplified_core partial_iface) $ \simpl_core -> do
        fs <- encodeIfaceForeign (hsc_logger hsc_env) (hsc_dflags hsc_env) stubs foreign_files
        return $ (simpl_core { mi_sc_foreign = fs })

    full_iface <-
      {-# SCC "addFingerprints" #-}
      addFingerprints hsc_env $ set_mi_simplified_core mi_simplified_core $ set_mi_decls decls partial_iface

    -- Debug printing
    let unit_state = hsc_units hsc_env
    putDumpFileMaybe (hsc_logger hsc_env) Opt_D_dump_hi "FINAL INTERFACE" FormatText
      (pprModIface unit_state full_iface)
    final_iface <- shareIface (hsc_NC hsc_env) (flagsToIfCompression $ hsc_dflags hsc_env) full_iface
    return final_iface

-- | Compress an 'ModIface' and share as many values as possible, depending on the 'CompressionIFace' level.
-- See Note [Sharing of ModIface].
--
-- We compress the 'ModIface' by serialising the 'ModIface' to an in-memory byte array, and then deserialising it.
-- The deserialisation will deduplicate certain values depending on the 'CompressionIFace' level.
-- See Note [Deduplication during iface binary serialisation] for how we do that.
--
-- Additionally, we cache the serialised byte array, so if the 'ModIface' is not modified
-- after calling 'shareIface', 'writeBinIface' will reuse that buffer without serialising the 'ModIface' again.
-- Modifying the 'ModIface' forces us to re-serialise it again.
shareIface :: NameCache -> CompressionIFace -> ModIface -> IO ModIface
shareIface _ NormalCompression mi = do
  -- In 'NormalCompression', the sharing isn't reducing the memory usage, as 'Name's and 'FastString's are
  -- already shared, and at this compression level, we don't compress/share anything else.
  -- Thus, for a brief moment we simply double the memory residency for no reason.
  -- Therefore, we only try to share expensive values if the compression mode is higher than
  -- 'NormalCompression'
  pure mi
shareIface nc compressionLevel  mi = do
  bh <- openBinMem initBinMemSize
  start <- tellBinWriter bh
  putIfaceWithExtFields QuietBinIFace compressionLevel bh mi
  rbh <- shrinkBinBuffer bh
  seekBinReader rbh start
  res <- getIfaceWithExtFields nc rbh
  forceModIface res
  return res

-- | Initial ram buffer to allocate for writing interface files.
initBinMemSize :: Int
initBinMemSize = 1024 * 1024 -- 1 MB

updateDecl :: [IfaceDecl] -> Maybe StgCgInfos -> Maybe CmmCgInfos -> [IfaceDecl]
updateDecl decls Nothing Nothing = decls
updateDecl decls m_stg_infos m_cmm_infos
  = map update_decl decls
  where
    (non_cafs,lf_infos) = maybe (mempty, mempty)
                                (\cmm_info -> (ncs_nameSet (cgNonCafs cmm_info), cgLFInfos cmm_info))
                                m_cmm_infos
    tag_sigs = fromMaybe mempty m_stg_infos

    update_decl decl@(IfaceId { ifName = nm, ifIdInfo = infos })
      | let not_caffy = elemNameSet nm non_cafs
      , let mb_lf_info = lookupNameEnv lf_infos nm
      , let sig = lookupNameEnv tag_sigs nm
      , warnPprTrace (isNothing mb_lf_info) "updateDecl" (text "Name without LFInfo:" <+> ppr nm) True
        -- Only allocate a new IfaceId if we're going to update the infos
      , isJust mb_lf_info || not_caffy || isJust sig
      = decl { ifIdInfo =
          (if not_caffy then (HsNoCafRefs :) else id) $
          (if isJust sig then (HsTagSig (fromJust sig):) else id) $
          (case mb_lf_info of
             Nothing -> infos -- LFInfos not available when building .cmm files
             Just lf_info -> HsLFInfo (toIfaceLFInfo nm lf_info) : infos) }

    update_decl decl
      = decl




-- | Make an interface from the results of typechecking only.  Useful
-- for non-optimising compilation, or where we aren't generating any
-- object code at all ('NoBackend').
mkIfaceTc :: HscEnv
          -> SafeHaskellMode    -- The safe haskell mode
          -> ModDetails         -- gotten from mkBootModDetails, probably
          -> ModSummary
          -> Maybe CoreProgram
          -> Maybe ModBreaks
          -> TcGblEnv           -- Usages, deprecations, etc
          -> IO ModIface
mkIfaceTc = mkIfaceTcWithStamps noDefinitionStamps

-- | Variant of 'mkIfaceTc' with the definitions that the stored proofs of the module use.
mkIfaceTcWithStamps :: DefinitionStamps -> HscEnv -> SafeHaskellMode -> ModDetails -> ModSummary
                    -> Maybe CoreProgram -> Maybe ModBreaks -> TcGblEnv -> IO ModIface
mkIfaceTcWithStamps definition_stamps hsc_env safe_mode mod_details mod_summary mb_program mb_modBreaks
  tc_result@TcGblEnv{ tcg_mod = this_mod,
                      tcg_src = hsc_src,
                      tcg_imports = imports,
                      tcg_import_decls = import_decls,
                      tcg_rdr_env = rdr_env,
                      tcg_fix_env = fix_env,
                      tcg_warns = warns
                    }
  = do    let pluginModules = map lpModule (loadedPlugins (hsc_plugins hsc_env))
          let home_unit     = hsc_home_unit hsc_env
          let dflags        = ms_hspp_opts mod_summary
          let deps = mkDependencies home_unit
                                    (tcg_mod tc_result)
                                    (tcg_imports tc_result)
                                    (map mi_module pluginModules)
                                    (ruleModulesForInterface hsc_env tc_result (sourceRuleOwners (tcg_rules tc_result)))

          usage <- mkRecompUsageInfo hsc_env tc_result
          proof_units <- mkInstalledProofUnits hsc_env tc_result
          docs  <- extractDocs dflags tc_result
          self_recomp <- traverse (mkSelfRecomp hsc_env this_mod (ms_hs_hash mod_summary)) usage

          trusted_tcs <- readIORef (tcg_trusted_tcs tc_result)
          total_pragmas <- readIORef (tcg_total tc_result)
          partial_iface <- mkIface_ hsc_env
                   this_mod (fromMaybe [] mb_program) hsc_src
                   deps rdr_env import_decls
                   fix_env warns
                   (imp_trust_own_pkg imports) safe_mode self_recomp proof_units
                   docs
                   mod_details
                   mb_modBreaks
                   (sourceRuleOwners (tcg_rules tc_result))
                   (tcg_withheld_bodies tc_result)
                   trusted_tcs
                   total_pragmas
                   definition_stamps

          mkFullIface hsc_env partial_iface Nothing Nothing NoStubs []

{- Note [Installed proof dependencies]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Suppose package P stores the simplified Core of f, but no unfolding.
A client C can use this Core to check a proof with a type that mentions
P.T:f. A later client that imports C reconstructs P.T:f from P. If we
replace P under the same unit ID and keep its ABI, the old proof can
then have a different type. Even a fresh compiler can accept False :~: True.

* Include the stored bindings in the full interface hash in addFingerprints.
  Leave the ABI of an ordinary function alone. A term use of f still needs
  only the ABI. See Note [Source tables of imported functions] in
  GHC.Tc.Gen.ImportedTable.
* Include the rule heads of 'sourceRuleHeadsField' in this hash too. With
  -fomit-interface-pragmas, the interface has no other trace of a user
  rule. GHC rejects a proof that uses a function with such a rule. So a
  rule that is added in a module that the proof records must invalidate
  the old proof.
* If a check asked which rules count, record also each module below with a
  user rule for a function of another module. The whole interface hash is
  necessary. GHC follows the unfoldings of the functions that a rule
  mentions, so a hash of the rules alone misses a change there. An installed
  proof does not notice when another module gets its first such rule.
  See Note [Rules that count for a module] in GHC.Iface.RuleScope.
* A proof records the full interface hashes of the installed modules
  whose tables or bodies it uses. This includes callees of a table.
  Carry these hashes through imports, even if an intermediate module
  only forwards the proof. A home module can also become an installed
  module. Keep the dependency list in stable usage order.
* Use the full-interface check in checkModUsage when C has source.
  Also save the installed part in an interface field. An installed C
  need not contain self-recompilation data. Check this field before
  loading C and require a rebuild on a mismatch. The list is transitive,
  so this check need not load a graph of declarations.
* An empty list needs no field. The reader must still distinguish this
  case from files made before the compiler checked proof dependencies.
  See ifaceCheckedProofDepsBit in GHC.Unit.Module.ModIface.
* Closed compile-time evaluation in types ('GHC.Tc.Gen.ClosedEval') links
  and executes compiled code from installed units. An installed unit can
  change its object or shared library without changing its interface hash
  (for example at -O0 -fomit-interface-pragmas without
  -fwrite-if-simplified-core), or a direct callee in an ordinary installed
  unit without -XDependentTypes can call a transitive installed unit whose
  implementation changed under the same ABI.
* Record every transitively linked external non-boot unit in
  'scs_closed_eval_units', fingerprint its compiled library files on disk
  independently of the client build way and file paths
  ('installedUnitCodeFingerprint' in GHC.Iface.Load), and carry these
  @(UnitId, Fingerprint)@ pairs transitively through imports in
  'installedProofUnitsField' (@ghc.installed-proof-units.v1@). Check them
  both in 'checkInstalledProofDeps' when loading an installed interface and
  in 'checkVersions' during home-module recompilation.
-}

-- | The function tables of other modules that the declarations of this module
-- reach through a type.
-- See Note [Fresh hashes of function tables] in GHC.Iface.Recomp.Tables.
tablesInTypes :: HscEnv -> TcGblEnv -> IO NameSet
tablesInTypes hsc_env env = do
  has_dep_imports <- readIORef (tcg_has_dep_imports env)
  let is_table tc = isJust (functionTable_maybe (getOccName tc))
      things = typeEnvElts (tcg_type_env env)
      axiom_types ax = [ ty | br <- fromBranches (coAxiomBranches ax), ty <- coAxBranchRHS br : coAxBranchLHS br ]
      types (AnId v) = [idType v]
      types (AConLike (RealDataCon con)) = [idType (dataConWorkId con)]
      types (AConLike (PatSynCon ps)) = let (_, ty, _) = patSynMatcher ps in [ty]
      types (ACoAxiom ax) | is_table (coAxiomTyCon ax) = []
                          | otherwise = axiom_types ax
      types (ATyCon tc)
        | is_table tc = []
        | otherwise = tyConKind tc : maybeToList (synTyConRhs_maybe tc)
                      ++ maybe [] axiom_types (closedFamilyTyConCoAxiom_maybe tc)
      mentioned = nonDetEltsUniqSet $ tyConsOfTypes $
        concatMap types things
        ++ map (idType . instanceDFunId) (tcg_insts env)
        ++ concatMap (axiom_types . toBranchedAxiom . famInstAxiom) (tcg_fam_insts env)
      foreign_table tc = is_table tc && not (nameIsLocalOrFrom (tcg_semantic_mod env) (tyConName tc))
  pure $ if xopt LangExt.DependentTypes (hsc_dflags hsc_env) || has_dep_imports
    then mkNameSet [ tyConName tc | tc <- reachedFamilies (followsTable hsc_env) (filter is_table mentioned)
                                  , foreign_table tc ]
    else emptyNameSet

-- | Collect the body-level Names whose defining modules justify proofs or
-- published source tables in this module.
proofBodyNames :: HscEnv -> TcGblEnv -> IO NameSet
proofBodyNames hsc_env tc_result = do
  let dflags = hsc_dflags hsc_env
  scs <- readIORef (tcg_source_check tc_result)
  -- Include imported pattern-synonym helpers inlined into published source
  -- tables, plus imported pattern synonyms referenced by local pattern-synonym
  -- definitions (so transitive chains A.P1 -> B.P2 -> C.g stay tracked even
  -- when -O2 inlines A.$bP1 into B.$bP2).
  imported_patsyn_deps <-
    if null (tcg_patsyns tc_result) || not (xopt LangExt.DependentTypes dflags)
      then pure emptyNameSet
      else do
        eps <- hscEPS hsc_env
        let is_imported_patsyn nm = case lookupTypeEnv (eps_PTE eps) nm of
              Just (AConLike (PatSynCon _)) -> True
              _                             -> False
        pure (filterNameSet is_imported_patsyn (mkUsedNames tc_result))
  let patsyn_helpers = mkNameSet
        [ h
        | AnId fn <- typeEnvElts (tcg_type_env tc_result)
        , CheckedClosureSourceTableId _ _ hs <- [idDetails fn]
        , h <- hs
        , is_patsyn_helper_occ (nameOccName h) ]
  type_tables <- tablesInTypes hsc_env tc_result
  pure (scs_table_uses scs `unionNameSet` scs_evaluated_uses scs `unionNameSet` scs_read_bodies scs
        `unionNameSet` type_tables
        `unionNameSet` patsyn_helpers `unionNameSet` imported_patsyn_deps)

-- | Collect the installed interfaces that justify this module's proofs.
installedProofUses :: HscEnv -> TcGblEnv -> NameSet -> IO (Map.Map Module Fingerprint)
installedProofUses hsc_env env body_names = do
    let this_mod = tcg_mod env
        external m = moduleUnitId m `Set.notMember` hsc_all_home_unit_ids hsc_env
        body_modules = Set.fromList [ m | n <- nonDetEltsUniqSet body_names
                                    , not (isWiredInName n)
                                    , Just m <- [nameModule_maybe n]
                                    , not (isHoleModule m || isInteractiveModule m)
                                    , external m ]
        imports = Map.keysSet (imp_mods (tcg_imports env))
    -- If a check asked for rules, record the modules whose rules count.
    -- See Note [Rules that count for a module] in GHC.Iface.RuleScope.
    scs <- readIORef (tcg_source_check env)
    let rule_modules = if scs_asked_rules scs then Set.fromList (ruleModulesBelow hsc_env env) else Set.empty
        providers = Set.union body_modules rule_modules
        modules = Set.delete this_mod (Set.union providers imports)
    checked <- forM (Set.toList modules) $ \m -> do
        if m `Set.member` providers
          then do
            iface <- initIfaceLoad hsc_env $
                       loadSysInterface (text "installed proof dependency") m
            deps <- installedProofDeps (hsc_NC hsc_env) iface
            pure ((m, mi_iface_hash iface) : deps)
          else do
            mb_iface <- lookupIfaceByModuleHsc hsc_env m
            maybe (pure []) (installedProofDeps (hsc_NC hsc_env)) mb_iface
    pure (Map.fromList (concat checked))

-- | Collect the installed non-boot unit library hashes that justify closed
-- compile-time evaluations in this module or its imports.
-- See Note [Installed proof dependencies].
mkInstalledProofUnits :: HscEnv -> TcGblEnv -> IO [(UnitId, Fingerprint)]
mkInstalledProofUnits hsc_env env = do
    scs <- readIORef (tcg_source_check env)
    body_names <- proofBodyNames hsc_env env
    let this_mod = tcg_mod env
        external m = moduleUnitId m `Set.notMember` hsc_all_home_unit_ids hsc_env
        providers = Set.fromList [ m | n <- nonDetEltsUniqSet body_names
                                    , not (isWiredInName n)
                                    , Just m <- [nameModule_maybe n]
                                    , not (isHoleModule m || isInteractiveModule m)
                                    , external m ]
        imports = Map.keysSet (imp_mods (tcg_imports env))
        modules = Set.delete this_mod (Set.union providers imports)
    direct <- forM (Set.toList (scs_closed_eval_units scs)) $ \uid -> do
        mb_fp <- installedUnitCodeFingerprint hsc_env uid
        pure (uid, fromMaybe fingerprint0 mb_fp)
    inherited <- forM (Set.toList modules) $ \m -> do
        if m `Set.member` providers
          then do
            iface <- initIfaceLoad hsc_env $
                       loadSysInterface (text "installed proof unit dependency") m
            installedProofUnits (hsc_NC hsc_env) iface
          else do
            mb_iface <- lookupIfaceByModuleHsc hsc_env m
            maybe (pure []) (installedProofUnits (hsc_NC hsc_env)) mb_iface
    pure (Map.toList (Map.fromList (concat inherited ++ direct)))

-- | Carry proof dependencies to interface construction in both compilation paths.
mkRecompUsageInfo :: HscEnv -> TcGblEnv -> IO (Maybe [Usage])
mkRecompUsageInfo hsc_env tc_result = do
  let dflags = hsc_dflags hsc_env
  scs <- readIORef (tcg_source_check tc_result)
  body_names <- proofBodyNames hsc_env tc_result
  proofs <- installedProofUses hsc_env tc_result body_names
  if not (gopt Opt_WriteSelfRecompInfo dflags)
    then return (if Map.null proofs then Nothing else Just (addHomeRuleUsageInfo proofs []))
    else do
     let home_rule_deps = scs_home_rule_deps scs
         source_names = mkUsedNames tc_result
         used_names = source_names `unionNameSet` body_names
         -- See Note [Ordinary fingerprints] in GHC.Iface.Recomp.Tables.
         can_change n = not (isWiredInName n) && not (nameIsLocalOrFrom (tcg_semantic_mod tc_result) n)
                        && canChange hsc_env n
         uses_body = nameSetAny can_change body_names ||
                     nameSetAny (\n -> isJust (functionTable_maybe (nameOccName n)) && can_change n) source_names
         -- See Note [Plugins and definition reuse] in GHC.Tc.Reuse.Key.
         no_plugins = not (pluginsPreventReuse hsc_env)
     dep_files <- (readIORef (tcg_dependent_files tc_result))
     dep_dirs  <- (readIORef (tcg_dependent_dirs tc_result))
     (needed_links, needed_pkgs) <- readIORef (tcg_th_needed_deps tc_result)
     let uc = (initUsageConfig hsc_env)
                { uc_ordinary = tcg_src tc_result == HsSrcFile && no_plugins && not uses_body }
         plugins = hsc_plugins hsc_env
         fc = hsc_FC hsc_env
         unit_env = hsc_unit_env hsc_env

     -- Do NOT use semantic module here; this_mod in mkUsageInfo
     -- is used solely to decide if we should record a dependency
     -- or not.  When we instantiate a signature, the semantic
     -- module is something we want to record dependencies for,
     -- but if you pass that in here, we'll decide it's the local
     -- module and does not need to be recorded as a dependency.
     -- See Note [Identity versus semantic module]
     usages <- initIfaceLoad hsc_env $
        mkUsageInfo uc plugins fc unit_env
          (tcg_mod tc_result)
          (imp_mods (tcg_imports tc_result))
          (tcg_import_decls tc_result)
          used_names
          dep_files
          dep_dirs
          (tcg_merged tc_result)
          needed_links
          needed_pkgs
     return (Just (addHomeRuleUsageInfo (Map.union proofs home_rule_deps) usages))

-- | The usages after the driver published tables from the final Core. If this read
-- more bodies, compute the usages again. The second argument is the state at the
-- time of the first usages.
-- See Note [Ordinary fingerprints] in GHC.Iface.Recomp.Tables.
lateRecompUsageInfo :: HscEnv -> TcGblEnv -> SourceCheckState -> ModGuts -> IO ModGuts
lateRecompUsageInfo hsc_env tc_result early guts = do
  late <- readIORef (tcg_source_check tc_result)
  let same :: Eq a => (SourceCheckState -> a) -> Bool
      same field = field late == field early
  if same scs_read_bodies && same scs_table_uses && same scs_evaluated_uses && same scs_asked_rules
    then pure guts
    else do
      usages <- mkRecompUsageInfo hsc_env tc_result
      proof_units <- mkInstalledProofUnits hsc_env tc_result
      pure guts { mg_usages = usages, mg_proof_units = proof_units }

mkIface_ :: HscEnv -> Module -> CoreProgram -> HscSource
         -> Dependencies -> GlobalRdrEnv -> [ImportUserSpec]
         -> NameEnv FixItem -> Warnings GhcRn
         -> Bool
         -> SafeHaskellMode
         -> Maybe IfaceSelfRecomp
         -> [(UnitId, Fingerprint)]
         -> Maybe Docs
         -> ModDetails
         -> Maybe ModBreaks
         -> NameSet
         -> Maybe NameSet
         -> NameSet
         -> NameSet
         -> DefinitionStamps
         -> IO PartialModIface
mkIface_ hsc_env
         this_mod core_prog hsc_src deps rdr_env import_decls fix_env src_warns
         pkg_trust_req safe_mode self_recomp proof_units
         docs
         ModDetails{  md_defaults  = defaults,
                      md_insts     = insts,
                      md_fam_insts = fam_insts,
                      md_rules     = rules,
                      md_anns      = anns,
                      md_types     = type_env,
                      md_exports   = exports,
                      md_complete_matches = complete_matches }
-- NB:  notice that mkIface does not look at the bindings
--      only at the TypeEnv.  The previous Tidy phase has
--      put exactly the info into the TypeEnv that we want
--      to expose in the interface
        modBreaks
        source_rule_owners
        withheld_bodies
        trusted_tcs
        total_pragmas
        definition_stamps
  = do
    iface_rules <- traverse (coreRuleToIfaceRule hsc_env type_env) rules
    for_ withheld_bodies $ \withheld -> warnWithheldBodyUses hsc_env this_mod withheld type_env
    let home_unit    = hsc_home_unit hsc_env
        semantic_mod = homeModuleNameInstantiation home_unit (moduleName this_mod)
        entities = typeEnvElts (withholdSourceBodies (fromMaybe emptyNameSet withheld_bodies) type_env)

        simplified_core =
          if gopt Opt_WriteIfSimplifiedCore dflags
          then Just (IfaceSimplifiedCore [ toIfaceTopBind b | b <- core_prog ] modBreaks emptyIfaceForeign)
          else Nothing
        raw_decls = [ tyThingToIfaceDecl entity
                    | entity <- entities,
                      let name = getName entity,
                      not (isImplicitTyThing entity),
                         -- No implicit Ids and class tycons in the interface file
                      not (isWiredInName name),
                         -- Nor wired-in things; the compiler knows about them anyhow
                      nameIsLocalOrFrom semantic_mod name ]
                         -- Sigh: see Note [Root-main Id] in GHC.Tc.Module
                         -- NB: ABSOLUTELY need to check against semantic_mod,
                         -- because all of the names in an hsig p[H=<H>]:H
                         -- are going to be for <H>, not the former id!
                         -- See Note [Identity versus semantic module]
        local_iface_occs = mkOccSet
          [ occ
          | d <- raw_decls
          , occ <- getOccName d : ifaceDeclImplicitBndrs d ]
        iface_rule_heads = mkNameSet
          [ ifRuleHead rule
          | rule <- iface_rules
          , not (ifRuleAuto rule)
          , not (isNeverActive (ifActivation rule)) ]
        all_rule_heads_set = source_rule_owners `unionNameSet` iface_rule_heads
        local_rule_occs = mkOccSet
          [ nameOccName nm
          | nm <- nameSetElemsStable all_rule_heads_set
          , nameIsLocalOrFrom semantic_mod nm ]
        decls = map (sanitizeIfaceDeclTotality (gopt Opt_WriteTotality dflags)
                                               semantic_mod local_iface_occs trusted_tcs total_pragmas
                                               all_rule_heads_set local_rule_occs) raw_decls

        fixities    = sortBy (comparing fst)
          [(occ,fix) | FixItem occ fix <- nonDetNameEnvElts fix_env]
          -- The order of fixities returned from nonDetNameEnvElts is not
          -- deterministic, so we sort by OccName to canonicalize it.
          -- See Note [Deterministic UniqFM] in GHC.Types.Unique.DFM for more details.
        warns       = toIfaceWarnings src_warns
        iface_insts = map instanceToIfaceInst $ fixSafeInstances safe_mode (instEnvElts insts)
        iface_fam_insts = map famInstToIfaceFamInst fam_insts
        trust_info  = setSafeMode safe_mode
        annotations = map mkIfaceAnnotation anns
        icomplete_matches = map mkIfaceCompleteMatch complete_matches
        !rdrs = mkIfaceTopEnv rdr_env

    let all_rule_heads = nameSetElemsStable $ filterNameSet isExternalName all_rule_heads_set
        stripped_rule_heads = nameSetElemsStable $ filterNameSet isExternalName $
          source_rule_owners `minusNameSet` iface_rule_heads
    let withheld_set = fromMaybe emptyNameSet withheld_bodies
        core_rule_heads = mkNameSet
          [ ru_fn r
          | r@Rule{} <- rules
          , not (isAutoRule r)
          , not (isNeverActive (ruleActivation r)) ]
        teb_rule_heads = all_rule_heads_set `unionNameSet` core_rule_heads
        teb_local_rule_occs = local_rule_occs `unionOccSets` mkOccSet
          [ nameOccName nm
          | nm <- nameSetElemsStable core_rule_heads
          , nameIsLocalOrFrom semantic_mod nm ]
        type_eval_bodies = mkTypeEvalBodies dflags semantic_mod withheld_set
                                            teb_rule_heads teb_local_rule_occs
                                            type_env local_iface_occs decls core_prog
    fields0 <- if null all_rule_heads
      then pure emptyExtensibleFields
      else writeFieldWith sourceRuleHeadsField
             (\bh -> putWithUserData QuietBinIFace NormalCompression bh
                       (all_rule_heads, stripped_rule_heads))
             emptyExtensibleFields
    fields1 <- case type_eval_bodies of
      Nothing  -> pure fields0
      Just teb -> writeFieldWith typeEvalBodiesField
                    (\bh -> putWithUserData QuietBinIFace NormalCompression bh teb)
                    fields0
    -- See Note [Ordinary fingerprints] in GHC.Iface.Recomp.Tables.
    let structural = sortBy stableNameCmp [tyConName tc | ATyCon tc <- entities, isStructuralSourceTable tc]
    fields_structural <- if null structural
      then pure fields1
      else writeFieldWith structuralTablesField
             (\bh -> putWithUserData QuietBinIFace NormalCompression bh structural) fields1
    -- See Note [Installed proof dependencies].
    let proof_deps = [ (m, fp) | Just sr <- [self_recomp]
                              , UsageHomeModuleInterface m fp <- mi_sr_usages sr
                              , moduleUnitId m `Set.notMember` hsc_all_home_unit_ids hsc_env ]
    fields2 <- if null proof_deps
      then pure fields_structural
      else writeFieldWith installedProofDepsField
             (\bh -> putWithUserData QuietBinIFace NormalCompression bh proof_deps) fields_structural
    fields3 <- if null proof_units
      then pure fields2
      else writeFieldWith installedProofUnitsField
             (\bh -> putWithUserData QuietBinIFace NormalCompression bh proof_units) fields2
    fields <- writeDefinitionStamps definition_stamps fields3
    direct_dep_flags <- forM (Set.toList (dep_direct_mods deps)) $ \(_, uid, gwib) -> do
      let mod = mkModule (RealUnit (Definite uid)) (gwib_mod gwib)
      maybe (False, False) (\i -> (mi_has_dep_constructs i, mi_has_logical_constructs i))
        <$> lookupIfaceByModuleHsc hsc_env mod
    let direct_dep_has_dep     = any fst direct_dep_flags
        direct_dep_has_logical = any snd direct_dep_flags
        has_existential = any decl_has_existential decls || any rule_has_existential iface_rules
        has_depfun_unfold = any has_special_depfun_unfold decls
        -- Ordinary user RULES (all_rule_heads / sourceRuleHeadsField) do not
        -- make a module dependently typed; gating mi_has_dep_constructs on
        -- them would set the flag on base/Prelude and defeat ordinary-Haskell
        -- fast paths in every downstream module.
        has_dep_constructs = has_existential
                          || has_depfun_unfold
                          || any decl_has_dep decls
                          || any rule_has_dep iface_rules
                          || direct_dep_has_dep
        has_logical_constructs = direct_dep_has_logical
                              || any decl_has_logical decls
                              || any rule_has_logical iface_rules
        dep_flags :: Word8
        !dep_flags = (if has_dep_constructs then Bits.bit ifaceHasDepConstructsBit else 0)
                 .|. (if has_existential then Bits.bit ifaceHasExistentialBit else 0)
                 .|. (if has_depfun_unfold then Bits.bit ifaceHasDepFunUnfoldingBit else 0)
                 .|. (if has_logical_constructs then Bits.bit ifaceHasLogicalConstructsBit else 0)

    pure $ emptyPartialModIface this_mod
          -- Need to record this because it depends on the -instantiated-with flag
          -- which could change
          & set_mi_sig_of           (if semantic_mod == this_mod
                                      then Nothing
                                      else Just semantic_mod)
          & set_mi_hsc_src          hsc_src
          & set_mi_dep_flags        dep_flags
          & set_mi_self_recomp      (if gopt Opt_WriteSelfRecompInfo dflags
                                     then self_recomp else Nothing)
          & set_mi_deps             deps
          & set_mi_exports          (mkIfaceExports exports)

          & set_mi_defaults         (defaultsToIfaceDefaults defaults)

          -- Sort these lexicographically, so that
          -- the result is stable across compilations
          & set_mi_insts            (sortBy cmp_inst     iface_insts)
          & set_mi_fam_insts        (sortBy cmp_fam_inst iface_fam_insts)
          & set_mi_rules            (sortBy cmp_rule     iface_rules)

          & set_mi_fixities         fixities
          & set_mi_warns            warns
          & set_mi_anns             annotations
          & set_mi_top_env          rdrs
          & set_mi_decls            decls
          & set_mi_simplified_core  simplified_core
          & set_mi_trust            trust_info
          & set_mi_trust_pkg        pkg_trust_req
          & set_mi_complete_matches (icomplete_matches)
          & set_mi_docs             docs
          & set_mi_abi_hashes       ()
          & set_mi_ext_fields       fields
          & set_mi_hi_bytes         PartialIfaceBinHandle

  where
     cmp_rule     = lexicalCompareFS `on` ifRuleName
     -- Compare these lexicographically by OccName, *not* by unique,
     -- because the latter is not stable across compilations:
     cmp_inst     = comparing (nameOccName . ifDFun)
     cmp_fam_inst = comparing (nameOccName . ifFamInstTcName)

     dflags = hsc_dflags hsc_env

     -- We only fill in mi_top_env if the module was compiled to byte
     -- code.  Otherwise, the compiler may not have retained all the
     -- top-level bindings and they won't be in the TypeEnv (see
     -- Desugar.addExportFlagsAndRules).  The mi_top_env field is used
     -- by GHCi to decide whether the module has its full top-level
     -- scope available. (#5534)
     mkIfaceTopEnv :: GlobalRdrEnv -> IfaceTopEnv
     mkIfaceTopEnv rdr_env
        = let !exports = sortAvails $ gresToAvailInfo $ globalRdrEnvElts $ globalRdrEnvLocal rdr_env
              !imports = mkIfaceImports import_decls
           in IfaceTopEnv exports imports

     ifFamInstTcName = ifFamInstFam

     has_special_depfun_unfold (IfaceId { ifType = ty, ifIdInfo = infos })
       | hasIfaceDepFunType ty = any is_special infos
       where
         is_special (HsUnfold _ (IfCoreUnfold src _ _ rhs))
           = isStableUserSource src
             && (hasIfacePackageExpr rhs
                 || hasIfaceScopedDictType ty
                 || has_iface_scoped_dict_expr rhs)
         is_special _ = False
     has_special_depfun_unfold _ = False

     has_iface_scoped_dict_expr = go_expr
       where
         go_expr IfaceDictApp{} = True
         go_expr (IfaceType ty) = hasIfaceScopedDictType ty
         go_expr (IfaceCo co) = hasIfaceScopedDictCo co
         go_expr (IfaceTuple _ args) = any go_expr args
         go_expr (IfaceLam (bndr, _, _) rhs) = go_bndr bndr || go_expr rhs
         go_expr (IfaceApp fun arg) = go_expr fun || go_expr arg
         go_expr (IfaceIndexedConArg _ arg) = go_expr arg
         go_expr (IfaceRetainedCharArg arg) = go_expr arg
         go_expr (IfaceRetainedNaturalArg arg) = go_expr arg
         go_expr (IfaceCase scrut _ alts) =
           go_expr scrut || any (\(IfaceAlt _ _ rhs) -> go_expr rhs) alts
         go_expr (IfaceECase scrut ty) = go_expr scrut || hasIfaceScopedDictType ty
         go_expr (IfaceLet binding rhs) = go_bind binding || go_expr rhs
         go_expr (IfaceCast rhs co) = go_expr rhs || hasIfaceScopedDictCo co
         go_expr (IfaceLitRubbish _ ty) = hasIfaceScopedDictType ty
         go_expr (IfaceFCall _ ty) = hasIfaceScopedDictType ty
         go_expr (IfaceTick (IfaceBreakpoint _ args) rhs) =
           any go_expr args || go_expr rhs
         go_expr (IfaceTick _ rhs) = go_expr rhs
         go_expr (IfacePack s w rhs) =
           hasIfaceScopedDictType s || hasIfaceScopedDictType w || go_expr rhs
         go_expr (IfaceUnpack (_, k) (w, _, ty) pkg body) =
           hasIfaceScopedDictType k || hasIfaceScopedDictType w
             || hasIfaceScopedDictType ty || go_expr pkg || go_expr body
         go_expr _ = False

         go_bndr (IfaceTvBndr (_, k)) = hasIfaceScopedDictType k
         go_bndr (IfaceIdBndr (w, _, ty)) =
           hasIfaceScopedDictType w || hasIfaceScopedDictType ty

         go_bind (IfaceNonRec binder rhs) = go_pair (binder, rhs)
         go_bind (IfaceRec pairs) = any go_pair pairs

         go_pair (IfLetBndr _ ty info _, rhs) =
           hasIfaceScopedDictType ty || go_expr rhs || any go_info info

         go_info (HsUnfold _ (IfCoreUnfold _ _ _ rhs)) = go_expr rhs
         go_info (HsUnfold _ (IfDFunUnfold bs args)) =
           any go_bndr bs || any go_expr args
         go_info _ = False

     type_has_exists (IfaceExistsTy {}) = True
     type_has_exists (IfaceDepFunTy _ (w, _, dom) res) =
       type_has_exists w || type_has_exists dom || type_has_exists res
     type_has_exists (IfaceDepDictTy (w, _, dom) res) =
       type_has_exists w || type_has_exists dom || type_has_exists res
     type_has_exists (IfaceForAllTy ma (Bndr b _) body) =
       type_has_exists ma || bndr_has_exists b || type_has_exists body
     type_has_exists (IfaceFunTy _ ma w arg res) =
       type_has_exists ma || type_has_exists w || type_has_exists arg || type_has_exists res
     type_has_exists (IfaceAppTy f args) =
       type_has_exists f || any type_has_exists (appArgsIfaceTypes args)
     type_has_exists (IfaceTyConApp _ args) =
       any type_has_exists (appArgsIfaceTypes args)
     type_has_exists (IfaceTupleTy _ _ args) =
       any type_has_exists (appArgsIfaceTypes args)
     type_has_exists (IfaceCastTy ty _) = type_has_exists ty
     type_has_exists _ = False

     bndr_has_exists (IfaceTvBndr (_, k)) = type_has_exists k
     bndr_has_exists (IfaceIdBndr (w, _, t)) = type_has_exists w || type_has_exists t

     decl_has_existential (IfaceId { ifType = ty, ifIdInfo = infos }) =
       type_has_exists ty || any info_has_pkg infos
       where
         info_has_pkg (HsUnfold _ (IfCoreUnfold _ _ _ rhs)) = hasIfacePackageExpr rhs
         info_has_pkg _ = False
     decl_has_existential (IfaceSynonym { ifSynRhs = rhs }) = type_has_exists rhs
     decl_has_existential (IfaceData { ifCons = cons }) =
       any (any (type_has_exists . snd) . ifConArgTys) (visibleIfConDecls cons)
     decl_has_existential (IfaceAxiom { ifAxBranches = bs }) =
       any (type_has_exists . ifaxbRHS) bs
     decl_has_existential _ = False

     rule_has_existential r =
       isLexicalPackageRule r || any expr_has_exists (ifRuleRhs r : ifRuleArgs r)
       where
         expr_has_exists (IfaceType t) = type_has_exists t
         expr_has_exists e = hasIfacePackageExpr e

     type_has_dep (IfaceDepFunTy {}) = True
     type_has_dep (IfaceDepDictTy {}) = True
     type_has_dep (IfaceExistsTy {}) = True
     type_has_dep (IfaceTermVar {}) = True
     type_has_dep (IfaceNamedTermVar {}) = True
     type_has_dep (IfaceTermAppTy {}) = True
     type_has_dep (IfaceClassAppTy {}) = True
     type_has_dep (IfaceForAllTy ma (Bndr b _) body) =
       type_has_dep ma || bndr_has_dep b || type_has_dep body
     type_has_dep (IfaceFunTy _ ma w arg res) =
       type_has_dep ma || type_has_dep w || type_has_dep arg || type_has_dep res
     type_has_dep (IfaceAppTy f args) =
       type_has_dep f || any type_has_dep (appArgsIfaceTypes args)
     type_has_dep (IfaceTyConApp tc args) =
       isJust (sourceTableTermOcc (nameOccName (ifaceTyConName tc)))
       || any type_has_dep (appArgsIfaceTypes args)
     type_has_dep (IfaceTupleTy _ _ args) =
       any type_has_dep (appArgsIfaceTypes args)
     type_has_dep (IfaceCastTy ty _) = type_has_dep ty
     type_has_dep _ = False

     bndr_has_dep (IfaceTvBndr (_, k)) = type_has_dep k
     bndr_has_dep (IfaceIdBndr (w, _, t)) = type_has_dep w || type_has_dep t

     vbndr_has_dep (Bndr b _) = bndr_has_dep b

     decl_has_dep (IfaceId { ifType = ty, ifIdDetails = dets, ifIdSourceProofRules = prfs }) =
       not (null prfs) || dets_has_dep dets || type_has_dep ty
       where
         dets_has_dep (IfCheckedClosureSourceTableId {}) = True
         dets_has_dep (IfRecSelId { ifRecSelSourceTable = Just _ }) = True
         dets_has_dep _ = False
     decl_has_dep (IfaceData { ifKind = k, ifBinders = bs, ifResKind = rk, ifCtxt = ctxt, ifCons = cons }) =
       type_has_dep k || any vbndr_has_dep bs || type_has_dep rk
       || any type_has_dep ctxt || any con_has_dep (visibleIfConDecls cons)
       where
         con_has_dep c = not (null (ifConArgBinders c))
                      || any (type_has_dep . snd) (ifConArgTys c)
                      || any (type_has_dep . snd) (ifConEqSpec c)
                      || any type_has_dep (ifConCtxt c)
     decl_has_dep (IfaceSynonym { ifKind = k, ifBinders = bs, ifResKind = rk, ifSynRhs = rhs, ifSynSourceProofRules = prfs }) =
       not (null prfs) || type_has_dep k || any vbndr_has_dep bs || type_has_dep rk || type_has_dep rhs
     decl_has_dep (IfaceFamily { ifKind = k, ifBinders = bs, ifResKind = rk, ifFamFlav = flav }) =
       flav_has_dep flav || type_has_dep k || any vbndr_has_dep bs || type_has_dep rk
       where
         flav_has_dep IfaceConstrainedTypeFamilyTyCon = True
         flav_has_dep (IfaceClosedTypeFamilyTyCon IfaceScopedClosedTyFamTyCon{}) = True
         flav_has_dep (IfaceClosedTypeFamilyTyCon IfaceLambdaClosedTyFamTyCon{}) = True
         flav_has_dep _ = False
     decl_has_dep (IfaceAxiom { ifTyCon = tc, ifAxBranches = bs, ifAxSourceProofRules = prfs }) =
       not (null prfs)
       || (isNothing (sourceTableTermOcc (nameOccName (ifaceTyConName tc)))
           && any (\b -> any type_has_dep (appArgsIfaceTypes (ifaxbLHS b)) || type_has_dep (ifaxbRHS b)) bs)
     decl_has_dep (IfaceClass { ifKind = k, ifBinders = bs, ifBody = body }) =
       type_has_dep k || any vbndr_has_dep bs || body_has_dep body
       where
         body_has_dep IfAbstractClass = False
         body_has_dep (IfConcreteClass { ifClassCtxt = ctxt, ifATs = ats, ifSigs = sigs }) =
           any type_has_dep ctxt
           || any (\(IfaceAT d defs) -> decl_has_dep d || any type_has_dep defs) ats
           || any (\(IfaceClassOp _ ty _ _) -> type_has_dep ty) sigs
     decl_has_dep (IfacePatSyn { ifPatArgs = args, ifPatTy = pat_ty }) =
       any type_has_dep (pat_ty : args)

     rule_has_dep r =
       ifRuleKind r `notElem` [IfaceUserRule, IfaceAutoRule]
       || hasIfacePackageExpr (ifRuleRhs r)

     app_args_has_logical IA_Nil = False
     app_args_has_logical (IA_Arg ty vis rest) =
       forAllTermMode (ifaceForAllTyFlag vis) == LogicalMode
       || type_has_logical ty
       || app_args_has_logical rest

     id_bndr_has_logical (w, _, t) = type_has_logical w || type_has_logical t

     bndr_has_logical (IfaceTvBndr (_, k)) = type_has_logical k
     bndr_has_logical (IfaceIdBndr b)      = id_bndr_has_logical b

     tcb_has_logical (Bndr b vis) =
       (case vis of
          NamedTCB flag  -> forAllTermMode flag == LogicalMode
          AnonTCBWith af -> funTyTermMode af == LogicalMode)
       || bndr_has_logical b

     fa_bndr_has_logical (Bndr b vis) =
       forAllTermMode (ifaceForAllTyFlag vis) == LogicalMode
       || bndr_has_logical b

     type_has_logical (IfaceFunTy af ma w arg res) =
       funTyTermMode af == LogicalMode
       || type_has_logical ma || type_has_logical w
       || type_has_logical arg || type_has_logical res
     type_has_logical (IfaceForAllTy ma b body) =
       type_has_logical ma || fa_bndr_has_logical b || type_has_logical body
     type_has_logical (IfaceDepFunTy vis b res) =
       depFunTermMode vis == LogicalMode || id_bndr_has_logical b || type_has_logical res
     type_has_logical (IfaceDepDictTy b res) =
       id_bndr_has_logical b || type_has_logical res
     type_has_logical (IfaceExistsTy _ (_, k) body) =
       type_has_logical k || type_has_logical body
     type_has_logical (IfaceAppTy f args) =
       type_has_logical f || app_args_has_logical args
     type_has_logical (IfaceTyConApp _ args) = app_args_has_logical args
     type_has_logical (IfaceTupleTy _ _ args) = app_args_has_logical args
     type_has_logical (IfaceCastTy ty co) = type_has_logical ty || co_has_logical co
     type_has_logical (IfaceCoercionTy co) = co_has_logical co
     type_has_logical (IfaceTermAppTy _ arg) = type_has_logical arg
     type_has_logical (IfaceFreeTermAppTy _ arg) = type_has_logical arg
     type_has_logical (IfaceClassAppTy _ insts fn arg) =
       any type_has_logical insts || type_has_logical fn || type_has_logical arg
     type_has_logical _ = False

     mco_has_logical IfaceMRefl    = False
     mco_has_logical (IfaceMCo co) = co_has_logical co

     co_has_logical (IfaceFunCo mode _ c1 c2 c3 c4) =
       mode == LogicalMode
       || co_has_logical c1 || co_has_logical c2
       || co_has_logical c3 || co_has_logical c4
     co_has_logical (IfaceDepFunCo f1 f2 b mco body) =
       depFunTermMode f1 == LogicalMode || depFunTermMode f2 == LogicalMode
       || id_bndr_has_logical b || mco_has_logical mco || co_has_logical body
     co_has_logical (IfaceForAllCo b f1 f2 kco mco body) =
       forAllTermMode (ifaceForAllTyFlag f1) == LogicalMode
       || forAllTermMode (ifaceForAllTyFlag f2) == LogicalMode
       || bndr_has_logical b || co_has_logical kco
       || mco_has_logical mco || co_has_logical body
     co_has_logical (IfaceReflCo t) = type_has_logical t
     co_has_logical (IfaceGReflCo _ t mco) = type_has_logical t || mco_has_logical mco
     co_has_logical (IfaceTermAppCo _ c) = co_has_logical c
     co_has_logical (IfaceTyConAppCo _ _ cs) = any co_has_logical cs
     co_has_logical (IfaceAppCo c1 c2) = co_has_logical c1 || co_has_logical c2
     co_has_logical (IfaceAxiomCo _ cs) = any co_has_logical cs
     co_has_logical (IfaceUnivCo _ _ t1 t2 _) = type_has_logical t1 || type_has_logical t2
     co_has_logical (IfaceSymCo c) = co_has_logical c
     co_has_logical (IfaceTransCo c1 c2) = co_has_logical c1 || co_has_logical c2
     co_has_logical (IfaceSelCo _ c) = co_has_logical c
     co_has_logical (IfaceLRCo _ c) = co_has_logical c
     co_has_logical (IfaceInstCo c1 c2) = co_has_logical c1 || co_has_logical c2
     co_has_logical (IfaceKindCo c) = co_has_logical c
     co_has_logical (IfaceSubCo c) = co_has_logical c
     co_has_logical _ = False

     expr_has_logical (IfaceType t) = type_has_logical t
     expr_has_logical (IfaceCo c) = co_has_logical c
     expr_has_logical (IfaceTuple _ args) = any expr_has_logical args
     expr_has_logical (IfaceLam (b, _, mode) rhs) =
       mode == LogicalMode || bndr_has_logical b || expr_has_logical rhs
     expr_has_logical (IfaceApp f a) = expr_has_logical f || expr_has_logical a
     expr_has_logical (IfaceDictApp f _) = expr_has_logical f
     expr_has_logical (IfaceIndexedConArg _ a) = expr_has_logical a
     expr_has_logical (IfaceRetainedCharArg a) = expr_has_logical a
     expr_has_logical (IfaceRetainedNaturalArg a) = expr_has_logical a
     expr_has_logical (IfaceCase scrut _ alts) =
       expr_has_logical scrut || any (\(IfaceAlt _ _ rhs) -> expr_has_logical rhs) alts
     expr_has_logical (IfaceECase scrut ty) = expr_has_logical scrut || type_has_logical ty
     expr_has_logical (IfaceLet binding rhs) = bind_has_logical binding || expr_has_logical rhs
     expr_has_logical (IfaceCast e c) = expr_has_logical e || co_has_logical c
     expr_has_logical (IfaceLitRubbish _ t) = type_has_logical t
     expr_has_logical (IfaceFCall _ t) = type_has_logical t
     expr_has_logical (IfaceTick (IfaceBreakpoint _ args) rhs) =
       any expr_has_logical args || expr_has_logical rhs
     expr_has_logical (IfaceTick _ rhs) = expr_has_logical rhs
     expr_has_logical (IfacePack s w rhs) =
       type_has_logical s || type_has_logical w || expr_has_logical rhs
     expr_has_logical (IfaceUnpack (_, k) b pkg body) =
       type_has_logical k || id_bndr_has_logical b
       || expr_has_logical pkg || expr_has_logical body
     expr_has_logical _ = False

     bind_has_logical (IfaceNonRec b rhs) = pair_has_logical (b, rhs)
     bind_has_logical (IfaceRec prs)      = any pair_has_logical prs

     pair_has_logical (IfLetBndr _ ty infos _, rhs) =
       type_has_logical ty || expr_has_logical rhs || any info_has_logical infos

     info_has_logical (HsUnfold _ (IfCoreUnfold _ _ _ rhs)) = expr_has_logical rhs
     info_has_logical (HsUnfold _ (IfDFunUnfold bs args)) =
       any bndr_has_logical bs || any expr_has_logical args
     info_has_logical _ = False

     decl_has_logical (IfaceId { ifType = ty, ifIdInfo = infos }) =
       type_has_logical ty || any info_has_logical infos
     decl_has_logical (IfaceData { ifKind = k, ifBinders = bs, ifResKind = rk, ifCtxt = ctxt, ifCons = cons }) =
       type_has_logical k || any tcb_has_logical bs || type_has_logical rk
       || any type_has_logical ctxt || any con_has_logical (visibleIfConDecls cons)
       where
         con_has_logical c =
           any bndr_has_logical (ifConUnivTvs c)
           || any bndr_has_logical (ifConExTCvs c)
           || any fa_bndr_has_logical (ifConUserTvBinders c)
           || any (\flag -> depFunTermMode flag == LogicalMode) (ifConRetainedFlags c)
           || any (fa_bndr_has_logical . snd) (ifConTeleBndrs c)
           || any (\(w, t) -> type_has_logical w || type_has_logical t) (ifConArgTys c)
           || any (type_has_logical . snd) (ifConEqSpec c)
           || any type_has_logical (ifConCtxt c)
     decl_has_logical (IfaceSynonym { ifKind = k, ifBinders = bs, ifResKind = rk, ifSynRhs = rhs }) =
       type_has_logical k || any tcb_has_logical bs || type_has_logical rk || type_has_logical rhs
     decl_has_logical (IfaceFamily { ifKind = k, ifBinders = bs, ifResKind = rk }) =
       type_has_logical k || any tcb_has_logical bs || type_has_logical rk
     decl_has_logical (IfaceAxiom { ifAxBranches = bs }) =
       any (\b -> any (type_has_logical . snd) (ifaxbTyVars b)
                  || any (type_has_logical . snd) (ifaxbEtaTyVars b)
                  || any id_bndr_has_logical (ifaxbCoVars b)
                  || app_args_has_logical (ifaxbLHS b)
                  || type_has_logical (ifaxbRHS b)) bs
     decl_has_logical (IfaceClass { ifKind = k, ifBinders = bs, ifBody = body }) =
       type_has_logical k || any tcb_has_logical bs || body_has_logical body
       where
         body_has_logical IfAbstractClass = False
         body_has_logical (IfConcreteClass { ifClassCtxt = ctxt, ifATs = ats, ifSigs = sigs }) =
           any type_has_logical ctxt
           || any (\(IfaceAT d defs) -> decl_has_logical d || any type_has_logical defs) ats
           || any (\(IfaceClassOp _ ty dm hdr) ->
                    type_has_logical ty
                    || (case dm of
                          Just (GenericDM dm_ty) -> type_has_logical dm_ty
                          _                      -> False)
                    || maybe False (any (\(_, flag) -> forAllTermMode flag == LogicalMode)) hdr) sigs
     decl_has_logical (IfacePatSyn { ifPatUnivBndrs = ubs, ifPatExBndrs = ebs
                                   , ifPatProvCtxt = pctx, ifPatReqCtxt = rctx
                                   , ifPatArgs = args, ifPatTy = pat_ty }) =
       any fa_bndr_has_logical ubs || any fa_bndr_has_logical ebs
       || any type_has_logical pctx || any type_has_logical rctx
       || any type_has_logical (pat_ty : args)

     rule_has_logical r =
       any bndr_has_logical (ifRuleBndrs r)
       || any expr_has_logical (ifRuleRhs r : ifRuleArgs r)

{- Note [Sanitising totality culprits in interfaces]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
An exported binding's totality verdict can name a local binding or datatype
from the same module, such as an unexported helper, an unexported TERMINATING
binding, or a non-positive datatype that does not appear in the interface
declarations. Interface fingerprinting looks up every local name in the
declaration table and panics if the name is absent.

Strip any local name whose OccName is not declared by the interface
(including implicit binders) and any internal name. Keep wired-in names and
external names from other modules. When all assumed TERMINATING names are
stripped, keep VerdictTotalAssuming [] so importers still know that the
binding relies on a TERMINATING assumption.
-}

-- | Drop local names in 'ifIdTotality' that are absent from the interface
-- declarations, and clear unrequested totality verdicts when '-fwrite-totality'
-- is off while preserving @TERMINATING@ and @TRUSTED@ assumptions.
-- See Note [Sanitising totality culprits in interfaces] and
-- Note [Logical sorts and universe stratification] in GHC.Core.Termination.
sanitizeIfaceDeclTotality :: Bool -> Module -> OccSet -> NameSet -> NameSet -> NameSet -> OccSet -> IfaceDecl -> IfaceDecl
sanitizeIfaceDeclTotality write_totality semantic_mod local_occs trusted_tcs total_pragmas rule_heads local_rule_occs
  decl@(IfaceId { ifName = nm, ifIdTotality = tot, ifIdLogicalResult = lr }) =
  decl { ifIdTotality      = if write_totality || nm `elemNameSet` total_pragmas || totalityInfoAssumesPragmas tot
                               then sanitize_info tot
                               else TotalityUnchecked
       , ifIdLogicalResult =
           if totalityInfoAssumesPragmas tot || nm `elemNameSet` rule_heads
              || intersectsNameSet trusted_tcs (freeNamesIfDecl decl)
           then NoLogicalResult
           else lr
       }
  where
    sanitize_info TotalityUnchecked         = TotalityUnchecked
    sanitize_info (TotalityFunInfo v ss fp) = TotalityFunInfo (sanitize_verdict v) ss fp
    sanitize_info (TotalityDFunInfo own fs)    =
      TotalityDFunInfo (sanitize_verdict own) (map sanitize_field fs)
    sanitize_info (TotalityDefault v sel)      = TotalityDefault (sanitize_verdict v) sel

    sanitize_field (DFunField v fp)         = DFunField (sanitize_verdict v) fp
    sanitize_field (DFunSuperField v fs fp) =
      DFunSuperField (sanitize_verdict v) (map sanitize_field fs) fp
    sanitize_field f@(DFunParamField _ _)   = f

    sanitize_verdict (VerdictTotal p) = VerdictTotal p
    sanitize_verdict (VerdictProductive p) = VerdictProductive p
    sanitize_verdict (VerdictTotalAssuming ta) =
      VerdictTotalAssuming (filterTotalityAssumptions (not . drop_name) ta)
    sanitize_verdict (VerdictTotalPendingBoot p ta bs) =
      let ta' = filterTotalityAssumptions (not . drop_name) ta
          bs' = filter (not . drop_name) bs
      in case bs' of
           [] -> VerdictUnknown ReasonSourceImport Nothing
           _  -> VerdictTotalPendingBoot p ta' bs'
    sanitize_verdict (VerdictNotTotal k (Just n))
      | drop_name n = VerdictNotTotal k Nothing
    sanitize_verdict (VerdictUnknown k (Just n))
      | drop_name n = VerdictUnknown k Nothing
    sanitize_verdict v = v

    drop_name n =
      not (isWiredInName n)
      && (not (isExternalName n)
          || (nameModule n == semantic_mod
              && not (getOccName n `elemOccSet` local_occs)))
sanitizeIfaceDeclTotality _ _ _ trusted_tcs _ _ _ decl@(IfaceData { ifName = nm, ifAssumedTrusted = cur }) =
  decl { ifAssumedTrusted = cur || nm `elemNameSet` trusted_tcs }
sanitizeIfaceDeclTotality _ _ _ trusted_tcs _ _ local_rule_occs decl@(IfaceFamily { ifName = nm, ifFamLogicalResult = lr }) =
  decl { ifFamLogicalResult = lr
                              && not (maybe False (`elemOccSet` local_rule_occs)
                                            (sourceEquationOwnerOcc (nameOccName nm)))
                              && not (intersectsNameSet trusted_tcs (freeNamesIfDecl decl)) }
sanitizeIfaceDeclTotality _ _ _ _ _ _ _ decl = decl

--------------------------
defaultsToIfaceDefaults :: DefaultEnv -> [IfaceDefault]
defaultsToIfaceDefaults = map toIface . defaultList
  where
    toIface ClassDefaults { cd_class = cls
                          , cd_types = tys
                          , cd_warn = warn }
      = IfaceDefault { ifDefaultCls = className cls
                     , ifDefaultTys = map toIfaceType tys
                     , ifDefaultWarn = fmap toIfaceWarningTxt warn }

--------------------------
instanceToIfaceInst :: ClsInst -> IfaceClsInst
instanceToIfaceInst (ClsInst { is_dfun = dfun_id, is_flag = oflag
                             , is_cls_nm = cls_name, is_cls = cls
                             , is_tcs = rough_tcs
                             , is_orphan = orph
                             , is_warn = warn })
  = assert (cls_name == className cls) $
    IfaceClsInst { ifDFun     = idName dfun_id
                 , ifOFlag    = oflag
                 , ifInstCls  = cls_name
                 , ifInstTys  = ifaceRoughMatchTcs $ tail rough_tcs
                   -- N.B. Drop the class name from the rough match template
                   --      It is put back by GHC.Core.InstEnv.mkImportedClsInst
                 , ifInstOrph = orph
                 , ifInstWarn = fmap toIfaceWarningTxt warn }

--------------------------
famInstToIfaceFamInst :: FamInst -> IfaceFamInst
famInstToIfaceFamInst (FamInst { fi_axiom    = axiom
                               , fi_fam      = fam
                               , fi_tcs      = rough_tcs
                               , fi_orphan   = orphan })
  = IfaceFamInst { ifFamInstAxiom    = coAxiomName axiom
                 , ifFamInstFam      = fam
                 , ifFamInstTys      = ifaceRoughMatchTcs rough_tcs
                 , ifFamInstOrph     = orphan }

ifaceRoughMatchTcs :: [RoughMatchTc] -> [Maybe IfaceTyCon]
ifaceRoughMatchTcs tcs = map do_rough tcs
  where
    do_rough RM_WildCard     = Nothing
    do_rough (RM_KnownTc n) = Just (toIfaceTyCon_name n)

--------------------------
coreRuleToIfaceRule :: HscEnv -> TypeEnv -> CoreRule -> IO IfaceRule
-- A plugin that installs a BuiltinRule in a CoreDoPluginPass should
-- ensure that there's another CoreDoPluginPass that removes the rule.
-- Otherwise a module using the plugin and compiled with -fno-omit-interface-pragmas
-- would cause panic when the rule is attempted to be written to the interface file.
coreRuleToIfaceRule _ _ rule@(BuiltinRule {})
  = pprPanic "toHsRule:" (pprRule rule)

coreRuleToIfaceRule hsc_env type_env rule@(Rule { ru_name = name, ru_fn = fn,
                            ru_act = act, ru_bndrs = bndrs,
                            ru_args = args, ru_rhs = rhs,
                            ru_orphan = orph, ru_auto = auto, ru_origin = origin })
  = do
    head_thing <- if not auto && imported
                  then GHC.Driver.Env.lookupType hsc_env fn
                  else pure (lookupTypeEnv type_env fn)
    pure IfaceRule { ifRuleName   = name,
                ifActivation = act,
                ifRuleBndrs  = map toIfaceBndr bndrs,
                ifRuleHead   = fn,
                ifRuleArgs   = map do_arg args,
                ifRuleRhs    = toIfaceExpr rhs,
                ifRuleKind   = kind head_thing,
                ifRuleOrph   = orph }
  where
    imported = maybe False (/= origin) (nameModule_maybe fn)
    kind head_thing
         | not auto, Just (AnId fun) <- head_thing, hasRetainedRuleHead fun =
             if imported then IfaceImportedRetainedRule else IfaceRetainedUserRule
         | hasNativeDependentProgram [] [rule] =
             if auto then IfaceRetainedAutoRule
             else case nameModule_maybe fn of
               Just owner | owner /= origin, NotOrphan{} <- orph -> IfaceAnchoredErasedRule
               _ -> IfaceErasedUserRule
         | auto = IfaceAutoRule
         | otherwise = IfaceUserRule

        -- For type args we must remove synonyms from the outermost
        -- level.  Reason: so that when we read it back in we'll
        -- construct the same ru_rough field as we have right now;
        -- see tcIfaceRule
    do_arg (Type ty)     = IfaceType (toIfaceType (deNoteType ty))
    do_arg (Coercion co) = IfaceCo   (toIfaceCoercion co)
    do_arg arg           = toIfaceExpr arg


{-
************************************************************************
*                                                                      *
       COMPLETE Pragmas
*                                                                      *
************************************************************************
-}

mkIfaceCompleteMatch :: CompleteMatch -> IfaceCompleteMatch
mkIfaceCompleteMatch (CompleteMatch cls mtc) =
  -- NB: Sorting here means that COMPLETE {P, Q} and COMPLETE {Q, P} are
  -- considered identical, in particular for recompilation checking.
  IfaceCompleteMatch (sortBy stableNameCmp $ uniqDSetToList cls) mtc


{-
************************************************************************
*                                                                      *
       Keeping track of what we've slurped, and fingerprints
*                                                                      *
************************************************************************
-}


mkIfaceAnnotation :: Annotation -> IfaceAnnotation
mkIfaceAnnotation (Annotation { ann_target = target, ann_value = payload })
  = IfaceAnnotation {
        ifAnnotatedTarget = fmap nameOccName target,
        ifAnnotatedValue = payload
    }

mkIfaceImports :: [ImportUserSpec] -> [IfaceImport]
mkIfaceImports = map go
  where
    go (ImpUserSpec decl ImpUserAll)
      = IfaceImport decl ImpIfaceAll
    go (ImpUserSpec decl (ImpUserExplicit env parents_of_implicits))
      = IfaceImport decl (ImpIfaceExplicit (sortAvails env) (nameSetElemsStable parents_of_implicits))
    go (ImpUserSpec decl (ImpUserEverythingBut ns))
      = IfaceImport decl (ImpIfaceEverythingBut (nameSetElemsStable ns))
    go (ImpUserSpec decl ImpUserDependOnly)
      = IfaceImport decl ImpIfaceDependOnly

mkIfaceExports :: [AvailInfo] -> [IfaceExport] -- Sort to make canonical
mkIfaceExports as = case sortAvails as of DefinitelyDeterministicAvails sas -> sas

{- Note [Type-level evaluation bodies in interfaces]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Cross-module open-type evaluation (`GHC.Tc.Gen.OpenTypeEval`), imported 0-ary
constants, ground dictionary method-worker lookups, and equational rewrite-rule
verification (`GHC.Tc.Gen.SourceTable.readRuleIfaceUnfolding`) previously read
`HsUnfold (IfCoreUnfold ...)` / `IfDFunUnfold` from `mi_decls`. At `-O0`,
`Opt_OmitInterfacePragmas` strips all non-compulsory unfoldings, forcing
provider modules to compile at `-O1` (which also exposes large runtime
unfoldings to the Simplifier).

To decouple type-level availability from `-O1` runtime inlining, `mkIface_`
writes an optional `ExtensibleFields` entry (`typeEvalBodiesField` =
`"ghc.type-eval-bodies.v1"`) gated on `Opt_WriteSourceEquations` (set by
`-XDependentTypes`):

* It contains `iteb_bodies` (Core bodies for non-withheld 0-ary constants,
  uncertified open-eval functions, exported constraint-free pattern-synonym
  matchers and builders, ground dictionary workers not already carrying a
  `SourceTable` or `HsUnfold`, and subclass `DFunId`s without an interface
  `DFunUnfolding`) and `iteb_dfuns` (compact `(selector, worker)` maps for
  ground `DFunId`s).
* Private non-external top-level helpers referenced by an eligible binding are
  wrapped as local `Let` bindings before `toIfaceExpr`, keeping `mi_decls` and
  `GHC.Iface.Tidy.chooseExternalIds` untouched.
* `GHC.IfaceToCore.tcIdInfo` never reads this field, so runtime-only clients
  pay zero deserialisation cost and the Simplifier never inlines from it.
* `GHC.Iface.Recomp.addAbiHashes` folds each entry into its owner's
  `IfaceIdExtras` so clients that depend on an exported body recompile soundly
  even at `-O0`.
-}

-- | True for derived pattern-synonym matcher (@$mP@) and builder (@$bP@)
-- occurrences.
is_patsyn_helper_occ :: OccName -> Bool
is_patsyn_helper_occ occ =
  isVarOcc occ && case occNameString occ of
    '$' : tag : c : _ | tag == 'm' || tag == 'b' -> isUpper c || c == ':'
    _ -> False

-- | Build the optional @ghc.type-eval-bodies.v1@ payload for a module compiled
-- with @-fwrite-source-equations@ / @-XDependentTypes@.
-- See Note [Type-level evaluation bodies in interfaces].
mkTypeEvalBodies :: DynFlags
                 -> Module
                 -> NameSet
                 -> NameSet
                 -> OccSet
                 -> TypeEnv
                 -> OccSet
                 -> [IfaceDecl]
                 -> CoreProgram
                 -> Maybe IfaceTypeEvalBodies
mkTypeEvalBodies dflags semantic_mod withheld_set rule_heads_set local_rule_occs type_env local_iface_occs decls core_prog
  | not (xopt LangExt.DependentTypes dflags && gopt Opt_WriteSourceEquations dflags) = Nothing
  | null sorted_bodies && null sorted_dfuns    = Nothing
  | otherwise = Just (IfaceTypeEvalBodies sorted_bodies sorted_dfuns)
  where
    has_iface_unfold :: OccSet
    has_iface_unfold = mkOccSet
      [ nameOccName nm
      | IfaceId { ifName = nm, ifIdInfo = infos } <- decls
      , any is_unfold infos ]
      where
        is_unfold (HsUnfold _ IfCoreUnfold{}) = True
        is_unfold (HsUnfold _ IfDFunUnfold{}) = True
        is_unfold _                           = False

    top_bind_env = mkVarEnv [(b, (b, rhs)) | (b, rhs) <- flattenBinds core_prog]

    -- Private non-external top-level bindings, kept in CoreProgram order.
    -- CoreTidy globalises every top-level binder, so private helpers are
    -- identified by having an internal Name (not isLocalId).
    is_private_id :: Var -> Bool
    is_private_id v = isId v && not (isExternalName (idName v))

    local_binds :: [CoreBind]
    local_binds = mapMaybe extract_local core_prog
      where
        extract_local b@(NonRec v _)
          | is_private_id v = Just b
          | otherwise       = Nothing
        extract_local (Rec prs)
          = case [(v, r) | (v, r) <- prs, is_private_id v] of
              []        -> Nothing
              local_prs -> Just (Rec local_prs)

    -- Map each private helper to its own RHS so a monolithic top-level Rec
    -- group at -O0 does not pull unrelated helpers into the wrapped closure.
    local_rhs_by_var = mkVarEnv
      [ (v, r)
      | b <- local_binds
      , (v, r) <- case b of
                    NonRec v r -> [(v, r)]
                    Rec prs    -> prs ]

    is_withheld v =
      idName v `elemNameSet` withheld_set
      || case idDetails v of
           WithheldBodyId           -> True
           UninterpTableId _ _ True -> True
           _                        -> False

    local_ext_ok n =
      nameModule_maybe n /= Just semantic_mod
      || getOccName n `elemOccSet` local_iface_occs

    -- Ground DFun (selectorName, workerName) maps.
    dfun_entries :: [(OccName, [(IfExtName, IfExtName)], [Id])]
    dfun_entries =
      [ (getOccName v, pairs, workers)
      | AnId v <- typeEnvElts type_env
      , isDFunId v
      , isExternalName (idName v)
      , nameIsLocalOrFrom semantic_mod (idName v)
      , getOccName v `elemOccSet` local_iface_occs
      , not (getOccName v `elemOccSet` has_iface_unfold)
      , Just (cls, [domain]) <- [getClassPredTys_maybe (idType v)]
      , Just (_, rhs) <- [lookupVarEnv top_bind_env v]
      , let raw_workers = extract_dfun_workers cls rhs
            valid = [ (idName sel, w)
                    | (sel, w) <- raw_workers
                    , isGlobalId w
                    , isExternalName (idName w)
                    , local_ext_ok (idName w)
                    , not (is_withheld w)
                    , not (is_proof_only_res_ty (idType w))
                    , idType w `tcEqType` classMethodInstTy sel [domain] ]
            pairs   = [(s, idName w) | (s, w) <- valid]
            workers = map snd valid
      , not (null pairs) ]

    extract_dfun_workers cls rhs = case rhs of
      Cast (Var w) _ | [sel] <- classAllSelIds cls -> [(sel, w)]
      _ | (Var con, args) <- collectArgs rhs
        , isDataConId_maybe con == Just (classDataCon cls)
        , let val_args = [a | a <- args, not (isTypeArg a)]
              sels     = classAllSelIds cls
        , length sels == length val_args
        -> [ (sel, w) | (sel, Var w) <- zip sels val_args ]
      _ -> []

    dfun_worker_names :: NameSet
    dfun_worker_names = mkNameSet [ idName w | (_, _, ws) <- dfun_entries, w <- ws ]

    -- Exported constraint-free, non-existential pattern-synonym matchers and
    -- builders so importers can certify equations that use them at -O0.
    -- See Note [Expanding pattern synonyms in source tables] in
    -- GHC.Tc.Gen.SourceTable.
    patsyn_helper_names :: NameSet
    patsyn_helper_names = mkNameSet
      [ h
      | AConLike (PatSynCon ps) <- typeEnvElts type_env
      , isExternalName (getName ps)
      , nameIsLocalOrFrom semantic_mod (getName ps)
      , getOccName ps `elemOccSet` local_iface_occs
      , let (_, req, exs, prov, _, _) = patSynSig ps
      , null req, null exs, null prov
      , let (m, _, _) = patSynMatcher ps
      , h <- m : [b | Just (b, _, _) <- [patSynBuilder ps]] ]

    sorted_dfuns :: [(OccName, [(IfExtName, IfExtName)])]
    sorted_dfuns = sortBy (comparing fst) [(occ, ps) | (occ, ps, _) <- dfun_entries]

    is_io_ty :: Type -> Bool
    is_io_ty ty = case splitTyConApp_maybe res of
      Just (tc, _) -> tc `hasKey` ioTyConKey
      Nothing      -> False
      where
        (_, _, rho) = tcSplitSigmaTy ty
        (_, _, res) = tcSplitFunTys rho

    -- Compiler-generated Typeable descriptors ($tc*, $trModule, $krep*) are
    -- never evaluated in source types.
    is_typeable_ty :: Type -> Bool
    is_typeable_ty ty = case splitTyConApp_maybe res of
      Just (tc, _) ->
        tc `hasKey` trTyConTyConKey
        || (nameModule_maybe (tyConName tc) == Just gHC_TYPES
            && (getOccName tc == trModuleTyConOcc
                || getOccName tc == kindRepTyConOcc))
      Nothing -> False
      where
        (_, _, rho) = tcSplitSigmaTy ty
        (_, _, res) = tcSplitFunTys rho

    -- Proof-only equality witnesses such as (:~:), (:~~:), or Eq# carry only
    -- coercion fields and are not useful for type-level evaluation.
    is_proof_only_res_ty :: Type -> Bool
    is_proof_only_res_ty ty = case splitTyConApp_maybe (peel_res ty) of
      Just (tc, _)
        | isAlgTyCon tc, not (isClassTyCon tc), not (isNewTyCon tc)
        , [dc] <- tyConDataCons tc
        , let rep_args = dataConRepArgTys dc
        -> all (isCoVarType . scaledThing) rep_args
           && (any isCoVar (dataConExTyCoVars dc) || not (null rep_args))
      _ -> False
      where
        peel_res t = case coreView t of
          Just t' -> peel_res t'
          Nothing -> case t of
            ForAllTy _ _ res  -> peel_res res
            FunTy _ _ _ _ res -> peel_res res
            DepFunTy _ _ res  -> peel_res res
            DepDictTy _ res   -> peel_res res
            _                 -> t

    -- Short-circuit check for coercion-heavy proof bodies, mirroring the
    -- auto-unfolding cap in GHC.Iface.Tidy.
    expr_coercion_size_exceeds :: Int -> CoreExpr -> Bool
    expr_coercion_size_exceeds limit expr0 = go 0 expr0 > limit
      where
        go !acc _ | acc > limit = acc
        go !acc e = case e of
          Var _          -> acc
          Lit _          -> acc
          Type _         -> acc
          Coercion co    -> acc + coercionSize co
          App f a        -> go (go acc f) a
          Lam _ b        -> go acc b
          Cast x co      -> go (acc + coercionSize co) x
          Tick _ x       -> go acc x
          Pack _ _ x     -> go acc x
          Unpack _ _ s b -> go (go acc s) b
          Let (NonRec _ r) b -> go (go acc r) b
          Let (Rec prs) b    -> go (foldl' (\a (_, r) -> go a r) acc prs) b
          Case s _ _ as      -> foldl' (\a (Alt _ _ r) -> go a r) (go acc s) as

    dfun_entry_occs :: OccSet
    dfun_entry_occs = mkOccSet [occ | (occ, _, _) <- dfun_entries]

    is_eval_dfun :: Id -> Bool
    is_eval_dfun v =
      isDFunId v && case splitSourceDFunTy (idType v) of
        Just (_, _, cls, _) ->
          not (null (classSCSelIds cls))
          || not (getOccName v `elemOccSet` dfun_entry_occs)
        Nothing -> False

    body_entries :: [(OccName, IfaceExpr)]
    body_entries =
      [ (getOccName v, if_expr)
      | AnId v <- typeEnvElts type_env
      , isExternalName (idName v)
      , nameIsLocalOrFrom semantic_mod (idName v)
      , getOccName v `elemOccSet` local_iface_occs
      , not (is_withheld v)
      , not (isImplicitId v)
      , let eval_dfun = is_eval_dfun v
      , not (isDFunId v) || eval_dfun
      , not (getOccName v `elemOccSet` has_iface_unfold)
      , isNothing (sourceTableId_maybe v)
      , not (hasNativeDepFunType (idType v))
      , not (is_io_ty (idType v))
      , not (is_typeable_ty (idType v))
      , not (is_proof_only_res_ty (idType v))
      , let is_const = not eval_dfun && isJust (openTypeConstantSignature False v)
            is_patsyn_helper = idName v `elemNameSet` patsyn_helper_names
            eligible = eval_dfun
                       || is_const
                       || is_patsyn_helper
                       || idName v `elemNameSet` dfun_worker_names
                       || isJust (openTypeFunctionSignature False v)
                       || isJust (logicalConstructorFnSig_maybe (idType v))
      , eligible
      , Just (orig_v, rhs0) <- [lookupVarEnv top_bind_env v]
      , not (isOpaquePragma (idInlinePragma orig_v))
      , not (is_patsyn_helper && isNeverActive (idInlineActivation orig_v))
      , Just wrapped <- [wrap_local_helpers is_patsyn_helper rhs0]
      , not (hasExistentialExpr wrapped)
      , not (has_fcall wrapped)
      , not (expr_coercion_size_exceeds 128 wrapped)
      , expr_nodes_le (if is_const then 4000 else 2000) wrapped
      , let if_expr = toIfaceExpr wrapped
            free_nms = nameSetElemsStable (freeNamesIfExpr if_expr)
      , all local_ext_ok free_nms
      , not (eval_dfun && any (`elemNameSet` withheld_set) free_nms)
      , not (is_patsyn_helper && any bad_local_ext_name free_nms) ]

    sorted_bodies :: [(OccName, IfaceExpr)]
    sorted_bodies = sortBy (comparing fst) body_entries

    -- Reject exposing a pattern-synonym body if it directly references a local
    -- external helper that is withheld, OPAQUE, NOINLINE, or targeted by an
    -- active rewrite rule.
    bad_local_ext_name :: Name -> Bool
    bad_local_ext_name nm
      | nm `elemNameSet` withheld_set = True
      | nameIsLocalOrFrom semantic_mod nm =
          nm `elemNameSet` rule_heads_set
          || nameOccName nm `elemOccSet` local_rule_occs
          || case lookupTypeEnv type_env nm of
               Just (AnId u) ->
                 is_withheld u
                 || isOpaquePragma (idInlinePragma u)
                 || isNeverActive (idInlineActivation u)
                 || not (null (idCoreRules u))
                 || maybe False (\(orig_u, _) ->
                      isOpaquePragma (idInlinePragma orig_u)
                      || isNeverActive (idInlineActivation orig_u)
                      || not (null (idCoreRules orig_u))) (lookupVarEnv top_bind_env u)
               _ -> False
      | otherwise = False

    -- Refuse to wrap a private helper with strip_bndr when doing so would drop
    -- OPAQUE, NOINLINE (for pattern synonyms), withheld status, or local RULES.
    bad_private_helper :: Bool -> Id -> Bool
    bad_private_helper reject_noinline b =
      bad_id b || case lookupTypeEnv type_env (idName b) of
        Just (AnId env_b) -> bad_id env_b
        _                 -> False
      where
        bad_id u =
          is_withheld u
          || isOpaquePragma (idInlinePragma u)
          || (reject_noinline && isNeverActive (idInlineActivation u))
          || not (null (idCoreRules u))
          || idName u `elemNameSet` rule_heads_set
          || getOccName u `elemOccSet` local_rule_occs

    wrap_local_helpers :: Bool -> CoreExpr -> Maybe CoreExpr
    wrap_local_helpers reject_noinline rhs0 =
      let init_fvs = exprSomeFreeVars is_private_id rhs0
          needed   = collect_needed init_fvs emptyVarSet
          binds    = mapMaybe (select_needed needed) local_binds
          wrapped  = foldr Let rhs0 binds
          rem_fvs  = exprSomeFreeVars is_private_id wrapped
      in if isEmptyVarSet rem_fvs && not (any (bad_private_helper reject_noinline) (nonDetEltsUniqSet needed))
           then Just wrapped
           else Nothing
      where
        collect_needed frontier seen
          | isEmptyVarSet frontier = seen
          | otherwise =
              let seen' = seen `unionVarSet` frontier
                  next  = unionVarSets
                            [ exprSomeFreeVars is_private_id r
                            | u <- nonDetEltsUniqSet frontier
                            , Just r <- [lookupVarEnv local_rhs_by_var u] ]
                          `minusVarSet` seen'
              in collect_needed next seen'
        select_needed needed (NonRec b r)
          | b `elemVarSet` needed = Just (NonRec (strip_bndr b) r)
          | otherwise             = Nothing
        select_needed needed (Rec prs) =
          case [(strip_bndr b, r) | (b, r) <- prs, b `elemVarSet` needed] of
            []       -> Nothing
            [(b, r)] | not (b `elemVarSet` exprSomeFreeVars is_private_id r)
                     -> Just (NonRec b r)
            kept     -> Just (Rec kept)
        -- Localise wrapped top-level helpers so Core Lint and interface
        -- deserialisation see ordinary local Let binders.
        strip_bndr b = setIdInfo (localiseId b) vanillaIdInfo

    has_fcall :: CoreExpr -> Bool
    has_fcall (Var u)          = isFCallId u
    has_fcall (Lit _)          = False
    has_fcall (Type _)         = False
    has_fcall (Coercion _)     = False
    has_fcall (App f a)        = has_fcall f || has_fcall a
    has_fcall (Lam _ b)        = has_fcall b
    has_fcall (Cast e _)       = has_fcall e
    has_fcall (Tick _ e)       = has_fcall e
    has_fcall (Pack _ _ e)     = has_fcall e
    has_fcall (Unpack _ _ s b) = has_fcall s || has_fcall b
    has_fcall (Let (NonRec _ r) b) = has_fcall r || has_fcall b
    has_fcall (Let (Rec prs) b)    = any (has_fcall . snd) prs || has_fcall b
    has_fcall (Case s _ _ as)      = has_fcall s || any (\(Alt _ _ r) -> has_fcall r) as

    expr_nodes_le :: Int -> CoreExpr -> Bool
    expr_nodes_le limit = not . exprWeightExceeds limit (const 1)

{-
Note [Original module]
~~~~~~~~~~~~~~~~~~~~~
Consider this:
        module X where { data family T }
        module Y( T(..) ) where { import X; data instance T Int = MkT Int }
The exported Avail from Y will look like
        X.T{X.T, Y.MkT}
That is, in Y,
  - only MkT is brought into scope by the data instance;
  - but the parent (used for grouping and naming in T(..) exports) is X.T
  - and in this case we export X.T too

In the result of mkIfaceExports, the names are grouped by defining module,
so we may need to split up a single Avail into multiple ones.
-}

{-
Note [Sharing of ModIface]
~~~~~~~~~~~~~~~~~~~~~~~~~~
A 'ModIface' contains many duplicated values such as 'Name', 'FastString' and 'IfaceType'.
'Name's and 'FastString's are already deduplicated by default using the 'NameCache' and
'FastStringTable' respectively.
However, 'IfaceType' can be quite expensive in terms of memory usage.
To improve the sharing of 'IfaceType', we introduced deduplication tables during
serialisation of 'ModIface', see Note [Deduplication during iface binary serialisation].

We can improve the sharing of 'ModIface' at run-time as well, by serialising the 'ModIface' to
an in-memory buffer, and then deserialising it again.
This implicitly shares duplicated values.

To avoid re-serialising the 'ModIface' when writing it to disk, we save the serialised 'ModIface' buffer
in 'mi_hi_bytes_' field of said 'ModIface'. This buffer is written to disk directly in 'putIfaceWithExtFields'.
If we have to modify the 'ModIface' after 'shareIface' is called, the buffer needs to be discarded.
-}
