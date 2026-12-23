-- | A body-free native entry for the checked unary Nat transport fragment.
module GHC.Driver.NativeNatTransport
  ( hscGenNativeNatTransportHardCode
  , hscCompileNativeNatTransport
  , hscCompileNativeNatDefinition
  , hscCompileNativeNatModule
  , checkRetainedProof
  ) where

import GHC.Prelude

import GHC.Builtin.Modules (gHC_INTERNAL_TYPENATS)
import GHC.Builtin.WiredIn.TypeLits (typeNatSubTyCon)
import GHC.Builtin.WiredIn.Types (liftedTypeKind, manyDataConTy, unmatchableDataConTy)
import GHC.Core (bindersOfBinds)
import GHC.Core.Coercion (Role(..), Coercion, coercionKind, coercionRole,
                          mkNomReflCo, mkSymCo, mkTransCo, mkTyConAppCo, mkUnbranchedAxInstCo)
import GHC.Core.Coercion.Axiom (ClosedTyFam(..), coAxiomBranches, coAxiomName, coAxiomRole, numBranches)
import GHC.Core.DataCon (DataCon, promoteDataCon)
import GHC.Core.FamInstEnv (FamInstEnvs, FamInstMatch(..), fi_axiom,
                           emptyFamInstEnv, emptyFamInstEnvs, extendFamInstEnvList,
                           lookupFamInstEnv, reduceTyFamApp_maybe)
import GHC.Core.Lint (LintConfig, lintCoercion_InScope)
import GHC.Core.Lint.Induction (checkStructuralInduction)
import GHC.Core.Reduction (Reduction(..))
import GHC.Core.TyCo.Compare (eqType)
import GHC.Core.TyCo.FVs (tyCoVarsOfCo)
import GHC.Core.Termination (isFiniteLogicalIndex)
import GHC.Core.TyCo.Rep (Type(..), TyLit(NumTyLit))
import GHC.Core.TyCo.Subst (substTyWith)
import GHC.Core.TyCon
import GHC.Core.Type (coreFullView, mkTyConApp, mkTyConTy,
                      mkTyVarTy, mkVisFunTyManyM, mkVisFunTyManyU, splitFunTy_maybe, typeKind)
import GHC.Data.Bag (isEmptyBag)
import GHC.Data.FastString (fsLit)
import GHC.Data.OsPath (unsafeEncodeUtf)
import GHC.Data.Pair (Pair(..))
import GHC.Driver.Backend (DefunctionalizedCodeOutput(NcgCodeOutput), backendCodeOutput, backendGeneratesCode)
import GHC.Driver.Config.Core.Lint (initLintConfig)
import GHC.Driver.Config.Stg.Pipeline (initStgPipelineOpts)
import GHC.Driver.Env
import GHC.Driver.Hooks (stgToCmmHook, cmmToRawCmmHook, hscFrontendHook, runPhaseHook)
import GHC.Driver.Main.Compile (hscGenHardCode, hscGenHardCodeWithNativeBinding, hscMaybeWriteIface)
import GHC.Driver.Main.Hsc (hscSimpleIface)
import GHC.Driver.Main.Passes (hscDesugar, hscDesugarAndSimplifyWithOpaqueBinding, hscTidy)
import GHC.Driver.NativeNatTransport.Proof (CheckedBoxedProof(..), InductionShape(..), boxedTheorem,
                                           branchingInductionShape, checkRetainedProof, inductionShape,
                                           retainedMotive, splitLogicalIndices)
import GHC.Driver.NativeNatTransport.Source (checkNativeDefinition, checkedNativeSource)
import GHC.Driver.Phases (Phase(As), StopPhase(NoStop))
import GHC.Driver.Pipeline.Execute (runAsPhase)
import GHC.Driver.Pipeline.Monad (PipeEnv(..), PipelineOutput(Persistent, SpecificFile))
import GHC.Driver.Plugins (hasActiveLatePlugins, hasNonHoleFitPlugins)
import GHC.Driver.Session
import GHC.Iface.Make (mkFullIface, mkPartialIface)
import qualified GHC.LanguageExtensions as LangExt
import GHC.Stg.EnforceEpt.TagSig (StgCgInfos)
import GHC.Stg.Pipeline (stg2stg)
import GHC.Stg.Syntax
import qualified GHC.StgToCmm as Native
import GHC.StgToCmm.Config (stgToCmmThisModule)
import GHC.StgToCmm.Types (CmmCgInfos(..))
import GHC.Tc.Types (FrontendResult(FrontendTypecheck), TcGblEnv(..))
import GHC.Types.Avail (availNames)
import GHC.Types.Basic (Levity(Lifted))
import GHC.Types.CostCentre (dontCareCCS)
import GHC.Types.Error (emptyMessages)
import GHC.Types.ForeignStubs (CHeader(..), CStub(..), ForeignStubs(..))
import GHC.Types.Id (idName, idType, mkExportedVanillaId, mkGlobalId, mkLocalId)
import GHC.Types.Id.Info (IdDetails(WithheldBodyId), vanillaIdInfo)
import GHC.Types.Name (Name, mkSysTvName, mkSystemVarName, nameModule_maybe, nameOccName)
import GHC.Types.Name.Env (delFromNameEnv)
import GHC.Types.Name.Occurrence (mkTcOcc)
import GHC.Types.Name.Set (NonCaffySet(..), delFromNameSet)
import GHC.Types.RepType (PrimRep(BoxedRep), dataConRuntimeRepStrictness, typePrimRep_maybe)
import GHC.Types.SourceFile (HscSource(HsBootFile, HsSrcFile))
import GHC.Types.TyThing (TyThing(AnId))
import GHC.Types.TypeEnv (extendTypeEnv, lookupTypeEnv)
import GHC.Types.Unique (Unique, UniqueTag(StgTag, TcTag))
import GHC.Types.Unique.Supply (mkSplitUniqSupply, uniqFromTag, uniqsFromSupply)
import GHC.Types.Var
import GHC.Types.Var.Env (mkInScopeSet)
import GHC.Types.Var.Set (isEmptyDVarSet, mkVarSet, subVarSet)
import GHC.Unit.External (eps_fam_inst_env)
import GHC.Unit.Finder (mkObjectLinkable)
import GHC.Unit.Home.Graph (allInstances)
import GHC.Unit.Home (mkHomeModule)
import GHC.Unit.Module (Module, moduleName, moduleNameSlashes)
import GHC.Unit.Module.Location (ModLocation(ml_hi_file_ospath, ml_obj_file_ospath),
                                 ml_hi_file, ml_hs_file, ml_obj_file)
import GHC.Unit.Module.ModIface (ModIface, PartialModIface)
import GHC.Unit.Module.ModDetails (ModDetails(..))
import GHC.Unit.Module.ModGuts (CgGuts(..), ModGuts(mg_binds, mg_hsc_src, mg_rules))
import GHC.Unit.Module.ModSummary (ModSummary(..), ms_hsc_src)
import GHC.Unit.Module.Status (HscBackendAction(..), HscRecompStatus(..), RecompLinkables,
                               emptyRecompLinkables, justObjects)
import GHC.Utils.Panic (GhcException(ProgramError), throwGhcExceptionIO)
import GHC.Utils.Fingerprint (Fingerprint, getFileHash)
import GHC.Utils.Outputable (PprStyle(PprCode), isEmpty)
import GHC.Utils.TmpFs (TempDir(TempDir), initTmpFs, withTempDirectory)

import Control.Exception (bracket_, mask, mask_, onException)
import Control.Monad (foldM, unless, void, when)
import Control.Monad.IO.Class (liftIO)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Maybe (isNothing)
import System.Directory (canonicalizePath, createDirectory, createDirectoryIfMissing,
                         doesFileExist, doesPathExist, getModificationTime, pathIsSymbolicLink,
                         removeDirectory, removeFile, renameDirectory, renameFile, setModificationTime)
import System.FilePath ((</>), (<.>), (-<.>), dropExtension, dropTrailingPathSeparator,
                        takeDirectory, takeFileName)
import System.IO.Error (catchIOError, isDoesNotExistError, tryIOError)

-- | A decoded unary Nat domain and its two promoted constructors.
data NatShape = NatShape Type TyCon TyCon

-- | A checked endomorphism with one structural index argument.
data IndexEndo
  = IndexIdentity
  | NatSuccessor TyCon IndexEndo
  | IndexFamily TyCon [Reduction] [Reduction]

-- | The implementation types of a validated opaque declaration.
data NatEntry = NatEntry Id NatRhs

data NatRhs = TransportPayload Type Type | BoxedTheorem DataCon Type

-- | Checked code generation inputs and the opaque interface before writing.
data PreparedNatModule = PreparedNatModule NatEntry CgGuts PartialModIface (Maybe Name)

{- Note [Body-free native Nat transport]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The public Id fixes the source and result types at the same lexical Nat
index. Only a source-shape check and independent nominal family premise
checks can construct NatEntry. Do not model this with an ordinary Core
identity at the declared type. Its two indexed fiber types may remain
distinct in FC.

The explicit native entry handles a single declaration with no ordinary
bindings. It installs the checked STG binding after ordinary CoreToStg.
The lexical Nat index and the premise coercions occupy no runtime slots.
The STG passes can use the producer's optimization settings. Recheck the
exact one-argument, capture-free entry before passing it to the native
backend.

The native driver writes directly to its output path. Stage the assembly
and backend temporary files beside the destination. Publish the assembly
with one rename after code generation has returned and all checks pass.
This also permits concurrent calls to stage separate files.

The paired API accepts one checked signature-only module or one whole source
definition. The latter must come from the compiler-owned source check. This
check inspects the resolved body and the ordinary checked private proof. Use
the module's normal dependency data with the exact checked Id.
Add the Id after Core Tidy, so no fictitious Core body can contribute
optimizer metadata. Assemble before writing the normal interface. Publish
both files with one directory rename. This path does not change ordinary
compilation and cannot replace an existing destination directory.

See Note [Ordinary exports with a checked native binding] for the normal driver.
-}

-- | Generate native assembly for one verified body-free declaration.
-- Only this explicit API entry installs the private code generation hook.
hscGenNativeNatTransportHardCode
  :: HscEnv -> CgGuts -> ModLocation -> FilePath -> Id
  -> IO FilePath
hscGenNativeNatTransportHardCode env guts location output declaration = do
  entry <- checkNativeEntry env guts Nothing declaration
  emitNativeEntry env guts location output entry

-- | Publish the normal interface and native object for one checked declaration.
-- The summary, typechecked module and home environment must have the same
-- dependency snapshot. The destination directory must be unused. Return the
-- interface path followed by the object path.
hscCompileNativeNatTransport
  :: HscEnv -> ModSummary -> TcGblEnv -> FilePath -> IO (FilePath, FilePath)
hscCompileNativeNatTransport = compileNativeNatTransport HsBootFile Nothing

-- | Check a whole source definition and publish its normal native pair.
-- Use the actual source module and keep its ordinary dependency information.
hscCompileNativeNatDefinition
  :: HscEnv -> ModSummary -> FilePath -> IO (FilePath, FilePath)
hscCompileNativeNatDefinition env summary output = do
  checked <- checkNativeDefinition env summary
  let (original, tc, ordinary_export, boxed) = checkedNativeSource checked
  unless (isNothing ordinary_export) $
    throwGhcExceptionIO (ProgramError "invalid native reflection definition: the transport must be the sole export")
  compileNativeNatTransport HsSrcFile boxed (hscSetFlags (ms_hspp_opts original) env) original tc output

-- Validate the ordinary driver's mode before using a cached result.
checkNativeNatModuleMode :: PipeEnv -> HscEnv -> ModSummary -> IO ()
checkNativeNatModuleMode pipe env summary = do
  let dflags = hsc_dflags env
      hooks = hsc_hooks env
      persistent = case (stop_phase pipe, output_spec pipe) of
        (NoStop, Persistent) -> True
        (NoStop, SpecificFile) -> True
        _ -> False
      -- One-shot mode selects the output before reading module options.
      check_only = case stop_phase pipe of
        NoStop -> not (backendGeneratesCode (backend dflags)) && nativeNatValidationSupported env
        _ -> False
      writes_pair = persistent && nativeNatBackendSupported env
        && all (`gopt` dflags) [Opt_KeepHiFiles, Opt_KeepOFiles]
  runCheck "unsupported checked native transport compilation mode" $
    (check_only || writes_pair) && ms_hsc_src summary == HsSrcFile
      && gopt Opt_WriteSelfRecompInfo dflags
      && not (any (`gopt` dflags) [Opt_WriteHie, Opt_KeepSFiles, Opt_WriteByteCode])
      && not (hasNonHoleFitPlugins env)
      && isNothing (hscFrontendHook hooks) && isNothing (runPhaseHook hooks)
  runCheck "checked native transport does not support -fno-code with -fwrite-interface" $
    not (check_only && gopt Opt_WriteInterface dflags)

-- | Check or compile a marked module after the ordinary freshness check.
hscCompileNativeNatModule
  :: PipeEnv -> HscEnv -> ModSummary -> HscRecompStatus -> IO (ModIface, RecompLinkables)
hscCompileNativeNatModule pipe env summary status = do
  checkNativeNatModuleMode pipe env summary
  let location = ms_location summary
      hi = ml_hi_file location
      object = ml_obj_file location
  source <- maybe (failNat "expected the original source path") pure (ml_hs_file location)
  canonical_source <- canonicalizePath source
  preprocessed_source <- canonicalizePath (ms_hspp_file summary)
  let dflags = hsc_dflags env
  -- The preprocessor can remove the pragma that enabled it. Check the
  -- parser input path as well as the module's effective flags.
  runCheck "checked native transport requires an unpreprocessed source file" $
    canonical_source == preprocessed_source && not (xopt LangExt.Cpp dflags || gopt Opt_Pp dflags)
  if not (backendGeneratesCode (backend dflags))
    then do
      iface <- case status of
        HscUpToDate iface _ -> pure iface
        HscRecompNeeded _ -> checkNativeNatModule env summary
      pure (iface, emptyRecompLinkables)
    else do
      hi_path <- nativeDestination hi
      object_path <- nativeDestination object
      runCheck "expected distinct source, interface and object paths" $
        hi_path /= object_path && hi_path /= canonical_source && object_path /= canonical_source
      case status of
        HscUpToDate iface linkable -> pure (iface, linkable)
        HscRecompNeeded _ -> do
          (iface, obj_hash) <- compileNativeNatModuleFiles env summary source hi_path object_path
          pure (iface, justObjects (mkObjectLinkable (ms_mod summary) object obj_hash))

{- Note [Checking native declarations without code generation]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Use the ordinary freshness check and the same sealed source and nominal
premise checks as the native producer. Build a simple interface containing
the opaque Id. GHC can install this interface in the home package table
for an ordinary importing module. There is no linkable or output path.

Keep the checked interface in memory even if there is an old native pair.
Writing a simple interface over the native interface can leave it beside
an object for an earlier declaration. Refuse -fwrite-interface until the
write path can distinguish a check-only interface from a native pair.
-}

checkNativeNatModule :: HscEnv -> ModSummary -> IO ModIface
checkNativeNatModule env summary = do
  checked <- checkNativeDefinition env summary
  let (original, tc, ordinary_export, boxed) = checkedNativeSource checked
  decl <- case ordinary_export of
    Nothing -> singleNativeDeclaration tc
    Just (transport, _) -> pure transport
  NatEntry entry _ <- validateNativeEntry env (ms_mod original) boxed decl
  let opaque = mkGlobalId WithheldBodyId (idName entry) (idType entry) vanillaIdInfo
      checked_tc = tc { tcg_type_env = extendTypeEnv (tcg_type_env tc) (AnId opaque) }
  fst <$> hscSimpleIface env Nothing Nothing checked_tc original

compileNativeNatModuleFiles
  :: HscEnv -> ModSummary -> FilePath -> FilePath -> FilePath -> IO (ModIface, Fingerprint)
compileNativeNatModuleFiles env summary source hi_path object_path = do
  checked <- checkNativeDefinition env summary
  let (original, tc, ordinary_export, boxed) = checkedNativeSource checked
  prepared <- case ordinary_export of
    Nothing -> prepareNativeNatTransport HsSrcFile boxed env original tc
    Just (transport, exported) -> prepareCoexistingNativeNatTransport env original tc boxed transport exported
  withTempDirectory (takeDirectory hi_path) ".ghc-nat-iface." $ \hi_dir ->
    withTempDirectory (takeDirectory object_path) ".ghc-nat-object." $ \obj_dir -> do
      let staged_hi = hi_dir </> "module.hi"
          staged_obj = obj_dir </> "module.o"
          old_hi = hi_dir </> "previous.hi"
      iface <- writeNativeNatPair env (ms_location summary) prepared staged_hi staged_obj
      setModificationTime staged_hi =<< getModificationTime staged_obj
      hi_time <- getModificationTime staged_hi
      obj_time <- getModificationTime staged_obj
      runCheck "native object's time precedes the staged interface" (obj_time >= hi_time)
      obj_hash <- getFileHash staged_obj
      current <- getFileHash source
      runCheck "source changed during native compilation" (current == ms_hs_hash summary)
      publishNativeNatPair hi_path object_path staged_hi staged_obj old_hi
      pure (iface, obj_hash)

-- Resolve directory aliases but refuse existing symbolic-link destinations.
-- Ordinary GHC compilation requires exclusive access to its output paths.
nativeDestination :: FilePath -> IO FilePath
nativeDestination path = do
  createDirectoryIfMissing True (takeDirectory path)
  parent <- canonicalizePath (takeDirectory path)
  let destination = parent </> takeFileName path
  symlink <- catchIOError (pathIsSymbolicLink destination) $ \err ->
    if isDoesNotExistError err then pure False else ioError err
  exists <- doesPathExist destination
  file <- doesFileExist destination
  runCheck "expected a native file destination or an unused path" $
    not symlink && (not exists || file)
  pure destination

{- Note [Publishing a normal native Nat pair]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Build and validate both files before changing the final paths. The two paths
can be on different filesystems. Each rename stays within one filesystem.
Remove the old interface name before replacing the object. Install the new
interface name last. After an interruption before that last rename the next
GHC invocation sees a missing interface and rebuilds. Restore the old
interface only if the object rename failed. If the interface rename fails
after a successful object rename, keep the interface absent.

The normal native recompilation check requires the object timestamp to be
at least the interface timestamp. Set and check that order before publication.
Like the ordinary GHC driver, this path requires one writer for each output
path. It does not provide synchronization between independent invocations.
-}
publishNativeNatPair :: FilePath -> FilePath -> FilePath -> FilePath -> FilePath -> IO ()
publishNativeNatPair iface object staged_iface staged_object old_iface = mask_ $ do
  has_iface <- doesFileExist iface
  when has_iface (renameFile iface old_iface)
  renameFile staged_object object `onException` when has_iface (renameFile old_iface iface)
  renameFile staged_iface iface

compileNativeNatTransport
  :: HscSource -> Maybe CheckedBoxedProof -> HscEnv -> ModSummary -> TcGblEnv -> FilePath -> IO (FilePath, FilePath)
compileNativeNatTransport expected_source boxed env summary tc requested = do
  let output = dropTrailingPathSeparator requested
      lock = output <.> "lock"
      base = moduleNameSlashes (moduleName (ms_mod summary))
  runCheck "destination must be unused" . not =<< doesPathExist output
  bracket_ (createDirectory lock) (void (tryIOError (removeDirectory lock))) $ do
    runCheck "destination must be unused" . not =<< doesPathExist output
    prepared <- prepareNativeNatTransport expected_source boxed env summary tc
    mask $ \restore -> withTempDirectory (takeDirectory output) ".ghc-nat-module." $ \dir -> do
      let iface = dir </> base <.> "hi"
          object = dir </> base <.> "o"
      _ <- restore (writeNativeNatPair env (ms_location summary) prepared iface object)
      runCheck "destination must be unused" . not =<< doesPathExist output
      renameDirectory dir output
      pure (output </> base <.> "hi", output </> base <.> "o")

writeNativeNatPair :: HscEnv -> ModLocation -> PreparedNatModule -> FilePath -> FilePath -> IO ModIface
writeNativeNatPair env original (PreparedNatModule checked cg partial ordinary_export) iface object = do
  let dflags = hsc_dflags env
      assembly = object -<.> "s"
      location = original { ml_hi_file_ospath = unsafeEncodeUtf iface
                          , ml_obj_file_ospath = unsafeEncodeUtf object }
      pipe = PipeEnv NoStop assembly (dropExtension object) "s" (As False) SpecificFile
  createDirectoryIfMissing True (takeDirectory assembly)
  (stg_infos, cmm_infos) <- case ordinary_export of
    Nothing -> do
      _ <- emitNativeEntry env cg location assembly checked
      pure (Nothing, Nothing)
    Just exported -> emitCoexistingNativeEntry env cg location assembly checked exported
  assembled <- runAsPhase False pipe (hscSetFlags (dflags { outputFile_ = Just object }) env)
                 (Just location) assembly
  runCheck "expected the staged native object" (assembled == object)
  removeFile assembly
  full <- mkFullIface env partial stg_infos cmm_infos NoStubs []
  hscMaybeWriteIface (hsc_logger env) dflags False full Nothing location
  complete <- traverse doesFileExist [object, iface]
  runCheck "incomplete native object and interface" (and complete)
  pure full

prepareNativeNatTransport
  :: HscSource -> Maybe CheckedBoxedProof -> HscEnv -> ModSummary -> TcGblEnv -> IO PreparedNatModule
prepareNativeNatTransport expected_source boxed env summary tc = do
  let modl = ms_mod summary
      source_flags = ms_hspp_opts summary
  used_th <- readIORef (tcg_th_used tc)
  runCheck "expected a checked module with no runtime bindings" $
    ms_hsc_src summary == expected_source && tcg_src tc == expected_source && tcg_mod tc == modl
      && maybe False (\home -> mkHomeModule home (moduleName modl) == modl) (hsc_home_unit_maybe env)
      && not used_th && not (any (`gopt` source_flags) deferredFlags)
      && null (tcg_binds tc) && null (tcg_tcs tc) && null (tcg_insts tc)
      && null (tcg_fam_insts tc) && null (tcg_rules tc) && null (tcg_fords tc)
      && not (hasNonHoleFitPlugins (hscSetFlags source_flags env))
  decl <- singleNativeDeclaration tc
  guts <- hscDesugar (hscSetFlags source_flags env) summary tc
  runCheck "unexpected bindings or rules in native module" $
    null (bindersOfBinds (mg_binds guts)) && null (mg_rules guts)
  -- The desugarer groups even an empty value program as Rec [].
  let normal_guts = guts { mg_hsc_src = HsSrcFile, mg_binds = [] }
  (cg, details) <- hscTidy env normal_guts
  checked@(NatEntry entry _) <- checkNativeEntry env cg boxed decl
  runCheck "duplicate native declaration after Tidy" $
    isNothing (lookupTypeEnv (md_types details) (idName entry))
  let opaque = mkGlobalId WithheldBodyId (idName entry) (idType entry) vanillaIdInfo
      public = details { md_types = extendTypeEnv (md_types details) (AnId opaque) }
  partial <- mkPartialIface env [] public summary (tcg_import_decls tc) normal_guts
  pure (PreparedNatModule checked cg partial Nothing)

singleNativeDeclaration :: TcGblEnv -> IO Id
singleNativeDeclaration tc = case concatMap availNames (tcg_exports tc) of
  [name] | Just (AnId i) <- lookupTypeEnv (tcg_type_env tc) name -> pure i
  _ -> failNat "expected exactly one exported value declaration"

{- Note [Ordinary exports with a checked native binding]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
When a marked module exports its retained proof or ordinary helper, run
the normal Haskell frontend and backend for the ordinary bindings. Add
only the checked opaque Id after Core Tidy. Codegen checks the Name of
an ordinary export in STG before adding the capture-free native binding.
This Name stays visible even when the optimizer removes a private proof.
The checked binding has no reference to the proof or helper. The interface
writer excludes only the checked binding's backend information.
-}
prepareCoexistingNativeNatTransport
  :: HscEnv -> ModSummary -> TcGblEnv -> Maybe CheckedBoxedProof -> Id -> Name -> IO PreparedNatModule
prepareCoexistingNativeNatTransport env summary tc boxed transport ordinary_export = do
  checked@(NatEntry entry _) <- checkTypedNativeEntry env (ms_mod summary) boxed transport
  let opaque = mkGlobalId WithheldBodyId (idName entry) (idType entry) vanillaIdInfo
  result <- runHsc env $
    hscDesugarAndSimplifyWithOpaqueBinding opaque summary (FrontendTypecheck tc) emptyMessages Nothing
  case result of
    HscRecomp {hscs_guts = cg, hscs_partial_iface = partial} ->
      pure (PreparedNatModule checked cg partial (Just ordinary_export))
    _ -> failNat "expected ordinary native code for the marked module"

checkNativeEntry :: HscEnv -> CgGuts -> Maybe CheckedBoxedProof -> Id -> IO NatEntry
checkNativeEntry env guts boxed declaration = do
  let dflags = hsc_dflags env
      modl = cg_module guts
      empty_source = null (cg_binds guts) && null (cg_tycons guts)
        && null (cg_ccs guts) && null (cg_foreign_files guts)
        && null (cg_spt_entries guts) && isNothing (cg_modBreaks guts)
      empty_stubs = case cg_foreign guts of
        NoStubs -> True
        -- Desugaring a module can append an empty initialization stub.
        ForeignStubs (CHeader h) (CStub c [] []) ->
          let context = initSDocContext dflags PprCode
          in isEmpty context h && isEmpty context c
        _ -> False
  runCheck "unexpected ordinary native module contents" (empty_source && empty_stubs)
  checkTypedNativeEntry env modl boxed declaration

checkTypedNativeEntry :: HscEnv -> Module -> Maybe CheckedBoxedProof -> Id -> IO NatEntry
checkTypedNativeEntry env modl boxed declaration = do
  runCheck "unsupported producer mode" (nativeNatBackendSupported env)
  validateNativeEntry env modl boxed declaration

validateNativeEntry :: HscEnv -> Module -> Maybe CheckedBoxedProof -> Id -> IO NatEntry
validateNativeEntry env modl boxed declaration = do
  eps <- hscEPS env
  (_, home) <- allInstances (hsc_HUG env)
  let dflags = hsc_dflags env
      families = (eps_fam_inst_env eps, extendFamInstEnvList emptyFamInstEnv home)
  supply <- mkSplitUniqSupply TcTag
  either failNat pure (checkEntry (initLintConfig dflags []) families dflags modl
    (uniqsFromSupply supply) boxed declaration)

nativeNatBackendSupported :: HscEnv -> Bool
nativeNatBackendSupported env =
  nativeNatValidationSupported env &&
    case backendCodeOutput (backend (hsc_dflags env)) of
      Just NcgCodeOutput -> True
      _ -> False

nativeNatValidationSupported :: HscEnv -> Bool
nativeNatValidationSupported env =
  ways dflags == mempty && not (hasActiveLatePlugins env)
    && isNothing (stgToCmmHook hooks) && isNothing (cmmToRawCmmHook hooks)
    && not (any (`gopt` dflags)
         (deferredFlags ++ [ Opt_Hpc, Opt_InfoTableMap, Opt_WriteIfSimplifiedCore
                           , Opt_ByteCode, Opt_ByteCodeAndObjectCode, Opt_BuildDynamicToo ]))
  where
    hooks = hsc_hooks env
    dflags = hsc_dflags env

deferredFlags :: [GeneralFlag]
deferredFlags = [Opt_DeferTypeErrors, Opt_DeferTypedHoles, Opt_DeferOutOfScopeVariables]

emitNativeEntry :: HscEnv -> CgGuts -> ModLocation -> FilePath -> NatEntry -> IO FilePath
emitNativeEntry env guts location output entry = do
  let modl = cg_module guts
      hooks = hsc_hooks env
      flags = gopt_set (gopt_set (hsc_dflags env) Opt_DoStgLinting) Opt_DoCmmLinting
  stg <- prepareEntry env flags modl entry
  mask $ \restore -> withTempDirectory (takeDirectory output) ".ghc-nat-transport." $ \dir -> do
    let staged = dir </> takeFileName output
    restore $ do
      consumed <- newIORef False
      tmpfs <- initTmpFs
      let emit cfg provenance tycons ccs bindings = do
            liftIO $ do
              used <- readIORef consumed
              runCheck "native emitter received unexpected bindings or module"
                (not used && stgToCmmThisModule cfg == modl && null bindings && null tycons)
              writeIORef consumed True
            fst <$> Native.codeGen (hsc_logger env) tmpfs cfg provenance tycons ccs [stg]
          staged_flags = flags { tmpDir = TempDir dir, stubDir = Just dir }
          configured = (hscSetFlags staged_flags env)
            { hsc_hooks = hooks { stgToCmmHook = Just emit }, hsc_tmpfs = tmpfs }
      (generated, stubs, foreign_files, _, _) <- hscGenHardCode configured guts location staged
      readIORef consumed >>= runCheck "checked native emitter did not run"
      runCheck "unexpected native output" (generated == staged && isNothing stubs && null foreign_files)
    renameFile staged output
    pure output

-- Keep the STG/Cmm information for the ordinary bindings. The separate
-- checked transport has a body-free interface with no backend metadata.
emitCoexistingNativeEntry :: HscEnv -> CgGuts -> ModLocation -> FilePath -> NatEntry -> Name
                          -> IO (Maybe StgCgInfos, Maybe CmmCgInfos)
emitCoexistingNativeEntry env guts location output entry@(NatEntry i _) ordinary_export = do
  let flags = gopt_set (gopt_set (hsc_dflags env) Opt_DoStgLinting) Opt_DoCmmLinting
      transport = idName i
  binding <- prepareEntry env flags (cg_module guts) entry
  withTempDirectory (takeDirectory output) ".ghc-nat-coexist." $ \tmp -> do
    tmpfs <- initTmpFs
    let configured = (hscSetFlags (flags { tmpDir = TempDir tmp, stubDir = Just tmp }) env)
          { hsc_tmpfs = tmpfs }
    (generated, stubs, foreign_files, stg_infos, cmm_infos) <-
      hscGenHardCodeWithNativeBinding ordinary_export binding configured guts location output
    runCheck "unexpected ordinary native output" (generated == output && isNothing stubs && null foreign_files)
    let without_transport infos = infos
          { cgNonCafs = NonCaffySet (ncs_nameSet (cgNonCafs infos) `delFromNameSet` transport)
          , cgLFInfos = cgLFInfos infos `delFromNameEnv` transport }
    pure (fmap (`delFromNameEnv` transport) stg_infos, fmap without_transport cmm_infos)

runCheck :: String -> Bool -> IO ()
runCheck message ok = unless ok (failNat message)

failNat :: String -> IO a
failNat = throwGhcExceptionIO . ProgramError . ("Invalid native Nat declaration: " ++)

checkEntry :: LintConfig -> FamInstEnvs -> DynFlags -> Module -> [Unique] -> Maybe CheckedBoxedProof -> Id
           -> Either String NatEntry
checkEntry lint families flags modl uniques boxed decl = do
  require "expected an external declaration in this module"
    (isNonCoVarId decl && nameModule_maybe (idName decl) == Just modl)
  let ty = idType decl
  rhs <- case boxed of
    Nothing -> checkTransportEntry lint families flags uniques ty
    Just expected -> checkBoxedEntry lint families uniques expected ty
  pure (NatEntry (mkExportedVanillaId (idName decl) ty) rhs)

checkTransportEntry :: LintConfig -> FamInstEnvs -> DynFlags -> [Unique] -> Type
                    -> Either String NatRhs
checkTransportEntry lint families flags uniques ty = do
  (n, params, a, arrow) <- case splitLogicalIndices ty of
    Just (n, params, ForAllTy ma (Bndr a af) body)
      | ma `eqType` unmatchableDataConTy, isTyVar a, varTermMode a == ProgrammaticMode
      , cmpForAllTyFlagExactly af (InvisibleForAll ProgrammaticMode SpecifiedSpec) == EQ
      , a `notElem` (n : params) -> Right (n, params, a, body)
    _ -> Left "expected a specified logical Nat binder and a specified programmatic binder"
  let domain = varType n
  (source, target) <- case splitFunTy_maybe arrow of
    Just (_, _, _, source, target) | arrow `eqType` mkVisFunTyManyU source target -> Right (source, target)
    _ -> Left "expected one ordinary programmatic payload argument"
  (left, right) <- checkFiber domain a source target
  require "expected distinct neutral fiber types" (not (source `eqType` target))
  require "expected one lifted boxed runtime payload in both fibers" $
    case (typePrimRep_maybe source, typePrimRep_maybe target) of
      (Just before@[BoxedRep (Just Lifted)], Just after@[BoxedRep (Just Lifted)]) ->
        primRepsCompatible (targetPlatform flags) before after
      _ -> False
  checkIndexPremises lint families uniques n params left right
  pure (TransportPayload source target)

-- The source checker certifies the retained proof body and resolves Refl.
-- Recheck the declared endpoints independently before installing a static
-- constructor. A boxed theorem has no runtime index or witness argument.
checkBoxedEntry :: LintConfig -> FamInstEnvs -> [Unique] -> CheckedBoxedProof -> Type -> Either String NatRhs
checkBoxedEntry lint families uniques (CheckedBoxedProof expected helpers) ty = do
  (n, params, con, left, right, result) <- boxedTheorem ty
  require "expected the certified zero-payload lifted Refl constructor" $
    con == expected && null (dataConRuntimeRepStrictness con)
      && typePrimRep_maybe result == Just [BoxedRep (Just Lifted)]
  case branchingInductionShape (varType n) of
    Just _ -> do
      require "branching induction accepts one erased logical index" (null params)
      lemmas <- foldM checkLemma [] helpers
      void (checkStructuralInduction lint uniques lemmas n [] left right)
    Nothing -> checkIndexPremises lint families uniques n params left right
  pure (BoxedTheorem con result)
  where
    checkLemma previous helper = do
      (n, params, left, right) <- retainedMotive helper
      checked <- checkStructuralInduction lint uniques previous n params left right
      pure (checked : previous)

-- | Validate the same nominal induction premises for transport and boxed equality.
checkIndexPremises :: LintConfig -> FamInstEnvs -> [Unique] -> TyVar -> [TyVar] -> Type -> Type
                   -> Either String ()
checkIndexPremises lint _ _ n (m : rest) left right = checkRigidNatPremises lint n m rest left right
checkIndexPremises lint families uniques n [] left right =
  case inductionShape domain of
    Just (InductionShape _ zero successor []) -> do
      let succ_tc = promoteDataCon successor
          nat = NatShape domain (promoteDataCon zero) succ_tc
          endo = checkEndo (Just succ_tc) (checkFixedNat lint families nat) n
      f <- endo left
      g <- endo right
      checkPremises lint nat n f g
    Just (InductionShape args nil cons prefix) -> do
      let finite = isFiniteLogicalIndex (const False) domain
          fixed arg
            | finite arg = Right (Reduction (mkNomReflCo arg) arg)
            | otherwise = Left "expected a fixed finite list argument"
          endo = checkEndo Nothing fixed n
          fields = zipWith (\u -> mkTyVar (mkSysTvName u (fsLit "head"))) uniques prefix
      f <- endo left
      g <- endo right
      checkListPremises lint finite args (promoteDataCon nil) (promoteDataCon cons) fields n f g
    Nothing -> Left "expected a closed Nat or list spine kind"
  where
    domain = varType n

-- | Check a common successor context with rigid logical Nat parameters.
-- See Note [Native induction with rigid Nat parameters].
checkRigidNatPremises :: LintConfig -> TyVar -> TyVar -> [TyVar] -> Type -> Type -> Either String ()
checkRigidNatPremises lint n m rest lhs rhs = do
  (zero, successor) <- case inductionShape (varType n) of
    Just (InductionShape [] z s []) -> pure (promoteDataCon z, promoteDataCon s)
    _ -> Left "logical parameters require a unary Nat domain"
  family <- case coreFullView lhs of
    TyConApp f [_, _]
      | tyConArity f == 2, Just (CTF (Just ax)) <- closedTypeFamily_maybe f
      , numBranches (coAxiomBranches ax) == 2 -> pure f
    _ -> Left "parameterized Nat induction requires one binary closed family with two equations"
  let z = mkTyConTy zero
      s t = mkTyConApp successor [t]
      f a b = mkTyConApp family [a, b]
      nv = mkTyVarTy n
      mv = mkTyVarTy m
      parameters = m : rest
      scope = n : parameters
      bound = 8 :: Int
      finite vars depth t =
        depth > 0 && case coreFullView t of
          TyVarTy v -> v `elem` vars && varType v `eqType` varType n
          TyConApp tc [] -> tc == zero
          TyConApp tc [a] | tc == successor -> finite vars (depth - 1) a
          TyConApp tc [a, b] | tc == family -> all (finite vars (depth - 1)) [a, b]
          _ -> False
      familyStep a b = case reduceTyFamApp_maybe emptyFamInstEnvs Nominal family [a, b] of
        Just result -> Right result
        Nothing -> Left "binary Nat family does not reduce at a constructor with a rigid parameter"
      reduceHead t =
        case coreFullView t of
          TyConApp tc [a, b] | tc == family -> do
            Reduction before a' <- reduceHead a
            let argument = mkTyConAppCo Nominal family [before, mkNomReflCo b]
            case coreFullView a' of
              TyConApp c [] | c == zero -> select argument a' b
              TyConApp c [_] | c == successor -> select argument a' b
              _ -> pure (Reduction argument (f a' b))
          TyConApp tc [a] | tc == successor -> liftNatSuccessor successor <$> reduceHead a
          _ -> pure (Reduction (mkNomReflCo t) t)
      select argument a b = do
        Reduction co t <- familyStep a b
        pure (Reduction (mkTransCo argument co) t)
      instantiate t = substTyWith [n] [t]
      step t = do
        let source = instantiate (s nv) t
        Reduction co target <- reduceHead source
        let count !depth node
              | node `eqType` t = Right depth
              | TyConApp tc [child] <- coreFullView node, tc == successor =
                  count (depth + 1) child
              | otherwise = Left "parameterized step must preserve the lexical recursive endpoint"
        depth <- count (0 :: Int) target
        verifyNatCo lint scope source target co
        pure depth
  require "expected bounded Nat motives with the original logical parameters"
    (all (finite scope bound) [lhs, rhs])
  Reduction baseCo base <- familyStep z mv
  Reduction stepCo successorResult <- familyStep (s nv) mv
  require "binary Nat family has a nonstructural base or successor equation" $
    base `eqType` mv && successorResult `eqType` s (f nv mv)
  verifyNatCo lint [m] (f z mv) mv baseCo
  verifyNatCo lint [n, m] (f (s nv) mv) (s (f nv mv)) stepCo
  let baseL = instantiate z lhs
      baseR = instantiate z rhs
  Reduction leftCo leftBase <- reduceHead baseL
  Reduction rightCo rightBase <- reduceHead baseR
  require "expected a common finite base over the rigid parameters" $
    finite parameters bound leftBase && leftBase `eqType` rightBase
  verifyNatCo lint parameters baseL baseR (mkTransCo leftCo (mkSymCo rightCo))
  leftDepth <- step lhs
  rightDepth <- step rhs
  require "parameterized steps use different successor contexts" (leftDepth == rightDepth)

{- Note [Native induction with rigid Nat parameters]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Check both equations of a binary Peano family at rigid variables. For
finite x and y, these equations make f x y finite by induction on x.
This also makes every checked motive finite under a finite substitution
for its lexical variables. A common base such as f m k can stay neutral.
Its two nominal reductions still finish at the same checked motive.

Inspect only a bounded motive tree. Walk through its successors and the
first argument of each family application. Perform one nominal step if
the first argument reduces to a constructor. Leave the second argument
and each newly produced family result intact. This exposes the step of
both f (f n m) k and S (f n m). Check the original recursive endpoint
inside the same successor context on both sides. Only the fixed logical
parameters can occur in the base evidence. The step can also mention
the predecessor.
-}

-- | Find the two indices in applications of the same lifted type constructor.
-- See Note [Fiber-polymorphic Nat transport].
checkFiber :: Type -> TyVar -> Type -> Type -> Either String (Type, Type)
checkFiber domain parameter source target = case (coreFullView source, coreFullView target) of
  (AppTy (TyVarTy f) left, AppTy (TyVarTy g) right)
    | f == parameter, g == parameter
    , let kind = varType parameter
    , kind `eqType` mkVisFunTyManyM domain liftedTypeKind
      || kind `eqType` mkVisFunTyManyU domain liftedTypeKind
    , varType f `eqType` kind, varType g `eqType` kind
    , typeKind left `eqType` domain, typeKind right `eqType` domain
    -> Right (left, right)
  (TyConApp f [firstL, secondL], TyConApp g [firstR, secondR])
    | varType parameter `eqType` liftedTypeKind
    , f == g, isAlgTyCon f, not (isNewTyCon f), tyConArity f == 2
    , let usesElement (TyVarTy v) = v == parameter
          usesElement _ = False
          hasKind a b = eqType (tyConKind f) (mkVisFunTyManyM a (mkVisFunTyManyM b liftedTypeKind))
    -> case tyConRoles f of
        [Nominal, Representational]
          | usesElement secondL && usesElement secondR && hasKind domain liftedTypeKind -> Right (firstL, firstR)
        [Representational, Nominal]
          | usesElement firstL && usesElement firstR && hasKind liftedTypeKind domain -> Right (secondL, secondR)
        _ -> Left "expected a lifted data fiber with nominal index and representational element roles"
  _ -> Left "expected both payloads to use the same indexed type constructor"

{- Note [Fiber-polymorphic Nat transport]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The induction premises establish nominal equality of the indices. Applying
one lexical type constructor p :: Nat -> Type to those indices preserves
that equality. Forward congruence also holds for an unmatchable predicate.
The argument equality comes from induction on the index. Check the same
binder on both sides and require lifted results so the native function
can return its payload unchanged.
An ordinary client can instantiate p with ((:~:) left) and pass Refl.
This yields a boxed equality at the checked indices without adding a rule
to the Core coercion language.
-}

checkEndo :: Maybe TyCon -> (Type -> Either String Reduction) -> TyVar -> Type -> Either String IndexEndo
checkEndo natSuccessor fixed n kinded =
  case coreFullView kinded of
    TyVarTy v | v == n -> Right IndexIdentity
    TyConApp con [child] | Just con == natSuccessor ->
      NatSuccessor con <$> checkEndo natSuccessor fixed n child
    TyConApp family args
      | tyConArity family == length args
      , Just (CTF (Just _)) <- closedTypeFamily_maybe family
      , (before, _ : after) <- break isIndex args
      , typeKind kinded `eqType` varType n ->
        IndexFamily family <$> traverse fixed before <*> traverse fixed after
    _ -> Left "expected a saturated closed Nat endomorphism with one lexical argument"
  where
    isIndex (TyVarTy v) = v == n
    isIndex _ = False

{- Note [Fixed numeral arguments in native Nat transport]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The stored type of `plus n 0` can contain a checked source-table family and
the synonym `NaturalLiteral Nat 0`. Keep the actual closed family and lift
the nominal argument reductions into its application. The original source
and result types remain the entry's types.

For a bounded literal, accept only the standard `FromNatural`, with one
matching nominal family axiom in the module that defines this Nat. The
normalizer follows promoted successors and saturated closed families owned
by that same module. Reduce the wired-in type-level subtraction only at a
pair of bounded natural literals in a family argument. This covers the
successor and zero equations of Peano numeral conversion. Use a fixed fuel
bound for all family and constructor steps. Recheck the complete nominal
coercion at the original endpoints with empty lexical scope.
-}

-- | Prove a fixed Nat argument finite. See Note [Fixed numeral arguments in native Nat transport].
checkFixedNat :: LintConfig -> FamInstEnvs -> NatShape -> Type -> Either String Reduction
checkFixedNat lint families shape@(NatShape domain _ successor) input
  | finiteNat shape input = Right (Reduction (mkNomReflCo input) input)
  | TyConApp nat [] <- domain
  , Just owner <- nameModule_maybe (tyConName nat)
  , TyConApp family args@[target, LitTy (NumTyLit numeral)] <- coreFullView input
  , let familyName = tyConName family
  , nameModule_maybe familyName == Just gHC_INTERNAL_TYPENATS
  , nameOccName familyName == mkTcOcc "FromNatural"
  , isOpenTypeFamilyTyCon family, tyConArity family == 2
  , target `eqType` domain
  , [FamInstMatch { fim_instance = inst,
                    fim_tys = tys, fim_cos = [] }] <- lookupFamInstEnv families family args
  , let ax = fi_axiom inst
  , coAxiomRole ax == Nominal, nameModule_maybe (coAxiomName ax) == Just owner = do
      require "fixed Nat numeral exceeds the native literal bound" (numeral <= literalBound)
      let co = mkUnbranchedAxInstCo Nominal ax tys []
          Pair _ rhs = coercionKind co
      Reduction reduction result <- normalize owner (2 * fromInteger literalBound + 2) rhs
      let proof = mkTransCo co reduction
      verifyNatCo lint [] input result proof
      pure (Reduction proof result)
  | otherwise = Left "expected a fixed finite Nat argument or a unique owned FromNatural equation"
  where
    literalBound = 32

    normalize :: Module -> Int -> Type -> Either String Reduction
    normalize owner fuel ty
      | finiteNat shape ty = Right (Reduction (mkNomReflCo ty) ty)
      | fuel == 0 = Left "fixed Nat numeral exhausted bounded Peano reductions"
      | TyConApp con [child] <- coreFullView ty, con == successor =
          liftNatSuccessor successor <$> normalize owner (fuel - 1) child
      | TyConApp family args <- coreFullView ty
      , nameModule_maybe (tyConName family) == Just owner
      , Just (CTF (Just _)) <- closedTypeFamily_maybe family
      , length args == tyConArity family = do
          normalized <- traverse normalizeSubtraction args
          let argument_co = mkTyConAppCo Nominal family (map reductionCoercion normalized)
          case reduceTyFamApp_maybe emptyFamInstEnvs Nominal family (map reductionReducedType normalized) of
            Just (Reduction step rhs) -> do
              Reduction rest result <- normalize owner (fuel - 1) rhs
              pure (Reduction (mkTransCo argument_co (mkTransCo step rest)) result)
            Nothing -> notFinite
      | otherwise = notFinite

    normalizeSubtraction arg
      | TyConApp sub args@[LitTy (NumTyLit a), LitTy (NumTyLit b)] <- coreFullView arg
      , sub == typeNatSubTyCon = do
          require "fixed Nat subtraction operands exceed the native literal bound"
            (a <= literalBound && b <= literalBound)
          maybe notFinite Right (reduceTyFamApp_maybe emptyFamInstEnvs Nominal sub args)
      | otherwise = Right (Reduction (mkNomReflCo arg) arg)

    notFinite = Left "fixed Nat numeral did not reduce to a finite constructor tree"

finiteNat :: NatShape -> Type -> Bool
finiteNat (NatShape _ z _) (TyConApp con []) = con == z
finiteNat shape@(NatShape _ _ s) (TyConApp con [n]) = con == s && finiteNat shape n
finiteNat _ _ = False

-- | Lift the fixed argument reductions through an endomorphism at this index.
applyEndo :: IndexEndo -> Type -> Reduction
applyEndo IndexIdentity n = Reduction (mkNomReflCo n) n
applyEndo (NatSuccessor successor child) n = liftNatSuccessor successor (applyEndo child n)
applyEndo (IndexFamily family before after) n =
  let args = before ++ (Reduction (mkNomReflCo n) n : after)
  in Reduction (mkTyConAppCo Nominal family (map reductionCoercion args))
               (mkTyConApp family (map reductionReducedType args))

liftNatSuccessor :: TyCon -> Reduction -> Reduction
liftNatSuccessor successor (Reduction co result) =
  Reduction (mkTyConAppCo Nominal successor [co]) (mkTyConApp successor [result])

-- | Check the finite base and common successor context of both endomorphisms.
-- See Note [Common Nat induction step].
checkPremises :: LintConfig -> NatShape -> TyVar -> IndexEndo -> IndexEndo -> Either String ()
checkPremises lint shape@(NatShape _ z s) n f g = do
  let zero = mkTyConTy z
      succOf x = mkTyConApp s [x]
      step family = do
        let predecessor = mkTyVarTy n
            next = succOf predecessor
            Reduction nextArgs _ = applyEndo family next
            Reduction predArgs normalPred = applyEndo family predecessor
            Pair originalNext _ = coercionKind nextArgs
            Pair originalPred _ = coercionKind predArgs
            close_step !depth rhs
              | rhs `eqType` normalPred =
                  Right (depth, Reduction (mkSymCo predArgs) originalPred)
              | TyConApp con [child] <- coreFullView rhs, con == s = do
                  (count, Reduction close target) <- close_step (depth + 1) child
                  pure (count, Reduction (mkTyConAppCo Nominal s [close]) (succOf target))
              | otherwise = Left "invalid nominal Nat induction premise"
        Reduction proof rhs <- reduceEndo family next
        (depth, Reduction close target) <- close_step (0 :: Int) rhs
        verifyNatCo lint [n] originalNext target (mkTransCo proof close)
        pure depth
  checkBase lint (finiteNat shape) zero f g
  leftDepth <- step f
  rightDepth <- step g
  require "invalid nominal Nat induction premise: steps use different successor contexts" (leftDepth == rightDepth)

-- | Check the step with rigid data fields and the lexical predecessor.
-- See Note [Native list induction step].
checkListPremises :: LintConfig -> (Type -> Bool) -> [Type] -> TyCon -> TyCon
                  -> [TyVar] -> TyVar -> IndexEndo -> IndexEndo -> Either String ()
checkListPremises lint finite args nil cons fields n f g = do
  checkBase lint finite (mkTyConApp nil args) f g
  step f
  step g
  where
    prefix = args ++ map mkTyVarTy fields
    consOf x = mkTyConApp cons (prefix ++ [x])
    step family = do
      let predecessor = mkTyVarTy n
          next = consOf predecessor
          Reduction nextArgs _ = applyEndo family next
          Reduction predArgs normalPred = applyEndo family predecessor
          Pair originalNext _ = coercionKind nextArgs
          Pair originalPred _ = coercionKind predArgs
          close = mkTyConAppCo Nominal cons (map mkNomReflCo prefix ++ [mkSymCo predArgs])
      Reduction proof rhs <- reduceEndo family next
      require "list induction step must preserve the data fields and recurse on the tail"
        (rhs `eqType` consOf normalPred)
      verifyNatCo lint (n : fields) originalNext (consOf originalPred) (mkTransCo proof close)

-- | Check both base reductions at the exact nullary constructor application.
checkBase :: LintConfig -> (Type -> Bool) -> Type -> IndexEndo -> IndexEndo -> Either String ()
checkBase lint finite zero f g = do
  let Reduction leftArgs _ = applyEndo f zero
      Reduction rightArgs _ = applyEndo g zero
      Pair originalLeft _ = coercionKind leftArgs
      Pair originalRight _ = coercionKind rightArgs
  Reduction left leftBase <- reduceEndo f zero
  Reduction right rightBase <- reduceEndo g zero
  require "expected a common finite base reduct"
    (finite leftBase && finite rightBase && leftBase `eqType` rightBase)
  verifyNatCo lint [] originalLeft originalRight (mkTransCo left (mkSymCo right))

-- | Take one nominal family step at the supplied constructor.
reduceEndo :: IndexEndo -> Type -> Either String Reduction
reduceEndo (NatSuccessor successor child) index = liftNatSuccessor successor <$> reduceEndo child index
reduceEndo endo index = case applyEndo endo index of
  Reduction argsCo (TyConApp family args) | Just (CTF (Just _)) <- closedTypeFamily_maybe family ->
    case reduceTyFamApp_maybe emptyFamInstEnvs Nominal family args of
      Just (Reduction co rhs) -> Right (Reduction (mkTransCo argsCo co) rhs)
      Nothing -> Left "closed family has no applicable constructor equation"
  call -> Right call

{- Note [Native list induction step]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Both families take one step at the same constructor with fresh rigid fields
and the lexical tail. Each step must preserve the fields in their declared
order and put the recursive application at the tail position. Equality at
the tail then gives equality of the whole constructor by nominal congruence.
The field variables are available to Core Lint only for checking the step.
They do not become part of the declaration or its native entry.
-}

{- Note [Common Nat induction step]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Suppose f and g share a finite base. A single nominal family reduction
under any outer successors must expose the same number of successor constructors
around its own application at the lexical predecessor. The common context
can be empty. It preserves the induction hypothesis by congruence.

Lift each fixed-argument coercion back through its successor context. Check
the complete step at the original endpoints, in the scope of the predecessor
alone. Inspect synonyms with coreFullView. Do not reduce another family in
the step result or accept a different recursive argument.
-}

-- | Check exact nominal endpoints and the permitted lexical scope.
verifyNatCo :: LintConfig -> [TyVar] -> Type -> Type -> Coercion -> Either String ()
verifyNatCo lint binders lhs rhs co = do
  let vars = mkVarSet binders
      Pair actualL actualR = coercionKind co
  require "invalid nominal Nat induction premise"
    (coercionRole co == Nominal && lhs `eqType` actualL && rhs `eqType` actualR
      && tyCoVarsOfCo co `subVarSet` vars
      && isEmptyBag (snd (lintCoercion_InScope lint (mkInScopeSet vars) co)))

prepareEntry :: HscEnv -> DynFlags -> Module -> NatEntry -> IO CgStgTopBinding
prepareEntry env flags modl (NatEntry entry (TransportPayload source target)) = do
  unique <- uniqFromTag StgTag
  let arg = mkLocalId (mkSystemVarName unique (fsLit "payload")) manyDataConTy source
      rhs = StgRhsClosure noExtFieldSilent dontCareCCS ReEntrant [arg] (StgApp arg []) target
  (bindings, _) <- stg2stg (hsc_logger env) [] (initStgPipelineOpts flags False) modl
    [StgTopLifted (StgNonRec entry rhs)]
  case bindings of
    [(binding@(StgTopLifted (StgNonRec b
         (StgRhsClosure free _ ReEntrant [payload] (StgApp occurrence []) result))), _)]
      | b == entry, payload == arg, occurrence == arg
      , isEmptyDVarSet free
      , idType b `eqType` idType entry, idType payload `eqType` source
      , idType occurrence `eqType` source, result `eqType` target -> pure binding
    _ -> failNat "expected one checked STG binding"
prepareEntry env flags modl (NatEntry entry (BoxedTheorem con result)) = do
  let rhs = StgRhsCon dontCareCCS con NoNumber [] [] result
  (bindings, _) <- stg2stg (hsc_logger env) [] (initStgPipelineOpts flags False) modl
    [StgTopLifted (StgNonRec entry rhs)]
  case bindings of
    [(binding@(StgTopLifted (StgNonRec b (StgRhsCon _ actual NoNumber [] [] ty))), _)]
      | b == entry, actual == con, idType b `eqType` idType entry, ty `eqType` result ->
          pure binding
    _ -> failNat "expected one checked boxed STG binding"

require :: String -> Bool -> Either String ()
require message ok = unless ok (Left message)
