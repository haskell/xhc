module NatTransportFromSource (compileDeclaration, main) where

import Control.Monad (unless)
import Control.Monad.IO.Class (liftIO)
import Data.IORef (modifyIORef', readIORef)
import Data.List (nub)
import qualified GHC
import GHC.Data.OsPath (unsafeEncodeUtf)
import GHC.Driver.Config.Diagnostic (initDiagOpts, initPrintConfig)
import GHC.Driver.Downsweep (SummariseResult(..), defaultSourceFileOptions, summariseSourceFile)
import GHC.Driver.Env (HscEnv, hscSetFlags, hsc_dflags, hsc_home_unit, hsc_logger, hsc_tmpfs)
import GHC.Driver.Errors (printOrThrowDiagnostics)
import GHC.Driver.Errors.Types (GhcMessage(GhcDriverMessage))
import GHC.Driver.Monad (reflectGhc, reifyGhc)
import GHC.Driver.NativeNatTransport
  (checkRetainedProof, hscCompileNativeNatDefinition, hscCompileNativeNatTransport)
import GHC.Driver.Plugins (hasNonHoleFitPlugins)
import GHC.Driver.Session (defaultFatalMessager, defaultFlushOut)
import GHC.Tc.Types (tcg_dependent_files, tcg_exports, tcg_rules, tcg_th_used, tcg_type_env)
import GHC.Types.Avail (availNames)
import GHC.Types.SourceError (initSourceErrorContext, throwErrors)
import GHC.Types.SourceFile (HscSource(HsBootFile, HsSrcFile))
import GHC.Types.TypeEnv (lookupTypeEnv)
import GHC.Unit.Module.ModSummary (ModSummary, ms_hs_hash, ms_hsc_src, ms_hspp_opts)
import GHC.Utils.Fingerprint (getFileHash)
import GHC.Utils.TmpFs (TempDir(TempDir), initTmpFs, withTempDirectory)
import System.Directory (makeAbsolute)
import System.Environment (getArgs)
import System.Exit (die, exitFailure)

main :: IO ()
main = GHC.defaultErrorHandler defaultFatalMessager defaultFlushOut $ do
  args <- getArgs
  case args of
    libdir : source : output : "--proof" : proof : binding : options ->
      run libdir (compileRequested (Signature (Just (proof, binding))) source output options)
    libdir : source : output : "--definition" : options ->
      run libdir (compileRequested Definition source output options)
    libdir : source : output : options -> run libdir (compileDeclaration source output options)
    _ -> die "usage: nat-transport LIBDIR SOURCE OUTPUT_DIR [--definition | --proof SOURCE BINDING] [GHC_FLAGS...]"
  where
    run libdir compile = GHC.runGhc (Just libdir) $
      GHC.handleSourceError report $ do
        (iface, object) <- compile
        liftIO (putStrLn iface >> putStrLn object)
    report err = GHC.printException err >> liftIO exitFailure

-- | Check just this signature-only file with normal package flags and publish
-- its opaque interface and native object to a fresh directory.
compileDeclaration :: FilePath -> FilePath -> [String] -> GHC.Ghc (FilePath, FilePath)
compileDeclaration = compileRequested (Signature Nothing)

data Request = Definition | Signature (Maybe (FilePath, String))

compileRequested :: Request -> FilePath -> FilePath -> [String]
                 -> GHC.Ghc (FilePath, FilePath)
compileRequested request source output options = do
  initial <- GHC.getSession
  let logger = hsc_logger initial
  (flags, extra, warnings) <- GHC.parseDynamicFlags logger (hsc_dflags initial) (map GHC.noLoc options)
  unless (null extra) $ liftIO (die ("unexpected arguments: " ++ unwords (map GHC.unLoc extra)))
  liftIO $ printOrThrowDiagnostics logger (initPrintConfig flags) (initDiagOpts flags)
    (GhcDriverMessage <$> warnings)
  GHC.setSessionDynFlags (flags { GHC.ghcMode = GHC.OneShot, GHC.ghcLink = GHC.NoLink })
  env <- GHC.getSession
  summary <- sourceSummary env source
  case request of
    Definition -> liftIO (hscCompileNativeNatDefinition env summary output)
    Signature proof_request -> compileSignature env summary output proof_request

compileSignature :: HscEnv -> ModSummary -> FilePath -> Maybe (FilePath, String)
                 -> GHC.Ghc (FilePath, FilePath)
compileSignature env summary output proof_request = do
  unless (ms_hsc_src summary == HsBootFile) $ liftIO (die "expected a signature-only .hs-boot input")
  parsed <- GHC.parseModule summary
  checked <- GHC.typecheckModule GHC.StartAndKeepRunningTcMPlugins parsed
  let (tc, _) = GHC.tm_internals_ checked
  case proof_request of
    Nothing -> pure ()
    Just (proof, binding) -> do
      unless (GHC.gopt GHC.Opt_WriteSelfRecompInfo (ms_hspp_opts summary)) $
        liftIO (die "proof mode requires -fwrite-if-self-recomp")
      decl <- case concatMap availNames (tcg_exports tc) of
        [name] | Just (GHC.AnId i) <- lookupTypeEnv (tcg_type_env tc) name -> pure i
        _ -> liftIO (die "expected exactly one exported transport declaration")
      files <- checkProof env decl proof binding
      liftIO $ modifyIORef' (tcg_dependent_files tc) (nub . (files ++))
  liftIO (hscCompileNativeNatTransport (hscSetFlags (ms_hspp_opts summary) env) summary tc output)

sourceSummary :: HscEnv -> FilePath -> GHC.Ghc ModSummary
sourceSummary env source = do
  result <- liftIO $ summariseSourceFile env (hsc_home_unit env) defaultSourceFileOptions (unsafeEncodeUtf source)
  case result of
    SummariseFound summary -> pure summary
    SummariseNotThere -> liftIO (die ("cannot find declaration: " ++ source))
    SummariseFailed errs -> liftIO $
      throwErrors (initSourceErrorContext (hsc_dflags env)) (GhcDriverMessage <$> errs)

checkProof :: HscEnv -> GHC.Id -> FilePath -> String -> GHC.Ghc [FilePath]
checkProof env decl path binding = reifyGhc $ \session ->
  -- The parser excludes files under its temporary directory from source
  -- dependencies. Limit that exclusion to this proof's generated files.
  withTempDirectory parent "ghc-proof." $ \tmp -> do
    source <- makeAbsolute path
    tmpfs <- initTmpFs
    let proof_env = (hscSetFlags (dflags { GHC.tmpDir = TempDir tmp }) env) { hsc_tmpfs = tmpfs }
    reflectGhc (check proof_env source) session
  where
    dflags = hsc_dflags env
    TempDir parent = GHC.tmpDir dflags

    check proof_env source = do
      summary <- sourceSummary proof_env source
      let flags = ms_hspp_opts summary
          deferred = any (`GHC.gopt` flags)
            [GHC.Opt_DeferTypeErrors, GHC.Opt_DeferTypedHoles, GHC.Opt_DeferOutOfScopeVariables]
      unless (ms_hsc_src summary == HsSrcFile && not deferred
              && not (hasNonHoleFitPlugins (hscSetFlags flags env))) $
        liftIO (die "the proof requires ordinary source checking")
      parsed <- GHC.parseModule summary
      checked <- GHC.typecheckModule GHC.NoTcMPlugins parsed
      let (tc, _) = GHC.tm_internals_ checked
      liftIO $ do
        used_th <- readIORef (tcg_th_used tc)
        unless (not used_th && null (tcg_rules tc)) $
          die "the proof cannot use Template Haskell or rewrite rules"
        either (die . ("invalid retained proof: " ++)) pure (checkRetainedProof decl binding tc)
        current <- getFileHash source
        unless (current == ms_hs_hash summary) (die "proof source changed during checking")
        extra <- readIORef (tcg_dependent_files tc)
        (source :) <$> traverse makeAbsolute extra
