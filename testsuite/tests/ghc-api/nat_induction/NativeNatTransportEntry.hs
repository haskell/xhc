module Main (main) where

import Control.Exception (throwIO, try)
import Control.Monad (unless)
import Control.Monad.IO.Class (liftIO)
import Data.List (isInfixOf, isPrefixOf)
import Data.IORef (newIORef, readIORef, writeIORef)
import qualified Data.Set as Set
import qualified GHC
import GHC.Driver.Backend (llvmBackend, ncgBackend)
import GHC.Driver.Env (HscEnv(hsc_logger), hscSetFlags)
import GHC.Driver.NativeNatTransport (hscGenNativeNatTransportHardCode)
import GHC.Driver.Session (DynFlags(..), updOptLevel)
import GHC.Tc.Types (TcGblEnv(tcg_type_env))
import GHC.Types.ForeignStubs (ForeignStubs(NoStubs))
import GHC.Types.HpcInfo (emptyHpcInfo)
import GHC.Types.Name (getOccString)
import GHC.Types.TypeEnv (lookupTypeEnv)
import GHC.Types.Var.Env (emptyVarEnv)
import GHC.Unit.Module.ModGuts (CgGuts(..))
import GHC.Unit.Module.ModSummary (ms_hsc_src, ms_location, ms_mod)
import GHC.Types.SourceFile (HscSource(HsBootFile))
import GHC.Utils.Panic (GhcException(ProgramError))
import GHC.Utils.Logger (LogFlags(log_default_user_context), pushLogHook)
import GHC.Utils.Outputable (showSDocOneLine)
import System.Directory (doesFileExist, listDirectory)
import System.Environment (getArgs)
import System.Exit (die)
import System.FilePath ((</>))
import System.IO (readFile')

main :: IO ()
main = getArgs >>= \args -> case args of
  [libdir] -> GHC.runGhc (Just libdir) run
  _ -> die "usage: NativeNatTransportEntry LIBDIR"

run :: GHC.Ghc ()
run = do
  initial <- GHC.getSession
  flags <- GHC.getSessionDynFlags
  (configured, extra, _) <- GHC.parseDynamicFlags (hsc_logger initial) flags
    (map GHC.noLoc ["-package-env", "-", "-no-user-package-db", "-fno-code"])
  unless (null extra) $ liftIO (die "unexpected driver flags")
  GHC.setSessionDynFlags configured
  seed <- GHC.guessTarget "NativeNatSchema.hs" Nothing Nothing
  GHC.setTargets [seed]
  loaded <- GHC.load GHC.LoadAllTargets
  case loaded of
    GHC.Succeeded -> pure ()
    GHC.Failed -> liftIO (die "schema module did not load")
  root <- GHC.guessTarget "NativeNatTransportGraph.hs" Nothing Nothing
  GHC.setTargets [seed, root]
  summaries <- GHC.mgModSummaries <$> GHC.depanal [] True
  summary <- case [ms | ms <- summaries, ms_hsc_src ms == HsBootFile] of
    [ms] -> pure ms
    _ -> liftIO (die "did not find exactly one signature-only module")
  parsed <- GHC.parseModule summary
  checked <- GHC.typecheckModule GHC.StartAndKeepRunningTcMPlugins parsed
  env <- GHC.getSession
  effective <- GHC.getSessionDynFlags
  let modl = ms_mod summary
      lookupDecl label = do
        let actual = [n | n <- GHC.modInfoExports (GHC.moduleInfo checked), getOccString n == label]
            types = tcg_type_env (fst (GHC.tm_internals_ checked))
        case [i | n <- actual, Just (GHC.AnId i) <- [lookupTypeEnv types n]] of
          [i] -> pure i
          _ -> die ("missing public Id for " ++ label)
      guts = CgGuts
        { cg_module = modl, cg_tycons = [], cg_binds = [], cg_ccs = []
        , cg_foreign = NoStubs, cg_foreign_files = [], cg_dep_pkgs = Set.empty
        , cg_modBreaks = Nothing, cg_spt_entries = [], cg_hpc_info = emptyHpcInfo
        , cg_has_dep_constructs = False, cg_has_logical_constructs = False
        , cg_logical_bodies = emptyVarEnv }
      ncg = hscSetFlags (effective { backend = ncgBackend }) env
      generate with = hscGenNativeNatTransportHardCode with guts (ms_location summary)
  liftIO $ do
    transport <- lookupDecl "transport"
    copy <- lookupDecl "transportCopy"
    elements <- lookupDecl "transportElements"
    numeral <- lookupDecl "transportNumeral"
    successor <- lookupDecl "transportSuccessor"
    nested <- lookupDecl "transportNested"
    positive (generate ncg "transport.s" transport) "transport.s" "transport_info"
    positive (generate ncg "copy.s" copy) "copy.s" "transportCopy_info"
    positive (generate ncg "elements.s" elements) "elements.s" "transportElements_info"
    positive (generate ncg "numeral.s" numeral) "numeral.s" "transportNumeral_info"
    positive (generate ncg "successor.s" successor) "successor.s" "transportSuccessor_info"
    positive (generate ncg "nested.s" nested) "nested.s" "transportNested_info"
    fiber <- lookupDecl "transportFiber"
    positive (generate ncg "fiber.s" fiber) "fiber.s" "transportFiber_info"
    double <- lookupDecl "transportDouble"
    positive (generate ncg "double.s" double) "double.s" "transportDouble_info"
    reset <- lookupDecl "transportReset"
    positive (generate ncg "reset.s" reset) "reset.s" "transportReset_info"
    unmatchable <- lookupDecl "transportUnmatchable"
    positive (generate ncg "unmatchable.s" unmatchable) "unmatchable.s" "transportUnmatchable_info"
    list <- lookupDecl "transportList"
    positive (generate ncg "list.s" list) "list.s" "transportList_info"
    assoc <- lookupDecl "transportAssoc"
    positive (generate ncg "assoc.s" assoc) "assoc.s" "transportAssoc_info"
    let badFamily = "parameterized Nat induction requires one binary closed family with two equations"
    rejectDecl lookupDecl (generate ncg) "wrongParameterBase" "expected a common finite base over the rigid parameters"
    rejectDecl lookupDecl (generate ncg) "blockedAssoc" badFamily
    rejectDecl lookupDecl (generate ncg) "refinedAssoc"
      "binary Nat family does not reduce at a constructor with a rigid parameter"
    rejectDecl lookupDecl (generate ncg) "partialAssoc" badFamily
    rejectDecl lookupDecl (generate ncg) "otherFiber" "expected both payloads to use the same indexed type constructor"
    rejectDecl lookupDecl (generate ncg) "tooLargeNumeral" "fixed Nat numeral exceeds the native literal bound"
    rejectDecl lookupDecl (generate ncg) "alienZero" "expected a fixed finite Nat argument or a unique owned FromNatural equation"
    rejectDecl lookupDecl (generate ncg) "overlappingZero" "expected a fixed finite Nat argument or a unique owned FromNatural equation"
    rejectDecl lookupDecl (generate ncg) "programmatic" "expected a specified logical Nat binder and a specified programmatic binder"
    rejectDecl lookupDecl (generate ncg) "wrongStep" "invalid nominal Nat induction premise: steps use different successor contexts"
    rejectDecl lookupDecl (generate ncg) "wrongPredecessor" "invalid nominal Nat induction premise"
    rejectDecl lookupDecl (generate ncg) "hiddenStep" "invalid nominal Nat induction premise"
    rejectDecl lookupDecl (generate ncg) "differentBase" "expected a common finite base reduct"
    let badListStep = "list induction step must preserve the data fields and recurse on the tail"
    rejectDecl lookupDecl (generate ncg) "discardedHead" badListStep
    rejectDecl lookupDecl (generate ncg) "wrongListTail" badListStep
    rejectDecl lookupDecl (generate ncg) "swappedFields" badListStep
    rejectDecl lookupDecl (generate ncg) "nonfinite" "expected a common finite base reduct"
    reject (generate env "no-code.s" transport) "no-code.s" "unsupported producer mode"
    let llvm = hscSetFlags (effective { backend = llvmBackend }) env
    reject (generate llvm "llvm.s" transport) "llvm.s" "unsupported producer mode"
    let optimized n = hscSetFlags (updOptLevel n (effective { backend = ncgBackend })) env
    positive (generate (optimized 1) "transport-o1.s" transport) "transport-o1.s" "transport_info"
    positive (generate (optimized 2) "transport-o2.s" transport) "transport-o2.s" "transport_info"
    let verbose = hscSetFlags (effective { backend = ncgBackend, verbosity = 2 }) env
    writeFile "existing.s" "existing destination\n"
    rejectLate (\with path -> generate with path transport) verbose "existing.s" True
    rejectLate (\with path -> generate with path transport) verbose "absent.s" False

positive :: IO FilePath -> FilePath -> String -> IO ()
positive compile path symbol = do
  output <- compile
  asm <- readFile path
  unless (output == path && symbol `isInfixOf` asm && not ("error_closure" `isInfixOf` asm)) $
    die "missing the body-free native entry"
  putStrLn ("PASS native entry " ++ path ++ " | " ++ symbol)

rejectLate :: (HscEnv -> FilePath -> IO FilePath) -> HscEnv -> FilePath -> Bool -> IO ()
rejectLate emit env output existing = do
  reached <- newIORef False
  let tempOutputs = filter (".ghc-nat-transport." `isPrefixOf`) <$> listDirectory "."
      inject _ flags _ _ doc
        | "!!! CodeGen" `isPrefixOf` showSDocOneLine (log_default_user_context flags) doc = do
            dirs <- tempOutputs
            case dirs of
              [dir] -> do
                assembly <- readFile' (dir </> output)
                unless ("transport_info" `isInfixOf` assembly) $
                  die "post-emission failure hook did not find the native entry"
              _ -> die "expected one staged native output directory"
            writeIORef reached True
            throwIO (userError "injected after native emission")
        | otherwise = pure ()
      injected = env { hsc_logger = pushLogHook inject (hsc_logger env) }
  result <- try (emit injected output)
  ran <- readIORef reached
  leftover <- tempOutputs
  intact <- if existing then (== "existing destination\n") <$> readFile output
                        else not <$> doesFileExist output
  case result of
    Left err | err == userError "injected after native emission"
             , ran && intact && null leftover -> putStrLn ("REJECT after native emission | " ++ output)
    _ -> die ("post-emission failure changed the destination or left temporary files for " ++ output)

rejectDecl :: (String -> IO a) -> (FilePath -> a -> IO b) -> String -> String -> IO ()
rejectDecl lookupDecl emit label message = do
  decl <- lookupDecl label
  let output = label ++ ".s"
  reject (emit output decl) output message

reject :: IO a -> FilePath -> String -> IO ()
reject action output message = do
  result <- try (action >> pure ())
  leftover <- doesFileExist output
  case result of
    Left (ProgramError actual) | message `isInfixOf` actual && not leftover ->
      putStrLn ("REJECT " ++ output ++ " | " ++ message)
    _ -> die ("expected a checked refusal without assembly for " ++ output)
