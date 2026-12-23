{-# LANGUAGE GADTs #-}
{-# LANGUAGE TypeFamilies #-}

-- | Check a whole source binding before preparing native code.
module GHC.Driver.NativeNatTransport.Source
  ( CheckedNativeDefinition
  , checkNativeDefinition
  , checkedNativeSource
  ) where

import GHC.Prelude

import Control.Monad (filterM, forM, unless, when)
import Control.Monad.IO.Class (liftIO)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import qualified Data.List.NonEmpty as NE
import Data.Maybe (isJust, mapMaybe)
import GHC.Core.Termination (LogicalSoundnessFailure(..), checkLogicalTypePredicative)
import GHC.Core.TyCo.Rep (Type)
import GHC.Data.Bag (emptyBag)
import GHC.Driver.Config.Diagnostic (initDiagOpts, initPrintConfig)
import GHC.Driver.Env (HscEnv(hsc_logger, hsc_plugins), hscEPS, hscSetActiveUnitId, hscSetFlags)
import GHC.Driver.Errors (printOrThrowDiagnostics)
import GHC.Driver.Main.Passes (hscParse, hscTypecheckRenameWithDiagnostics)
import GHC.Driver.NativeNatTransport.Proof (CheckedBoxedProof, branchingInductionShape, checkReflectedProof,
                                           explicitBinderNames, proofApplication, splitLogicalIndices)
import GHC.Driver.Plugins (Plugin(..), PluginWithArgs(..), Plugins(..), StaticPlugin(..),
                           defaultPlugin, hasNonHoleFitPlugins)
import GHC.Driver.Session (GeneralFlag(..), gopt, gopt_set, gopt_unset, xopt)
import GHC.Hs
import qualified GHC.LanguageExtensions as LangExt
import GHC.Tc.Gen.Head (isReflectEqName)
import GHC.Tc.Gen.HsType (UserTypeCtxt(FunSigCtxt), tcHsSigType)
import GHC.Tc.Gen.Sig (isCompleteHsSig)
import GHC.Tc.Gen.Totality (checkModuleTotality)
import GHC.Tc.Types (TcGblEnv(..), TcM)
import GHC.Tc.Types.ErrCtxt (ReportRedundantConstraints(NoRRC))
import GHC.Tc.Utils.Monad (TcMPluginHandling(NoTcMPlugins), setGblEnv)
import GHC.Types.Avail (availNames)
import GHC.Types.Basic (RecFlag(NonRecursive))
import GHC.Types.Id (Id, idName, idType, mkGlobalId)
import GHC.Types.Id.Info (IdDetails(WithheldBodyId), vanillaIdInfo)
import GHC.Types.Name (Name)
import GHC.Types.Name.Env (lookupNameEnv)
import GHC.Types.Name.Reader (WithUserRdr(..))
import GHC.Types.Name.Set (elemNameSet)
import GHC.Types.SourceFile (HscSource(HsSrcFile))
import GHC.Types.SrcLoc (GenLocated(..), unLoc)
import GHC.Types.Totality (TotalityInfo(..), TotalityProvenance(..), TotalityVerdict(..))
import GHC.Types.TyThing (TyThing(AnId))
import GHC.Types.TypeEnv (extendTypeEnv)
import GHC.Types.Var (varType)
import GHC.Unit.External (eps_fam_inst_env)
import GHC.Unit.Module (moduleUnit, toUnitId)
import GHC.Unit.Module.Location (ml_hs_file)
import GHC.Unit.Module.ModSummary (ModSummary, ms_hsc_src, ms_hs_hash, ms_hspp_opts, ms_location, ms_mod)
import GHC.Utils.Fingerprint (getFileHash)
import GHC.Utils.Panic (GhcException(ProgramError), throwGhcExceptionIO)

data CheckedBinding = CheckedBinding Id Name [Name] (Maybe Name)

-- | A source module whose proof and whole transport binding were checked.
-- The optional pair identifies the opaque transport and an ordinary export.
-- The optional boxed proof supplies the resolved Refl and auxiliary motives.
data CheckedNativeDefinition = CheckedNativeDefinition ModSummary TcGblEnv (Maybe (Id, Name)) (Maybe CheckedBoxedProof)

-- | The summary and checked environment for the native producer.
checkedNativeSource :: CheckedNativeDefinition -> (ModSummary, TcGblEnv, Maybe (Id, Name), Maybe CheckedBoxedProof)
checkedNativeSource (CheckedNativeDefinition summary tc ordinary_export boxed) =
  (summary, tc, ordinary_export, boxed)

-- | Certify one ordinary source module without building a transport body in FC.
checkNativeDefinition :: HscEnv -> ModSummary -> IO CheckedNativeDefinition
checkNativeDefinition env summary = do
  let flags = ms_hspp_opts summary
      source_env = hscSetFlags flags (hscSetActiveUnitId (toUnitId (moduleUnit (ms_mod summary))) env)
      deferred = any (`gopt` flags)
        [Opt_DeferTypeErrors, Opt_DeferTypedHoles, Opt_DeferOutOfScopeVariables]
      unsupported = any (`xopt` flags)
        [LangExt.TemplateHaskell, LangExt.TemplateHaskellQuotes, LangExt.QuasiQuotes, LangExt.Strict]
  unless (xopt LangExt.LogicalTypes flags) $
    reject "reflectEq requires LogicalTypes"
  unless (ms_hsc_src summary == HsSrcFile && not deferred && not unsupported
          && not (hasNonHoleFitPlugins source_env)) $
    reject "expected ordinary source without deferred checks, plugins, TH, or Strict"
  unless (gopt Opt_WriteSelfRecompInfo flags) $
    reject "definition mode requires -fwrite-if-self-recomp"
  source <- maybe (reject "expected the original source path") pure
              (ml_hs_file (ms_location summary))
  parsed <- hscParse source_env summary
  case unLoc (hpm_module parsed) of
    HsModule _ (Just _) (Just _) _ decls
      | any isAssumedTotalDecl decls ->
          reject "checked native logical proof cannot rely on TERMINATING or TRUSTED pragmas"
      | all allowed decls -> pure ()
    _ -> reject "expected a named module with one transport and one retained proof"
  binding <- newIORef Nothing
  -- The renamer checks duplicate declarations before invoking this hook.
  -- Keep the hook local to this invocation so no ordinary entry can drop
  -- the transport body without requiring a checked native result.
  let hook = defaultPlugin { renamedResultAction = \_ -> checkBinding binding }
      plugins = hsc_plugins source_env
      registered = StaticPlugin (PluginWithArgs hook []) False
      checking_env = source_env { hsc_plugins = plugins { staticPlugins = registered : staticPlugins plugins } }
  ((tc, _), warnings) <- hscTypecheckRenameWithDiagnostics checking_env summary NoTcMPlugins parsed
  printOrThrowDiagnostics (hsc_logger source_env) (initPrintConfig flags) (initDiagOpts flags) warnings
  result <- readIORef binding
  case result of
    Just (CheckedBinding transport proof helpers boxed_result) -> do
      let exports = concatMap availNames (tcg_exports tc)
          transport_name = idName transport
          ordinary = filter (/= transport_name) exports
      unless (transport_name `elem` exports && all (`elem` (proof : helpers)) ordinary) $
        reject "export the transport and only its local proof or helper"
      when (isJust (tcg_module_trusted tc)) $
        reject "checked native logical transport cannot be declared in a TRUSTED module"
      terminating <- readIORef (tcg_terminating tc)
      trusted_ids <- readIORef (tcg_trusted tc)
      trusted_tcs <- readIORef (tcg_trusted_tcs tc)
      let checked_names =
            if isBranchingBoxed boxed_result (idType transport)
              then proof : helpers
              else [proof]
      when (any (\n -> n `elemNameSet` terminating || n `elemNameSet` trusted_ids)
                (transport_name : checked_names)) $
        reject "checked native logical proof cannot rely on TERMINATING or TRUSTED pragmas"
      eps <- hscEPS source_env
      let fam_envs = (eps_fam_inst_env eps, tcg_fam_inst_env tc)
      case checkLogicalTypePredicative fam_envs trusted_tcs (idType transport) of
        Right _ -> pure ()
        Left (LogicalNonPositiveDatatype _) ->
          reject "checked native logical transport cannot use a non-strictly-positive datatype"
        Left (LogicalCoinductiveDatatype _) ->
          reject "checked native logical transport cannot use a coinductive datatype"
        Left (LogicalTrustedDatatype _) ->
          reject "checked native logical transport cannot rely on a TRUSTED datatype"
        Left (LogicalAssumedTotalBinding _) ->
          reject "checked native logical transport cannot rely on a TERMINATING or TRUSTED binding"
        Left (LogicalUniverseViolation _) ->
          reject "checked native logical transport violates predicative universe stratification"
      boxed <- either reject pure (checkReflectedProof transport proof helpers boxed_result tc)
      -- Require strictly assumption-free unconditional built-in totality for
      -- the retained induction proof (and branching auxiliary helpers) before
      -- erasure. See Note [Logical sorts and universe stratification] in GHC.Core.Termination.
      let proof_flags = gopt_set (gopt_unset flags Opt_LogicalTotalityScope) Opt_WriteTotality
          totality_env = hscSetFlags proof_flags source_env
      (_, verdicts) <- checkModuleTotality totality_env tc Nothing
      let total n = case lookupNameEnv verdicts n of
            Just (TotalityFun (VerdictTotal CoreTotalityProv)) -> True
            _ -> False
          totality_msg
            | isBranchingBoxed boxed_result (idType transport) =
                "branching proof and its calls must pass the built-in totality check without TERMINATING or TRUSTED assumptions"
            | otherwise =
                "checked proof and its calls must pass the built-in totality check without TERMINATING or TRUSTED assumptions"
      unless (all total checked_names) $
        reject totality_msg
      current <- getFileHash source
      unless (current == ms_hs_hash summary) $ reject "source changed during checking"
      -- The checked binding captures no other top-level values. Compile
      -- the ordinary bindings when the module has an ordinary export.
      pure $ case ordinary of
        exported : _ -> CheckedNativeDefinition summary tc (Just (transport, exported)) boxed
        [] -> CheckedNativeDefinition summary (tc { tcg_binds = [], tcg_ev_binds = emptyBag }) Nothing boxed
    Nothing -> reject "expected a checked source definition"
  where
    isAssumedTotalDecl (L _ (SigD _ TerminatingSig{})) = True
    isAssumedTotalDecl (L _ (SigD _ TrustedSig{}))     = True
    isAssumedTotalDecl _                               = False

    allowed (L _ (SigD _ TypeSig{})) = True
    allowed (L _ (ValD _ FunBind{})) = True
    allowed _ = False

checkBinding :: IORef (Maybe CheckedBinding) -> TcGblEnv -> HsGroup GhcRn
             -> TcM (TcGblEnv, HsGroup GhcRn)
checkBinding slot tc group = case hs_valds group of
  XValBindsLR (HsVBG groups signatures) -> do
    let values = [ (flag, n, fvs, body)
                 | (flag, binds) <- groups
                 , L _ FunBind{fun_id = L _ n, fun_ext = fvs, fun_matches = body} <- binds ]
        candidates = [ (n, use) | (_, n, _, body) <- values, Just use <- [transportUse body] ]
    marked <- filterM (\(_, (marker, _, _, _, _, _)) -> isReflectEqName marker) candidates
    case marked of
      [(owner, (_, proofName, operand, params, result, payload))]
        | owner == proofName || not (any (\(_, n, _, _) -> n == proofName) values) ->
            liftIO (reject "expected the exact local proof binding")
        | [sig] <- signatureOf owner signatures
        , [_] <- signatureOf proofName signatures
        , Just (index : binders) <- explicitBinderNames sig -> do
          unless (index == operand) $ liftIO (reject "proof argument must name the lexical erased index")
          unless (params == take (length params) binders) $
            liftIO (reject "proof must forward the lexical erased parameters in order")
          boxed <- case payload of
            Just bound -> do
              unless (result == bound) $ liftIO (reject "reflection must return the bound payload")
              pure Nothing
            Nothing -> pure (Just result)
          ty <- setGblEnv tc (tcHsSigType (FunSigCtxt owner NoRRC) sig)
          let others = [(flag, n, fvs) | (flag, n, fvs, _) <- values, n /= owner, n /= proofName]
              independent fvs = not (owner `elemNameSet` fvs || proofName `elemNameSet` fvs)
          helpers <- if isBranchingBoxed boxed ty
            then forM others $ \(_, n, fvs) -> case signatureOf n signatures of
              [_] | independent fvs -> pure n
              _ -> liftIO (reject "expected a local auxiliary proof with a complete signature")
            else case others of
              [] -> pure []
              [(NonRecursive, n, fvs)] | independent fvs -> pure [n]
              _ -> liftIO (reject "expected at most one independent nonrecursive ordinary helper")
          case splitLogicalIndices ty of
            Just (_, logicalParams, _) | length params /= length logicalParams ->
              liftIO (reject "proof must explicitly forward every logical parameter")
            _ -> pure ()
          let transportId = mkGlobalId WithheldBodyId owner ty vanillaIdInfo
              keepOrdinary (flag, binds) = case filter (not . hasOwner owner) binds of
                [] -> Nothing
                keep -> Just (flag, keep)
              rest = filter (not . signatureNamed owner) signatures
          liftIO (writeIORef slot (Just (CheckedBinding transportId proofName helpers boxed)))
          pure (tc { tcg_type_env = extendTypeEnv (tcg_type_env tc) (AnId transportId) },
                group { hs_valds = XValBindsLR (HsVBG (mapMaybe keepOrdinary groups) rest) })
      [] | not (null candidates) -> liftIO (reject "expected the resolved base reflectEq marker")
      _ -> noBinding
  _ -> noBinding
  where
    noBinding = liftIO (reject "expected a whole reflectEq binding with a complete signature")

    hasOwner n (L _ FunBind{fun_id = L _ m}) = n == m
    hasOwner _ _ = False

    signatureNamed n (L _ (TypeSig _ [] [L _ m] _)) = n == m
    signatureNamed _ _ = False

    signatureOf n signatures =
      [ sig | L _ (TypeSig _ [] [L _ m] wc@(HsWC _ sig)) <- signatures, n == m, isCompleteHsSig wc ]

-- | Test whether the source requests boxed equality at a branching index.
isBranchingBoxed :: Maybe Name -> Type -> Bool
isBranchingBoxed boxed ty
  | isJust boxed, Just (n, [], _) <- splitLogicalIndices ty
  = isJust (branchingInductionShape (varType n))
  | otherwise = False

transportUse :: MatchGroup GhcRn (LHsExpr GhcRn) -> Maybe (Name, Name, Name, [Name], Name, Maybe Name)
transportUse (MG{mg_alts = L _ [L _ Match{m_pats = L _ pats,
                        m_grhss = GRHSs _ (L _ (GRHS _ [] body) NE.:| []) (L _ EmptyLocalBinds{})}]}) = do
  payload <- case pats of
    [L _ (VarPat _ (L _ name))] -> Just (Just name)
    [] -> Just Nothing
    _ -> Nothing
  HsApp _ application result <- pure (unLoc (stripParensLHsExpr body))
  HsApp _ reflector proof <- pure (unLoc (stripParensLHsExpr application))
  (witness, params, arg) <- proofApplication proof
  marker <- variable reflector
  operand <- case unLoc (stripParensLHsExpr arg) of
    HsEmbTy _ (HsWC _ (L _ (HsTyVar _ NotPromoted (L _ (WithUserRdr _ n))))) -> Just n
    _ -> variable arg
  actualResult <- variable result
  pure (marker, witness, operand, params, actualResult, payload)
  where
    variable expr = case unLoc (stripParensLHsExpr expr) of
      HsVar _ (L _ (WithUserRdr _ name)) -> Just name
      _ -> Nothing
transportUse _ = Nothing

reject :: String -> IO a
reject = throwGhcExceptionIO . ProgramError . ("invalid native reflection definition: " ++)
