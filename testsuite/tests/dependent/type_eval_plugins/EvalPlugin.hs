module EvalPlugin (plugin) where

import Control.Concurrent.MVar (readMVar)
import Control.Monad (when)
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import GHC.Core.Coercion.Axiom
  (CoAxiomRule(BranchedAxiom), coAxiomSingleBranch_maybe, coAxBranchTyVars)
import GHC.Core.TyCo.Compare (eqType)
import GHC.Core.TyCo.Rep (UnivCoProvenance(PluginProv, ZappedProv))
import GHC.Plugins
import GHC.Types.Name.Cache (NameCache(nsNames), lookupOrigNameCache)
import GHC.Types.TyThing (TyThing(ATyCon))

-- The fixture's external identity rule covers the two Bool constructors.
-- No additional rule applies to unknown operands or other type families.
plugin :: Plugin
plugin = defaultPlugin
  { typeEvalPlugin = hook
  , pluginRecompile = purePlugin
  }
  where
    -- If a module supplies its own option, it comes after the command line.
    hook options = case reverse options of
      [] -> Nothing
      "empty" : _ -> Nothing
      mode : _ -> Just TypeEvalPlugin
        { typeEvalPluginInit = \_ -> newIORef 0 <* lifecycle mode "start"
        , typeEvalPluginStep = step mode
        , typeEvalPluginStop = \_ -> lifecycle mode "stop"
        }

lifecycle :: CommandLineOption -> String -> IO ()
lifecycle mode event = when (mode `elem` ["identity", "decline", "ordinary"]) $
  appendFile ("lifecycle-" ++ mode ++ ".log") (event ++ "\n")

step :: CommandLineOption -> IORef Int -> TypeEvalCtx -> Type -> IO TypeEvalResult
step "ordinary" _ _ _ = TypeEvalNoRewrite <$ lifecycle "ordinary" "step"
step mode used ctx lhs
  | Just (family, args) <- splitTyConApp_maybe lhs
  , Just origin <- nameModule_maybe (tyConName family)
  , moduleUnit origin == homeUnitAsUnit (hsc_home_unit (tec_hsc_env ctx))
  , moduleNameString (moduleName origin) == "EvalPluginFamilies"
  = case (occNameString (nameOccName (tyConName family)), args) of
      ("NativeIdentity", [_]) -> fail "The built-in family reduced only after plugin dispatch"
      ("ExternalIdentity", [arg]) -> identityStep origin arg
      ("DependentIdentity", [_, arg]) | mode == "dependent-identity" ->
        pure $ TypeEvalRewriteTo
          (mkUnivCo (PluginProv "EvalPluginFamilies.DependentIdentity") [] Nominal lhs arg) arg
      _ -> pure TypeEvalNoRewrite
  | otherwise = pure TypeEvalNoRewrite
  where
    identityStep origin arg = case mode of
      "identity"
        | any (eqType arg) [mkPromotedDataConApp trueDataCon [], mkPromotedDataConApp falseDataCon []] ->
          pure $ TypeEvalRewriteTo
            (mkUnivCo (PluginProv "EvalPluginFamilies.ExternalIdentity") [] Nominal lhs arg) arg
      "same" -> limited 1 $ pure $ TypeEvalRewriteTo (mkNomReflCo lhs) lhs
      "kind" -> pure $ TypeEvalRewriteTo (mkNomReflCo lhs) boolTy
      "zapped" -> pure $ TypeEvalRewriteTo (mkUnivCo ZappedProv [] Nominal lhs arg) arg
      _ | mode `elem` ["axiom", "cycle", "ordinary-depth-disabled", "role", "endpoint", "scope"] ->
        limited axiomLimit $ do
          -- A variable quantified by the equation is local to that equation.
          let argument = if mode == "scope" then Nothing else Just arg
          (co, rhs) <- reverseAlias ctx origin argument
          pure $ case mode of
            "role" -> TypeEvalRewriteTo (mkSubCo co) rhs
            "endpoint" -> TypeEvalRewriteTo co arg
            _ -> TypeEvalRewriteTo co rhs
      _ -> pure TypeEvalNoRewrite

    -- Bound the test's work independently of the compiler's fuel.
    axiomLimit = case mode of
      "cycle" -> 8
      "ordinary-depth-disabled" -> 512
      _ -> 1

    limited limit run = do
      previous <- atomicModifyIORef' used (\n -> (n + 1, n))
      if previous < limit then run else pure TypeEvalNoRewrite

-- Use the declared nominal equation Alias (Just b) ~ ExternalIdentity b in the
-- opposite direction. Native reduction of Alias then restores the redex.
reverseAlias :: TypeEvalCtx -> Module -> Maybe Type -> IO (Coercion, Type)
reverseAlias ctx origin argument = do
  let env = tec_hsc_env ctx
  names <- readMVar (nsNames (hsc_NC env))
  case lookupOrigNameCache names origin (mkTcOcc "Alias") of
    Nothing -> fail "The Alias family name is missing"
    Just name -> do
      thing <- lookupType env name
      case thing of
        Just (ATyCon alias)
          | Just axiom <- closedFamilyTyConCoAxiom_maybe alias
          , Just branch <- coAxiomSingleBranch_maybe axiom
          , [binder] <- coAxBranchTyVars branch ->
            let arg = maybe (mkTyVarTy binder) id argument
                co = mkSymCo (mkAxInstCo Nominal (BranchedAxiom axiom 0) [arg] [])
            in pure (co, coercionRKind co)
        _ -> fail "The Alias family axiom is missing"
