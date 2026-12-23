module GHC.Driver.Config.Core.Lint
  ( endPass
  , endPassHscEnvIO
  , endPassHscEnvIOWithBodies
  , ensureLogicalEndPassLint
  , needsPreErasureLogicalLint
  , requiresLogicalLint
  , initEndPassConfig
  , initLintPassResultConfig
  , initLintConfig
  ) where

import GHC.Prelude

import GHC.Driver.Env
import GHC.Driver.DynFlags
import GHC.Driver.Config.Diagnostic

import GHC.Core
import GHC.Core.Dependent ( hasLogicalProgram )
import GHC.Core.Lint
import GHC.Core.Lint.Interactive
import GHC.Core.Opt.Pipeline.Types
import GHC.Core.Opt.Simplify ( SimplifyOpts(..) )
import GHC.Core.Opt.Simplify.Env ( SimplMode(..), SimplPhase(..) )
import GHC.Core.Opt.Monad
import GHC.Core.Coercion

import qualified GHC.LanguageExtensions as LangExt
import GHC.Types.InlinePragma ( CompilerPhase(..) )
import GHC.Types.TyThing ( TyThing(..) )
import GHC.Types.Var.Env ( VarEnv, emptyVarEnv, isEmptyVarEnv )

import GHC.Utils.Monad ( mapMaybeM )
import GHC.Utils.Outputable as Outputable

{-
These functions are not CoreM monad stuff, but they probably ought to
be, and it makes a convenient place for them.  They print out stuff
before and after core passes, and do Core Lint when necessary.
-}

endPass :: CoreToDo -> CoreProgram -> [CoreRule] -> CoreM ()
endPass pass binds rules
  = do { hsc_env <- getHscEnv
       ; name_ppr_ctx <- getNamePprCtx
       ; liftIO $ endPassHscEnvIO hsc_env
           name_ppr_ctx pass binds rules
       }

endPassHscEnvIO :: HscEnv -> NamePprCtx
          -> CoreToDo -> CoreProgram -> [CoreRule] -> IO ()
endPassHscEnvIO = endPassHscEnvIOWithBodies True emptyVarEnv

-- | Like 'endPassHscEnvIO', supplying published logical-result bodies and the
-- precomputed logical-construct flag to Core Lint.
-- See Note [Always-on pre-erasure logical verification].
endPassHscEnvIOWithBodies :: Bool -> VarEnv CoreExpr -> HscEnv -> NamePprCtx
                          -> CoreToDo -> CoreProgram -> [CoreRule] -> IO ()
endPassHscEnvIOWithBodies has_logical logical_bodies hsc_env name_ppr_ctx pass binds rules
  = do { let dflags = hsc_dflags hsc_env
             extra_vars = interactiveInScope $ hsc_IC hsc_env
             cfg0 = withLogicalBodies logical_bodies $
               initEndPassConfig dflags extra_vars name_ppr_ctx pass
             cfg = ensureLogicalEndPassLint dflags extra_vars has_logical logical_bodies pass binds rules cfg0
       ; imported <- if judgesEvidence pass && requiresLogicalLint dflags has_logical logical_bodies binds rules
                       then mapMaybeM with_head rules
                       else pure []
       -- See Note [Deferred scoped dictionary Lint] in GHC.Core.Lint
       ; endDetectedScopesPassIO (hsc_logger hsc_env) (with_rules imported cfg) binds rules
       }
  where
    with_rules imported cfg = cfg { ep_lintPassResult =
      fmap (\lint_cfg -> lint_cfg { lpr_importedRules = imported }) (ep_lintPassResult cfg) }

    -- The type checker has loaded the head of the rule.
    with_head rule@Rule{ ru_fn = name } = do
      thing <- lookupType hsc_env name
      pure $ case thing of
        Just (AnId fun) -> Just (fun, rule)
        _               -> Nothing
    with_head BuiltinRule{} = pure Nothing

{- Note [Always-on pre-erasure logical verification]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Logical-mode soundness depends on checking finite %L arguments, erased %L
indices, and reflectEq coercions before CoreToStg erases them. Unlike
whole-program Lint for non-logical modules (see Note [Native Core Lint is opt-in]
in GHC.Driver.Main.Passes), this pre-erasure check must run even when
-dcore-lint is off or -fno-core-lint is set.

Enable Core Lint unconditionally whenever a module enables -XLogicalTypes, carries
logical-result lint bodies, or has logical-mode Core evidence ('hasLogicalProgram'):

1. After 'CoreDesugar' ('GHC.HsToCore.deSugar'), before any other pass. This is also
   the check of a build with -fno-code. It includes the rules of the module for
   imported functions.
2. For interactive expressions ('GHC.Driver.Config.Core.Lint.Interactive').

No later check is mandatory, because a later check does not judge evidence. See
Note [Judging logical evidence one time] in GHC.Core.Lint. A Core plugin runs after
this check. GHC trusts it, as it trusts unsafeCoerce.

Checked structural induction and boxed transport entries in
'GHC.Driver.NativeNatTransport' already run unconditionally without
-dcore-lint. Non-logical modules do not enable -XLogicalTypes and contain no
logical-mode Core evidence, so they pay no Core Lint overhead.
-}

-- | Return 'True' if this module enables @-XLogicalTypes@ or its Core program
-- contains logical-mode evidence that must be verified before erasure.
-- Skip the full Core scan when @has_logical@ is 'False' (no @-XLogicalTypes@,
-- no logical imports, no logical-result bodies, and no active Core or late plugins).
-- See Note [Always-on pre-erasure logical verification].
requiresLogicalLint :: DynFlags -> Bool -> VarEnv CoreExpr -> CoreProgram -> [CoreRule] -> Bool
requiresLogicalLint dflags has_logical logical_bodies binds rules
  = xopt LangExt.LogicalTypes dflags
    || not (isEmptyVarEnv logical_bodies)
    || (has_logical && hasLogicalProgram binds rules)

-- | Return 'True' when 'pass' is a pre-erasure verification boundary and the
-- program requires unconditional logical Core Lint.
-- See Note [Always-on pre-erasure logical verification].
needsPreErasureLogicalLint :: DynFlags -> CoreToDo -> Bool -> VarEnv CoreExpr -> CoreProgram -> [CoreRule] -> Bool
needsPreErasureLogicalLint dflags pass has_logical logical_bodies binds rules
  = judgesEvidence pass && requiresLogicalLint dflags has_logical logical_bodies binds rules

-- | Does Core Lint judge the evidence of logical arguments after this pass?
-- See Note [Judging logical evidence one time] in GHC.Core.Lint.
judgesEvidence :: CoreToDo -> Bool
judgesEvidence CoreDesugar = True
judgesEvidence _           = False

-- | Enable Core Lint on an 'EndPassConfig' at pre-erasure verification
-- boundaries when the program requires logical verification.
-- See Note [Always-on pre-erasure logical verification].
ensureLogicalEndPassLint
  :: DynFlags -> [Var] -> Bool -> VarEnv CoreExpr -> CoreToDo -> CoreProgram -> [CoreRule]
  -> EndPassConfig -> EndPassConfig
ensureLogicalEndPassLint dflags extra_vars has_logical logical_bodies pass binds rules cfg
  = case ep_lintPassResult cfg of
      Just _  -> cfg
      Nothing
        | needsPreErasureLogicalLint dflags pass has_logical logical_bodies binds rules ->
            withLogicalBodies logical_bodies $
              cfg { ep_lintPassResult =
                      Just (initLintPassResultConfig (gopt_set dflags Opt_DoCoreLinting) extra_vars pass) }
        | otherwise -> cfg

initEndPassConfig :: DynFlags -> [Var] -> NamePprCtx -> CoreToDo -> EndPassConfig
initEndPassConfig dflags extra_vars name_ppr_ctx pass = EndPassConfig
  { ep_dumpCoreSizes = not (gopt Opt_SuppressCoreSizes dflags)
  , ep_lintPassResult = if gopt Opt_DoCoreLinting dflags
      then Just $ initLintPassResultConfig dflags extra_vars pass
      else Nothing
  , ep_namePprCtx = name_ppr_ctx
  , ep_dumpFlag = coreDumpFlag pass
  , ep_prettyPass = ppr pass
  , ep_passDetails = pprPassDetails pass
  }

coreDumpFlag :: CoreToDo -> Maybe DumpFlag
coreDumpFlag (CoreDoSimplify {})      = Just Opt_D_verbose_core2core
coreDumpFlag (CoreDoPluginPass {})    = Just Opt_D_verbose_core2core
coreDumpFlag CoreDoFloatInwards       = Just Opt_D_dump_float_in
coreDumpFlag (CoreDoFloatOutwards {}) = Just Opt_D_dump_float_out
coreDumpFlag CoreLiberateCase         = Just Opt_D_dump_liberate_case
coreDumpFlag CoreDoStaticArgs         = Just Opt_D_dump_static_argument_transformation
coreDumpFlag CoreDoCallArity          = Just Opt_D_dump_call_arity
coreDumpFlag CoreDoExitify            = Just Opt_D_dump_exitify
coreDumpFlag (CoreDoDemand {})        = Just Opt_D_dump_dmdanal
coreDumpFlag CoreDoCpr                = Just Opt_D_dump_cpranal
coreDumpFlag CoreDoWorkerWrapper      = Just Opt_D_dump_worker_wrapper
coreDumpFlag CoreDoSpecialising       = Just Opt_D_dump_spec
coreDumpFlag CoreDoSpecConstr         = Just Opt_D_dump_spec_constr
coreDumpFlag CoreCSE                  = Just Opt_D_dump_cse
coreDumpFlag CoreDoEraseTotalProofs   = Just Opt_D_verbose_core2core
coreDumpFlag CoreDesugar              = Just Opt_D_dump_ds_preopt
coreDumpFlag CoreDesugarOpt           = Just Opt_D_dump_ds
coreDumpFlag CoreTidy                 = Just Opt_D_dump_simpl
coreDumpFlag CorePrep                 = Just Opt_D_dump_prep

coreDumpFlag CoreAddCallerCcs         = Nothing
coreDumpFlag CoreAddLateCcs           = Nothing
coreDumpFlag CoreDoPrintCore          = Nothing
coreDumpFlag (CoreDoRuleCheck {})     = Nothing
coreDumpFlag CoreDoNothing            = Nothing
coreDumpFlag (CoreDoPasses {})        = Nothing

initLintPassResultConfig :: DynFlags -> [Var] -> CoreToDo -> LintPassResultConfig
initLintPassResultConfig dflags extra_vars pass = LintPassResultConfig
  { lpr_diagOpts      = initDiagOpts dflags
  , lpr_platform      = targetPlatform dflags
  , lpr_makeLintFlags = perPassFlags dflags pass
  , lpr_passPpr       = ppr pass
  , lpr_preSubst      = doPreSubst pass
  , lpr_localsInScope = extra_vars
  , lpr_logicalBodies = emptyVarEnv
  , lpr_importedRules = []
  }

doPreSubst :: CoreToDo -> Bool
doPreSubst CoreDesugar = True   -- Output of desugarer, /before/ running any optimisation,
                                -- not even simpleOpt. See Note Note [Substituting type-lets]
                                -- in GHC.Core.SubstTypeLets
doPreSubst _           = False

perPassFlags :: DynFlags -> CoreToDo -> LintFlags
perPassFlags dflags pass
  = (defaultLintFlags dflags)
               { lf_check_global_ids           = check_globals
               , lf_check_inline_loop_breakers = check_lbs
               , lf_check_static_ptrs          = check_static_ptrs
               , lf_check_linearity            = check_linearity
               , lf_check_rubbish_lits         = check_rubbish
               , lf_allow_beta_joins           = allow_beta_joins
               , lf_allow_weak_joins           = allow_weak_joins
               , lf_allow_dead_occs            = False
               , lf_judge_evidence             = judgesEvidence pass }
  where
    -- See Note [Checking for global Ids]
    check_globals = case pass of
                      CoreTidy -> False
                      CorePrep -> False
                      _        -> True

    -- See Note [Checking for INLINE loop breakers]
    check_lbs = case pass of
                      CoreDesugar    -> False
                      CoreDesugarOpt -> False

                      -- Disable Lint warnings on the first simplifier pass, because
                      -- there may be some INLINE knots still tied, which is tiresomely noisy
                      CoreDoSimplify cfg
                        | SimplPhase InitialPhase <- sm_phase (so_mode cfg)
                        -> False
                      _              -> True

    -- See Note [Checking StaticPtrs]
    check_static_ptrs = case pass of
                          CoreTidy -> RejectEverywhere
                          CorePrep -> RejectEverywhere
                          _        -> AllowAtTopLevel

    -- See Note [Linting linearity]
    check_linearity = gopt Opt_DoLinearCoreLinting dflags || (
                        case pass of
                          CoreDesugar -> True
                          _ -> False)

    -- See Note [Checking for rubbish literals] in GHC.Core.Lint
    check_rubbish = case pass of
                      CorePrep -> True
                      _        -> False

    -- See Note [Linting join points with casts or ticks] in GHC.Core.Lint
    allow_weak_joins = case pass of
                      CorePrep -> True
                      _        -> False

    -- See Note [Join points and beta-redexes] in GHC.Core.Lint
    allow_beta_joins = case pass of
                          CoreDoWorkerWrapper -> True
                          _                   -> False

initLintConfig :: DynFlags -> [Var] -> LintConfig
initLintConfig dflags vars =LintConfig
  { l_diagOpts = initDiagOpts dflags
  , l_platform = targetPlatform dflags
  , l_flags    = defaultLintFlags dflags
  , l_vars     = vars
  , l_logical_bodies = emptyVarEnv
  }

defaultLintFlags :: DynFlags -> LintFlags
defaultLintFlags dflags = LF { lf_check_global_ids = False
                             , lf_check_inline_loop_breakers = True
                             , lf_check_static_ptrs = AllowAtTopLevel
                             , lf_check_linearity = gopt Opt_DoLinearCoreLinting dflags
                             , lf_report_unsat_syns = True
                             , lf_check_fixed_rep = True
                             , lf_check_rubbish_lits = True
                             , lf_allow_weak_joins = False
                             , lf_allow_beta_joins = False
                             , lf_allow_dead_occs  = False
                             , lf_after_core_prep  = False
                             , lf_tc_coercion      = False
                             , lf_judge_evidence   = True
                             }
