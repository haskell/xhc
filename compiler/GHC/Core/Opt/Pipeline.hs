{-
(c) The GRASP/AQUA Project, Glasgow University, 1992-1998

\section[SimplCore]{Driver for simplifying @Core@ programs}
-}

{-# LANGUAGE CPP #-}

module GHC.Core.Opt.Pipeline
  ( core2core
  , core2coreWithPluginMutations
  , core2coreRetained
  , core2coreRetainedWithPluginMutations
  , runRetainedCorePluginPasses
  , runRetainedCorePluginPassesWithPluginMutations
  , simplifyExpr
  , pairObservationOcc
  , pairObservationType
  , scalarRecipeTableOcc
  ) where

import GHC.Prelude

import GHC.Driver.DynFlags
import GHC.Driver.Plugins ( withPlugins, installCoreToDos )
import GHC.Driver.Env
import GHC.Driver.Config (initSimpleOpts)
import GHC.Driver.Config.Core.Lint ( initEndPassConfig, requiresLogicalLint )
import GHC.Driver.Config.Core.Opt.LiberateCase ( initLiberateCaseOpts )
import GHC.Driver.Config.Core.Opt.Simplify ( initSimplifyOpts, initSimplMode, initGentleSimplMode )
import GHC.Driver.Config.Core.Opt.WorkWrap ( initWorkWrapOpts )
import GHC.Driver.Config.Core.Rules ( initRuleOpts )
import GHC.Platform.Ways  ( hasWay, Way(WayProf) )

import GHC.Builtin.WiredIn.Types
  (boolTy, charTy, naturalTy, pairTyCon)
import GHC.Core
import GHC.Core.Coercion (mkCoVarCo, mkUnivCo)
import GHC.Core.DataCon
  (DataCon, dataConExTyCoVars, dataConInstArgTys_maybe, dataConRepArgBinders, dataConTyCon, dataConUnivTyVars)
import GHC.Core.FVs (exprFreeVars, exprsFreeVarsDSet)
import GHC.Core.Predicate (getEqPredTys_maybe)
import GHC.Core.Subst (Subst, extendCvSubst, mkEmptySubst, substExpr, substTy)
import GHC.Core.TyCo.FVs (tyCoVarsOfCos, tyCoVarsOfTypes)
import GHC.Core.TyCo.Rep (Coercion, UnivCoProvenance (PluginProv), scaledThing)
import GHC.Core.TyCo.Compare (eqType)
import GHC.Core.Type
  (Type, coreFullView, isTYPEorCONSTRAINT, mkVisFunTyManyU, splitFunTys, splitTyConApp_maybe, typeHasFixedRuntimeRep, typeKind)
import GHC.CoreToStg (erasedTotalProofCon_maybe, isSaturatedZeroPayloadProofExpr)
import GHC.Types.Basic (LeftOrRight(..))
import GHC.Types.Name.Occurrence (OccName, mkVarOcc, occNameString)
import GHC.Types.RepType (typePrimRep_maybe)
import GHC.Types.Var (CoVar, Var, isCoVar, varType)
import GHC.Core.Dependent
import GHC.Core.Lint ( EndPassConfig(..), endDetectedScopesPassIO, endPassDumpFlag, withLintLogicalBodies, withLogicalBodies )
import GHC.Core.Map.Expr ( eqCoreExpr )
import GHC.Core.SimpleOpt (simpleOptNativeProgram, simpleOptPgm)
import GHC.Core.Opt.CSE  ( cseProgramWithMode, cseLogicalProgramWithMode )
import GHC.Core.Rules   ( RuleBase, ruleCheckProgram, getRules )
import GHC.Core.Ppr     ( pprCoreBindings, pprRules )
import GHC.Core.Utils   ( dumpIdInfoOfProgram, diffBinds, exprType, stripTicksE )
import GHC.Core.Lint.Interactive ( interactiveInScope )
import GHC.Core.Opt.Simplify ( SimplifyExprOpts, SimplifyOpts(..), simplifyPgm )
import GHC.Core.Opt.Simplify.Env (SimplMode(..))
import qualified GHC.Core.Opt.Simplify as Simplify
import GHC.Core.Opt.Simplify.Monad
import GHC.Core.Opt.Monad
import GHC.Core.Opt.OccurAnal (SimplCoreMode(..))
import GHC.Core.Opt.Pipeline.Types
import GHC.Core.Opt.FloatIn      ( floatInwards )
import GHC.Core.Opt.FloatOut     ( floatOutwards )
import GHC.Core.Opt.LiberateCase ( liberateCase )
import GHC.Core.Opt.StaticArgs   ( doStaticArgs )
import GHC.Core.Opt.Specialise   ( specProgram)
import GHC.Core.Opt.SpecConstr   ( specConstrProgram)
import GHC.Core.Opt.DmdAnal
import GHC.Core.Opt.CprAnal      ( cprAnalProgram )
import GHC.Core.Opt.CallArity    ( callArityAnalProgram )
import GHC.Core.Opt.Exitify      ( exitifyProgram )
import GHC.Core.Opt.WorkWrap     ( wwTopBinds )
import GHC.Core.Opt.CallerCC     ( addCallerCostCentres )
import GHC.Core.LateCC.TopLevelBinds (topLevelBindsCCMG)
import GHC.Core.Seq (seqBinds)
import GHC.Core.FamInstEnv

import GHC.Utils.Error  ( withTiming, showPass )
import GHC.Utils.Logger as Logger
import GHC.Utils.Misc   ( equalLength )
import GHC.Utils.Outputable
import GHC.Utils.Panic

import GHC.Unit.Module.ModGuts
import GHC.Unit.External ( ExternalUnitCache )

import GHC.Types.Id (Id, idDetails, idInfo, idName, idType, isDeadBinder)
import GHC.Types.Id.Info
import GHC.Types.Tickish ( CoreTickish, tickishIsCode )
import GHC.Types.Totality ( TotalityInfo (..), TotalityVerdict (..) )
import GHC.Types.Var.Env ( VarEnv, delVarEnv, delVarEnvList, elemVarEnv, emptyInScopeSet, emptyVarEnv, extendVarEnv
                         , lookupVarEnv, mkInScopeSet, mkRnEnv2, mkVarEnv )
import GHC.Types.Var.Set
  ( dVarSetElems, VarSet, delVarSet, delVarSetList, elemVarSet, emptyVarSet, extendVarSetList, mkVarSet, unionVarSet )
import GHC.Types.InlinePragma ( CompilerPhase(..) )
import GHC.Types.Demand ( zapDmdEnvSig )
import GHC.Types.Name.Env ( mkNameEnv, lookupNameEnv )
import GHC.Types.Name.Ppr
import GHC.Types.Name.Set ( NameSet, elemNameSet, mkNameSet, unionNameSet )
import GHC.Types.Unique.Supply ( UniqueTag(..) )

import Control.Monad
import Data.IORef ( IORef, modifyIORef' )
import Data.Maybe ( fromMaybe, isNothing )
import GHC.Unit.Module

{-
************************************************************************
*                                                                      *
\subsection{The driver for the simplifier}
*                                                                      *
************************************************************************
-}

-- | Reject native dependent Core before simplifying a standalone expression.
simplifyExpr :: Logger -> ExternalUnitCache -> SimplifyExprOpts -> CoreExpr -> IO CoreExpr
simplifyExpr logger euc opts expr = do
  rejectNativeDependentExpr "expression simplification" expr
  Simplify.simplifyExpr logger euc opts expr

core2core :: HscEnv -> ModGuts -> IO ModGuts
core2core = core2coreWithPluginMutations Nothing

-- | Run the standard Core optimizer while recording top-level bindings mutated by 'CoreDoPluginPass'.
core2coreWithPluginMutations :: Maybe (IORef NameSet) -> HscEnv -> ModGuts -> IO ModGuts
core2coreWithPluginMutations mb_mut_ref = core2coreFor mb_mut_ref OrdinaryCore

-- | Run the standard optimizer for a module that passed the retained gate.
core2coreRetained :: HscEnv -> ModGuts -> IO ModGuts
core2coreRetained = core2coreRetainedWithPluginMutations Nothing

-- | Run the retained Core optimizer while recording top-level bindings mutated by 'CoreDoPluginPass'.
core2coreRetainedWithPluginMutations :: Maybe (IORef NameSet) -> HscEnv -> ModGuts -> IO ModGuts
core2coreRetainedWithPluginMutations mb_mut_ref = core2coreFor mb_mut_ref RetainedCore

-- | Run Core-to-Core plugin passes installed on an @-O0@ retained module.
-- See Note [Plugin hooks and Dependent Haskell pipelines] in GHC.Driver.Plugins.
runRetainedCorePluginPasses :: HscEnv -> ModGuts -> IO ModGuts
runRetainedCorePluginPasses = runRetainedCorePluginPassesWithPluginMutations Nothing

-- | Run @-O0@ retained Core plugin passes while recording mutated top-level bindings.
runRetainedCorePluginPassesWithPluginMutations :: Maybe (IORef NameSet) -> HscEnv -> ModGuts -> IO ModGuts
runRetainedCorePluginPassesWithPluginMutations mb_mut_ref hsc_env guts@(ModGuts { mg_module  = mod
                                                                                , mg_loc     = loc
                                                                                , mg_rdr_env = rdr_env })
  = do { hpt_rule_base <- hugRulesBelow hsc_env (moduleUnitId mod)
                            (GWIB { gwib_mod = moduleName mod, gwib_isBoot = NotBoot })
       ; (guts2, _) <- runCoreM hsc_env hpt_rule_base SimplTag mod name_ppr_ctx loc $
                         do { hsc_env' <- getHscEnv
                            ; raw_passes <- withPlugins (hsc_plugins hsc_env') installCoreToDos []
                            ; let passes = foldr adaptRetainedPass [] raw_passes
                            ; optimized <- runCorePasses mb_mut_ref RetainedCore passes guts
                            ; pure (optimized { mg_binds = simpleOptNativeProgram (mg_binds optimized) }) }
       ; return guts2 }
  where
    dflags       = hsc_dflags hsc_env
    unit_env     = hsc_unit_env hsc_env
    ptc          = initPromotionTickContext dflags
    name_ppr_ctx = mkNamePprCtx ptc unit_env rdr_env

-- | Adapt a 'CoreToDo' pass to 'RetainedCore' mode.
adaptRetainedPass :: CoreToDo -> [CoreToDo] -> [CoreToDo]
adaptRetainedPass CoreDesugarOpt rest = rest
adaptRetainedPass (CoreDoFloatOutwards opts) rest =
  CoreDoFloatOutwards (opts { floatCoreMode = RetainedCore }) : rest
adaptRetainedPass (CoreDoSimplify opts) rest =
  CoreDoSimplify (opts { so_mode = (so_mode opts) { sm_core_mode = RetainedCore } }) : rest
adaptRetainedPass (CoreDoPasses ps) rest =
  CoreDoPasses (foldr adaptRetainedPass [] ps) : rest
adaptRetainedPass pass rest = pass : rest

core2coreFor :: Maybe (IORef NameSet) -> SimplCoreMode -> HscEnv -> ModGuts -> IO ModGuts
core2coreFor mb_mut_ref mode hsc_env guts@(ModGuts { mg_module  = mod
                                , mg_loc     = loc
                                , mg_rdr_env = rdr_env })
  = do { hpt_rule_base <- home_pkg_rules
       ; let planned = getCoreToDo dflags hpt_rule_base extra_vars
             uniq_tag = SimplTag

       ; (guts2, stats) <- runCoreM hsc_env hpt_rule_base uniq_tag mod
                                    name_ppr_ctx loc $
                           do { hsc_env' <- getHscEnv
                              ; raw_passes <- withPlugins (hsc_plugins hsc_env')
                                                installCoreToDos planned
                              ; let all_passes = case mode of
                                      OrdinaryCore -> raw_passes
                                      RetainedCore -> foldr adaptRetainedPass [] raw_passes
                              ; optimized <- runCorePasses mb_mut_ref mode all_passes guts
                              ; let final
                                      | RetainedCore <- mode
                                      = optimized { mg_binds = simpleOptNativeProgram (mg_binds optimized) }
                                      | otherwise = optimized
                              ; pure final }

       ; Logger.putDumpFileMaybe logger Opt_D_dump_simpl_stats
             "Grand total simplifier statistics"
             FormatText
             (pprSimplCount stats)

       ; return guts2 }
  where
    dflags         = hsc_dflags hsc_env
    logger         = hsc_logger hsc_env
    unit_env       = hsc_unit_env hsc_env
    extra_vars | RetainedCore <- mode = []
               | otherwise = interactiveInScope (hsc_IC hsc_env)
    home_pkg_rules = hugRulesBelow hsc_env (moduleUnitId mod)
                      (GWIB { gwib_mod = moduleName mod, gwib_isBoot = NotBoot })
    name_ppr_ctx   = mkNamePprCtx ptc unit_env rdr_env
    ptc            = initPromotionTickContext dflags
    -- mod: get the module out of the current HscEnv so we can retrieve it from the monad.
    -- This is very convienent for the users of the monad (e.g. plugins do not have to
    -- consume the ModGuts to find the module) but somewhat ugly because mg_module may
    -- _theoretically_ be changed during the Core pipeline (it's part of ModGuts), which
    -- would mean our cached value would go out of date.

{- Note [Executable pair field observations]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Choose the ABI from the exported ordinary signature. A replacement body
must supply the same symbol even when its proof becomes false. The
pair ABI covers unrestricted arrows from a scalar codec to a pair of
scalar codecs. Relay entries support unrestricted arrows between the
same codecs. In the library error module, entries are also available
for functions with a universally quantified result. Their value arity
comes from their checked type. These restrictions bound code growth.

Read final Core after the user's RULES and plugins. Use the exact raise#
primitive as a proof of nonreturn. Serialize an imported call's exact
owner and value arity as a recipe. An older object can lack its hidden
entry without losing an ordinary symbol. The type checker resolves
the recipe in the interpreter, where each link is optional. The object
never refers to an imported proof closure from native code.

The first-field observer keeps its original name. The second-field
observer has a distinct name. A first-field-only object can still
supply the first observer after recompilation of its interface.

Publish one String table when the module can emit a scalar recipe.
An empty table keeps the same entry after an object-only replacement.
Only the interpreter looks up the table. Older objects can still provide
per-owner scalar entries.
-}

-- | Hidden executable entry with the ordinary owner's stable ABI arity.
pairObservationOcc :: Maybe LeftOrRight -> Int -> OccName -> OccName
pairObservationOcc side arity owner =
    mkVarOcc ("$readback2:" ++ side_tag ++ show arity ++ ":" ++ occNameString owner)
  where
    side_tag = case side of
      Just CRight -> "right:"
      _ -> ""

-- | Stable module entry for the scalar recipes. An empty table keeps the
-- publication marker across a later object-only replacement.
scalarRecipeTableOcc :: OccName
scalarRecipeTableOcc = mkVarOcc "$readback2:scalar-table"

-- | Recognize an ordinary producer supported by the first observation ABI.
pairObservationType :: Type -> Maybe (Type, Type)
pairObservationType ty = do
    (input, result) <- observationArrow ty
    (constructor, [left, right]) <- splitTyConApp_maybe result
    guard (constructor == pairTyCon && scalarCodec left && scalarCodec right)
    pure (input, result)

-- | One unrestricted argument with an existing scalar readback codec.
observationArrow :: Type -> Maybe (Type, Type)
observationArrow ty = do
    let (_, args, result) = splitFunTys ty
    [arg] <- pure args
    let input = scaledThing arg
    guard (scalarCodec input && ty `eqType` mkVisFunTyManyU input result)
    pure (input, result)

-- | Scalar codecs for the bounded native ABI.
scalarCodec :: Type -> Bool
scalarCodec ty = any (eqType ty) [boolTy, charTy, naturalTy]

{-
************************************************************************
*                                                                      *
           Generating the main optimisation pipeline
*                                                                      *
************************************************************************
-}

getCoreToDo :: DynFlags -> RuleBase -> [Var] -> [CoreToDo]
-- This function builds the pipeline of optimisations
getCoreToDo dflags hpt_rule_base extra_vars
  = flatten_todos core_todo
  where
    phases        = simplPhases        dflags
    max_iter      = maxSimplIterations dflags
    rule_check    = ruleCheck          dflags
    const_fold    = gopt Opt_CoreConstantFolding          dflags
    call_arity    = gopt Opt_CallArity                    dflags
    exitification = gopt Opt_Exitification                dflags
    opt_str       = gopt Opt_Strictness                   dflags
    opt_cpr       = gopt Opt_CprAnal                      dflags
    full_laziness = gopt Opt_FullLaziness                 dflags
    do_specialise = gopt Opt_Specialise                   dflags
    do_float_in   = gopt Opt_FloatIn                      dflags
    cse           = gopt Opt_CSE                          dflags
    spec_constr   = gopt Opt_SpecConstr                   dflags
    liberate_case = gopt Opt_LiberateCase                 dflags
    late_dmd_anal = gopt Opt_LateDmdAnal                  dflags
    late_specialise = gopt Opt_LateSpecialise             dflags
    static_args   = gopt Opt_StaticArgumentTransformation dflags
    rules_on      = gopt Opt_EnableRewriteRules           dflags
    opt_ww        = gopt Opt_WorkerWrapper                dflags
    erase_proofs  = gopt Opt_EraseTotalProofs             dflags
    profiling     = ways dflags `hasWay` WayProf

    do_presimplify = do_specialise -- TODO: any other optimizations benefit from pre-simplification?
    do_simpl3      = const_fold || rules_on -- TODO: any other optimizations benefit from three-phase simplification?

    maybe_rule_check phase = runMaybe rule_check (CoreDoRuleCheck phase)

    maybe_strictness_before (Phase phase)
      | phase `elem` strictnessBefore dflags = CoreDoDemand False
    maybe_strictness_before _
      = CoreDoNothing

    simpl_phase phase name iter
      = CoreDoPasses
      $   [ maybe_strictness_before phase
          , CoreDoSimplify $ initSimplifyOpts dflags extra_vars iter
                             (initSimplMode dflags phase name) hpt_rule_base
          , maybe_rule_check phase ]

    -- Run GHC's internal simplification phase, after all rules have run.
    -- See Note [Compiler phases] in GHC.Types.Basic
    simplify name = simpl_phase FinalPhase name max_iter

    -- initial simplify: mk specialiser happy: minimum effort please
    -- See Note [Inline in InitialPhase]
    -- See Note [RULEs enabled in InitialPhase]
    simpl_gently = CoreDoSimplify $ initSimplifyOpts dflags extra_vars max_iter
                                    (initGentleSimplMode dflags) hpt_rule_base

    -- dmd_cpr_ww: see Note [Demand and CPR analysis]
    dmd_cpr_ww simpl_name
      = CoreDoPasses
          [ runWhen do_dmd   (CoreDoDemand opt_ww)
          , runWhen do_cpr   CoreDoCpr
          , runWhen do_ww    CoreDoWorkerWrapper
          , runWhen do_simpl (simplify simpl_name) ]
      where
        do_dmd   = opt_str
        do_cpr   = opt_ww && opt_str && opt_cpr
        do_ww    = opt_ww && opt_str
        do_simpl = opt_str  -- No point if no strictness,
                            -- and hence no CPR nor worker/wrapper

    add_caller_ccs =
        runWhen (profiling && not (null $ callerCcFilters dflags)) CoreAddCallerCcs

    add_late_ccs =
        runWhen (profiling && gopt Opt_ProfLateInlineCcs dflags) $ CoreAddLateCcs

    core_todo =
     [
        -- We always perform a run of the simple optimizer after desugaring to
        -- remove really bad code
        CoreDesugarOpt,

        -- Erase proven-total zero-payload proof calls before the first
        -- simplifier run so gentle simplification, Specialise, FloatOut, and
        -- Simplifier phases 2, 1, 0 do not process dead proofs or dead index
        -- arithmetic. See Note [Erasing proven-total zero-payload proofs] in
        -- GHC.CoreToStg.
        runWhen erase_proofs CoreDoEraseTotalProofs,

        -- We want to do the static argument transform before full laziness as it
        -- may expose extra opportunities to float things outwards. However, to fix
        -- up the output of the transformation we need at do at least one simplify
        -- after this before anything else
        runWhen static_args (CoreDoPasses [ simpl_gently, CoreDoStaticArgs ]),

        -- initial simplify: mk specialiser happy: minimum effort please
        runWhen do_presimplify simpl_gently,

        -- Specialisation is best done before full laziness
        -- so that overloaded functions have all their dictionary lambdas manifest
        runWhen do_specialise CoreDoSpecialising,

        runWhen full_laziness
           (CoreDoFloatOutwards $ FloatOutSwitches
                { floatCoreMode       = OrdinaryCore
                , floatOutLambdas     = Just 0
                , floatOutConstants   = True
                , floatOutOverSatApps = False
                , floatToTopLevelOnly = False
                , floatJoinsToTop     = False  -- Initially, don't float join points at all
                }),
                -- I have no idea why, but not floating constants to
                -- top level is very bad in some cases.
                --
                -- Notably: p_ident in spectral/rewrite
                --          Changing from "gentle" to "constantsOnly"
                --          improved rewrite's allocation by 19%, and
                --          made 0.0% difference to any other nofib
                --          benchmark
                --
                -- Not doing floatOutOverSatApps yet, we'll do
                -- that later on when we've had a chance to get more
                -- accurate arity information.  In fact it makes no
                -- difference at all to performance if we do it here,
                -- but maybe we save some unnecessary to-and-fro in
                -- the simplifier.

        -- Run the simplifier phases 2,1,0 to allow rewrite rules to fire
        runWhen do_simpl3
            (CoreDoPasses $ [ simpl_phase (Phase phase) "main" max_iter
                            | phase <- [phases, phases-1 .. 1] ] ++
                            [ simpl_phase (Phase 0) "main" (max max_iter 3) ]),
                -- Phase 0: allow all Ids to be inlined now
                -- This gets foldr inlined before strictness analysis

                -- At least 3 iterations because otherwise we land up with
                -- huge dead expressions because of an infelicity in the
                -- simplifier.
                --      let k = BIG in foldr k z xs
                -- ==>  let k = BIG in letrec go = \xs -> ...(k x).... in go xs
                -- ==>  let k = BIG in letrec go = \xs -> ...(BIG x).... in go xs
                -- Don't stop now!

        runWhen do_float_in CoreDoFloatInwards,
            -- Run float-inwards immediately before the strictness analyser
            -- Doing so pushes bindings nearer their use site and hence makes
            -- them more likely to be strict. These bindings might only show
            -- up after the inlining from simplification.  Example in fulsom,
            -- Csg.calc, where an arg of timesDouble thereby becomes strict.

        runWhen call_arity $ CoreDoPasses
            [ CoreDoCallArity
            , simplify "post-call-arity"
            ],

        -- Re-run proof erasure after inlining and specialisation so Demand
        -- Analysis and Worker/Wrapper see dead proof-only index arguments.
        runWhen (erase_proofs && (opt_str || late_dmd_anal)) CoreDoEraseTotalProofs,

        -- Strictness analysis
        dmd_cpr_ww "post-worker-wrapper",

        runWhen exitification CoreDoExitify,
            -- See Note [Placement of the exitification pass]

        -- nofib/spectral/hartel/wang doubles in speed if you
        -- do full laziness late in the day.  It only happens
        -- after fusion and other stuff, so the early pass doesn't
        -- catch it.  For the record, the redex is
        --        f_el22 (f_el21 r_midblock)
        runWhen full_laziness $ CoreDoFloatOutwards $ FloatOutSwitches
               { floatCoreMode       = OrdinaryCore
               , floatOutLambdas     = floatLamArgs dflags
               , floatOutConstants   = True
               , floatOutOverSatApps = True
               , floatToTopLevelOnly = False
               , floatJoinsToTop     = True },
                -- floatJoinsToTop: floating joins to the top makes a huge difference to
                -- spectral/minimax; see XXX


        runWhen cse CoreCSE,
                -- We want CSE to follow the final full-laziness pass, because it may
                -- succeed in commoning up things floated out by full laziness.
                -- CSE used to rely on the no-shadowing invariant, but it doesn't any more

        runWhen do_float_in CoreDoFloatInwards,

        simplify "final",  -- Final tidy-up

        maybe_rule_check FinalPhase,

        --------  After this we have -O2 passes -----------------
        -- None of them run with -O

                -- Case-liberation for -O2.  This should be after
                -- strictness analysis and the simplification which follows it.
        runWhen liberate_case $ CoreDoPasses
           [ CoreLiberateCase, simplify "post-liberate-case" ],
           -- Run the simplifier after LiberateCase to vastly
           -- reduce the possibility of shadowing
           -- Reason: see Note [Shadowing in SpecConstr] in GHC.Core.Opt.SpecConstr

        runWhen spec_constr $ CoreDoPasses
           [ CoreDoSpecConstr, simplify "post-spec-constr"],
           -- See Note [Simplify after SpecConstr]

        maybe_rule_check FinalPhase,

        runWhen late_specialise $ CoreDoPasses
           [ CoreDoSpecialising, simplify "post-late-spec"],

        -- LiberateCase can yield new CSE opportunities because it peels
        -- off one layer of a recursive function (concretely, I saw this
        -- in wheel-sieve1), and I'm guessing that SpecConstr can too
        -- And CSE is a very cheap pass. So it seems worth doing here.
        runWhen ((liberate_case || spec_constr) && cse) $ CoreDoPasses
           [ CoreCSE, simplify "post-final-cse" ],

        ---------  End of -O2 passes --------------

        runWhen late_dmd_anal $ dmd_cpr_ww "post-late-ww",

        -- Final run of the demand_analyser, ensures that one-shot thunks are
        -- really really one-shot thunks. Only needed if the demand analyser
        -- has run at all. See Note [Final Demand Analyser run] in GHC.Core.Opt.DmdAnal
        -- It is EXTREMELY IMPORTANT to run this pass, otherwise execution
        -- can become /exponentially/ more expensive. See #11731, #12996.
        runWhen opt_str (CoreDoDemand False),

        maybe_rule_check FinalPhase,

        add_caller_ccs,
        add_late_ccs
     ]

    -- Remove 'CoreDoNothing' and flatten 'CoreDoPasses' for clarity.
    flatten_todos [] = []
    flatten_todos (CoreDoNothing : rest) = flatten_todos rest
    flatten_todos (CoreDoPasses passes : rest) =
      flatten_todos passes ++ flatten_todos rest
    flatten_todos (todo : rest) = todo : flatten_todos rest

-- The core-to-core pass ordering is derived from the DynFlags:
runWhen :: Bool -> CoreToDo -> CoreToDo
runWhen True  do_this = do_this
runWhen False _       = CoreDoNothing

runMaybe :: Maybe a -> (a -> CoreToDo) -> CoreToDo
runMaybe (Just x) f = f x
runMaybe Nothing  _ = CoreDoNothing

{- Note [The InitialPhase of the Simplifier]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The first run of the simplifier, historically called "gentle" simplification,
has phase=InitialPhase, which does a number of things:

* Usually sm_case_case is switched off in this phase; see
  Note [Case-of-case and full laziness] and `initGentleSimplMode`

* Inlining, however, is not switched off in InitialPhase.
  See Note [Inline in InitialPhase]

* Rules can run in InitialPhase
  Note [RULEs enabled in InitialPhase]

* Lint is a little aggressive about loop-breaker warnings in InitialPhase.
  See `check_lbs` in `GHC.Core.Lint.perPassFlags`.

Note [Inline in InitialPhase]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
In GHC 8 and earlier we did not inline anything in the InitialPhase. But that is
confusing for users because when they say INLINE they expect the function to inline
right away.

So now we do inlining immediately, even in the InitialPhase, assuming that the
Id's Activation allows it.

This is a surprisingly big deal. Compiler performance improved a lot
when I made this change:

   perf/compiler/T5837.run            T5837 [stat too good] (normal)
   perf/compiler/parsing001.run       parsing001 [stat too good] (normal)
   perf/compiler/T12234.run           T12234 [stat too good] (optasm)
   perf/compiler/T9020.run            T9020 [stat too good] (optasm)
   perf/compiler/T3064.run            T3064 [stat too good] (normal)
   perf/compiler/T9961.run            T9961 [stat too good] (normal)
   perf/compiler/T13056.run           T13056 [stat too good] (optasm)
   perf/compiler/T9872d.run           T9872d [stat too good] (normal)
   perf/compiler/T783.run             T783 [stat too good] (normal)
   perf/compiler/T12227.run           T12227 [stat too good] (normal)
   perf/should_run/lazy-bs-alloc.run  lazy-bs-alloc [stat too good] (normal)
   perf/compiler/T1969.run            T1969 [stat too good] (normal)
   perf/compiler/T9872a.run           T9872a [stat too good] (normal)
   perf/compiler/T9872c.run           T9872c [stat too good] (normal)
   perf/compiler/T9872b.run           T9872b [stat too good] (normal)
   perf/compiler/T9872d.run           T9872d [stat too good] (normal)

Note [RULEs enabled in InitialPhase]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
RULES are enabled when doing "gentle" simplification in InitialPhase,
or with -O0.  Two reasons:

  * We really want the class-op cancellation to happen:
        op (df d1 d2) --> $cop3 d1 d2
    because this breaks the mutual recursion between 'op' and 'df'

  * I wanted the RULE
        lift String ===> ...
    to work in Template Haskell when simplifying
    splices, so we get simpler code for literal strings

But watch out: list fusion can prevent floating.  So use phase control
to switch off those rules until after floating.

Note [Demand and CPR analysis]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
We run demand analysis, CPR analysis, worker/wrapper, and a simplifier run to clean
up, as a block; see `dmd_cpr_ww`. Each is controlled by its own flag, but they do
interact, as follows:

  * Demand analysis runs if `-fstrictness` is on.
    It does boxity analysis only if worker/wrapper follows, hence (CoreDoDemand opt_ww);
    see Note [Don't change boxity without worker/wrapper] in GHC.Core.Opt.DmdAnal

  * CPR analysis runs if `-fcpr-anal` is on, AND

      (a) Demand analysis is also on.  Legacy reasons: it no one has asked for CPR
          for CPR without strictness; and it'd require some code refactoring to
          support it.

      (b) Worker/wrapper follows. Reason: do not mislead callers.
          See Note [Don't change boxity without worker/wrapper] in GHC.Core.Opt.DmdAnal

  * Worker/wrapper runs if `-fworker-wrapper` is on, and at least one of the analyses
    has run.

  * The simplifier runs if at least one of the analyses has run, regardless of
    worker/wrapper.  (Maybe it'd be enough to run the simplifier only if
    worker/wrapper has run, but that for another day.)

Note [Simplify after SpecConstr]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
We want to run the simplifier after SpecConstr, and before late-Specialise,
for two reasons, both shown up in test perf/compiler/T16473,
with -O2 -flate-specialise

1.  I found that running late-Specialise after SpecConstr, with no
    simplification in between meant that the carefully constructed
    SpecConstr rule never got to fire.  (It was something like
          lvl = f a   -- Arity 1
          ....g lvl....
    SpecConstr specialised g for argument lvl; but Specialise then
    specialised lvl = f a to lvl = $sf, and inlined. Or something like
    that.)

2.  Specialise relies on unfoldings being available for top-level dictionary
    bindings; but SpecConstr kills them all!  The Simplifer restores them.

This extra run of the simplifier has a cost, but this is only with -O2.


************************************************************************
*                                                                      *
                  The CoreToDo interpreter
*                                                                      *
************************************************************************
-}

-- | Collect top-level binder names mutated or given new user rules by a 'CoreDoPluginPass'.
pluginMutatedBinders :: ModGuts -> ModGuts -> NameSet
pluginMutatedBinders before_guts after_guts =
  let strip_non_code = stripTicksE (not . tickishIsCode)
      before_flat = flattenBinds (mg_binds before_guts)
      after_map   = mkNameEnv [ (idName b, (b, rhs)) | (b, rhs) <- flattenBinds (mg_binds after_guts) ]
      unchanged (b_old, rhs_old)
        | Just (b_new, rhs_new) <- lookupNameEnv after_map (idName b_old)
        = idType b_old `eqType` idType b_new &&
          eqCoreExpr (strip_non_code rhs_old) (strip_non_code rhs_new)
        | otherwise = False
      mutated_binds = [ idName b_old | pair@(b_old, _) <- before_flat, not (unchanged pair) ]
      before_rule_cnt = length (mg_rules before_guts)
      added_rule_heads =
        [ fn
        | length (mg_rules after_guts) /= before_rule_cnt
        , Rule { ru_auto = False, ru_fn = fn } <- mg_rules after_guts ]
  in mkNameSet (mutated_binds ++ added_rule_heads)

runCorePasses :: Maybe (IORef NameSet) -> SimplCoreMode -> [CoreToDo] -> ModGuts -> CoreM ModGuts
runCorePasses mb_mut_ref mode passes guts
  = do { when (mode == OrdinaryCore && mg_has_dep_constructs guts) $ liftIO $
           rejectNativeDependentProgram "the Core optimization pipeline" (mg_binds guts) (mg_rules guts)
       ; foldM do_pass guts passes }
  where
    do_pass guts CoreDoNothing = return guts
    do_pass guts (CoreDoPasses ps) = foldM do_pass guts ps
    do_pass guts CoreDoEraseTotalProofs = do
      dflags <- getDynFlags
      if gopt Opt_DoAnnotationLinting dflags
        then do_normal_pass guts CoreDoEraseTotalProofs
        else case eraseTotalProofsProgram (mg_binds guts) of
          Nothing -> return guts
          Just binds' -> do
            logger <- getLogger
            withTiming logger (ppr CoreDoEraseTotalProofs <+> brackets (ppr mod))
                         (const ()) $ do
              let guts' = guts { mg_binds = binds' }
              hsc_env <- getHscEnv
              name_ppr_ctx <- getNamePprCtx
              let cfg = withLogicalBodies (mg_logical_bodies guts') $
                        initEndPassConfig (hsc_dflags hsc_env) (interactiveInScope (hsc_IC hsc_env))
                                          name_ppr_ctx CoreDoEraseTotalProofs
                  cfg' | mode == RetainedCore
                       , Just _ <- endPassDumpFlag logger cfg
                       , hasScopedDictionaryProgram binds'
                       = cfg { ep_namePprCtx = alwaysQualify }
                       | otherwise = cfg
              liftIO $ endDetectedScopesPassIO logger cfg' binds' (mg_rules guts')
              return guts'
    do_pass guts pass = do_normal_pass guts pass

    do_normal_pass guts pass = do
      logger <- getLogger
      withTiming logger (ppr pass <+> brackets (ppr mod))
                   (const ()) $ do
            guts' <- lintAnnots (ppr pass) (doCorePassFor mb_mut_ref mode pass) guts
            case pass of
              CoreDoPluginPass{} -> liftIO $ do
                when (mode == OrdinaryCore) $
                  rejectNativeDependentProgram "the output of a Core plugin" (mg_binds guts') (mg_rules guts')
                case mb_mut_ref of
                  Just mut_ref -> modifyIORef' mut_ref (`unionNameSet` pluginMutatedBinders guts guts')
                  Nothing      -> pure ()
              _ -> pure ()
            -- Always lint the output of a Core plugin on retained or logical Core.
            -- See Note [Native Core Lint is opt-in] in GHC.Driver.Main.Passes and
            -- Note [Always-on pre-erasure logical verification] in GHC.Driver.Config.Core.Lint.
            hsc_env <- getHscEnv
            let plugin_logical
                  | CoreDoPluginPass{} <- pass
                  = requiresLogicalLint (hsc_dflags hsc_env) True (mg_logical_bodies guts') (mg_binds guts') (mg_rules guts')
                  | otherwise = False
                guts'' | plugin_logical = guts' { mg_has_logical_constructs = True }
                       | otherwise      = guts'
                lint_env
                  | CoreDoPluginPass{} <- pass
                  , mode == RetainedCore || plugin_logical
                  = hscUpdateFlags (`gopt_set` Opt_DoCoreLinting) hsc_env
                  | otherwise = hsc_env
            -- Lint selects the scoped dictionary mode itself. Only a dump of a
            -- private dictionary program on retained Core needs the scan here.
            -- See Note [Deferred scoped dictionary Lint] in GHC.Core.Lint.
            name_ppr_ctx <- getNamePprCtx
            let cfg = withLogicalBodies (mg_logical_bodies guts'') $
                      initEndPassConfig (hsc_dflags lint_env) (interactiveInScope (hsc_IC hsc_env))
                                        name_ppr_ctx pass
                cfg' | mode == RetainedCore
                     , Just _ <- endPassDumpFlag logger cfg
                     , hasScopedDictionaryProgram (mg_binds guts'')
                     = cfg { ep_namePprCtx = alwaysQualify }
                     | otherwise = cfg
            liftIO $ endDetectedScopesPassIO logger cfg' (mg_binds guts'') (mg_rules guts'')
            return guts''

    mod = mg_module guts

doCorePassFor :: Maybe (IORef NameSet) -> SimplCoreMode -> CoreToDo -> ModGuts -> CoreM ModGuts
doCorePassFor mb_mut_ref core_mode pass guts = do
  logger    <- getLogger
  hsc_env   <- getHscEnv
  dflags    <- getDynFlags
  us        <- getUniqueSupplyM
  p_fam_env <- getPackageFamInstEnv
  let platform = targetPlatform dflags
  let fam_envs = (p_fam_env, mg_fam_inst_env guts)
  let updateBinds  f = return $ guts { mg_binds = f (mg_binds guts) }
  let updateBindsM f = f (mg_binds guts) >>= \b' -> return $ guts { mg_binds = b' }
  let updateBindsAndRulesM f = f (mg_binds guts) (mg_rules guts) >>= \(b',r') -> return $ guts { mg_binds = b', mg_rules = r' }
  -- Important to force this now as name_ppr_ctx lives through an entire phase in
  -- the optimiser and if it's not forced then the entire previous `ModGuts` will
  -- be retained until the end of the phase. (See #24328 for more analysis)
  let !rdr_env = mg_rdr_env guts
  let name_ppr_ctx =
        mkNamePprCtx
          (initPromotionTickContext dflags)
          (hsc_unit_env hsc_env)
          rdr_env


  case pass of
    CoreDesugarOpt            -> {-# SCC "DesugarOpt" #-}
                                 updateBindsAndRulesM (desugarOpt dflags logger (mg_module guts) (mg_has_dep_constructs guts))

    CoreDoSimplify opts       -> {-# SCC "Simplify" #-}
                                 let opts' = opts
                                       { so_mode = (so_mode opts)
                                           { sm_preserve_logical_results =
                                               sm_preserve_logical_results (so_mode opts)
                                               || mg_has_logical_constructs guts }
                                       , so_pass_result_cfg =
                                           fmap (withLintLogicalBodies (mg_logical_bodies guts))
                                                (so_pass_result_cfg opts) }
                                 in liftIOWithCount $ simplifyPgm logger (hsc_unit_env hsc_env) name_ppr_ctx opts' guts

    CoreCSE                   -> {-# SCC "CommonSubExpr" #-}
                                 updateBinds $
                                   if mg_has_logical_constructs guts
                                   then cseLogicalProgramWithMode core_mode
                                   else cseProgramWithMode core_mode

    CoreDoEraseTotalProofs    -> {-# SCC "EraseTotalProofs" #-}
                                 updateBinds (\bs -> fromMaybe bs (eraseTotalProofsProgram bs))

    CoreLiberateCase          -> {-# SCC "LiberateCase" #-}
                                 updateBinds (liberateCase (initLiberateCaseOpts dflags))

    CoreDoFloatInwards        -> {-# SCC "FloatInwards" #-}
                                 updateBinds (floatInwards platform)

    CoreDoFloatOutwards f     -> {-# SCC "FloatOutwards" #-}
                                 updateBindsM (liftIO . floatOutwards logger f us)

    CoreDoStaticArgs          -> {-# SCC "StaticArgs" #-}
                                 updateBinds (doStaticArgs us)

    CoreDoCallArity           -> {-# SCC "CallArity" #-}
                                 updateBinds callArityAnalProgram

    CoreDoExitify             -> {-# SCC "Exitify" #-}
                                 updateBinds exitifyProgram

    CoreDoDemand before_ww    -> {-# SCC "DmdAnal" #-}
                                 updateBindsM (liftIO . dmdAnal logger before_ww dflags fam_envs (mg_rules guts))

    CoreDoCpr                 -> {-# SCC "CprAnal" #-}
                                 updateBindsM (liftIO . cprAnalProgram logger fam_envs)

    CoreDoWorkerWrapper       -> {-# SCC "WorkWrap" #-}
                                 updateBinds (wwTopBinds core_mode
                                               (initWorkWrapOpts (mg_module guts) dflags fam_envs)
                                               us)

    CoreDoSpecialising        -> {-# SCC "Specialise" #-}
                                 specProgram core_mode guts

    CoreDoSpecConstr          -> {-# SCC "SpecConstr" #-}
                                 specConstrProgram guts

    CoreAddCallerCcs          -> {-# SCC "AddCallerCcs" #-}
                                 addCallerCostCentres guts

    CoreAddLateCcs            -> {-# SCC "AddLateCcs" #-}
                                 topLevelBindsCCMG guts

    CoreDoPrintCore           -> {-# SCC "PrintCore" #-}
                                 liftIO $ printCore logger (mg_binds guts) >> return guts

    CoreDoRuleCheck phase pat -> {-# SCC "RuleCheck" #-}
                                 ruleCheckPass phase pat guts
    CoreDoNothing             -> return guts
    CoreDoPasses passes       -> runCorePasses mb_mut_ref core_mode passes guts

    CoreDoPluginPass _ p      -> {-# SCC "Plugin" #-} p guts

    CoreDesugar               -> pprPanic "doCorePass" (ppr pass)
    CoreTidy                  -> pprPanic "doCorePass" (ppr pass)
    CorePrep                  -> pprPanic "doCorePass" (ppr pass)

{-
************************************************************************
*                                                                      *
\subsection{Core pass combinators}
*                                                                      *
************************************************************************
-}

printCore :: Logger -> CoreProgram -> IO ()
printCore logger binds
    = Logger.logDumpMsg logger "Print Core" (pprCoreBindings binds)

ruleCheckPass :: CompilerPhase -> String -> ModGuts -> CoreM ModGuts
ruleCheckPass current_phase pat guts = do
    dflags <- getDynFlags
    logger <- getLogger
    withTiming logger (text "RuleCheck"<+>brackets (ppr $ mg_module guts))
                (const ()) $ do
        rule_env <- initRuleEnv guts
        let rule_fn fn = getRules rule_env fn
            ropts = initRuleOpts dflags
        liftIO $ logDumpMsg logger "Rule check"
                     (ruleCheckProgram ropts current_phase pat
                        rule_fn (mg_binds guts))
        return guts

dmdAnal :: Logger -> Bool -> DynFlags -> FamInstEnvs -> [CoreRule] -> CoreProgram -> IO CoreProgram
dmdAnal logger before_ww dflags fam_envs rules binds = do
  let !opts = DmdAnalOpts
               { dmd_strict_dicts    = gopt Opt_DictsStrict dflags
               , dmd_do_boxity       = before_ww -- only run Boxity Analysis immediately preceding WW
               , dmd_unbox_width     = dmdUnboxWidth dflags
               , dmd_max_worker_args = maxWorkerArgs dflags
               }
      binds_plus_dmds = dmdAnalProgram opts fam_envs rules binds
  Logger.putDumpFileMaybe logger Opt_D_dump_dmd_signatures "Demand signatures" FormatText $
    dumpIdInfoOfProgram (hasPprDebug dflags) (ppr . zapDmdEnvSig . dmdSigInfo) binds_plus_dmds
  -- See Note [Stamp out space leaks in demand analysis] in GHC.Core.Opt.DmdAnal
  seqBinds binds_plus_dmds `seq` return binds_plus_dmds


-- | Simple optimization after desugaring.
--
-- This performs some quick basic optimizations even with -O0.
-- See Note [The simple optimiser] for details.
--
-- We could call it directly in the desugarer but we implement it as the first
-- Core-to-Core pass to accomodate Core plugins that want to see Core even
-- before the first (simple) optimization took place. See #23337
desugarOpt :: DynFlags -> Logger -> Module -> Bool -> CoreProgram -> [CoreRule] -> CoreM (CoreProgram,[CoreRule])
desugarOpt dflags logger mod has_dep binds rules = liftIO $ do
  when has_dep $
    rejectNativeDependentProgram "simpleOptPgm" binds rules
  let simpl_opts = initSimpleOpts dflags
  let !(ds_binds, ds_rules_for_imps, occ_anald_binds) = simpleOptPgm simpl_opts mod binds rules

  putDumpFileMaybe logger Opt_D_dump_occur_anal "Occurrence analysis"
    FormatCore (pprCoreBindings occ_anald_binds $$ pprRules ds_rules_for_imps )

  pure (ds_binds, ds_rules_for_imps)

{-
************************************************************************
*                                                                      *
\subsection{Annotation Linting}
*                                                                      *
************************************************************************
-}

-- | This checks whether a pass correctly looks through debug
-- annotations (@SourceNote@). This works a bit different from other
-- consistency checks: We check this by running the given task twice,
-- noting all differences between the results.
lintAnnots :: SDoc -> (ModGuts -> CoreM ModGuts) -> ModGuts -> CoreM ModGuts
lintAnnots pname pass guts = {-# SCC "lintAnnots" #-} do
  -- Run the pass as we normally would
  dflags <- getDynFlags
  logger <- getLogger
  when (gopt Opt_DoAnnotationLinting dflags) $
    liftIO $ showPass logger "Annotation linting - first run"
  -- If appropriate re-run it without debug annotations to make sure
  -- that they made no difference.
  if gopt Opt_DoAnnotationLinting dflags
    then do
      nguts <- pass guts
      liftIO $ showPass logger "Annotation linting - second run"
      nguts' <- withoutAnnots pass guts
      -- Finally compare the resulting bindings
      liftIO $ showPass logger "Annotation linting - comparison"
      let binds = flattenBinds $ mg_binds nguts
          binds' = flattenBinds $ mg_binds nguts'
          (diffs,_) = diffBinds True (mkRnEnv2 emptyInScopeSet) binds binds'
      when (not (null diffs)) $ putMsg $ vcat
        [ text "*** Annotation linting: the result of" <+> pname
            <+> text "depends on debug annotations ***"
        , text "Core changes with annotations:"
        , withPprStyle defaultDumpStyle $ nest 2 $ vcat diffs
        ]
      return nguts
    else
      pass guts

-- | Run the given pass without annotations. This means that we both
-- set the debugLevel setting to 0 in the environment as well as all
-- annotations from incoming modules.
withoutAnnots :: (ModGuts -> CoreM ModGuts) -> ModGuts -> CoreM ModGuts
withoutAnnots pass guts = do
  -- Remove debug flag from environment.
  -- TODO: supply tag here as well ?
  let withoutFlag = mapDynFlagsCoreM $ \(!dflags) -> dflags { debugLevel = 0 }
  -- Nuke existing ticks in module.
  -- TODO: Ticks in unfoldings. Maybe change unfolding so it removes
  -- them in absence of debugLevel > 0.
  let nukeTicks = stripTicksE (not . tickishIsCode)
      nukeAnnotsBind :: CoreBind -> CoreBind
      nukeAnnotsBind bind = case bind of
        Rec bs     -> Rec $ map (\(b,e) -> (b, nukeTicks e)) bs
        NonRec b e -> NonRec b $ nukeTicks e
      nukeAnnotsMod mg@ModGuts{mg_binds=binds}
        = mg{mg_binds = map nukeAnnotsBind binds}
  -- Perform pass with all changes applied. Drop the simple count so it doesn't
  -- effect the total also
  dropSimplCount $ withoutFlag $ pass (nukeAnnotsMod guts)

{-
************************************************************************
*                                                                      *
\subsection{Early Core erasure of proven-total zero-payload proofs}
*                                                                      *
************************************************************************
-}

{- Note [Conditions of an erased proof]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
This pass replaces a call of a total proof function by its result, with a UnivCo in the place of
each equality. The call can use an equality that holds only behind a match:

  turn :: a :~: b -> b :~: a                                      -- TOTAL
  f q i arr = case q of Refl (co :: b ~# True) ->
                case turn (Refl |> ..co..) of Refl (co' :: True ~# b) -> ..co'..

The equality co' is true only because co is. So the UnivCo for co' has co in its uco_deps. See
Note [The importance of tracking UnivCo dependencies] in GHC.Core.TyCo.Rep. Without it, GHC could
move a use of co' in front of the match on q, also a use in requires#. See Note [requires# magic]
in GHC.Builtin.WiredIn.Ids.

The conditions of a call are the coercion variables in its arguments. An argument can be a local
name for a proof, as in let p = Refl |> ..co.. in turn p. Then the conditions of p count too.

A call without conditions gives a UnivCo without dependencies. Nothing holds back its uses.

GHC has judged the evidence of each logical argument before this pass, see Note [Judging logical
evidence one time] in GHC.Core.Lint. So this pass erases proofs that are logical evidence as well.
-}

-- | Erase non-self calls to proven-total zero-payload proof functions in Core.
-- Returns 'Nothing' when no expression changes, avoiding extra AST allocation
-- and no-op pass dumps or lint passes on ordinary modules.
-- See Note [Erasing proven-total zero-payload proofs] in GHC.CoreToStg and
-- Note [Conditions of an erased proof].
eraseTotalProofsProgram :: CoreProgram -> Maybe CoreProgram
eraseTotalProofsProgram binds = mapMaybeList eraseTopBind binds
  where
    -- Map local top-level proven-total binders to their latest IdInfo so call
    -- sites see verdicts attached during Desugar before the first Simplifier
    -- pass refreshes Var occurrences.
    total_top_env :: VarEnv Id
    total_top_env = mkVarEnv
      [ (b, b)
      | b <- bindersOfBinds binds
      , hasTotalVerdict b
      ]

    -- Leave source-table owner bindings and their checked closure helpers
    -- untouched so compile-time source-table validation observes original Core.
    source_table_helpers :: NameSet
    source_table_helpers = mkNameSet
      [ h
      | b <- bindersOfBinds binds
      , CheckedClosureSourceTableId _ _ hs <- [idDetails b]
      , h <- hs
      ]

    isProtectedTopBinder :: Id -> Bool
    isProtectedTopBinder b = case idDetails b of
      SourceTableId {}               -> True
      CheckedClosureSourceTableId {} -> True
      _                              -> idName b `elemNameSet` source_table_helpers

    -- See Note [Erasing calls of logical declarations] in GHC.CoreToStg.
    hasTotalVerdict :: Id -> Bool
    hasTotalVerdict f = hasDeclaredLogicalResult (idInfo f) || case totalityInfo (idInfo f) of
      TotalityFun (VerdictTotal _) -> True
      _                            -> False

    resolveCallee :: Id -> Id
    resolveCallee f = fromMaybe f (lookupVarEnv total_top_env f)

    mapMaybeList :: (a -> Maybe a) -> [a] -> Maybe [a]
    mapMaybeList _ [] = Nothing
    mapMaybeList f (x:xs) = case f x of
      Nothing -> (x :) <$> mapMaybeList f xs
      Just x' -> Just (x' : map (\y -> fromMaybe y (f y)) xs)

    eraseTopBind :: CoreBind -> Maybe CoreBind
    eraseTopBind (NonRec b rhs)
      | isProtectedTopBinder b = Nothing
      | otherwise              = NonRec b <$> eraseExpr emptyVarSet emptyVarEnv rhs
    eraseTopBind (Rec prs) =
      let rec_bndrs = mkVarSet (map fst prs)
          erasePair (b, rhs)
            | isProtectedTopBinder b = Nothing
            | otherwise              = (b,) <$> eraseExpr rec_bndrs emptyVarEnv rhs
      in Rec <$> mapMaybeList erasePair prs

    eraseExpr :: VarSet -> VarEnv [CoVar] -> CoreExpr -> Maybe CoreExpr
    eraseExpr skip known_proofs expr = case expr of
      Var f -> tryEraseApp skip known_proofs [] f []
      Lit {} -> Nothing
      Type {} -> Nothing
      Coercion {} -> Nothing
      App {} ->
        let (fun, args) = collectArgs expr
            mb_args' = mapMaybeList (eraseExpr skip known_proofs) args
            args'    = fromMaybe args mb_args'
        in case peelNonCodeTicks fun of
             Just (ticks, Var f) ->
               case tryEraseApp skip known_proofs ticks f args' of
                 Just erased -> Just erased
                 Nothing     -> mkApps fun <$> mb_args'
             _ -> case (eraseExpr skip known_proofs fun, mb_args') of
                    (Nothing, Nothing) -> Nothing
                    (mfun,    _)       -> Just (mkApps (fromMaybe fun mfun) args')
      Lam b body ->
        Lam b <$> eraseExpr (delVarSet skip b) (delVarEnv known_proofs b) body
      Let (NonRec b rhs) body ->
        let mb_rhs' = eraseExpr skip known_proofs rhs
            rhs'    = fromMaybe rhs mb_rhs'
            skip'   = delVarSet skip b
            known_proofs'
              | isSaturatedZeroPayloadProofExpr rhs' = extendVarEnv known_proofs b (conditions known_proofs [rhs'])
              | otherwise                            = delVarEnv known_proofs b
            mb_body' = eraseExpr skip' known_proofs' body
        in case (mb_rhs', mb_body') of
             (Nothing, Nothing) -> Nothing
             _                  -> Just (Let (NonRec b rhs') (fromMaybe body mb_body'))
      Let (Rec prs) body ->
        let bndrs     = map fst prs
            skip_rhs  = extendVarSetList skip bndrs
            known_rhs = delVarEnvList known_proofs bndrs
            mb_prs'   = mapMaybeList (\(b, rhs) -> (b,) <$> eraseExpr skip_rhs known_rhs rhs) prs
            mb_body'  = eraseExpr (delVarSetList skip bndrs) known_rhs body
        in case (mb_prs', mb_body') of
             (Nothing, Nothing) -> Nothing
             _                  -> Just (Let (Rec (fromMaybe prs mb_prs')) (fromMaybe body mb_body'))
      Case scrut b ty alts ->
        let skip_alts  = delVarSet skip b
            known_alts = delVarEnv known_proofs b
            mb_alts'   = mapMaybeList (eraseAlt skip_alts known_alts) alts
            alts'      = fromMaybe alts mb_alts'
        in case tryEraseCase skip known_proofs scrut b alts' of
             Just erased -> Just erased
             Nothing -> case (eraseExpr skip known_proofs scrut, mb_alts') of
               (Nothing, Nothing) -> Nothing
               (mscrut,  _)       -> Just (Case (fromMaybe scrut mscrut) b ty alts')
      Cast e co -> (`Cast` co) <$> eraseExpr skip known_proofs e
      Tick t e  -> Tick t <$> eraseExpr skip known_proofs e
      Pack ex_ty wit_ty e -> Pack ex_ty wit_ty <$> eraseExpr skip known_proofs e
      Unpack tv v scrut body ->
        case ( eraseExpr skip known_proofs scrut
             , eraseExpr (delVarSetList skip [tv, v]) (delVarEnvList known_proofs [tv, v]) body ) of
          (Nothing, Nothing) -> Nothing
          (mscrut,  mbody)   -> Just (Unpack tv v (fromMaybe scrut mscrut) (fromMaybe body mbody))

    eraseAlt :: VarSet -> VarEnv [CoVar] -> CoreAlt -> Maybe CoreAlt
    eraseAlt skip known_proofs (Alt con bndrs rhs) =
      Alt con bndrs <$> eraseExpr (delVarSetList skip bndrs) (delVarEnvList known_proofs bndrs) rhs

    tryEraseCase :: VarSet -> VarEnv [CoVar] -> CoreExpr -> Id -> [CoreAlt] -> Maybe CoreExpr
    tryEraseCase skip known_proofs scrut b [Alt con bndrs rhs']
      | isDeadBinder b
      , Just (ticks, Var f, args) <- peelAppNonCode scrut
      , not (f `elemVarSet` skip)
      , let f' = resolveCallee f
      , hasTotalVerdict f'
      , let args' = map (\a -> fromMaybe a (eraseExpr skip known_proofs a)) args
      , Just dc <- erasedTotalProofCon_maybe (`elemVarEnv` known_proofs) f' args' (idType b)
      = case con of
          DEFAULT
            | null bndrs -> Just (foldr Tick rhs' ticks)
          DataAlt alt_dc
            | alt_dc == dc
            , all isCoVar bndrs
            , Just subst <- mkErasedCoVarSubst (conditions known_proofs args') rhs' bndrs
            -> Just (foldr Tick (substExpr subst rhs') ticks)
          _ -> Nothing
    tryEraseCase _ _ _ _ _ = Nothing

    tryEraseApp :: VarSet -> VarEnv [CoVar] -> [CoreTickish] -> Id -> [CoreArg] -> Maybe CoreExpr
    tryEraseApp skip known_proofs ticks f args'
      | not (f `elemVarSet` skip)
      , let f' = resolveCallee f
      , hasTotalVerdict f'
      , let res_ty = exprType (mkApps (Var f') args')
      , Just dc <- erasedTotalProofCon_maybe (`elemVarEnv` known_proofs) f' args' res_ty
      , Just con_app <- mkErasedProofConApp (conditions known_proofs args') dc res_ty
      = Just (foldr Tick con_app ticks)
      | otherwise
      = Nothing

    -- See Note [Conditions of an erased proof].
    conditions :: VarEnv [CoVar] -> [CoreExpr] -> [CoVar]
    conditions known_proofs args = concatMap of_var (dVarSetElems (exprsFreeVarsDSet args))
      where of_var v | isCoVar v = [v]
                     | otherwise = fromMaybe [] (lookupVarEnv known_proofs v)

    mkErasedProofConApp :: [CoVar] -> DataCon -> Type -> Maybe CoreExpr
    mkErasedProofConApp deps dc res_ty
      | Just (tc, tc_args) <- splitTyConApp_maybe (coreFullView res_ty)
      , tc == dataConTyCon dc
      , null (dataConExTyCoVars dc)
      , dataConUnivTyVars dc `equalLength` tc_args
      , all isNothing (dataConRepArgBinders dc)
      , Just rep_tys <- dataConInstArgTys_maybe dc tc_args
      , Just cos <- traverse (mkSafeEraseUnivCo deps . scaledThing) rep_tys
      , let con_app = mkConApp dc (map Type tc_args ++ map Coercion cos)
      , exprType con_app `eqType` res_ty
      = Just con_app
      | otherwise
      = Nothing

    mkErasedCoVarSubst :: [CoVar] -> CoreExpr -> [CoreBndr] -> Maybe Subst
    mkErasedCoVarSubst deps rhs bndrs = do
      let base_fvs = tyCoVarsOfTypes (map varType bndrs)
          base_in_scope = mkInScopeSet (delVarSetList (exprFreeVars rhs `unionVarSet` base_fvs) bndrs)
      pairs <- go (mkEmptySubst base_in_scope) bndrs
      let cos = map snd pairs
          in_scope = mkInScopeSet $
            delVarSetList (exprFreeVars rhs) bndrs `unionVarSet` tyCoVarsOfCos cos
      pure (foldl' (\s (cv, co) -> extendCvSubst s cv co) (mkEmptySubst in_scope) pairs)
      where
        go _ [] = Just []
        go s (cv:cvs) = do
          co   <- mkSafeEraseUnivCo deps (substTy s (varType cv))
          rest <- go (extendCvSubst s cv co) cvs
          pure ((cv, co) : rest)

    mkSafeEraseUnivCo :: [CoVar] -> Type -> Maybe Coercion
    mkSafeEraseUnivCo deps pred_ty
      | Just (role, lhs, rhs) <- getEqPredTys_maybe pred_ty
      , let tk1 = typeKind lhs
            tk2 = typeKind rhs
      , tk1 `eqType` tk2
      , not (isTYPEorCONSTRAINT tk1 && isTYPEorCONSTRAINT tk2)
        || (typeHasFixedRuntimeRep lhs
            && typeHasFixedRuntimeRep rhs
            && case (typePrimRep_maybe lhs, typePrimRep_maybe rhs) of
                 (Just r1, Just r2) -> r1 == r2
                 _                  -> False)
      = Just (mkUnivCo (PluginProv "erase-total-proof") (map mkCoVarCo deps) role lhs rhs)
      | otherwise
      = Nothing

    peelNonCodeTicks :: CoreExpr -> Maybe ([CoreTickish], CoreExpr)
    peelNonCodeTicks = go []
      where
        go ts (Tick t e)
          | not (tickishIsCode t) = go (t : ts) e
          | otherwise             = Nothing
        go ts e = Just (reverse ts, e)

    peelAppNonCode :: CoreExpr -> Maybe ([CoreTickish], CoreExpr, [CoreArg])
    peelAppNonCode expr = do
      (outer_ts, e1) <- peelNonCodeTicks expr
      let (fun, args) = collectArgs e1
      (inner_ts, f_expr) <- peelNonCodeTicks fun
      pure (outer_ts ++ inner_ts, f_expr, args)
