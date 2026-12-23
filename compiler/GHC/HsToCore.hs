{-# LANGUAGE MonadComprehensions #-}
{-# LANGUAGE TypeFamilies #-}

{-# OPTIONS_GHC -Wno-incomplete-uni-patterns #-}

{-
(c) The University of Glasgow 2006
(c) The GRASP/AQUA Project, Glasgow University, 1992-1998


The Desugarer: turning HsSyn into Core.
-}

module GHC.HsToCore (
    -- * Desugaring operations
    deSugar, deSugarExpr, deSugarExprWithAliases
    ) where

import GHC.Prelude

import GHC.Driver.DynFlags
import GHC.Driver.Config
import GHC.Driver.Config.Core.Lint ( endPassHscEnvIOWithBodies )
import GHC.Driver.Config.Core.Opt.Simplify ( initSimplifyExprOpts )
import GHC.Driver.Config.HsToCore.Ticks
import GHC.Driver.Env
import GHC.Driver.Backend
import GHC.Driver.Plugins

import GHC.Hs

import GHC.HsToCore.Monad
import GHC.HsToCore.Errors.Types
import GHC.HsToCore.Expr
import GHC.HsToCore.Binds
import GHC.HsToCore.Foreign.Decl
import GHC.HsToCore.Ticks
import GHC.HsToCore.Breakpoints
import GHC.HsToCore.Coverage
import GHC.HsToCore.Docs

import GHC.Tc.Types
import GHC.Tc.Types.Origin ( Position(..), mkArgPos )
import GHC.Tc.Utils.Monad
  ( TcMPluginHandling(..)
  , finalSafeMode, fixSafeInstances
  , getGblEnv, logicalDeclarations, setEnvs
  )
import GHC.Tc.Module ( runTcInteractive )
import GHC.Tc.Gen.SourceTable (sourceRuleOwners)
import GHC.Tc.Reuse.Group (dumpDefinitionReuse)
import GHC.Tc.Reuse.Store (collectDefinitions)
import GHC.Tc.Gen.Totality
  ( SharedDesugar (..)
  , checkModuleTotality
  , checkStoredCoverage
  , enableSharedPmcFlags
  , filterUserDsMessages
  , ordinaryTotalityRequested
  , setTotalityVerdicts
  )

import GHC.Core.Type
import GHC.Driver.Config.Diagnostic ( initDiagOpts )
import GHC.Data.Bag ( listToBag )
import Data.List ( nub )
import GHC.Core.Termination (certifiedResults, checkLogicalDefinitionBindsWithBreakpoints, isFiniteLogicalArgument, isLogicalIndexedPremise, isLogicalProofResultType, logicalConstructorFnSig_maybe)
import GHC.Core.TyCo.Compare( eqType )
import GHC.Core.TyCon       ( tyConDataCons )
import GHC.Core
import qualified GHC.Core as Core ( Expr(Tick) )
import GHC.Core.Dependent ( hasExistentialExpr, hasLogicalExpr, hasNativeDependentExpr )
import GHC.Core.FVs       ( exprFreeIdsList, exprSomeFreeVars, exprsSomeFreeVarsList, exprFreeVars, exprsFreeVars )
import GHC.Core.SimpleOpt ( simpleOptExpr, simpleOptNativeExpr )
import GHC.Core.Subst     ( extendIdSubst, substExpr )
import GHC.Core.Utils
import GHC.Core.Unfold.Make
import GHC.Core.Coercion
import GHC.Core.Predicate( scopedSort, mkNomEqPred )
import GHC.Core.DataCon ( dataConWrapId )
import GHC.Core.Make
import GHC.Core.Rules
import GHC.Core.Rules.Config ( RuleOpts(roBuiltinRules) )
import GHC.Core.Opt.Arity ( ArityOpts(..) )
import GHC.Core.Opt.Pipeline.Types ( CoreToDo(..) )
import GHC.Core.Opt.Simplify ( SimplifyExprOpts(..), simplifyExpr )
import GHC.Core.Opt.Simplify.Env ( SimplMode(..) )
import GHC.Core.Ppr

import GHC.Builtin.KnownKeys
import GHC.Builtin.WiredIn.Prim
import GHC.Builtin.WiredIn.Size ( isSizeEvidencePredTy )
import GHC.Builtin.WiredIn.Types
import GHC.Builtin.WiredIn.Ids ( mkRepPolyIdConcreteTyVars )

import GHC.Data.Maybe    ( expectJust, MaybeErr (..) )
import GHC.Data.OrdList
import qualified GHC.LanguageExtensions as LangExt
import GHC.Data.SizedSeq ( sizeSS )
import GHC.Data.FastString (mkFastStringShortText)

import GHC.HsToCore.Types (DsGblEnv(..))

import GHC.Iface.Load (KnownEntitySource(..), lookupKnownKeyName)
import GHC.Iface.RuleScope (countedRules, countsForModule, loadRuleScopeIO, ruleModulesForInterface)
import GHC.Iface.Make (mkInstalledProofUnits, mkRecompUsageInfo)

import GHC.Runtime.Interpreter (interpreterProfiled)

import GHC.Utils.Error
import GHC.Utils.Outputable
import GHC.Utils.Panic
import GHC.Utils.Misc
import GHC.Utils.Monad
import GHC.Utils.Logger

import GHC.Types.Id
import GHC.Types.Id.Info
import GHC.Types.InlinePragma ( alwaysInlinePragma, competesWith, isNeverActive )
import GHC.Types.ForeignStubs
import GHC.Types.Error (addMessage)
import GHC.Types.Avail
import GHC.Types.Var ( TerminationMode(LogicalMode), isNonCoVarId, varTermMode )
import GHC.Types.Var.Env ( isEmptyVarEnv, mkInScopeSet )
import GHC.Types.Var.Set
import GHC.Types.SrcLoc
import GHC.Types.SourceFile
import GHC.Types.TypeEnv
import GHC.Types.Name
import GHC.Types.Name.Set
import GHC.Types.Name.Env (NameEnv, emptyNameEnv, isEmptyNameEnv, lookupNameEnv, mkNameEnv, plusNameEnv)
import GHC.Types.Totality ( TotalityInfo(TotalityFun), TotalityVerdict(VerdictTotalAssuming)
                          , terminatingAssumptions, trustedAssumptions )
import GHC.Types.Name.Ppr
import GHC.Types.HpcInfo
import GHC.Types.Unique.FM
import GHC.Types.Unique.Set (nonDetEltsUniqSet)

import GHC.Unit
import GHC.Unit.Module.ModGuts
import GHC.Unit.Module.ModIface
import GHC.Unit.Module.Deps
import GHC.Unit.Env (ue_eps)
import GHC.Unit.External (eps_rule_base)

import Control.Monad (when)
import Data.List (partition)
import Data.IORef
import Data.Maybe (isJust, listToMaybe)

{-
************************************************************************
*                                                                      *
*              The main function: deSugar
*                                                                      *
************************************************************************
-}

-- | Main entry point to the desugarer.
deSugar :: HscEnv -> ModLocation -> TcGblEnv -> IO (Messages DsMessage, Maybe ModGuts)
-- Can modify PCS by faulting in more declarations

deSugar hsc_env
        mod_loc
        tcg_env@(TcGblEnv { tcg_mod          = id_mod,
                            tcg_semantic_mod = mod,
                            tcg_src          = hsc_src,
                            tcg_type_env     = type_env,
                            tcg_imports      = imports,
                            tcg_exports      = exports,
                            tcg_keep         = keep_var,
                            tcg_rdr_env      = rdr_env,
                            tcg_fix_env      = fix_env,
                            tcg_inst_env     = inst_env,
                            tcg_fam_inst_env = fam_inst_env,
                            tcg_warns        = warns,
                            tcg_anns         = anns,
                            tcg_binds        = binds,
                            tcg_imp_specs    = imp_specs,
                            tcg_ev_binds     = ev_binds,
                            tcg_th_foreign_files = th_foreign_files_var,
                            tcg_fords        = fords,
                            tcg_rules        = rules,
                            tcg_patsyns      = patsyns,
                            tcg_tcs          = tcs,
                            tcg_default_exports = defaults,
                            tcg_insts        = insts,
                            tcg_fam_insts    = fam_insts,
                            tcg_complete_matches = complete_matches,
                            tcg_self_boot    = self_boot
                            })

  = do { let dflags = hsc_dflags hsc_env
             logger = hsc_logger hsc_env
             ptc = initPromotionTickContext (hsc_dflags hsc_env)
             name_ppr_ctx = mkNamePprCtx ptc (hsc_unit_env hsc_env) rdr_env
        ; withTiming logger
                     (text "Desugar"<+>brackets (ppr mod))
                     (const ()) $
     do { -- Desugar the program
        ; let export_set = availsToNameSet exports
              bcknd      = backend dflags
              -- See Note [Named default declarations] in GHC.Tc.Gen.Default

        ; (binds_cvr, m_tickInfo)
                         <- if not (isHsBootOrSig hsc_src)
                              then addTicksToBinds
                                       (hsc_logger hsc_env)
                                       (initTicksConfig (hsc_dflags hsc_env))
                                       mod mod_loc
                                       export_set (typeEnvTyCons type_env)
                                       insts binds
                              else return (binds, Nothing)
        ; let modBreaks
                | Just (_, _, breakpointSpecs) <- m_tickInfo
                , breakpointsAllowed dflags
                = Just $ mkModBreaks (interpreterProfiled $ hscInterp hsc_env) mod breakpointSpecs
                | otherwise
                = Nothing

        ; ds_hpc_info <- case m_tickInfo of
            Just (orig_file2, hpcTicks, _)
              | gopt Opt_Hpc $ hsc_dflags hsc_env
              -> do
              hashNo <- if gopt Opt_Hpc $ hsc_dflags hsc_env
                then writeMixEntries (hpcDir dflags) mod hpcTicks orig_file2
                else return 0 -- dummy hash when none are written
              pure $ HpcInfo (fromIntegral $ sizeSS hpcTicks) hashNo
            _ -> pure $ emptyHpcInfo

        ; total_pragmas <- readIORef (tcg_total tcg_env)
        ; funext_proofs <- readIORef (tcg_funext_proofs tcg_env)
        ; let scoped_totality = gopt Opt_LogicalTotalityScope dflags
              want_binding_totality =
                not (isHsBootOrSig hsc_src)
                && (ordinaryTotalityRequested hsc_env
                    || not (isEmptyNameSet total_pragmas)
                    || not (null funext_proofs))
              want_totality =
                want_binding_totality
                || (not (isHsBootOrSig hsc_src)
                    && (wopt Opt_WarnNonPositiveDatatypes dflags
                        || isJust (tcg_module_trusted tcg_env)))
              -- A later edit can start a totality check of an unchanged function.
              -- See Note [Coverage of stored definitions] in GHC.Tc.Reuse.Store.
              want_coverage = want_binding_totality || isJust (tcg_reuse tcg_env)
              ds_hsc_env
                | want_coverage = hscUpdateFlags enableSharedPmcFlags hsc_env
                | otherwise     = hsc_env

        ; mb_tot_inc_ref <- if want_coverage
                              then Just <$> newIORef False
                              else pure Nothing
        ; (raw_msgs, mb_res) <- initDs ds_hsc_env tcg_env $
                       do { dsEvBinds ev_binds $ \ ds_ev_binds -> do
                          { core_prs <- withTotalityIncompleteRef mb_tot_inc_ref $
                                          dsTopLHsBinds binds_cvr
                          ; core_prs <- patchMagicDefns core_prs
                          ; (spec_prs, spec_rules) <- dsImpSpecs imp_specs
                          ; (ds_fords, foreign_prs) <- dsForeigns fords
                          ; ds_rules <- mapMaybeM dsRule rules
                          ; static_prs <- getStaticBinds
                          ; let hpc_init
                                  | gopt Opt_Hpc dflags = hpcInitCode (targetPlatform $ hsc_dflags hsc_env) mod ds_hpc_info
                                  | otherwise = mempty
                          ; return ( ds_ev_binds
                                   , core_prs
                                   , static_prs
                                     `appOL` foreign_prs
                                     `appOL` core_prs
                                     `appOL` spec_prs
                                   , spec_rules ++ ds_rules
                                   , ds_fords `appendStubC` hpc_init) } }

        ; let msgs
                | want_coverage = filterUserDsMessages dflags raw_msgs
                | otherwise     = raw_msgs

        ; case mb_res of {
           Nothing -> return (msgs, Nothing) ;
           Just (ds_ev_binds, core_prs, all_prs, all_rules, ds_fords) ->

     do {       -- Add export flags to bindings
          keep_alive <- readIORef keep_var
        ; let (rules_for_locals, ds_rules_for_imps) = partition isLocalRule all_rules
              final_prs = addExportFlagsAndRules bcknd export_set keep_alive
                              rules_for_locals (mapFst (restoreSourceTableId type_env) (fromOL all_prs))

              ds_binds = combineEvBinds ds_ev_binds final_prs
        -- Notice that we put the whole lot in a big Rec, even the foreign binds
        -- When compiling PrelFloat, which defines data Float = F# Float#
        -- we want F# to be in scope in the foreign marshalling code!
        -- You might think it doesn't matter, but the simplifier brings all top-level
        -- things into the in-scope set before simplifying; so we get no unfolding for F#!

        ; logical_bodies <- scs_logical_bodies <$> readIORef (tcg_source_check tcg_env)
        ; has_logical_imports <- readIORef (tcg_has_logical_imports tcg_env)
        ; let has_logical_constructs = xopt LangExt.LogicalTypes dflags
                                    || has_logical_imports
                                    || not (isEmptyVarEnv logical_bodies)
        ; endPassHscEnvIOWithBodies has_logical_constructs logical_bodies hsc_env name_ppr_ctx CoreDesugar ds_binds ds_rules_for_imps

        ; skip_pmc_inc <- maybe (pure False) readIORef mb_tot_inc_ref
        ; when (want_coverage && not want_binding_totality) $
            checkStoredCoverage hsc_env tcg_env
        ; (totality_msgs, raw_verdicts) <-
            if want_totality
              then let shared
                         | want_binding_totality = Just SharedDesugar
                             { sd_binds = mapFst (restoreSourceTableId type_env) (fromOL core_prs)
                             , sd_msgs  = raw_msgs
                             , sd_skip_pmc_incomplete = skip_pmc_inc
                             }
                         | otherwise = Nothing
                   in checkModuleTotality hsc_env tcg_env shared
              else return (emptyMessages, emptyNameEnv)

        -- Always record TERMINATING/TRUSTED assumptions on Ids so clients
        -- under -XLogicalTypes can reject assumed-total imports even when the
        -- provider did not pass -fwrite-totality.
        -- See Note [Logical sorts and universe stratification] in GHC.Core.Termination.
        ; verdicts <-
            if scoped_totality || isEmptyNameEnv raw_verdicts
              then do
                terminating_pragmas <- readIORef (tcg_terminating tcg_env)
                trusted_pragmas     <- readIORef (tcg_trusted tcg_env)
                partial_pragmas     <- readIORef (tcg_partial tcg_env)
                let mod_trusted = isJust (tcg_module_trusted tcg_env)
                if not mod_trusted
                   && isEmptyNameSet terminating_pragmas
                   && isEmptyNameSet trusted_pragmas
                  then return raw_verdicts
                  else do
                    let bind_names = [idName b | (b, _) <- flattenBinds ds_binds]
                        entries =
                          [ (n, TotalityFun (VerdictTotalAssuming (trustedAssumptions [n])))
                          | n <- bind_names
                          , not (n `elemNameSet` partial_pragmas)
                          , mod_trusted || n `elemNameSet` trusted_pragmas
                          ] ++
                          [ (n, TotalityFun (VerdictTotalAssuming (terminatingAssumptions [n])))
                          | n <- bind_names
                          , not (n `elemNameSet` partial_pragmas)
                          , not (mod_trusted || n `elemNameSet` trusted_pragmas)
                          , n `elemNameSet` terminating_pragmas
                          ]
                    return (mkNameEnv entries `plusNameEnv` raw_verdicts)
              else return raw_verdicts

        ; let pluginModules = map lpModule (loadedPlugins (hsc_plugins hsc_env))
              home_unit     = hsc_home_unit hsc_env
        ; let deps = mkDependencies home_unit
                                    (tcg_mod tcg_env)
                                    (tcg_imports tcg_env)
                                    (map mi_module pluginModules)
                                    (ruleModulesForInterface hsc_env tcg_env (sourceRuleOwners (tcg_rules tcg_env)))

        ; safe_mode <- finalSafeMode dflags tcg_env

        -- Before the usages, because these checks ask for rules.
        -- See Note [Rules that count for a module] in GHC.Iface.RuleScope.
        ; has_logical <- hasLogicalDeclarations dflags tcg_env
        ; is_logical <- logicalDeclarations dflags tcg_env
        ; (checked_binds, logical_msgs) <-
            if has_logical
              then checkLogicalModuleBinds hsc_env tcg_env ds_rules_for_imps ds_binds
              else pure (ds_binds, emptyMessages)
          -- A logical declaration has its own certificate.
        ; let certifies = (xopt LangExt.LogicalTypes dflags || xopt LangExt.DependentTypes dflags)
                          && any (hasClosedResult . idType) (bindersOfBinds ds_binds)
        ; has_rule <- if certifies then visibleUserRules hsc_env tcg_env else pure (const False)

        ; usages <- mkRecompUsageInfo hsc_env tcg_env
        ; proof_units <- mkInstalledProofUnits hsc_env tcg_env

        -- id_mod /= mod when we are processing an hsig, but hsigs
        -- never desugared and compiled (there's no code!)
        -- Consequently, this should hold for any ModGuts that make
        -- past desugaring. See Note [Identity versus semantic module].
        ; massert (id_mod == mod)

        ; foreign_files <- readIORef th_foreign_files_var
        ; has_dep_imports <- readIORef (tcg_has_dep_imports tcg_env)

        ; docs <- extractDocs dflags tcg_env

        ; when ((scoped_totality || has_logical)
                && logHasDumpFlag logger Opt_D_dump_totality) $
            putDumpFileMaybe' logger name_ppr_ctx Opt_D_dump_totality "Logical totality"
              FormatText $ vcat $
                [ if want_binding_totality
                    then text "Ordinary advisory binding scan: whole module (TOTAL or transitive assumption audit)"
                    else text "Ordinary advisory binding scan: skipped"
                | scoped_totality
                ] ++
                [ ppr (getOccName (idName b)) <> colon <+> text "checked under declared premises"
                | b <- bindersOfBinds checked_binds
                , hasDeclaredLogicalResult (idInfo b)
                ]
        ; trusted_tcs <- readIORef (tcg_trusted_tcs tcg_env)
        ; let checked_program = setTotalityVerdicts verdicts checked_binds
        ; certified <- if certifies
            then certifyProgram hsc_env (certifiedResults has_rule ds_rules_for_imps trusted_tcs emptyNameSet) checked_program
            else pure emptyNameSet

        ; when (gopt Opt_ReuseDefinitions dflags) $ do
            dumpDefinitionReuse logger name_ppr_ctx tcg_env
            collectDefinitions hsc_env tcg_env raw_msgs

        ; let mod_guts = ModGuts {
                mg_module       = mod,
                mg_hsc_src      = hsc_src,
                mg_loc          = mkFileSrcSpan mod_loc,
                mg_exports      = exports,
                mg_usages       = usages,
                mg_proof_units  = proof_units,
                mg_deps         = deps,
                mg_rdr_env      = rdr_env,
                mg_fix_env      = fix_env,
                mg_warns        = warns,
                mg_anns         = anns,
                mg_tcs          = tcs,
                mg_defaults     = defaults,
                mg_insts        = fixSafeInstances safe_mode insts,
                mg_fam_insts    = fam_insts,
                mg_inst_env     = inst_env,
                mg_fam_inst_env = fam_inst_env,
                mg_boot_exports = bootExports self_boot,
                mg_patsyns      = patsyns,
                mg_rules        = ds_rules_for_imps,
                mg_binds        = checked_program,
                mg_foreign      = ds_fords,
                mg_foreign_files = foreign_files,
                mg_hpc_info     = ds_hpc_info,
                mg_modBreaks    = modBreaks,
                mg_safe_haskell = safe_mode,
                mg_trust_pkg    = imp_trust_own_pkg imports,
                mg_complete_matches = complete_matches,
                mg_docs         = docs,
                mg_has_dep_constructs = xopt LangExt.DependentTypes dflags || has_dep_imports,
                mg_has_logical_constructs = has_logical_constructs,
                mg_logical_bodies = logical_bodies,
                mg_certified = certified
              }
        ; let unused_msgs
                | xopt LangExt.LogicalTypes dflags
                , wopt Opt_WarnUnusedLogicalProofs dflags
                = mkMessages $ listToBag
                    [ mkPlainMsgEnvelope (initDiagOpts dflags) (nameSrcSpan proof) (DsUnusedLogicalProof proof)
                    | proof <- unusedLogicalProofs [ rhs | (b, rhs) <- flattenBinds ds_binds, not (is_logical (idName b)) ] ]
                | otherwise = emptyMessages
              all_msgs = msgs `unionMessages` totality_msgs `unionMessages` logical_msgs `unionMessages` unused_msgs
        ; if errorsFound all_msgs
            then return (all_msgs, Nothing)
            else return (all_msgs, Just mod_guts)
        }}}}

-- | The logical proofs that a function takes, and that nothing in its body uses.
-- See Note [Unused logical proofs].
unusedLogicalProofs :: [CoreExpr] -> [Name]
unusedLogicalProofs = nub . concatMap go
  where
    go :: CoreExpr -> [Name]
    go expr = case expr of
      Lam b body
        | isNonCoVarId b, varTermMode b == LogicalMode
        , isLogicalIndexedPremise (idType b) || isLogicalProofResultType (idType b)
        , Just proof <- unused b body -> proof : go body
        | otherwise       -> go body
      App fun arg         -> go fun ++ go arg
      Let bind body       -> concatMap go (rhssOfBind bind) ++ go body
      Case scrut _ _ alts -> go scrut ++ concat [go rhs | Alt _ _ rhs <- alts]
      Cast body _         -> go body
      Core.Tick _ body    -> go body
      _                   -> []

    -- The name that the source gives to the proof, if nothing uses it.
    unused :: Id -> CoreExpr -> Maybe Name
    unused v body
      | v `elemVarSet` exprFreeVars (dropAliases v body) = Nothing
      | otherwise = listToMaybe (filter (isGoodSrcSpan . nameSrcSpan) (map idName (v : aliases v body)))

    -- The desugarer can bind the name of an equation to the parameter: let p = ds in ..
    -- Such a binding alone is no use.
    aliases v body = [x | Let (NonRec x (Var v')) _ <- spine body, v' == v]
    spine body = body : case body of { Let _ rest -> spine rest; Lam _ rest -> spine rest; Core.Tick _ rest -> spine rest; _ -> [] }
    dropAliases v body = case body of
      Let (NonRec x (Var v')) rest | v' == v, not (x `elemVarSet` exprFreeVars rest) -> dropAliases v rest
      Let bind rest -> Let bind (dropAliases v rest)
      Lam x rest    -> Lam x (dropAliases v rest)
      Core.Tick t rest -> Core.Tick t (dropAliases v rest)
      _             -> body

{- Note [Unused logical proofs]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A function can take a proof because one of its operations is unsafe without it:

  readAt :: forall k n a. Lt k n %L -> Idx k -> Arr n a -> a
  readAt _p (UnsafeIdx i) (UnsafeArr a) = case indexArray# a i of (# x #) -> x

Nothing connects the read with the proof here. GHC can move the read out of the function, and
before the match that proves Lt k n. The author must write (requires# p a), see Note [requires#
magic] in GHC.Builtin.WiredIn.Ids.

An author who forgets requires# often names the proof _p, because GHC warns about an unused p. So
an underscore does not silence this warning. An author who needs no protection writes requires# p
before the result. -Wno-unused-logical-proofs turns the warning off.

A logical declaration is a proof and has no unsafe operation, so it gets no warning. A lemma may
ignore a premise.
-}

-- | Can a function of this type have a certificate for its result?
hasClosedResult :: Type -> Bool
hasClosedResult ty = isNativeClosedIndexType ty || isJust (logicalConstructorFnSig_maybe ty)

-- | Certify the results of a program. Simplify a body with a pattern failure first, if it has no
-- certificate without that. See Note [Pattern failures and certificates].
certifyProgram :: HscEnv -> (CoreProgram -> NameSet) -> CoreProgram -> IO NameSet
certifyProgram hsc certify program
  | not (any fails (flattenBinds program)) = pure certified
  | otherwise = (certified `unionNameSet`) . certify <$> mapM simplify_bind program
  where
    certified = certify program

    fails (b, rhs) =
      not (idName b `elemNameSet` certified)
      && hasClosedResult (idType b)
      && not (null (exprsSomeFreeVarsList (`hasKey` patErrorIdKey) [rhs]))
      && not (hasNativeDependentExpr rhs || hasLogicalExpr rhs)

    simplify_bind (NonRec b rhs) = uncurry NonRec <$> simplify (b, rhs)
    simplify_bind (Rec pairs)    = Rec <$> mapM simplify pairs

    simplify (b, rhs)
      | fails (b, rhs) = (b,) <$> simplifyExpr (hsc_logger hsc) (ue_eps (hsc_unit_env hsc)) opts rhs
      | otherwise      = pure (b, rhs)

    opts0 = initSimplifyExprOpts (hsc_dflags hsc) (hsc_IC hsc)
    mode  = se_mode opts0
    opts  = opts0 { se_in_scope = mkVarSet [ b `setIdUnfolding` noUnfolding | b <- bindersOfBinds program ], se_mode = mode
      { sm_rules = False
      , sm_rule_opts = (sm_rule_opts mode) { roBuiltinRules = False }
      , sm_eta_expand = False
      , sm_do_eta_reduction = False
      , sm_arity_opts = (sm_arity_opts mode) { ao_ped_bot = True }
      } }

{- Note [Pattern failures and certificates]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The desugarer does not know that the equations of choose cover each case:

  choose :: Small -> Maybe Small -> Small
  choose _   (Just x) = x
  choose One Nothing  = One
  choose Two Nothing  = Two

It tests the second argument in the first equation and again in the others, and it adds a pattern
failure for the last test. Nothing can reach this failure. But the check of a result sees a body
that can fail, and gives no certificate.

So simplify such a body alone, and check the result again. The simplifier removes a failure that
nothing can reach. It uses -fpedantic-bottoms, and no inlining, no eta expansion and no rule. So the
answer does not depend on the optimisation level. The program keeps its body. A failure that a call
can reach stays in the simplified body, and the function gets no certificate.

Here the other bindings of the module are local names. The simplifier must not look into their
definitions, because these can mention names that the body does not mention:

  instance Num Nat where { .. }
  f n (Just m) = n - m
  ..

A built-in rule would replace (-) by the method in the definition of the instance $fNumNat. This
method is not free in f. So the built-in rules are off, and all top-level names are in scope
without their definitions.
-}

-- | The values that the source of a module defines.
sourceDefinitions :: TcGblEnv -> [Name]
sourceDefinitions env = maybe [] (collectHsValBinders CollNoDictBinders . hs_valds) (tcg_rn_decls env)

-- | Does the module define a logical declaration? See Note [The mode of a declaration] in
-- GHC.Tc.Utils.Monad.
hasLogicalDeclarations :: DynFlags -> TcGblEnv -> IO Bool
hasLogicalDeclarations dflags env
  | not (xopt LangExt.LogicalTypes dflags) = pure False
  | otherwise = (`any` sourceDefinitions env) <$> logicalDeclarations dflags env

-- | Does a user rule of a module below this one rewrite the function? Such a rule can give a
-- call another result. So neither the check of a logical declaration nor a certificate relies on
-- a function with a rule.
visibleUserRules :: HscEnv -> TcGblEnv -> IO (Id -> Bool)
visibleUserRules hsc env = do
  scope <- loadRuleScopeIO hsc env
  eps <- hscEPS hsc
  let mod = tcg_mod env
      src = tcg_src env
      orphans = tcVisibleOrphanMods env
  home <- hugRulesBelow hsc (homeUnitId (hsc_home_unit hsc))
                        (GWIB (moduleName mod) (hscSourceToIsBoot src))
  unloaded <- visibleSourceRuleHeads hsc (countsForModule scope) mod src orphans
  let visible = emptyRuleEnv { re_home_rules = home, re_eps_rules = countedRules scope (eps_rule_base eps)
                             , re_visible_orphs = orphans }
      blocks_rule BuiltinRule{} = False
      blocks_rule r = not (isAutoRule r) && not (isNeverActive (ruleActivation r))
  pure $ \v -> idName v `elemNameSet` unloaded || any blocks_rule (getRules visible (globaliseId v))

-- | Check source declarations before an optimisation can discard their bodies.
-- See Note [Checking logical module definitions] in GHC.Core.Termination.
checkLogicalModuleBinds :: HscEnv -> TcGblEnv -> [CoreRule] -> CoreProgram
                        -> IO (CoreProgram, Messages DsMessage)
checkLogicalModuleBinds hsc env rules binds = do
  programmatic <- readIORef (tcg_programmatic env)
  is_logical <- logicalDeclarations (hsc_dflags hsc) env
  proof_hosts <- mkNameEnv . map (\(host, (proof, _)) -> (proof, host))
                    <$> readIORef (tcg_funext_proofs env)
  trusted_tcs <- readIORef (tcg_trusted_tcs env)
  visible_rule <- visibleUserRules hsc env
  let has_rule v = visible_rule v || idName v `elemNameSet` rewritten
      -- The rules of this module for functions of other modules.
      rewritten = mkNameSet [ ru_fn r | r@Rule{} <- rules, not (isAutoRule r), not (isNeverActive (ruleActivation r)) ]
      definitions = sourceDefinitions env
      selected = mkNameSet (filter is_logical definitions)
      (checked, indexed_failures) =
        checkLogicalDefinitionBindsWithBreakpoints (breakpointsAllowed (hsc_dflags hsc)) selected
          (trusted_tcs `unionNameSet` programmatic) has_rule binds
      checked_names = mkNameSet
        (map idName (nonDetEltsUniqSet checked) ++
         [ idName b | (b, rhs) <- flattenBinds binds, idName b `elemNameSet` selected
                    , not (has_rule b), isFunExtProjection proof_hosts (idName b) rhs ])
      msgs = foldr add_error emptyMessages
               [ name | name <- definitions, name `elemNameSet` selected
                      , not (name `elemNameSet` checked_names) ]
      add_error name = addMessage $
        mkPlainErrorMsgEnvelope (nameSrcSpan name)
          (DsLogicalDefinition name (lookupNameEnv indexed_failures name) (unmarked name))
      unmarked name = nub
        [ idName callee
        | (b, rhs) <- flattenBinds binds, idName b == name
        , callee <- exprFreeIdsList rhs
        , idName callee `elem` definitions, not (is_logical (idName callee)) ]
      mark b
        | b `elemVarSet` checked = b `setIdInfo` setLogicalResultStatus (idInfo b) DeclaredPremisesResult
        | otherwise = b
      mark_bind (NonRec b rhs) = NonRec (mark b) rhs
      mark_bind (Rec pairs) = Rec [(mark b, rhs) | (b, rhs) <- pairs]
  pure (map mark_bind binds, msgs)

{- Note [Exported pointwise projections]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A logical declaration can return the result of one funextAt projection
under a retained logical binder. The type checker records the proof
binder with its source declaration. Check that the input to the proof
has a finite-value premise in that declaration and that the declaration
returns the proof application itself. The result can carry a cast
between applications of the same equality type constructor at the same
closed structural index kind. This cast can occur when the signature
expands an endpoint type lambda. The mandatory totality check checks the
proof and its captures.

This path gives no DeclaredPremisesResult certificate. The return type
is a dependent equality. An ordinary caller can apply the declaration at
checked indices and use the equality by matching on Refl. Evaluation of
the application still demands the proof.
-}

-- | Recognize the desugared body of a logical pointwise projection.
isFunExtProjection :: NameEnv Name -> Name -> CoreExpr -> Bool
isFunExtProjection proof_hosts host rhs
  | Lam n body <- strip rhs
  , isId n, varTermMode n == LogicalMode
  , Let (NonRec proof _) projected <- strip body
  , lookupNameEnv proof_hosts (idName proof) == Just host
  , App fun index <- strip_result_cast projected
  , Var applied <- strip fun
  , applied == proof
  = isFiniteLogicalArgument (== n) index
  | otherwise = False
  where
    strip = stripTicksTopE (const True)
    strip_result_cast expr
      | Cast e co <- strip expr
      , coercionRole co == Representational
      , let lhs_ty = coercionLKind co
      , exprType e `eqType` lhs_ty
      , Just (lhs_tc, [lhs_kind, _, _]) <- splitTyConApp_maybe lhs_ty
      , Just (rhs_tc, [rhs_kind, _, _]) <- splitTyConApp_maybe (coercionRKind co)
      , lhs_tc == rhs_tc
      , lhs_kind `eqType` rhs_kind
      , isNativeClosedIndexType lhs_kind
      = strip_result_cast e
      | otherwise = strip expr

combineEvBinds :: [CoreBind] -> [(Id,CoreExpr)] -> [CoreBind]
-- Top-level bindings can include coercion bindings, but not via superclasses
-- See Note [Top-level evidence]
combineEvBinds ev_binds val_prs
  | any is_top_size_ev ev_binds = go init_subst ev_binds val_prs
  | otherwise                   = go_plain ev_binds val_prs
  where
    is_top_size_ev (NonRec b _) = isId b && isSizeEvidencePredTy (idType b)
    is_top_size_ev _            = False

    init_subst =
      let fvs = exprsFreeVars (map snd val_prs ++ concatMap rhssOfBind ev_binds)
          bvs = mkVarSet (map fst val_prs ++ bindersOfBinds ev_binds)
      in mkEmptySubst (mkInScopeSet (fvs `unionVarSet` bvs))

    go subst [] prs
      = [Rec [ (b, substExpr subst r) | (b, r) <- prs ]]
    go subst (NonRec b r : bs) prs
      | isId b && isSizeEvidencePredTy (idType b)
      = let r'     = substExpr subst r
            subst' = extendIdSubst subst b r'
        in go subst' bs prs
      | isId b    = go subst bs ((b, substExpr subst r) : prs)
      | otherwise = NonRec b (substExpr subst r) : go subst bs prs
    go subst (Rec rprs : bs) prs
      = go subst bs ([ (b, substExpr subst r) | (b, r) <- rprs ] ++ prs)

    go_plain [] prs
      = [Rec prs]
    go_plain (NonRec b r : bs) prs
      | isId b    = go_plain bs ((b,r):prs)
      | otherwise = NonRec b r : go_plain bs prs
    go_plain (Rec rprs : bs) prs
      = go_plain bs (rprs ++ prs)

{-
Note [Top-level evidence]
~~~~~~~~~~~~~~~~~~~~~~~~~
Top-level evidence bindings may be mutually recursive with the top-level value
bindings, so we must put those in a Rec.  But we can't put them *all* in a Rec
because the occurrence analyser doesn't take account of type/coercion variables
when computing dependencies.

So we pull out the type/coercion variables (which are in dependency order),
and Rec the rest.
-}

deSugarExpr :: HscEnv -> LHsExpr GhcTc -> IO (Messages DsMessage, Maybe CoreExpr)
deSugarExpr hsc_env = deSugarExprWithAliases hsc_env []

-- | Desugar a prompt expression with its zonked aliases.
deSugarExprWithAliases :: HscEnv -> [(Id, Id)] -> LHsExpr GhcTc
                       -> IO (Messages DsMessage, Maybe CoreExpr)
deSugarExprWithAliases hsc_env aliases tc_expr = do
    let logger = hsc_logger hsc_env

    showPass logger "Desugar"

    -- Do desugaring
    (tc_msgs, mb_result) <- runTcInteractive NoTcMPlugins hsc_env $
                            initDsTc $
                            dsLExpr tc_expr

    massert (isEmptyMessages tc_msgs)  -- the type-checker isn't doing anything here

      -- mb_result is Nothing only when a failure happens in the type-checker,
      -- but mb_core_expr is Nothing when a failure happens in the desugarer
    let (ds_msgs, mb_body) = expectJust mb_result
        mb_core_expr = fmap (bindGhciAliases aliases) mb_body

    case mb_core_expr of
       Nothing   -> return ()
       Just expr -> putDumpFileMaybe logger Opt_D_dump_ds "Desugared"
                    FormatCore (pprCoreExpr expr)

      -- callers (i.e. ioMsgMaybe) expect that no expression is returned if
      -- there are errors
    let final_res | errorsFound ds_msgs = Nothing
                  | otherwise           = mb_core_expr

    return (ds_msgs, final_res)

-- | Bind only aliases used in Core terms, types or coercions.
-- See Note [Runtime indices from earlier GHCi commands] in GHC.Tc.Module.
bindGhciAliases :: [(Id, Id)] -> CoreExpr -> CoreExpr
bindGhciAliases [] body = body
bindGhciAliases aliases body = foldr bind body aliases
  where
    alias_ids = mkVarSet (map fst aliases)
    used = exprSomeFreeVars (`elemVarSet` alias_ids) body
    bind (alias, rhs) rest
      | alias `elemVarSet` used = Let (NonRec alias (Var rhs)) rest
      | otherwise = rest

{-
************************************************************************
*                                                                      *
*              Add rules and export flags to binders
*                                                                      *
************************************************************************
-}

addExportFlagsAndRules
    :: Backend -> NameSet -> NameSet -> [CoreRule]
    -> [(Id, t)] -> [(Id, t)]
addExportFlagsAndRules bcknd exports keep_alive rules
  = mapFst (addRulesToId rule_base . add_export_flag)
        -- addRulesToId: see Note [Attach rules to local ids]
        -- NB: the binder might have some existing rules,
        -- arising from specialisation pragmas

  where

    ---------- Rules --------
    rule_base = extendRuleBaseList emptyRuleBase rules

    ---------- Export flag --------
    -- See Note [Adding export flags]
    add_export_flag bndr
        | dont_discard bndr = setIdExported bndr
        | otherwise         = bndr

    dont_discard :: Id -> Bool
    dont_discard bndr = is_exported name
                     || name `elemNameSet` keep_alive
       where
         name = idName bndr

        -- In interactive mode, we don't want to discard any top-level
        -- entities at all (eg. do not inline them away during
        -- simplification), and retain them all in the TypeEnv so they are
        -- available from the command line.
        --
        -- isExternalName separates the user-defined top-level names from those
        -- introduced by the type checker.
    is_exported :: Name -> Bool
    is_exported | backendWantsGlobalBindings bcknd = isExternalName
                | otherwise                       = (`elemNameSet` exports)

{-
Note [Adding export flags]
~~~~~~~~~~~~~~~~~~~~~~~~~~
Set the no-discard flag if either
        a) the Id is exported
        b) it's mentioned in the RHS of an orphan rule
        c) it's in the keep-alive set

It means that the binding won't be discarded EVEN if the binding
ends up being trivial (v = w) -- the simplifier would usually just
substitute w for v throughout, but we don't apply the substitution to
the rules (maybe we should?), so this substitution would make the rule
bogus.

You might wonder why exported Ids aren't already marked as such;
it's just because the type checker is rather busy already and
I didn't want to pass in yet another mapping.

Note [Attach rules to local ids]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Find the rules for locally-defined Ids; then we can attach them
to the binders in the top-level bindings

Reason
  - It makes the rules easier to look up
  - It means that rewrite rules and specialisations for
    locally defined Ids are handled uniformly
  - It keeps alive things that are referred to only from a rule
    (the occurrence analyser knows about rules attached to Ids)
  - It makes sure that, when we apply a rule, the free vars
    of the RHS are more likely to be in scope
  - The imported rules are carried in the in-scope set
    which is extended on each iteration by the new wave of
    local binders; any rules which aren't on the binding will
    thereby get dropped


************************************************************************
*                                                                      *
*              Desugaring rewrite rules
*                                                                      *
************************************************************************
-}

dsRule :: LRuleDecl GhcTc -> DsM (Maybe CoreRule)
dsRule (L loc (HsRule { rd_name = name
                      , rd_act  = rule_act
                      , rd_bndrs = RuleBndrs { rb_ext = bndrs }
                      , rd_lhs  = lhs
                      , rd_rhs  = rhs }))
  = putSrcSpanDs (locA loc) $
    do  { let bndrs' = scopedSort bndrs
                 -- The scopedSort is because the binders may not
                 -- be in dependency order; see wrinkle (FTV1) in
                 -- Note [Free tyvars on rule LHS] in GHC.Tc.Zonk.Type

        ; lhs' <- unsetGOptM Opt_EnableRewriteRules $
                  unsetWOptM Opt_WarnIdentities     $
                  zapUnspecables                    $
                  dsLExpr lhs   -- Note [Desugaring RULE left hand sides]

        ; rhs' <- dsLExpr rhs
        ; this_mod <- getModule

        ; (bndrs'', lhs'', rhs'') <- unfold_coerce bndrs' lhs' rhs'

        -- Substitute the dict bindings eagerly,
        -- and take the body apart into a (f args) form
        ; dflags <- getDynFlags
        ; case decomposeRuleLhs dflags bndrs'' lhs'' (exprFreeVars rhs'') of {
                Left msg -> do { diagnosticDs msg; return Nothing } ;
                Right (final_bndrs, fn_id, args) -> do

        { let is_local = isLocalId fn_id
                -- NB: isLocalId is False of implicit Ids.  This is good because
                -- we don't want to attach rules to the bindings of implicit Ids,
                -- because they don't show up in the bindings until just before code gen
              fn_name   = idName fn_id
              simpl_opts = initSimpleOpts dflags
              final_rhs
                -- See Note [Pattern-match checking on native dependent expressions]
                -- in GHC.HsToCore.Pmc.Solver.
                | hasNativeDependentExpr rhs'' || hasExistentialExpr rhs''
                = simpleOptNativeExpr rhs''
                | otherwise
                = simpleOptExpr simpl_opts rhs''    -- De-crap it
              rule_name = mkFastStringShortText (unLoc name)
              rule = mkRule this_mod False is_local rule_name rule_act
                            fn_name final_bndrs args final_rhs
        ; dsWarnOrphanRule rule
        ; dsWarnRuleShadowing fn_id rule

        ; return (Just rule)
        } } }

dsWarnRuleShadowing :: Id -> CoreRule -> DsM ()
-- See Note [Rules and inlining/other rules]
dsWarnRuleShadowing fn_id
    (Rule { ru_name = rule_name, ru_act = rule_act, ru_bndrs = bndrs, ru_args = args})
  = do { check False fn_id    -- We often have multiple rules for the same Id in a
                              -- module. Maybe we should check that they don't overlap
                              -- but currently we don't
       ; mapM_ (check True) arg_ids }
  where
    bndrs_set = mkVarSet bndrs
    arg_ids = filterOut (`elemVarSet` bndrs_set) $
              exprsSomeFreeVarsList isNonCoVarId args

    check check_rules_too lhs_id
      | isLocalId lhs_id || canUnfold (idUnfolding lhs_id)
                       -- If imported with no unfolding, no worries
      , idInlineActivation lhs_id `competesWith` rule_act
      = diagnosticDs (DsRuleMightInlineFirst rule_name lhs_id rule_act)
      | check_rules_too
      , bad_rule : _ <- get_bad_rules lhs_id
      = diagnosticDs (DsAnotherRuleMightFireFirst rule_name (ruleName bad_rule) lhs_id)
      | otherwise
      = return ()

    get_bad_rules lhs_id
      = [ rule | rule <- idCoreRules lhs_id
               , ruleActivation rule `competesWith` rule_act ]

dsWarnRuleShadowing _ _ = return () -- Not expecting built-in rules here

-- See Note [Desugaring coerce as cast]
unfold_coerce :: [Id] -> CoreExpr -> CoreExpr -> DsM ([Var], CoreExpr, CoreExpr)
unfold_coerce bndrs lhs rhs = do
    (bndrs', wrap) <- go bndrs
    return (bndrs', wrap lhs, wrap rhs)
  where
    go :: [Id] -> DsM ([Id], CoreExpr -> CoreExpr)
    go []     = return ([], id)
    go (v:vs)
        | Just (tc, [k, t1, t2]) <- splitTyConApp_maybe (idType v)
        , tc `hasKey` coercibleTyConKey = do
            u <- newUnique

            let ty' = mkTyConApp eqReprPrimTyCon [k, t1, t2]
                v'  = mkLocalCoVar
                        (mkDerivedInternalName mkRepEqOcc u (getName v)) ty'
                box = Var (dataConWrapId coercibleDataCon) `mkTyApps`
                      [k, t1, t2] `App`
                      Coercion (mkCoVarCo v')

            (bndrs, wrap) <- go vs
            return (v':bndrs, mkCoreLet (NonRec v box) . wrap)
        | otherwise = do
            (bndrs,wrap) <- go vs
            return (v:bndrs, wrap)

{- Note [Desugaring RULE left hand sides]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
For the LHS of a RULE we do *not* want to desugar
    [x]   to    build (\cn. x `c` n)
We want to leave explicit lists simply as chains
of cons's. We can achieve that slightly indirectly by
switching off EnableRewriteRules.  See GHC.HsToCore.Expr.dsExplicitList.

That keeps the desugaring of list comprehensions simple too.

Nor do we want to warn of conversion identities on the LHS;
the rule is precisely to optimise them:
  {-# RULES "fromRational/id" fromRational = id :: Rational -> Rational #-}

Finally, the `zapUnspecables` is to implement (NC1) of
Note [Desugaring non-canonical evidence] in GHC.HsToCore.Expr

Note [Desugaring coerce as cast]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
We want the user to express a rule saying roughly “mapping a coercion over a
list can be replaced by a coercion”. But the cast operator of Core (▷) cannot
be written in Haskell. So we use `coerce` for that (#2110). The user writes
    map coerce = coerce
as a RULE, and this optimizes any kind of mapped' casts away, including `map
MkNewtype`.

For that we replace any forall'ed `c :: Coercible a b` value in a RULE by
corresponding `co :: a ~#R b` and wrap the LHS and the RHS in
`let c = MkCoercible co in ...`. This is later simplified to the desired form
by simpleOptExpr (for the LHS) resp. the simplifiers (for the RHS).
See also Note [Getting the map/coerce RULE to work] in GHC.Core.SimpleOpt.

Note [Rules and inlining/other rules]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
If you have
  f x = ...
  g x = ...
  {-# RULES "rule-for-f" forall x. f (g x) = ... #-}
then there's a good chance that in a potential rule redex
    ...f (g e)...
then 'f' or 'g' will inline before the rule can fire.  Solution: add an
INLINE [n] or NOINLINE [n] pragma to 'f' and 'g'.

Note that this applies to all the free variables on the LHS, both the
main function and things in its arguments.

We also check if there are Ids on the LHS that have competing RULES.
In the above example, suppose we had
  {-# RULES "rule-for-g" forally. g [y] = ... #-}
Then "rule-for-f" and "rule-for-g" would compete.  Better to add phase
control, so "rule-for-f" has a chance to fire before "rule-for-g" becomes
active; or perhaps after "rule-for-g" has become inactive. This is checked
by 'competesWith'

Class methods have a built-in RULE to select the method from the dictionary,
so you can't change the phase on this.  That makes id very dubious to
match on class methods in RULE lhs's.   See #10595.   I'm not happy
about this. For example in Control.Arrow we have

{-# RULES "compose/arr"   forall f g .
                          (arr f) . (arr g) = arr (f . g) #-}

and similar, which will elicit exactly these warnings, and risk never
firing.  But it's not clear what to do instead.  We could make the
class method rules inactive in phase 2, but that would delay when
subsequent transformations could fire.
-}

{-
************************************************************************
*                                                                      *
*              Magic definitions
*                                                                      *
************************************************************************

Note [Patching magic definitions]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
We sometimes need to have access to defined Ids in pure contexts. Usually, we
simply "wire in" these entities, as we do for types in GHC.Builtin.WiredIn.Types and for Ids
in GHC.Types.Id.Make. See Note [Wired-in Ids] in GHC.Types.Id.Make.

However, it is sometimes *much* easier to define entities in Haskell,
even if we need pure access; note that wiring-in an Id requires all
entities used in its definition *also* to be wired in, transitively
and recursively.  This can be a huge pain.  The little trick
documented here allows us to have the best of both worlds.
(This has been improved with the new known-occ/keys work.
 See Note [Overview of known entities] in GHC.Builtin.)

Motivating example: unsafeCoerce#. See [Wiring in unsafeCoerce#] for the
details.

The trick is to

* Define the known-key Id in a library module, with a stub definition,
     unsafeCoerce# :: ..a suitable type signature..
     unsafeCoerce# = error "urk"

* Magically over-write its RHS here in the desugarer, in
  patchMagicDefns.  This update can be done with full access to the
  DsM monad, and hence, dsLookupGlobal. We thus do not have to wire in
  all the entities used internally, a potentially big win.

  This step should not change the Name or type of the Id.

Because an Id stores its unfolding directly (as opposed to in the second
component of a (Id, CoreExpr) pair), the patchMagicDefns function returns
a new Id to use.

Here are the moving parts:

- patchMagicDefns checks whether we're in a module with magic definitions;
  if so, patch the magic definitions. If not, skip.

- patchMagicDefn just looks up in an environment to find a magic defn and
  patches it in.

- magicDefns holds the magic definitions.

- magicDefnsEnv allows for quick access to magicDefns.

- moduleHasMagicDefn, determines if the module being compiled has any
  magicDefns (if so, needs careful attention).

Note [Wiring in unsafeCoerce#]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
We want (Haskell)

  unsafeCoerce# :: forall (r1 :: RuntimeRep) (r2 :: RuntimeRep)
                          (a :: TYPE r1) (b :: TYPE r2).
                   a -> b
  unsafeCoerce# x = case unsafeEqualityProof @r1 @r2 of
    UnsafeRefl -> case unsafeEqualityProof @a @b of
      UnsafeRefl -> x

or (Core)

  unsafeCoerce# :: forall (r1 :: RuntimeRep) (r2 :: RuntimeRep)
                          (a :: TYPE r1) (b :: TYPE r2).
                   a -> b
  unsafeCoerce# = \ @r1 @r2 @a @b (x :: a).
    case unsafeEqualityProof @RuntimeRep @r1 @r2 of
      UnsafeRefl (co1 :: r1 ~# r2) ->
        case unsafeEqualityProof @(TYPE r2) @(a |> TYPE co1) @b of
          UnsafeRefl (co2 :: (a |> TYPE co1) ~# b) ->
            (x |> (GRefl :: a ~# (a |> TYPE co1)) ; co2)

It looks like we can write this in Haskell directly, but we can't:
the representation polymorphism checks defeat us. Note that `x` is a
representation-polymorphic variable. So we must wire it in with a
compulsory unfolding, like other representation-polymorphic primops.

The challenge is that UnsafeEquality is a GADT, and wiring in a GADT
is *hard*: it has a worker separate from its wrapper, with all manner
of complications. (Simon and Richard tried to do this. We nearly wept.)

The solution is documented in Note [Patching magic definitions]. We now
simply look up the UnsafeEquality GADT in the environment, leaving us
only to wire in unsafeCoerce# directly.

Wrinkle: see Note [Always expose compulsory unfoldings] in GHC.Iface.Tidy
-}


-- Postcondition: the returned Ids are in one-to-one correspondence as the
-- input Ids; each returned Id has the same type as the passed-in Id.
-- See Note [Patching magic definitions]
patchMagicDefns :: OrdList (Id,CoreExpr)
                -> DsM (OrdList (Id,CoreExpr))
patchMagicDefns pairs
  -- optimization: check whether we're in a magic module before looking
  -- at all the ids
  = do { is_magic_mod <- moduleHasMagicDefn
       ; if is_magic_mod
         then traverse patchMagicDefn pairs
         else return pairs }

patchMagicDefn :: (Id, CoreExpr) -> DsM (Id, CoreExpr)
patchMagicDefn orig_pair@(orig_id, orig_rhs)
  | Just mk_magic_pair <- lookupUFM magicDefnsEnv (getUnique orig_id)
  = do { magic_pair@(magic_id, _) <- mk_magic_pair orig_id orig_rhs

       -- Patching should not change the Name or the type of the Id
       ; massert (getUnique magic_id == getUnique orig_id)
       ; massert (varType magic_id `eqType` varType orig_id)

       ; return magic_pair }
  | otherwise
  = return orig_pair

magicDefns :: [(KnownKey,    Id -> CoreExpr     -- old Id and RHS
                      -> DsM (Id, CoreExpr) -- new Id and RHS
               )]
magicDefns = [ (unsafeCoercePrimIdKey, mkUnsafeCoercePrimPair) ]

magicDefnsEnv :: UniqFM KnownKey (Id -> CoreExpr -> DsM (Id, CoreExpr))
magicDefnsEnv = listToUFM magicDefns

-- | Find if the current module defines any magic names
moduleHasMagicDefn :: DsM Bool
moduleHasMagicDefn = do
  env      <- getGblEnv
  this_mod <- getModule
  -- If module -fdefines-known-key-names, look for the magic names in scope and
  -- check if this module is the magic name's module. If module doesn't
  -- -fdefines-known-key-names, it certainly doesn't define magic names.
  kksource <- dsGetKnownKeySource
  case kksource of
    KES_FromModule {} -> return False
    kes@KES_InScope{} -> do
      let definesMagicName magicKey = do
            mb_res <- lookupKnownKeyName magicKey kes
            case mb_res of
              Succeeded name -> return (nameModule name == this_mod)
              Failed _ -> return False
      dfns_magic <- setEnvs (ds_if_env env) $
        mapM (definesMagicName . fst) magicDefns
      pure $ any id dfns_magic

mkUnsafeCoercePrimPair :: Id -> CoreExpr -> DsM (Id, CoreExpr)
-- See Note [Wiring in unsafeCoerce#] for the defn we are creating here
mkUnsafeCoercePrimPair _old_id old_expr
  = do { unsafe_equality_proof_id <- dsLookupKnownKeyId unsafeEqualityProofIdKey
       ; unsafe_equality_tc       <- dsLookupKnownKeyTyCon unsafeEqualityTyConKey
       ; unsafeCoercePrimName     <- dsLookupKnownKeyName unsafeCoercePrimIdKey

       ; let [unsafe_refl_data_con] = tyConDataCons unsafe_equality_tc

             rhs = mkLams [ runtimeRep1TyVar, runtimeRep2TyVar
                          , openAlphaTyVar, openBetaTyVar
                          , x ] $
                   mkSingleAltCase scrut1
                                   (mkWildValBinder ManyTy scrut1_ty)
                                   (DataAlt unsafe_refl_data_con)
                                   [rr_cv] $
                   mkSingleAltCase scrut2
                                   (mkWildValBinder ManyTy scrut2_ty)
                                   (DataAlt unsafe_refl_data_con)
                                   [ab_cv] $
                   Var x `mkCast` x_co

             [x, rr_cv, ab_cv] = mkTemplateLocals
               [ openAlphaTy -- x :: a
               , rr_cv_ty    -- rr_cv :: r1 ~# r2
               , ab_cv_ty    -- ab_cv :: (alpha |> alpha_co ~# beta)
               ]

             -- Returns (scrutinee, scrutinee type, type of covar in AltCon)
             unsafe_equality k a b
               = ( mkTyApps (Var unsafe_equality_proof_id) [k,b,a]
                 , mkTyConApp unsafe_equality_tc [k,b,a]
                 , mkNomEqPred a b
                 )
             -- NB: UnsafeRefl :: (b ~# a) -> UnsafeEquality a b, so we have to
             -- carefully swap the arguments above

             (scrut1, scrut1_ty, rr_cv_ty) = unsafe_equality runtimeRepTy
                                                             runtimeRep1Ty
                                                             runtimeRep2Ty
             (scrut2, scrut2_ty, ab_cv_ty) = unsafe_equality (mkTYPEapp runtimeRep2Ty)
                                                             (openAlphaTy `mkCastTy` alpha_co)
                                                             openBetaTy

             -- alpha_co :: TYPE r1 ~# TYPE r2
             -- alpha_co = TYPE rr_cv
             alpha_co = mkTyConAppCo Nominal tYPETyCon [mkCoVarCo rr_cv]

             -- x_co :: alpha ~R# beta
             x_co = mkGReflMCo Representational openAlphaTy alpha_co `mkTransCo`
                    mkSubCo (mkCoVarCo ab_cv)


             info = noCafIdInfo `setInlinePragInfo` alwaysInlinePragma
                                `setUnfoldingInfo` mkCompulsoryUnfolding rhs
                                `setArityInfo`     arity

             ty = mkSpecForAllTys [(unmatchableDataConTy, tv)
                                  | tv <- [runtimeRep1TyVar, runtimeRep2TyVar
                                          , openAlphaTyVar, openBetaTyVar]] $
                  mkVisFunTyManyU openAlphaTy openBetaTy

             arity = 1

             concs = mkRepPolyIdConcreteTyVars
                     [((mkTyVarTy openAlphaTyVar, mkArgPos 1 Top), runtimeRep1TyVar)]
                     unsafeCoercePrimName

             id   = mkExportedLocalId (RepPolyId concs) unsafeCoercePrimName ty `setIdInfo` info
       ; return (id, old_expr) }
