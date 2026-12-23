-- | Shared and private desugaring, pattern-match coverage scanning, and
-- source-location helpers for totality checking.
module GHC.Tc.Gen.Totality.Scan
  ( SharedDesugar (..)
  , enableSharedPmcFlags
  , filterUserDsMessages
  , compareTopBinding
  , collectTopBindings
  , bindingCallees
  , enablePmcFlags
  , prepareSharedDesugar
  , needsPrivateDesugar
  , completeMatchNames
  , BindScan (..)
  , scanBindForTotality
  , totalitySimpleOpt
  , desugarBinding
  , desugarEvBinds
  , incompleteReason
  , enableDepMatchPmc
  , hasNoExpr
  , occurrenceSpan
  ) where

import GHC.Prelude

import GHC.Builtin.KnownKeys (patErrorIdKey)
import GHC.Builtin.WiredIn.Types
  ( consDataConName, listTyConName, nilDataConName, tupleDataCon, tupleTyCon )
import GHC.Core (Alt (..), Bind (..), CoreExpr, Expr (..), bindersOf, flattenBinds)
import GHC.Core.Dependent (hasExistentialExpr, hasNativeDependentExpr)
import GHC.Core.FVs (exprSomeFreeVarsList)
import GHC.Core.Positivity (compareSpanAndName)
import GHC.Core.SimpleOpt (SimpleOpts (so_eta_red), simpleOptExpr)
import GHC.Core.TyCo.FVs (coVarsOfCo, coVarsOfType)
import GHC.Core.TyCo.Rep (Coercion, Type)
import GHC.Core.TyCon (tyConName, tyConSingleDataCon_maybe)
import GHC.Core.DataCon (dataConName, dataConTyCon)
import GHC.Core.ConLike (ConLike (..))
import GHC.Data.Bag (bagToList, filterBag)
import GHC.Data.OrdList (fromOL)
import GHC.Driver.Config (initSimpleOpts)
import GHC.Driver.DynFlags
  ( DynFlags, GeneralFlag (Opt_EnableRewriteRules, Opt_Hpc), WarningFlag (..)
  , gopt, gopt_unset, wopt, wopt_set, wopt_unset )
import GHC.Driver.Env (HscEnv (..))
import GHC.Hs
import GHC.HsToCore.Binds (dsEvBinds, dsTopLHsBinds)
import GHC.HsToCore.Errors.Types (DsMessage (..), ExhaustivityCheckType (..))
import GHC.HsToCore.Monad (initDs)
import GHC.HsToCore.Pmc.Ppr (pprUncovered)
import GHC.HsToCore.Pmc.Utils (exhaustive)
import GHC.HsToCore.Types (DsGblEnv (..))
import GHC.Tc.Gen.Totality.Types (BindingCore (..), TopBinding (..), TotalityReason (..), largeProjection)
import GHC.Tc.Types (TcGblEnv (..))
import GHC.Tc.Types.Evidence (HsWrapper, TcEvBinds)
import GHC.Tc.Utils.Monad (updGblEnv)
import GHC.Types.Basic (DoPmc (..), Origin (..), requiresPMC)
import GHC.Types.CompleteMatch (CompleteMatchX (..), CompleteMatches)
import GHC.Types.Error
  ( Messages, MsgEnvelope (..), getMessages, isIntrinsicErrorMessage, mkMessages )
import GHC.Types.Id (Id, idName)
import GHC.Types.Name (Name, getOccName, isDerivedOccName, nameModule_maybe, nameSrcSpan)
import GHC.Types.Name.Env (lookupNameEnv, mkNameEnv)
import GHC.Types.Name.Set (NameSet, elemNameSet, emptyNameSet, mkNameSet)
import GHC.Types.SrcLoc (GenLocated (..), SrcSpan, isGeneratedSrcSpan, leftmost_smallest, unLoc)
import GHC.Types.Unique (hasKey)
import GHC.Types.Unique.DSet (uniqDSetToList)
import GHC.Types.Var (Var, isId, isLocalVar, varType)
import GHC.Types.Var.Set
  ( VarSet, delVarSetList, elemVarSet, emptyVarSet, unionVarSet, unitVarSet )
import GHC.Unit.Module (Module)
import GHC.Utils.Outputable (text)

import Data.Data (Data, cast, gmapQ, gmapT)
import Data.Foldable (toList)
import Data.List (sortBy)
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe, maybeToList)

-- | Pre-desugared Core and desugarer diagnostics from the module's main
-- desugaring pass. See Note [Sharing desugaring with totality checking] in GHC.Tc.Gen.Totality.
data SharedDesugar = SharedDesugar
  { sd_binds               :: ![(Id, CoreExpr)]
  , sd_msgs                :: !(Messages DsMessage)
  , sd_skip_pmc_incomplete :: !Bool
  }

-- | Enable the four exhaustiveness warning flags for a shared desugar pass
-- without altering rewrite rules or HPC instrumentation.
-- See Note [Sharing desugaring with totality checking] in GHC.Tc.Gen.Totality.
enableSharedPmcFlags :: DynFlags -> DynFlags
enableSharedPmcFlags dflags =
  foldl' wopt_set dflags
    [ Opt_WarnIncompletePatterns
    , Opt_WarnIncompleteUniPatterns
    , Opt_WarnIncompleteRecordSelectors
    , Opt_WarnIncompletePatternsRecUpd
    ]

-- | Remove exhaustiveness warnings that were only enabled for the shared
-- totality pass, preserving every diagnostic the user requested.
-- See Note [Sharing desugaring with totality checking] in GHC.Tc.Gen.Totality.
filterUserDsMessages :: DynFlags -> Messages DsMessage -> Messages DsMessage
filterUserDsMessages orig_dflags =
  mkMessages . filterBag keep . getMessages
  where
    had_any_pmc = any (`wopt` orig_dflags)
      [ Opt_WarnIncompletePatterns
      , Opt_WarnIncompleteUniPatterns
      , Opt_WarnIncompletePatternsRecUpd
      , Opt_WarnOverlappingPatterns
      , Opt_WarnIncompleteRecordSelectors
      ]
    keep env = case errMsgDiagnostic env of
      DsNonExhaustivePatterns _ (ExhaustivityCheckType (Just flg)) _ _ _ ->
        wopt flg orig_dflags
      DsIncompleteRecordSelector {} ->
        wopt Opt_WarnIncompleteRecordSelectors orig_dflags
      DsMaxPmCheckModelsReached {} ->
        had_any_pmc
      _ -> True

-- | Order top-level bindings deterministically by source span and name.
compareTopBinding :: TopBinding -> TopBinding -> Ordering
compareTopBinding a b =
  compareSpanAndName (tbSpan a) (tbName a) (tbSpan b) (tbName b)

-- | Collect the top-level bindings of this module, user-written or not,
-- including dictionary functions, instance methods, and default methods.
-- See Note [Totality of class instances and methods] in GHC.Tc.Gen.Totality.Dict.
collectTopBindings :: Module -> LHsBinds GhcTc -> [TopBinding]
collectTopBindings this_mod binds = concatMap top binds
  where
    -- Instance methods ($c...) and superclass bindings ($cp...) carry internal
    -- local names (nameModule_maybe == Nothing); keep them alongside external
    -- bindings of this module.
    local nm = case nameModule_maybe nm of
      Just m  -> m == this_mod
      Nothing -> True

    mk poly loc outer = TopBinding
      { tbPolyId    = poly
      , tbName      = idName poly
      , tbSpan      = loc
      , tbOuterBind = Just outer
      , tbUser      = not (isDerivedOccName (getOccName (idName poly)))
                        && not (isGeneratedSrcSpan (nameSrcSpan (idName poly)))
                        && not (isGeneratedSrcSpan loc)
      }

    top lbind@(L loc bind) = case bind of
      XHsBindsLR abs_b@(AbsBinds { abs_exports = exports, abs_binds = inner_binds }) ->
        let mono_to_abe = mkNameEnv
              [ (idName (abe_mono abe), abe)
              | abe <- exports
              , local (idName (abe_poly abe))
              ]
            from_inner = concatMap (innerTop lbind loc abs_b mono_to_abe) inner_binds
            covered    = mkNameSet (map tbName from_inner)
            -- Dictionary functions, superclass bindings, and VarBind-backed
            -- exports do not wrap a FunBind/PatBind directly.
            from_exports =
              [ mk (abe_poly abe) (locA loc)
                   (L loc (XHsBindsLR (abs_b { abs_exports = [abe] })))
              | abe <- exports
              , local (idName (abe_poly abe))
              , not (idName (abe_poly abe) `elemNameSet` covered)
              ]
        in from_inner ++ from_exports
      VarBind { var_id = poly }
        | local (idName poly) -> [mk poly (locA loc) lbind]
      FunBind { fun_id = L _ poly }
        | local (idName poly) -> [mk poly (locA loc) lbind]
      PatBind { pat_lhs = lhs } ->
        [ mk bndr (locA loc) lbind
        | bndr <- collectPatBinders CollNoDictBinders lhs
        , local (idName bndr)
        ]
      _ -> []

    -- Each export of an AbsBinds is desugared alone, so that the other
    -- members become local nodes. See Note [Totality of desugared Core] in GHC.Tc.Gen.Totality.Walk.
    innerTop outer_lbind outer_loc abs_b mono_to_abe (L inner_loc inner) = case inner of
      FunBind { fun_id = L _ mono }
        | Just abe <- lookupNameEnv mono_to_abe (idName mono) ->
            [ mk (abe_poly abe) (locA inner_loc)
                 (L outer_loc (XHsBindsLR (abs_b { abs_exports = [abe] }))) ]
      PatBind { pat_lhs = lhs } ->
        [ mk poly (locA inner_loc) outer_lbind
        | bndr <- collectPatBinders CollNoDictBinders lhs
        , Just (ABE { abe_poly = poly }) <- [lookupNameEnv mono_to_abe (idName bndr)]
        ]
      _ -> []

-- | The top-level bindings of this module that a binding's Core refers to.
bindingCallees :: NameSet -> BindingCore -> [Name]
bindingCallees top_set bc =
  [ nm
  | (_, rhs) <- bc_pairs bc
  , v <- exprSomeFreeVarsList isId rhs
  , let nm = idName v
  , nm `elemNameSet` top_set
  ]

-- | Enable pattern-match exhaustiveness checks in a local 'DynFlags' copy.
-- Disable rewrite rules so list literals desugar to constructors rather than
-- @build@ at @-O1@/@-O2@, and unset overlap and redundant-bang warnings that
-- totality checking ignores. See Note [Advisory totality report] in GHC.Tc.Gen.Totality.
enablePmcFlags :: DynFlags -> DynFlags
enablePmcFlags dflags =
  foldl' wopt_set
    (foldl' wopt_unset (gopt_unset (gopt_unset dflags Opt_Hpc) Opt_EnableRewriteRules)
       [ Opt_WarnOverlappingPatterns
       , Opt_WarnRedundantBangPatterns ])
    [ Opt_WarnIncompletePatterns
    , Opt_WarnIncompleteUniPatterns
    , Opt_WarnIncompleteRecordSelectors
    , Opt_WarnIncompletePatternsRecUpd ]

-- | Prepare a fast lookup from 'TopBinding' to a reused 'BindingCore' from
-- the module's shared desugaring pass, returning 'Nothing' for any binding
-- that must fall back to private 'desugarBinding'.
-- See Note [Sharing desugaring with totality checking] in GHC.Tc.Gen.Totality.
prepareSharedDesugar
  :: DynFlags
  -> DynFlags
  -> SimpleOpts
  -> NameSet
  -> Bool
  -> NameSet
  -> SharedDesugar
  -> TopBinding
  -> Maybe BindingCore
prepareSharedDesugar dflags pmc_dflags opts top_set has_local_complete complete_names sd =
  \tb -> case tbOuterBind tb of
    Nothing -> Nothing
    Just outer
      | not shared_usable -> Nothing
      | otherwise -> case lookupNameEnv sd_pair_env (tbName tb) of
          Just (b, rhs)
            | all (\v -> not (idName v `elemNameSet` sd_extra_set))
                  (exprSomeFreeVarsList isId rhs)
            , let scan = scanBindForTotality True pmc_dflags complete_names outer
            , not (needsPrivateDesugar dflags scan) ->
                Just BindingCore
                  { bc_coverage = Nothing
                  , bc_checked  = not (bs_has_pat_error scan) && bs_all_checked scan
                  , bc_pairs    = [(b, totalitySimpleOpt opts rhs)]
                  , bc_large_step = usesLargeProjection rhs
                  }
          _ -> Nothing
  where
    all_ms        = bagToList (getMessages (sd_msgs sd))
    has_err       = any isIntrinsicErrorMessage all_ms
    has_inc       = sd_skip_pmc_incomplete sd
                    || any (isJust . incompleteReason . errMsgDiagnostic) all_ms
    -- Disable shared desugar whenever any incomplete-pattern diagnostic exists
    -- in the module (avoiding LINE-pragma span redirection) or whenever the
    -- module defines a local COMPLETE pragma.
    shared_usable =
      not has_err
      && not has_inc
      && not has_local_complete
      && not (gopt Opt_Hpc dflags)
    sd_pair_env   = mkNameEnv [ (idName b, (b, rhs)) | (b, rhs) <- sd_binds sd ]
    sd_extra_set  = mkNameSet
      [ idName b
      | (b, _) <- sd_binds sd
      , not (idName b `elemNameSet` top_set)
      ]

-- | Does this binding need the private settings even when the shared
-- desugaring of the module had no coverage failures?
needsPrivateDesugar :: DynFlags -> BindScan -> Bool
needsPrivateDesugar dflags scan =
  (gopt Opt_EnableRewriteRules dflags && bs_list_rewrite scan) || bs_uses_complete scan

-- | Collect all constructor and result TyCon names referenced by @COMPLETE@
-- pragmas in scope.
completeMatchNames :: CompleteMatches -> NameSet
completeMatchNames cms = mkNameSet $ concat
  [ uniqDSetToList (cmConLikes cm) ++ maybeToList (cmResultTyCon cm)
  | cm <- cms
  ]

-- | Summary of a single direct traversal over a typechecked binding, replacing
-- separate generic SYB walks for list-literal rewrite detection, @COMPLETE@
-- pragma sensitivity, explicit @patError@ calls, and match coverage status.
-- See Note [Sharing desugaring with totality checking] in GHC.Tc.Gen.Totality.
data BindScan = BindScan
  { bs_list_rewrite  :: !Bool
  , bs_uses_complete :: !Bool
  , bs_has_pat_error :: !Bool
  , bs_all_checked   :: !Bool
  }

-- | Scan a typechecked binding in one direct structural pass without entering
-- types, wrappers, annotations, or evidence bindings.
scanBindForTotality :: Bool -> DynFlags -> NameSet -> LHsBind GhcTc -> BindScan
scanBindForTotality skip_pmc_checked dflags complete_names =
  goLBind (BindScan False False False True)
  where
    goLBind :: BindScan -> LHsBind GhcTc -> BindScan
    goLBind !acc (L _ bind) = goBind acc bind

    goBind :: BindScan -> HsBind GhcTc -> BindScan
    goBind !acc bind = case bind of
      FunBind { fun_matches = mg } -> goMG goLExpr acc mg
      PatBind { pat_lhs = lhs, pat_rhs = grhss } ->
        goGRHSs goLExpr (goLPat acc lhs) grhss
      VarBind { var_rhs = rhs } -> goLExpr acc rhs
      PatSynBind {} -> acc
      XHsBindsLR (AbsBinds { abs_binds = bs }) -> foldl' goLBind acc bs

    goLocalBinds :: BindScan -> LHsLocalBinds GhcTc -> BindScan
    goLocalBinds !acc (L _ lb) = case lb of
      EmptyLocalBinds {} -> acc
      HsValBinds _ vb -> case vb of
        XValBindsLR (HsVBG grps _) ->
          foldl' (\a (_, bs) -> foldl' goLBind a bs) acc grps
        ValBinds _ vbs ->
          foldl' (\a v -> case v of VbBind b -> goLBind a b; VbSig {} -> a) acc vbs
      HsIPBinds _ (IPBinds _ ip_binds) ->
        foldl' (\a (L _ (IPBind _ _ rhs)) -> goLExpr a rhs) acc ip_binds

    goMG :: (BindScan -> body -> BindScan) -> BindScan -> MatchGroup GhcTc body -> BindScan
    goMG goBody !acc (MG { mg_ext = MatchGroupTc { mg_origin = origin }, mg_alts = L _ alts }) =
      let ok = bs_all_checked acc && originChecked origin && all (exhaustive dflags . m_ctxt . unLoc) alts
          acc1 = acc { bs_all_checked = ok }
      in foldl' (goMatch goBody) acc1 alts

    originChecked (Generated _ SkipPmc) = skip_pmc_checked
    originChecked origin                = requiresPMC origin

    goMatch :: (BindScan -> body -> BindScan) -> BindScan -> LMatch GhcTc body -> BindScan
    goMatch goBody !acc (L _ (Match { m_pats = L _ pats, m_grhss = grhss })) =
      goGRHSs goBody (foldl' goLPat acc pats) grhss

    goGRHSs :: (BindScan -> body -> BindScan) -> BindScan -> GRHSs GhcTc body -> BindScan
    goGRHSs goBody !acc (GRHSs _ grhss local_binds) =
      let acc1 = foldl' (goGRHS goBody) acc grhss
      in goLocalBinds acc1 local_binds

    goGRHS :: (BindScan -> body -> BindScan) -> BindScan -> LGRHS GhcTc body -> BindScan
    goGRHS goBody !acc (L _ (GRHS _ guards body)) =
      goBody (foldl' (goLStmt goLExpr) acc guards) body

    goLStmt :: (BindScan -> body -> BindScan) -> BindScan -> LStmt GhcTc body -> BindScan
    goLStmt goBody !acc (L _ stmt) = case stmt of
      LastStmt _ body _ ret ->
        goSyntaxExpr (goBody acc body) ret
      BindStmt (XBindStmtTc { xbstc_bindOp = bind_op, xbstc_failOp = fail_op }) pat body ->
        let acc1 = acc { bs_all_checked = bs_all_checked acc && isSimpleIrrefutablePat (unLoc pat) }
            acc2 = goBody (goLPat acc1 pat) body
            acc3 = goSyntaxExpr acc2 bind_op
        in maybe acc3 (goSyntaxExpr acc3) fail_op
      BodyStmt _ body seq_op guard_op ->
        goSyntaxExpr (goSyntaxExpr (goBody acc body) seq_op) guard_op
      LetStmt _ binds -> goLocalBinds acc binds
      ParStmt _ blocks mzip_op bind_op ->
        let acc1 = foldl' (\a (ParStmtBlock _ stmts _ ret_op) ->
                             goSyntaxExpr (foldl' (goLStmt goLExpr) a stmts) ret_op)
                          acc (toList blocks)
        in goSyntaxExpr (goExpr acc1 mzip_op) bind_op
      TransStmt { trS_stmts = stmts, trS_using = using, trS_by = mb_by
                , trS_ret = ret, trS_bind = bind, trS_fmap = fmap_e } ->
        let acc1 = foldl' (goLStmt goLExpr) acc stmts
            acc2 = goLExpr acc1 using
            acc3 = maybe acc2 (goLExpr acc2) mb_by
        in goExpr (goSyntaxExpr (goSyntaxExpr acc3 ret) bind) fmap_e
      RecStmt { recS_stmts = L _ stmts
              , recS_ret_fn = ret, recS_mfix_fn = mfix, recS_bind_fn = bind
              , recS_ext = RecStmtTc { recS_later_rets = lrs, recS_rec_rets = rrs } } ->
        let acc1 = foldl' (goLStmt goBody) acc stmts
            acc2 = foldl' goExpr (foldl' goExpr acc1 lrs) rrs
        in goSyntaxExpr (goSyntaxExpr (goSyntaxExpr acc2 ret) mfix) bind
      XStmtLR (ApplicativeStmt _ args mb_join) ->
        let acc1 = foldl' goAppArg acc args
        in maybe acc1 (goSyntaxExpr acc1) mb_join
      where
        goAppArg !a (op, arg) =
          let a1 = goSyntaxExpr a op
          in case arg of
               ApplicativeArgOne { xarg_app_arg_one = mb_fail, app_arg_pattern = pat, arg_expr = rhs } ->
                 let a2 = a1 { bs_all_checked = bs_all_checked a1 && isSimpleIrrefutablePat (unLoc pat) }
                     a3 = goLExpr (goLPat a2 pat) rhs
                 in maybe a3 (goSyntaxExpr a3) mb_fail
               ApplicativeArgMany { app_stmts = stmts, final_expr = fe, bv_pattern = pat } ->
                 goLPat (goExpr (foldl' (goLStmt goLExpr) a1 stmts) fe) pat

    goSyntaxExpr :: BindScan -> SyntaxExpr GhcTc -> BindScan
    goSyntaxExpr !acc (SyntaxExprTc { syn_expr = e }) = goExpr acc e
    goSyntaxExpr !acc NoSyntaxExprTc                  = acc

    goOverLit :: BindScan -> HsOverLit GhcTc -> BindScan
    goOverLit !acc (OverLit { ol_ext = OverLitTc { ol_witness = e } }) = goExpr acc e

    goLExpr :: BindScan -> LHsExpr GhcTc -> BindScan
    goLExpr !acc (L _ e) = goExpr acc e

    goExpr :: BindScan -> HsExpr GhcTc -> BindScan
    goExpr !acc expr = case expr of
      HsVar _ (L _ v)
        | v `hasKey` patErrorIdKey -> acc { bs_has_pat_error = True }
        | otherwise                -> acc
      HsOverLit _ ol               -> goOverLit acc ol
      HsLit {}                     -> acc
      HsQualLit {}                 -> acc
      HsLam _ _ mg                 -> goMG goLExpr acc mg
      HsApp _ e1 e2                -> goLExpr (goLExpr acc e1) e2
      HsAppType _ e _              -> goLExpr acc e
      NegApp _ e neg_op            -> goSyntaxExpr (goLExpr acc e) neg_op
      HsPar _ e                    -> goLExpr acc e
      ExplicitTuple _ args _       ->
        foldl' (\a arg -> case arg of Present _ e -> goLExpr a e; Missing {} -> a) acc args
      ExplicitSum _ _ _ e          -> goLExpr acc e
      HsCase _ scrut mg            -> goMG goLExpr (goLExpr acc scrut) mg
      HsIf _ p t e                 -> goLExpr (goLExpr (goLExpr acc p) t) e
      HsMultiIf _ grhss            -> foldl' (goGRHS goLExpr) acc (toList grhss)
      HsLet _ binds body           -> goLExpr (goLocalBinds acc binds) body
      HsDo _ flavour (L _ stmts) ->
        let acc1 = case flavour of
              ListComp -> acc { bs_list_rewrite = True }
              _        -> acc
        in foldl' (goLStmt goLExpr) acc1 stmts
      ExplicitList _ es ->
        foldl' goLExpr (acc { bs_list_rewrite = True }) es
      RecordCon { rcon_ext = con_e, rcon_flds = flds } ->
        foldl' (\a (L _ fld) -> goLExpr a (hfbRHS fld)) (goExpr acc con_e) (rec_flds flds)
      ExprWithTySig _ e _          -> goLExpr acc e
      ArithSeq _ mb_from info ->
        let acc1 = maybe acc (goSyntaxExpr acc) mb_from
        in case info of
             From e1             -> goLExpr acc1 e1
             FromThen e1 e2      -> goLExpr (goLExpr acc1 e1) e2
             FromTo e1 e2        -> goLExpr (goLExpr acc1 e1) e2
             FromThenTo e1 e2 e3 -> goLExpr (goLExpr (goLExpr acc1 e1) e2) e3
      HsTypedBracket _ e           -> goLExpr acc e
      HsUntypedBracket {}          -> acc
      HsTypedSplice {}             -> acc
      HsProc _ pat cmd_top         -> goLCmdTop (goLPat acc pat) cmd_top
      HsStatic _ e                 -> goLExpr acc e
      HsPragE _ _ e                -> goLExpr acc e
      HsHole {}                    -> acc
      XExpr xe -> case xe of
        WrapExpr _ e                           -> goExpr acc e
        ExpandedThingTc (HSE _ e)              -> goLExpr acc e
        RetainedAppTc _ _ f a                  -> goLExpr (goLExpr acc f) a
        NativeExistsPack _ _ p                 -> goLExpr acc p
        NativeExistsUnpack _ _ _ p b           -> goLExpr (goLExpr acc p) b
        NativeExistsQualUnpack _ _ _ _ p b     -> goLExpr (goLExpr acc p) b
        NativeCaseAlias s _ _ _ b              -> goLExpr (goLExpr acc s) b
        NativeLetAlias r _ _ _ _ b             -> goLExpr (goLExpr acc r) b
        ConLikeTc {}                           -> acc
        HsTick _ e                             -> goLExpr acc e
        HsBinTick _ _ e                        -> goLExpr acc e
        HsRecSelTc {}                          -> acc
        -- See Note [Stand-in for a reused definition] in GHC.Hs.Expr.
        ReusedDefinitionTc _ facts             -> BindScan
          { bs_list_rewrite  = bs_list_rewrite acc || sf_list_rewrite facts
          , bs_uses_complete = bs_uses_complete acc || sf_uses_complete facts
          , bs_has_pat_error = bs_has_pat_error acc || sf_has_pat_error facts
          , bs_all_checked   = bs_all_checked acc && sf_all_checked facts }
      HsOverLabel x _              -> dataConCantHappen x
      HsIPVar x _                  -> dataConCantHappen x
      OpApp x _ _ _                -> dataConCantHappen x
      SectionL x _ _               -> dataConCantHappen x
      SectionR x _ _               -> dataConCantHappen x
      RecordUpd x _ _              -> dataConCantHappen x
      HsGetField x _ _             -> dataConCantHappen x
      HsProjection x _             -> dataConCantHappen x
      HsUntypedSplice x _          -> dataConCantHappen x
      HsEmbTy x _                  -> dataConCantHappen x
      HsStar x                     -> dataConCantHappen x
      HsForAll x _ _               -> dataConCantHappen x
      HsQual x _ _                 -> dataConCantHappen x
      HsFunArr x _ _ _             -> dataConCantHappen x

    goLCmdTop :: BindScan -> LHsCmdTop GhcTc -> BindScan
    goLCmdTop !acc (L _ (HsCmdTop _ cmd)) = goLCmd acc cmd

    goLCmd :: BindScan -> LHsCmd GhcTc -> BindScan
    goLCmd !acc (L _ cmd) = goCmd acc cmd

    goCmd :: BindScan -> HsCmd GhcTc -> BindScan
    goCmd !acc cmd = case cmd of
      HsCmdArrApp _ e1 e2 _ _  -> goLExpr (goLExpr acc e1) e2
      HsCmdArrForm _ op _ cmds -> foldl' goLCmdTop (goLExpr acc op) cmds
      HsCmdApp _ c e           -> goLExpr (goLCmd acc c) e
      HsCmdLam _ _ mg          -> goMG goLCmd acc mg
      HsCmdPar _ c             -> goLCmd acc c
      HsCmdCase _ scrut mg     -> goMG goLCmd (goLExpr acc scrut) mg
      HsCmdIf _ cond_op p t e  -> goLCmd (goLCmd (goLExpr (goSyntaxExpr acc cond_op) p) t) e
      HsCmdLet _ binds c       -> goLCmd (goLocalBinds acc binds) c
      HsCmdDo _ (L _ stmts)    -> foldl' (goLStmt goLCmd) acc stmts
      XCmd (HsWrap _ c)        -> goCmd acc c

    goLPat :: BindScan -> LPat GhcTc -> BindScan
    goLPat !acc (L _ p) = goPat acc p

    goPat :: BindScan -> Pat GhcTc -> BindScan
    goPat !acc pat =
      let acc1 = if bs_uses_complete acc
                   then acc
                   else acc { bs_uses_complete = patUsesComplete pat }
      in case pat of
        WildPat {}                  -> acc1
        VarPat {}                   -> acc1
        LitPat {}                   -> acc1
        QualLitPat {}               -> acc1
        SplicePat {}                -> acc1
        InvisPat {}                 -> acc1
        EmbTyPat {}                 -> acc1
        LazyPat _ p                 -> goLPat acc1 p
        AsPat _ _ p                 -> goLPat acc1 p
        ParPat _ p                  -> goLPat acc1 p
        BangPat _ p                 -> goLPat acc1 p
        SumPat _ p _ _              -> goLPat acc1 p
        SigPat _ p _                -> goLPat acc1 p
        ModifiedPat _ _ p           -> goLPat acc1 p
        ListPat _ ps                -> foldl' goLPat acc1 ps
        TuplePat _ ps _             -> foldl' goLPat acc1 ps
        OrPat _ ps                  -> foldl' goLPat acc1 (toList ps)
        ConPat { pat_args = args }  -> foldl' goLPat acc1 (hsConPatArgs args)
        ViewPat _ e p               -> goLPat (goLExpr acc1 e) p
        NPat _ (L _ ol) mb_neg eq_op ->
          let a1 = goOverLit acc1 ol
              a2 = maybe a1 (goSyntaxExpr a1) mb_neg
          in goSyntaxExpr a2 eq_op
        NPlusKPat _ _ (L _ ol1) ol2 ge_op minus_op ->
          goSyntaxExpr (goSyntaxExpr (goOverLit (goOverLit acc1 ol1) ol2) ge_op) minus_op
        XPat (CoPat _ p _)          -> goPat acc1 p
        XPat (ExpansionPat _ p)     -> goPat acc1 p
        XPat (NativeExistsPat _ _ _ _ p) -> goPat acc1 p

    patUsesComplete :: Pat GhcTc -> Bool
    patUsesComplete pat = case pat of
      ConPat { pat_con = L _ con } -> conUsesComplete con
      ListPat {} ->
        listTyConName `elemNameSet` complete_names
          || nilDataConName `elemNameSet` complete_names
          || consDataConName `elemNameSet` complete_names
      TuplePat _ pats boxity ->
        let arity = length pats
        in tyConName (tupleTyCon boxity arity) `elemNameSet` complete_names
             || dataConName (tupleDataCon boxity arity) `elemNameSet` complete_names
      SumPat {}    -> True
      NPat {}      -> True
      NPlusKPat {} -> True
      LitPat {}    -> True
      ViewPat {}   -> True
      SplicePat {} -> True
      _            -> False

    conUsesComplete (PatSynCon {})   = True
    conUsesComplete (RealDataCon dc) =
      dataConName dc `elemNameSet` complete_names
        || tyConName (dataConTyCon dc) `elemNameSet` complete_names

    -- Reject refutable patterns in do/ApplicativeDo bind statements so that
    -- monadic pattern failure (patError) is never suppressed by we_checked.
    -- Single-constructor algebraic data constructors and tuples whose
    -- subpatterns are irrefutable cannot fail.
    isSimpleIrrefutablePat :: Pat GhcTc -> Bool
    isSimpleIrrefutablePat pat = case pat of
      WildPat {}                       -> True
      VarPat {}                        -> True
      LazyPat {}                       -> True
      ParPat _ p                       -> isSimpleIrrefutablePat (unLoc p)
      BangPat _ p                      -> isSimpleIrrefutablePat (unLoc p)
      AsPat _ _ p                      -> isSimpleIrrefutablePat (unLoc p)
      SigPat _ p _                     -> isSimpleIrrefutablePat (unLoc p)
      ModifiedPat _ _ p                -> isSimpleIrrefutablePat (unLoc p)
      TuplePat _ ps _                  -> all (isSimpleIrrefutablePat . unLoc) ps
      ConPat { pat_con = L _ (RealDataCon dc), pat_args = details }
        | Just dc' <- tyConSingleDataCon_maybe (dataConTyCon dc)
        , dc' == dc -> all (isSimpleIrrefutablePat . unLoc) (hsConPatArgs details)
      XPat (CoPat _ p _)               -> isSimpleIrrefutablePat p
      XPat (ExpansionPat _ p)          -> isSimpleIrrefutablePat p
      XPat (NativeExistsPat _ _ _ _ p) -> isSimpleIrrefutablePat p
      _                                -> False

-- | Simplify non-dependent Core with the simple optimiser while preserving
-- native dependent and existential expressions unchanged.
totalitySimpleOpt :: SimpleOpts -> CoreExpr -> CoreExpr
totalitySimpleOpt opts e
  | hasExistentialExpr e || hasNativeDependentExpr e = e
  | otherwise                                        = simpleOptExpr (opts { so_eta_red = False }) e

-- | Does the expression use a coercion that takes something large out of an
-- equality? The simple optimiser can move such a coercion into a 'UnivCo', which
-- keeps only the variables, so this looks at the Core before the optimiser. GHC also
-- binds steps that nothing uses. They do not count.
-- See Note [Taking something large out of a type] in GHC.Tc.Gen.Totality.
usesLargeProjection :: CoreExpr -> Bool
usesLargeProjection = fst . go
  where
    -- Is there such a coercion, and which local variables are used?
    go :: CoreExpr -> (Bool, VarSet)
    go expr = case expr of
      Var v | isLocalVar v -> (False, unitVarSet v)
            | otherwise    -> none
      Lit _                -> none
      Type ty              -> (False, coVarsOfType ty)
      Coercion co          -> in_co co
      App f a              -> go f `both` go a
      Lam b body           -> bind [b] (go body)
      Let bnd body
        | not (any (`elemVarSet` snd res) bndrs) -> res
        | NonRec _ rhs <- bnd -> go rhs `both` bind bndrs res
        | Rec prs <- bnd      -> bind bndrs (foldr (both . go . snd) res prs)
        where
          res   = go body
          bndrs = bindersOf bnd
      Case scrut b ty alts ->
        (False, coVarsOfType ty) `both` go scrut
          `both` bind [b] (foldr (\(Alt _ bs rhs) -> both (bind bs (go rhs))) none alts)
      Cast e co            -> in_co co `both` go e
      Tick _ e             -> go e
      Pack t1 t2 e         -> (False, coVarsOfType t1 `unionVarSet` coVarsOfType t2) `both` go e
      Unpack tv x p body   -> go p `both` bind [tv, x] (go body)

    none                   = (False, emptyVarSet)
    in_co co               = (largeProjection co, coVarsOfCo co)
    both (l1, u1) (l2, u2) = (l1 || l2, u1 `unionVarSet` u2)
    bind bs (large, used)  =
      (large, foldr (unionVarSet . coVarsOfType . varType) (delVarSetList used bs) bs)

-- | Desugar one binding privately: run the coverage check without COMPLETE
-- pragmas and keep the Core. See Note [Advisory totality report] in GHC.Tc.Gen.Totality and
-- Note [Coverage checking of generated dependent matches].
desugarBinding :: HscEnv -> TcGblEnv -> TopBinding -> IO BindingCore
desugarBinding pmc_hsc_env tcg_env tb = case tbOuterBind tb of
  Nothing ->
    pure BindingCore { bc_coverage = Just UnsupportedBinding, bc_checked = False, bc_pairs = [], bc_large_step = False }
  Just raw_outer -> do
    let outer = enableDepMatchPmc raw_outer
    (msgs, mb_res) <- initDs pmc_hsc_env tcg_env $
      updGblEnv (\env -> env { ds_complete_matches = []
                             , ds_assume_total_args = True })
        (dsTopLHsBinds [outer])
    let dflags   = hsc_dflags pmc_hsc_env
        opts     = initSimpleOpts dflags
        all_ms   = bagToList (getMessages msgs)
        has_err  = any isIntrinsicErrorMessage all_ms
        coverage = listToMaybe (mapMaybe (incompleteReason . errMsgDiagnostic) all_ms)
    pure $ case mb_res of
      Just core | not has_err ->
        let scan = scanBindForTotality False dflags emptyNameSet outer
        in BindingCore
          { bc_coverage = coverage
          , bc_checked  = isNothing coverage && not (bs_has_pat_error scan) && bs_all_checked scan
          , bc_pairs    = [ (b, totalitySimpleOpt opts e) | (b, e) <- fromOL core ]
          , bc_large_step = any (usesLargeProjection . snd) (fromOL core)
          }
      _ -> BindingCore { bc_coverage = Just UnsupportedBinding, bc_checked = False, bc_pairs = [], bc_large_step = False }

-- | Desugar the module's top-level evidence bindings privately.
-- See Note [Totality of class instances and methods] in GHC.Tc.Gen.Totality.Dict.
desugarEvBinds :: HscEnv -> TcGblEnv -> IO [((Id, CoreExpr), Bool)]
desugarEvBinds pmc_hsc_env tcg_env = do
  (_, mb_res) <- initDs pmc_hsc_env tcg_env $
    dsEvBinds (tcg_ev_binds tcg_env) pure
  let opts = initSimpleOpts (hsc_dflags pmc_hsc_env)
  pure $ case mb_res of
    Just binds -> [ ((b, totalitySimpleOpt opts e), usesLargeProjection e) | (b, e) <- flattenBinds binds ]
    Nothing    -> []

-- | The coverage reason of a pattern-match checker message.
incompleteReason :: DsMessage -> Maybe TotalityReason
incompleteReason msg = case msg of
  DsNonExhaustivePatterns _ _ _ args nablas -> Just $ MissingCases $ case (args, nablas) of
    ([], _)         -> text "the guards do not cover every case"
    (_, nabla : _)  -> pprUncovered nabla (map fst args)
    _               -> text "an incomplete match"
  DsIncompleteRecordSelector name _ _ -> Just (PartialSelector name)
  DsMaxPmCheckModelsReached {}        -> Just (MissingCases (text "the coverage check gave up"))
  _                                   -> Nothing

{- Note [Coverage checking of generated dependent matches]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The typechecker lowers multi-column dependent equations ('compileDepClauseCols'
in GHC.Tc.Gen.Match) and refined single-constructor splits ('split_second_col'
in GHC.Tc.Gen.Match) into nested @HsCase@ match groups whose 'MatchGroupTc'
carries @Generated OtherExpansion SkipPmc@. Normal compilation marks them
@SkipPmc@ to avoid redundant overlap or inaccessible-code warnings on cloned
rows.

Leaving them @SkipPmc@ in 'desugarBinding' causes two problems for totality:
  1. GHC's pattern-match checker does not run on the generated inner cases,
     and 'discard_warnings_if_skip_pmc' in GHC.HsToCore.Match discards
     warnings inside their bodies.
  2. 'allMatchesChecked' sees @SkipPmc@ and returns @False@, so even a
     genuinely exhaustive dependent match is rejected when desugaring emits an
     unreachable @patError@ failure join point.

In the private copy passed to 'desugarBinding', 'enableDepMatchPmc' rewrites
@Generated reason SkipPmc@ to @Generated reason DoPmc@ on every 'MatchGroupTc'
without touching 'tcg_binds' or normal compilation diagnostics. GHC's real
pattern-match checker then verifies every generated match group for
exhaustiveness:
  * Exhaustive dependent matches (including GADT index contradictions proved
    through closed type families and retained equalities) produce zero
    uncovered cases, so 'allMatchesChecked' succeeds and unreachable
    @patError@ join points are ignored.
  * Incomplete dependent matches produce a 'DsNonExhaustivePatterns' warning
    in the private desugaring pass (at the enclosing source span from
    'getSrcSpanDs'), so they are rejected as 'MissingCases'.
  * 'allMatchesChecked' also checks 'exhaustive' directly (rather than
    'isMatchContextPmChecked', which is True for overlap-only contexts such as
    'StmtCtxt') and rejects bindings that already contain an explicit
    'patError' call in the typechecked AST ('hasExplicitPatError', for example
    an open runtime @Type@ case without a catch-all).
-}

-- | Rewrite @SkipPmc@ to @DoPmc@ on 'MatchGroupTc' nodes inside a binding's
-- private totality copy so generated dependent match trees are checked by
-- GHC's pattern-match checker.
-- See Note [Coverage checking of generated dependent matches].
enableDepMatchPmc :: LHsBind GhcTc -> LHsBind GhcTc
enableDepMatchPmc = go
  where
    go :: Data a => a -> a
    go node
      | Just mg <- cast node :: Maybe MatchGroupTc =
          case mg_origin mg of
            Generated reason SkipPmc ->
              fromMaybe node (cast (mg { mg_origin = Generated reason DoPmc }))
            _ -> node
      | hasNoExpr node = node
      | otherwise = gmapT go node

-- | Parts of a typechecked binding that contain no source expression. The
-- generic walks stop there, because types, renamed subtrees, and evidence are large.
hasNoExpr :: Data a => a -> Bool
hasNoExpr node =
  isJust (cast node :: Maybe Type) || isJust (cast node :: Maybe Coercion)
    || isJust (cast node :: Maybe HsWrapper) || isJust (cast node :: Maybe TcEvBinds)
    || isJust (cast node :: Maybe Var) || isJust (cast node :: Maybe SrcSpan)
    || isJust (cast node :: Maybe (HsExpr GhcRn)) || isJust (cast node :: Maybe (Pat GhcRn))
    || isJust (cast node :: Maybe (LHsWcType GhcRn)) || isJust (cast node :: Maybe (LHsSigWcType GhcRn))
    || isJust (cast node :: Maybe (HsPatSigType GhcRn))

-- | The first source occurrence of a name in a binding.
occurrenceSpan :: Name -> LHsBind GhcTc -> Maybe SrcSpan
occurrenceSpan nm bind = case sortBy leftmost_smallest (go bind) of
  sp : _ -> Just sp
  []     -> Nothing
  where
    go :: Data a => a -> [SrcSpan]
    go node
      | Just (L l e) <- (cast node :: Maybe (LHsExpr GhcTc))
      , Just v <- occVar e
      , sameBinder (idName v) = [locA l]
      | hasNoExpr node = []
      | otherwise = concat (gmapQ go node)

    occVar :: HsExpr GhcTc -> Maybe Id
    occVar (HsVar _ (L _ v))       = Just v
    occVar (XExpr (HsRecSelTc fo)) = Just (unLoc (foLabel fo))
    occVar (XExpr (WrapExpr _ e))  = occVar e
    occVar _                       = Nothing

    -- The monomorphic Id of a binding has another Name than the
    -- polymorphic one, but the same occurrence name and binding site.
    sameBinder v = v == nm || (getOccName v == getOccName nm && nameSrcSpan v == nameSrcSpan nm)
