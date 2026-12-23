{-# LANGUAGE RecordWildCards  #-}
{-# LANGUAGE ViewPatterns #-}
{-# LANGUAGE TypeFamilies     #-}
{-# LANGUAGE MonadComprehensions  #-}
{-# LANGUAGE PartialTypeSignatures #-}

{-# OPTIONS_GHC -Wno-partial-type-signatures   #-}
{-# OPTIONS_GHC -Wno-incomplete-uni-patterns   #-}

{-
(c) The University of Glasgow 2006
(c) The GRASP/AQUA Project, Glasgow University, 1992-1998

-}

-- | Typecheck some @Matches@
module GHC.Tc.Gen.Match
   ( tcFunBindMatches
   , tcCaseMatches, tcExprCaseMatches, tcIndexedCaseMatches, caseDependsOnIndex
   , tcRetainedCase, tcRetainedCaseWithDomain, tcNormaliseRetainedScrutineeDomain
   , tcRetainedCallCase, tcEmptyRetainedScrutinee
   , tcLambdaMatches
   , tcMatches
   , tcOpenImplicitPackage
   , tcOpenImplicitPackageAt
   , tcOpenImplicitPackageWith
   , implicitPayloadType
   , matchesImplicitPayloadPat
   , matchImplicitPayloadPatM
   , tcGRHSNE
   , tcGRHSsPat
   , TcStmtChecker
   , TcExprStmtChecker
   , TcCmdStmtChecker
   , tcStmts
   , tcStmtsAndThen
   , tcDoStmts
   , tcBody
   , tcScopedRuntimeBody, tcCloseRuntimeScope
   , tcDoStmt
   , tcGuardStmt
   , checkArgCounts
   )
where

import GHC.Prelude

import {-# SOURCE #-}   GHC.Tc.Gen.Expr( etaExpandLargeElim, tcSyntaxOp, tcInferRho, tcInferRhoFRRNC
                                       , tcMonoLExprNC, tcExpr
                                       , tcCheckMonoExpr, tcCheckMonoExprNC
                                       , tcCheckPolyExpr, tcPolyLExpr )

import GHC.Rename.Utils ( bindLocalNames, wrapGenSpan, wrapGenSpan'
                        , genLHsVar, genHsApps, genSimpleFunBind, genHsLet, mkExpandedExpr )
import GHC.Tc.Errors.Types
import GHC.Tc.Utils.Monad
import GHC.Tc.Utils.Env
import GHC.Tc.Instance.Family ( tcGetFamInstEnvs, tcLookupDataFamInst_maybe )
import GHC.Tc.Solver ( tcNormaliseWithGivens, tcRewriteFamilyAxioms )
import GHC.Tc.Solver.Monad ( runTcS, runTcSEqualities )
import GHC.Tc.Solver.Solve ( solveSimpleGivens )
import GHC.Tc.Solver.Rewrite ( rewriteFamilyAxioms, rewriteTyConAppArgsNom )
import GHC.Tc.Types.Constraint ( mkGivens )
import GHC.Tc.Types.CtLoc ( ctLocEnv, ctLocLevel, mkGivenLoc )
import GHC.Tc.Zonk.TcType ( zonkId, zonkTcType )
import GHC.Tc.Gen.Pat
import GHC.Tc.Gen.Head( tcCheckId )
import GHC.Tc.Utils.TcMType
import GHC.Tc.Utils.TcType
import GHC.Tc.Gen.Bind
import GHC.Tc.Gen.SourceTable ( sourceTableFamilyAppUse )
import GHC.Tc.Utils.Concrete ( hasFixedRuntimeRep_syntactic )
import GHC.Tc.Utils.Unify
import GHC.Tc.Types.Origin
import GHC.Tc.Types.ErrCtxt( UserTypeCtxt( GenSigCtxt ), pprUserTypeCtxt )
import GHC.Tc.Types.Evidence
import GHC.Rename.Env ( irrefutableConLikeTc )

import GHC.Core.Multiplicity
import GHC.Core.UsageEnv
import GHC.Core.TyCon
import GHC.Core.Termination (isLogicalProofArrow, logicalProofSignature)
import GHC.Core ( Expr(Var, App, Cast, Type), exprToNativeIndex, isNativeIndexedGadtCon
                , liftPromotedNewtypeCo )
import GHC.Core.Dependent ( hasNativeDependentExpr, hasNativeDepFunType )
import GHC.Core.TyCo.Rep ( Type(DepDictTy, DepFunTy, ExistsTy, ForAllTy, FunTy, ft_af, ft_res, TermVarTy, TyConApp)
                         , Coercion(SubCo) )
import GHC.Core.Subst ( extendIdSubstWithClone )
import qualified GHC.Core.TyCo.Subst as Subst
import GHC.Core.Type ( coreFullView, expandTypeSynonyms, isFamFreeTy, isManyTy, isOneTy, splitTyConApp_maybe
                     , anyFreeVarsOfType, typeKind, isNativeIndexFunctionId, isNativeOpaqueValueId
                     , isNativeOpaqueValueType, isNativeIndexType, isNativeClosedIndexType, isStrictRetainedRecordType
                     , isNativeNewtypeId, isNativeNewtypeDomain, nativeNewtypeConTyArgs
                     , isInvisibleForAllTyFlag, isNativeIndexId, nativeIndexDataConTyArgs
                     , isStrictRetainedRecordId, strictRetainedRecordDataConTyArgs
                     , splitFunTy_maybe, nativeCallSpine_maybe, isInferredRetainedBinder
                     , mkCastTy, mkDepFunTyWithVis )
import GHC.Core.Coercion ( CoercionR, MCoercion(MRefl, MCo), mkCoVarCo, mkCoCast, coercionType, isReflCo
                         , mkSymCo, mkSubCo, coercionKind, coercionLKind
                         , mkFunCo, mkFunResCo, mkHomoForAllCos
                         , mkTransCo, mkTyConAppCo, mkNomReflCo, mkRepReflCo, mkDepFunCo, mkDepFunCoWithVis )
import GHC.Core.TyCo.FVs ( tyCoVarsOfCoList )
import GHC.Core.DataCon ( DataCon, dataConCannotMatch, dataConFieldLabels, dataConInStrictRetainedRecord
                        , dataConInstOrigArgTys, promoteDataCon, promotedDataConMatchabilityArgs
                        , retainedRecordWitnessSlots
                        , dataConFullSig, dataConName, dataConOrigArgTys, dataConSourceArity, dataConTyCon, dataConUnivTyVars, dataConWorkId, dataConWrapId
                        , dataConRepArgBinders, dataConWrapId_maybe, isNativeOpaquePlainCon
                        , isNativeIndexedRetainedCon, isVanillaDataCon )
import GHC.Types.FieldLabel ( flSelector )
import GHC.Types.Var ( TerminationMode(..), setVarName, setVarTermMode, tyVarKind, varTermMode )
import GHC.Core.ConLike ( ConLike(RealDataCon) )
import GHC.Core.Predicate ( getClassPredTys_maybe, getEqPredTys_maybe, mkNomEqPred )
import GHC.Core.Reduction ( Reduction(..) )
import GHC.Core.Utils ( applyTypeToArgs, exprType, isEmptyTy, mkLamType )
-- Create chunkified tuple types for monad comprehensions
import GHC.Core.Make.BigTuple

import GHC.Hs

import GHC.Builtin.WiredIn.Types
import GHC.Builtin.WiredIn.Prim

import GHC.Utils.Outputable
import GHC.Utils.Panic
import GHC.Utils.Misc

import GHC.Types.Name
import GHC.Types.Name.Env ( NameEnv, anyNameEnv, mkNameEnv )
import GHC.Types.Name.Reader
import GHC.Types.Name.Set
import GHC.Types.Unique (getUnique)
import GHC.Types.Unique.Set (sizeUniqSet)
import GHC.Types.Id
import GHC.Types.Var ( binderFlag, EvVar, DepFunTyFlag(..), FunTyFlag(FTF_T_T), ExistsTyFlag(ImplicitExists), Specificity(SpecifiedSpec), VarBndr(Bndr), varType, tyVarKind, isCoVar, isTyCoVar, isTyVar, isVisibleFunArg, isInferredForAllTyFlag )
import GHC.Types.Var.Env ( elemVarEnv, emptyVarEnv, extendVarEnv, lookupVarEnv, mkInScopeSetList, unitVarEnv )
import GHC.Types.Var.Set ( elemVarSet, emptyVarSet, extendVarSetList, mkVarSet )
import GHC.Types.SrcLoc
import GHC.Types.Basic( VisArity, RecFlag(NonRecursive), TypeOrKind(TypeLevel), Origin(Generated, FromSource), GenReason(OtherExpansion, DepClauseCoverage, DepClauseMissingOuter, DepClauseForce, DepClauseNewtype, CodataProducer), DoPmc(DoPmc, SkipPmc) )
import GHC.Data.Bag ( Bag, emptyBag, isEmptyBag, listToBag, unionBags )
import GHC.Data.FastString ( fsLit )
import GHC.Data.Pair ( pSnd )
import GHC.Data.Maybe ( MaybeT, catMaybes, fromMaybe, isJust, isNothing, liftMaybeT, runMaybeT )

import qualified GHC.Data.List.NonEmpty as NE
import Data.Data ( Data, cast, gmapQ, gmapT )

import Control.Monad
import Control.Arrow ( second )
import Data.Foldable (toList)
import Data.List (find, nub, nubBy, partition, transpose, zipWith4)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (listToMaybe, mapMaybe, maybeToList)

import qualified GHC.LanguageExtensions as LangExt


{-
************************************************************************
*                                                                      *
\subsection{tcFunBindMatches, tcCaseMatches}
*                                                                      *
************************************************************************

`tcFunBindMatches` typechecks a `[Match]` list which occurs in a
`FunBind`.  The second argument is the name of the function, which
is used in error messages.  It checks that all the equations have the
same number of arguments before using `tcMatches` to do the work.
-}

tcFunBindMatches :: UserTypeCtxt
                 -> Name            -- Function name
                 -> Mult            -- The multiplicity of the binder
                 -> MatchGroup GhcRn (LHsExpr GhcRn)
                 -> [ExpPatType]    -- Scoped skolemised binders
                 -> ExpRhoType      -- Expected type of function; caller
                                    -- has skolemised any outer forall's
                 -> TcM (HsWrapper, MatchGroup GhcTc (LHsExpr GhcTc))
-- See Note [Skolemisation overview] in GHC.Tc.Utils.Unify
tcFunBindMatches ctxt fun_name mult written_matches invis_pat_tys source_exp_ty
  = assertPpr (funBindPrecondition written_matches) (pprMatches written_matches) $
    do  { -- See Note [Eta-expanding Type-valued definitions] in GHC.Tc.Gen.Expr.
          source_matches <- eta_expand_rhs source_exp_ty written_matches
          -- Check that they all have the same no of arguments
        ; source_arity <- checkArgCounts source_matches
        ; (visibility_wrap, matches, exp_ty, arity)
            <- case source_exp_ty of
                 Check ty
                   | not (rhs_has_invis_lam source_matches)
                   , (indices@(_:_), co) <- exposeInvisibleRetained ty -> do
                       alts' <- traverse (traverse (alignInvisibleRetainedPatterns True invis_pat_tys indices))
                                  (mg_alts source_matches)
                       pure ( mkWpCastR co
                            , source_matches { mg_alts = alts' }
                            , mkCheckExpType (coercionLKind co)
                            , source_arity + length indices )
                 _ -> pure (idHsWrapper, source_matches, source_exp_ty, source_arity)
        ; let herald = ExpectedFunTyMatches (NameThing fun_name) source_matches
              tc_matches pat_tys rhs_ty = tcScalingUsage mult $
                do { traceTc "tcFunBindMatches 2" $
                     vcat [ text "ctxt:" <+> pprUserTypeCtxt ctxt
                          , text "arity:" <+> ppr arity
                          , text "invis_pat_tys:" <+> ppr invis_pat_tys
                          , text "pat_tys:" <+> ppr pat_tys
                          , text "rhs_ty:" <+> ppr rhs_ty ]
                   ; let all_pat_tys = invis_pat_tys ++ pat_tys
                   ; prepared <- prepareCodataProducerArgs all_pat_tys matches
                   ; tcFunMatchesWithImplicitPackages mctxt all_pat_tys rhs_ty prepared }
        ; traceTc "tcFunBindMatches 1" (ppr fun_name $$ ppr mult $$ ppr exp_ty $$ ppr arity)

        ; (wrap_fun, r)
             <- case exp_ty of
                  Check ty | not (rhs_has_invis_lam source_matches)
                           , hasRetainedFunTy ty
                    -> tcScalingUsage mult $
                       tcRetainedMatches herald ctxt mctxt arity invis_pat_tys ty (restoreCodataSourceOrigin matches)
                  _ -> matchExpectedFunTys herald ctxt arity exp_ty tc_matches

        ; return (visibility_wrap <.> wrap_fun, r) }
  where
    mctxt  = mkPrefixFunRhs (noLocA fun_name) noAnn

    eta_expand_rhs (Check ty)
                   mg@(MG { mg_alts = L l [L ml m@Match
                     { m_pats = L _ []
                     , m_grhss = grhss@GRHSs { grhssGRHSs = L gl (GRHS x [] (L bl body)) :| []
                                             , grhssLocalBinds = L _ EmptyLocalBinds{} } }] })
      = do { enabled <- xoptM LangExt.DependentTypes
           ; mb_lam <- if enabled then etaExpandLargeElim ty body else pure Nothing
           ; pure $ case mb_lam of
               Nothing  -> mg
               Just lam -> mg { mg_alts = L l [L ml m { m_grhss = grhss
                                  { grhssGRHSs = L gl (GRHS x [] (L bl (mkExpandedExpr body lam))) :| [] } }] } }
    eta_expand_rhs _ mg = pure mg

    rhs_has_invis_lam (MG { mg_alts = L _ [L _ Match { m_pats = L _ pats
                                                     , m_grhss = GRHSs { grhssGRHSs = L _ (GRHS _ [] body) :| [] } }] })
      | all (not . isVisArgLPat) pats
      , L _ (HsLam _ _ (MG { mg_alts = L _ (L _ Match { m_pats = L _ (L _ InvisPat{} : _) } : _) }))
          <- stripParensLHsExpr body
      = True
    rhs_has_invis_lam _ = False

-- | Expose leading implicit runtime binders and preserve their scope in the cast.
exposeInvisibleRetained :: Type -> ([Id], CoercionR)
exposeInvisibleRetained ty
  | DepFunTy vis@(InvisibleDepFun mode _) binder body <- coreFullView ty
  = let (binders, co) = exposeInvisibleRetained body
    in ( binder : binders
       , mkDepFunCoWithVis (VisibleDepFun mode) vis binder MRefl co )
  | otherwise = ([], mkRepReflCo ty)

-- | Align written @\@pat@ abstractions with 'SpecifiedSpec' invisible retained
-- binders and insert implicit runtime patterns for omitted or 'InferredSpec'
-- binders. See Note [Invisible retained definition patterns].
alignInvisibleRetainedPatterns :: Bool -> [ExpPatType] -> [Id]
                               -> LMatch GhcRn body -> TcM (LMatch GhcRn body)
alignInvisibleRetainedPatterns from_fun_bind invis_pat_tys indices
                               (L loc match@Match { m_pats = L pat_loc pats })
  = do { (retained_pats, leftover_invis) <- build_retained indices rem_invis
       ; pure (L loc (match { m_pats = L pat_loc (erased_invis ++ retained_pats ++ leftover_invis ++ values) })) }
  where
    (leading_invis, values) = span (not . isVisArgLPat) pats
    (erased_invis, rem_invis) = split_erased invis_pat_tys leading_invis

    split_erased [] ps = ([], ps)
    split_erased (ExpForAllPatTy _ (Bndr _ (Invisible spec)) : ptys)
                 (p@(L _ (InvisPat pat_spec _)) : ps)
      | pat_spec == spec
      = let (taken, rest) = split_erased ptys ps
        in (p : taken, rest)
    split_erased (_ : ptys) ps = split_erased ptys ps

    implicit_pat b
      | from_fun_bind = noLocA (VarPat noExtField (noLocA (idName b)))
      | otherwise     = noLocA (WildPat noExtField)

    build_retained [] ps = pure ([], ps)
    build_retained (b : bs) ps
      | isInferredRetainedBinder b
      = do { (more, rest) <- build_retained bs ps
           ; pure (implicit_pat b : more, rest) }
      | L ploc (InvisPat SpecifiedSpec tp) : ps' <- ps
      = do { mb_pat <- tyPatToRetainedPat ploc tp
           ; case mb_pat of
               Just pat -> do { (more, rest) <- build_retained bs ps'
                              ; pure (pat : more, rest) }
               Nothing  -> do { (more, rest) <- build_retained bs ps
                              ; pure (implicit_pat b : more, rest) } }
      | otherwise
      = do { (more, rest) <- build_retained bs ps
           ; pure (implicit_pat b : more, rest) }

-- | Remove synthetic lazy patterns only from an ordinary codata producer.
-- See Note [Lowering codata observations] in GHC.Rename.Codata.
prepareCodataProducerArgs :: [ExpPatType] -> MatchGroup GhcRn (LHsExpr GhcRn)
                          -> TcM (MatchGroup GhcRn (LHsExpr GhcRn))
prepareCodataProducerArgs pat_tys group@MG
  { mg_ext = (Generated CodataProducer _, _)
  , mg_alts = L loc [L mloc match@Match { m_pats = L ploc pats }] }
  | Just args <- traverse ordinary_arg (filter isVisibleExpPatType pat_tys)
  , Just vars <- traverse forwarding_var pats
  , length args == length pats
  = do { logical <- inLogicalDeclaration
       ; if logical then pure (restoreCodataSourceOrigin group) else do
           { zipWithM_ check_many pats args
           ; pure (group { mg_alts = L loc [L mloc (match { m_pats = L ploc vars })] }) } }
  where
    ordinary_arg (ExpFunPatTy ProgrammaticMode (Scaled mult _)) = Just mult
    ordinary_arg _ = Nothing
    forwarding_var (L _ (LazyPat _ pat@(L _ VarPat{}))) = Just pat
    forwarding_var _ = Nothing
    check_many pat = tcSubMult (NonLinearPatternOrigin LazyPatternReason pat) ManyTy
prepareCodataProducerArgs _ group = pure (restoreCodataSourceOrigin group)

-- | Preserve the previous checking path for producer binders we do not lower.
restoreCodataSourceOrigin :: MatchGroup GhcRn (LHsExpr GhcRn)
                          -> MatchGroup GhcRn (LHsExpr GhcRn)
restoreCodataSourceOrigin group@MG { mg_ext = (Generated CodataProducer _, ann) }
  = group { mg_ext = (FromSource, ann) }
restoreCodataSourceOrigin group = group

-- | Check the original equations beneath lazy openings of known package columns.
-- See Note [Implicit existential function patterns].
tcFunMatchesWithImplicitPackages
  :: HsMatchContextRn -> [ExpPatType] -> ExpRhoType
  -> MatchGroup GhcRn (LHsExpr GhcRn)
  -> TcM (MatchGroup GhcTc (LHsExpr GhcTc))
tcFunMatchesWithImplicitPackages ctxt pat_tys exp_ty group
  | Check result <- exp_ty
  = do { has_pkg <- anyM is_pkg_arg pat_tys
       ; if not has_pkg
         then tcExprMatchesWithWhereFrom id ctxt pat_tys exp_ty group
         else do
           { let columns = transpose (map (filter isVisArgLPat . hsLMatchPats) (unLoc (mg_alts group)))
           ; plan <- select pat_tys columns
           ; if not (any (isJust . snd) plan)
             then tcExprMatchesWithWhereFrom id ctxt pat_tys exp_ty group
             else do
               { when (any isLogicalExpPatType pat_tys) $
                   failWithTc (TcRnLogicalArrowRestriction LogicalArrowWrapper)
               ; args <- mapM new_arg [scaled | ExpFunPatTy _ scaled <- pat_tys]
               ; body <- go result plan args [] []
               ; strict <- xoptM LangExt.Strict
               ; let arg_types = map (\arg -> Scaled (idMult arg) (idType arg)) args
                     arg_pat arg = let var = noLocA (VarPat noExtField (noLocA arg))
                                   in if strict then noLocA (LazyPat noExtField var) else var
                     equation = mkSimpleMatch ctxt (noLocA (map arg_pat args)) (noLocA body)
               ; return (MG { mg_alts = noLocA [equation]
                            , mg_ext = MatchGroupTc arg_types result (Generated OtherExpansion SkipPmc) }) } } }
  | otherwise
  = tcExprMatchesWithWhereFrom id ctxt pat_tys exp_ty group
  where
    is_pkg_arg (ExpFunPatTy _ (Scaled _ (Check ty))) = case coreFullView ty of
      ExistsTy ImplicitExists _ _ -> pure True
      _ -> isJust <$> matchQualifiedPair ty
    is_pkg_arg _ = pure False

    select [] _ = pure []
    select (pat_ty:rest) columns
      | isVisibleExpPatType pat_ty, pats:later <- columns
      = do { picked <- source_span pat_ty pats
           ; more   <- select rest later
           ; pure ((pat_ty, picked) : more) }
      | otherwise
      = ((pat_ty, Nothing) :) <$> select rest columns

    source_span (ExpFunPatTy _ (Scaled _ (Check ty))) pats = first_match ty pats
    source_span _ _ = pure Nothing

    first_match _ [] = pure Nothing
    first_match ty (p:ps) = do
      mb <- matchImplicitPayloadPatM ty p
      case mb of
        Just open_qual -> pure (Just (getLocA p, open_qual))
        Nothing        -> first_match ty ps

    new_arg (Scaled mult ty) = do { ty' <- readExpType ty
                                 ; newSysLocalId (fsLit "package_arg") mult ty' }

    go result ((ExpFunPatTy _ _, open):rest) (arg:args) checked_tys operands =
      case open of
        Just (loc, open_qual) ->
          tcOpenImplicitPackageWith open_qual ManyTy loc (idType arg) (nlHsVar arg) result $ \payload ->
            go result rest args (payload_pat payload : checked_tys) (nlHsVar payload : operands)
        Nothing -> go result rest args (payload_pat arg : checked_tys) (nlHsVar arg : operands)
      where
        payload_pat p = mkCheckExpFunPatTy (Scaled (idMult arg) (idType p))
    go result ((pat_ty@ExpForAllPatTy{}, _):rest) args checked_tys operands =
      go result rest args (pat_ty : checked_tys) operands
    go _ [] [] checked_tys operands =
      do { inner <- tcExprMatchesWithWhereFrom id ctxt (reverse checked_tys) exp_ty group
         ; return $ case operands of
             [operand] -> HsCase ctxt operand inner
             _ -> unLoc (mkHsApps (L (getLoc (mg_alts inner)) (HsLam noAnn LamCases inner))
                                  (reverse operands)) }
    go _ _ _ _ _ = panic "tcFunMatchesWithImplicitPackages"

{- Note [Implicit existential function patterns]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A data constructor of a dot package's payload selects elimination in that
argument column. Check the original equations and guards together beneath
one opening for each selected argument. The normal matcher uses the original
arrow multiplicities. Its result type is outside every witness scope.

The outer equations bind only generated arguments. Apply the checked inner
match group to their payloads and to the other ordinary arguments. Unpack is
lazy, so the source match group still determines clause order and demand.
With Strict, an outer lazy pattern prevents a generated argument from
becoming strict before any source pattern runs. The inner matches retain
their FunRhs context for coverage checks and match failures.
-}

-- | Open checked dot binders with the result type outside every scope.
tcOpenImplicitPackage :: SrcSpan -> TcType -> LHsExpr GhcTc -> TcRhoType
                      -> (Id -> TcM (HsExpr GhcTc)) -> TcM (HsExpr GhcTc)
tcOpenImplicitPackage = tcOpenImplicitPackageWith False ManyTy

-- | Open checked dot binders with the multiplicity of the payload pattern.
-- See Note [Type synonyms in implicit existential openings].
tcOpenImplicitPackageAt :: Mult -> SrcSpan -> TcType -> LHsExpr GhcTc -> TcRhoType
                        -> (Id -> TcM (HsExpr GhcTc)) -> TcM (HsExpr GhcTc)
tcOpenImplicitPackageAt = tcOpenImplicitPackageWith False

-- | Open checked implicit existential binders and, when @open_qual@ is True,
-- qualified pairs @C /\\ t@, keeping the result type outside every scope.
-- See Note [Type synonyms in implicit existential openings]
-- and Note [Lazy implicit opening of qualified pairs].
tcOpenImplicitPackageWith :: Bool -> Mult -> SrcSpan -> TcType -> LHsExpr GhcTc -> TcRhoType
                          -> (Id -> TcM (HsExpr GhcTc)) -> TcM (HsExpr GhcTc)
tcOpenImplicitPackageWith open_qual mult loc schema checked result_ty check_body =
  open schema checked
  where
    open cur_schema cur_checked =
      case coreFullView cur_schema of
        ExistsTy ImplicitExists binder payload_ty ->
          do { let origin = UnifyForAllSkol cur_schema
             ; skol <- mkSkolemInfo origin
             ; uniq <- newUnique
             ; let name = mkSystemNameAt uniq (getOccName binder) loc
             ; witness <- pushTcLevelM_ $ newSkolemTyVar skol name (tyVarKind binder)
             ; let body_ty = substTyWith [binder] [mkTyVarTy witness]
                                         (expandTypeSynonyms payload_ty)
             ; payload <- newSysLocalId (fsLit "unpacked") mult body_ty
             ; (ev_binds, body) <- setSrcSpan loc $
                 checkConstraints origin [witness] [] $
                   continue body_ty payload
             ; return (XExpr (NativeExistsUnpack witness payload result_ty cur_checked
                                 (mkHsDictLet ev_binds (noLocA body)))) }
        _ | open_qual ->
          do { mb_pair <- matchQualifiedPair cur_schema
             ; case mb_pair of
                 Just (c, a) ->
                   do { let origin = UnifyForAllSkol cur_schema
                            body_ty = expandTypeSynonyms a
                      ; ev_var <- newEvVar c
                      ; payload <- newSysLocalId (fsLit "unpacked") ManyTy body_ty
                      ; (ev_binds, body) <- setSrcSpan loc $
                          checkConstraints origin [] [ev_var] $
                            continue body_ty payload
                      ; return (XExpr (NativeExistsQualUnpack ev_var payload cur_schema result_ty
                                          cur_checked (mkHsDictLet ev_binds (noLocA body)))) }
                 Nothing -> failWithTc (TcRnExistsPack (ExistsPackInvalidSchema cur_schema)) }
        _ -> failWithTc (TcRnExistsPack (ExistsPackInvalidSchema cur_schema))

    continue body_ty payload =
      case coreFullView body_ty of
        ExistsTy ImplicitExists _ _ -> open body_ty (noLocA (mkHsVar (noLocA payload)))
        _ | open_qual -> do
              mb_pair <- matchQualifiedPair body_ty
              case mb_pair of
                Just _  -> open body_ty (noLocA (mkHsVar (noLocA payload)))
                Nothing -> check_body payload
          | otherwise -> check_body payload

{- Note [Type synonyms in implicit existential openings]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The result type of Unpack is outside the witness's scope. Suppose a
package contains Tile (Constant shape) shape, where Constant is a synonym
for Bool. A reader can infer Constant shape as its result element type.
The synonym is equal to Bool, but its argument still refers to shape in
Core. Expand synonyms in the payload before checking the reader. This
keeps discarded arguments out of the inferred result. Any genuine use of
the witness stays in scope for checking the reader.
-}

{- Note [Lazy implicit opening of qualified pairs]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Draft GHC proposal #473 sketches an implicit-Given mechanism (IGiven) that
exposes every in-scope qualified pair @C /\\ t@ to the constraint solver
across the entire enclosing scope. GHC does not implement ambient IGiven
scoping. Instead, GHC opens qualified pairs lazily at well-defined demand
sites and relies on 'withEvidence' (or an explicit 'MkCPair' match) when a
program needs broader evidence scope.

Three design constraints motivate this choice:

1. Laziness and forcing order:
   A qualified pair @MkCPair d x@ is a lifted value. Evaluating the
   projected dictionary @d@ (or unboxing an equality witness @(~)@) forces
   the pair thunk. If the solver silently pulled an IGiven dictionary from
   an arbitrary in-scope binding that the program never otherwise demands,
   solver search order would decide which thunks are forced and could turn
   a terminating lazy expression into bottom.

2. Coherence and instance shadowing:
   Opening every in-scope qualified pair eagerly puts local Given
   dictionaries from unused bindings into scope. Those Givens would
   silently shadow top-level class instances and make dictionary resolution
   depend on unrelated parameters.

3. Deterministic elaboration scope:
   GHC opens qualified pairs only at explicit demand boundaries:
   applications whose formal parameter demands a payload rather than
   @C' /\\ t'@ ('GHC.Tc.Gen.App'), compound expressions (tuples, lists,
   @if@ conditions, @case@ scrutinees, and singleton non-recursive @let@
   RHSs in 'GHC.Tc.Gen.Expr'), function equations and lambdas
   ('GHC.Tc.Gen.Match'), and nested constructor or literal patterns
   ('GHC.Tc.Gen.Pat'). Each 'NativeExistsQualUnpack' then has a single
   syntactic anchor and a deterministic lazy projection scope. See
   Note [Lazy qualified pair unpacking] in GHC.HsToCore.Expr.

When a program intentionally wants the constraint @C@ from a qualified
pair in scope across an entire block or independent of payload demand,
'withEvidence' or an explicit 'MkCPair' pattern states both the exact
evaluation point and the exact lexical scope of the evidence.
-}

{- Note [Invisible retained definition patterns]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Leading invisible @foreach@ binders in a function signature enter scope across
the definition (see Note [Invisible retained definitions] in GHC.Rename.Bind
and GHC Proposal #281). After outer skolemisation, 'alignInvisibleRetainedPatterns'
places written erased @\@a@ patterns first, inserts runtime variable or
@\@pat@ patterns for invisible retained binders against the exposed visible
endpoints of the telescope, and casts the checked value back to its declared
visibility without adding extra lambdas or demand.
-}

-- | Return the runtime data constructors of an algebraic 'TyCon', returning
-- @[]@ for @type data@ declarations whose constructors exist only at the type level.
runtimeTyConDataCons :: TyCon -> [DataCon]
runtimeTyConDataCons tc
  | isTypeDataTyCon tc = []
  | otherwise          = tyConDataCons tc

-- | Resolve the runtime data constructors of a match domain, looking through
-- data family instances via 'tcLookupDataFamInst_maybe' while never treating
-- @type data@ declarations as runtime algebraic domains.
lookupMatchDataCons :: Type -> TcM (Bool, [DataCon])
lookupMatchDataCons ty
  | Just (tc, args) <- splitTyConApp_maybe (coreFullView ty)
  = if isDataFamilyTyCon tc
    then do { fam_envs <- tcGetFamInstEnvs
            ; pure $ case tcLookupDataFamInst_maybe fam_envs tc args of
                Just (rep_tc, _, _)
                  | not (isTypeDataTyCon rep_tc)
                  -> (True, runtimeTyConDataCons rep_tc)
                _ -> (False, []) }
    else pure (False, runtimeTyConDataCons tc)
  | otherwise = pure (False, [])

-- | Test whether a 'GRHSs' has at least one syntactically unconditional branch
-- (no guards, or a single @otherwise@ / @True@ guard).
grhssIsExhaustive :: GRHSs GhcRn (LHsExpr GhcRn) -> Bool
grhssIsExhaustive (GRHSs { grhssGRHSs = grhss }) = any is_exhaustive_grhs grhss
  where
    is_exhaustive_grhs (L _ (GRHS _ [] _)) = True
    is_exhaustive_grhs (L _ (GRHS _ [L _ (BodyStmt _ e _ _)] _))
      | HsVar _ (L _ name) <- unLoc (stripParensLHsExpr e)
      , let nm = unwrapUserRdr name
      = nm == dataConName trueDataCon
        || (isExternalName nm && occNameFS (nameOccName nm) == fsLit "otherwise")
    is_exhaustive_grhs _ = False

-- | Expand any positional record patterns inside retained match clauses while
-- leaving ordinary clauses untouched.
normalizeRetainedMatchGroup
  :: MatchGroup GhcRn (LHsExpr GhcRn)
  -> TcM (MatchGroup GhcRn (LHsExpr GhcRn))
normalizeRetainedMatchGroup group@(MG { mg_alts = L loc rows })
  | not (any has_rec rows) = pure group
  | otherwise = do
      rows' <- forM rows $ \(L rloc m@(Match { m_pats = L ploc ps })) -> do
        ps' <- mapM (\p -> if isVisArgLPat p && pat_has_rec p then expandRetainedPat p else pure p) ps
        pure (L rloc (m { m_pats = L ploc ps' }))
      pure (group { mg_alts = L loc rows' })
  where
    has_rec m = any pat_has_rec (hsLMatchPats m)
    pat_has_rec (L _ (ParPat _ p))    = pat_has_rec p
    pat_has_rec (L _ (BangPat _ p))   = pat_has_rec p
    pat_has_rec (L _ (AsPat _ _ p))   = pat_has_rec p
    pat_has_rec (L _ (SigPat _ p _))  = pat_has_rec p
    pat_has_rec (L _ (ListPat _ ps))  = any pat_has_rec ps
    pat_has_rec (L _ (TuplePat _ ps _)) = any pat_has_rec ps
    pat_has_rec (L _ (ConPat { pat_args = RecCon{} })) = True
    pat_has_rec (L _ (ConPat { pat_args = PrefixCon _ ps })) = any pat_has_rec ps
    pat_has_rec (L _ (ConPat { pat_args = InfixCon _ l r })) = pat_has_rec l || pat_has_rec r
    pat_has_rec _ = False

-- | Structural tree shape of a constructor-only prefix pattern for
-- 'splitInteriorForAllMatches'. Non-constructor patterns return 'Nothing' so
-- the split bails out rather than conflating distinct patterns.
data PrefixPatShape
  = ShapeLeaf
  | ShapeBangLeaf
  | ShapeCon Bool Name [PrefixPatShape]
  deriving Eq

-- | Split multi-clause matches across an interior @forall@ or constraint suffix
-- by grouping adjacent equations that share the same constructor-only prefix
-- pattern into an inner 'HsLam' checked at the branch-transported suffix
-- polytype. Bail out if any prefix uses a non-constructor pattern or if an
-- earlier group overlaps a later group without an unconditionally exhaustive
-- suffix, so clause order and fallthrough semantics are always preserved.
splitInteriorForAllMatches
  :: VisArity -> Type -> MatchGroup GhcRn (LHsExpr GhcRn)
  -> TcM (Maybe (VisArity, MatchGroup GhcRn (LHsExpr GhcRn)))
splitInteriorForAllMatches arity ty group@(MG { mg_alts = L loc rows, mg_ext = ext })
  | Just (prefix_arity, is_constraint) <- match_interior_prefix ty
  , prefix_arity > 0
  , prefix_arity < arity || (not is_constraint && any (has_trailing_invis prefix_arity) rows)
  , let vis_prefixes = [take prefix_arity (filter isVisArgLPat (hsLMatchPats r)) | r <- rows]
  , not (retainedCaseHasQuote group)
  = if any (any (not . isRetainedVarPat)) vis_prefixes
    then if is_constraint
            && (length rows < 2 || any (has_con_in_retained_prefix prefix_arity ty) rows)
         then pure Nothing
         else case group_adjacent prefix_arity rows of
                Just grouped | sound_split grouped ->
                  Just . (prefix_arity,) <$> build_split grouped
                _ -> pure Nothing
    else if (length rows >= 2
             || if is_constraint
                then any (has_con_in_retained_suffix prefix_arity ty) rows
                else any (any isRetainedConPat . drop prefix_arity . filter isVisArgLPat . hsLMatchPats) rows)
            && all (all is_plain_var_prefix) vis_prefixes
            && not (any (has_invis_in_prefix prefix_arity) rows)
    then Just . (prefix_arity,) <$> build_var_prefix_split prefix_arity rows
    else pure Nothing
  | otherwise = pure Nothing
  where
    match_interior_prefix sigma =
      case interior_forall_prefix False 0 sigma of
        Just k  -> Just (k, False)
        Nothing -> (, True) <$> interior_constraint_prefix False 0 sigma

    dep_cols :: Int -> Type -> [Int]
    dep_cols col sigma = case coreFullView sigma of
      DepFunTy DepFunVisible _ body     -> col : dep_cols (col + 1) body
      ForAllTy _ (Bndr _ Required) body -> dep_cols (col + 1) body
      ForAllTy _ _ body                 -> dep_cols col body
      FunTy af _ _ _ body
        | isVisibleFunArg af -> dep_cols (col + 1) body
        | otherwise          -> dep_cols col body
      _ -> []

    has_con_in_retained_prefix k sigma row =
      let rcols = filter (< k) (dep_cols 0 sigma)
          vis   = filter isVisArgLPat (hsLMatchPats row)
      in any (\c -> maybe False (not . isRetainedVarPat) (listToMaybe (drop c vis))) rcols

    has_con_in_retained_suffix k sigma row =
      let rcols = filter (>= k) (dep_cols 0 sigma)
          vis   = filter isVisArgLPat (hsLMatchPats row)
      in any (\c -> maybe False isRetainedConPat (listToMaybe (drop c vis))) rcols
    -- Plain variable or wildcard prefix patterns without bang or signature
    -- wrappers can share one outer binder across all equations without
    -- altering strictness or clause order.
    is_plain_var_prefix (L _ (ParPat _ p))    = is_plain_var_prefix p
    is_plain_var_prefix (L _ (AsPat _ _ p))   = is_plain_var_prefix p
    is_plain_var_prefix (L _ VarPat{})        = True
    is_plain_var_prefix (L _ WildPat{})       = True
    is_plain_var_prefix _                     = False

    has_invis_in_prefix k m =
      any (not . isVisArgLPat) (fst (split_at_vis k (hsLMatchPats m)))

    build_var_prefix_split k rs = do
      let splits   = [(r, split_at_vis k (hsLMatchPats r)) | r <- rs]
          col_pats = transpose [pref | (_, (pref, _)) <- splits]
      shared_nms <- forM col_pats $ \ps ->
        case [ (locA nloc, nameOccName nm)
             | p <- ps, (nloc, nm) <- pat_var_locs p ] of
          (vspan, occ) : _ -> newNameAt occ vspan
          []               -> newSysName (mkVarOcc "_")
      let lam_var = case splits of
            [(L _ m0, _)]
              | GRHSs { grhssGRHSs = L _ (GRHS _ [] _) :| []
                      , grhssLocalBinds = L _ EmptyLocalBinds{} } <- m_grhss m0
              -> LamSingle
            _ -> LamCases
          mk_inner (L iloc im, (pref, suf)) =
            let ren = [ (old, sh)
                      | (p, sh) <- zip pref shared_nms
                      , old <- pat_vars p, old /= sh ]
                im' = renameRetainedMatch ren
                        (im { m_ctxt = LamAlt lam_var
                            , m_pats = L (getLoc (m_pats im)) suf })
            in L iloc im'
          L first_loc first_m = head rs
          inner_alts = map mk_inner splits
          lam_e = L first_loc (HsLam noAnn lam_var (MG { mg_alts = L loc inner_alts, mg_ext = ext }))
          outer_m = first_m { m_pats  = L (getLoc (m_pats first_m)) (map nlVarPat shared_nms)
                            , m_grhss = unguardedGRHSs (locA first_loc) lam_e noAnn }
      pure (group { mg_alts = L loc [L first_loc outer_m] })

    pat_var_locs (L _ (ParPat _ p))          = pat_var_locs p
    pat_var_locs (L _ (AsPat _ (L l nm) p))  = (l, nm) : pat_var_locs p
    pat_var_locs (L _ (VarPat _ (L l nm)))   = [(l, nm)]
    pat_var_locs _                           = []
    interior_forall_prefix seen_rt k sigma = case coreFullView sigma of
      DepFunTy DepFunVisible _ body -> interior_forall_prefix True (k + 1) body
      FunTy af _ _ _ body
        | isVisibleFunArg af -> interior_forall_prefix True (k + 1) body
        | seen_rt            -> interior_forall_prefix True k body
        | otherwise          -> interior_forall_prefix False k body
      ForAllTy _ (Bndr _ Required) body
        | not seen_rt        -> interior_forall_prefix False (k + 1) body
        | otherwise          -> Just k
      ForAllTy{}
        | seen_rt            -> Just k
      _                      -> Nothing

    -- Find the first interior constraint after a visible runtime binder so
    -- variable-prefix equations can split into a lambda under that context.
    interior_constraint_prefix seen_rt k sigma = case coreFullView sigma of
      DepFunTy DepFunVisible _ body -> interior_constraint_prefix True (k + 1) body
      FunTy af _ _ _ body
        | isVisibleFunArg af -> interior_constraint_prefix True (k + 1) body
        | seen_rt            -> Just k
        | otherwise          -> interior_constraint_prefix False k body
      ForAllTy _ (Bndr _ Required) body
        | not seen_rt        -> interior_constraint_prefix False (k + 1) body
        | otherwise          -> Nothing
      ForAllTy{}             -> Nothing
      _                      -> Nothing

    has_trailing_invis k m =
      not (null (snd (split_at_vis k (hsLMatchPats m))))

    split_at_vis 0 ps = ([], ps)
    split_at_vis n (p : ps)
      | isVisArgLPat p = let (b, a) = split_at_vis (n - 1) ps in (p : b, a)
      | otherwise      = let (b, a) = split_at_vis n ps in (p : b, a)
    split_at_vis _ [] = ([], [])

    build_split grouped = do
      outer_rows <- forM grouped $ \(_, (L mloc first_m, pref_pats), members) -> do
        (outer_pref, ren_per_member) <- case members of
          [_] -> pure (pref_pats, [[]])
          _   -> do
            let slot_cols = transpose [slots | (slots, _) <- members]
            shared_nms <- forM slot_cols $ \col ->
              case concat col of
                (vloc, nm) : _ -> newNameAt (nameOccName nm) (locA vloc)
                []             -> newSysName (mkVarOcc "_")
            let outer_pref' = fill_vis_slots shared_nms pref_pats
                rens = [ [ (nm, sh)
                         | (slot, sh) <- zip slots shared_nms
                         , (_, nm) <- slot, nm /= sh ]
                       | (slots, _) <- members ]
            pure (outer_pref', rens)
        let mk_inner (ren, (_, (L iloc im, suf_pats))) =
              let im' = renameRetainedMatch ren (im { m_pats = L (getLoc (m_pats im)) suf_pats })
              in L iloc im'
            lam_var = case members of
              [(_, (L _ m0, _))]
                | GRHSs { grhssGRHSs = L _ (GRHS _ [] _) :| []
                        , grhssLocalBinds = L _ EmptyLocalBinds{} } <- m_grhss m0
                -> LamSingle
              _ -> LamCases
            inner_alts = [mk_inner (ren, (v, (L il (im { m_ctxt = LamAlt lam_var }), sp)))
                         | (ren, (v, (L il im, sp))) <- zip ren_per_member members]
            lam_e = L mloc (HsLam noAnn lam_var (MG { mg_alts = L loc inner_alts, mg_ext = ext }))
            outer_m = first_m { m_pats  = L (getLoc (m_pats first_m)) outer_pref
                              , m_grhss = unguardedGRHSs (locA mloc) lam_e noAnn }
        pure (L mloc outer_m)
      pure (group { mg_alts = L loc outer_rows })

    -- Group only contiguous rows with identical tree-structured constructor
    -- shapes so equations are never reordered past overlapping clauses.
    group_adjacent _ [] = Just []
    group_adjacent k (r@(L _ (Match { m_pats = L _ ps })) : rest) = do
      let (pref, suf) = split_at_vis k ps
          vis_pref    = filter isVisArgLPat pref
      key <- traverse pat_shape vis_pref
      let slots = concatMap pat_slots vis_pref
      (same, others) <- take_same k key (length slots) rest
      more <- group_adjacent k others
      pure ((key, (r, pref), (slots, (r, suf)) : same) : more)

    take_same _ _ _ [] = Just ([], [])
    take_same k key nslots (cand@(L _ (Match { m_pats = L _ cps })) : rest) = do
      let (cpref, csuf) = split_at_vis k cps
          cvis          = filter isVisArgLPat cpref
      ckey <- traverse pat_shape cvis
      let cslots = concatMap pat_slots cvis
      if ckey == key && length cslots == nslots
        then do
          (more_same, others) <- take_same k key nslots rest
          pure ((cslots, (cand, csuf)) : more_same, others)
        else pure ([], cand : rest)

    -- An earlier group whose prefix can overlap a later group must have an
    -- unconditionally exhaustive suffix; otherwise committing to its outer
    -- branch would drop fallthrough to the later group.
    sound_split [] = True
    sound_split ((key, _, members) : rest) =
      (all (\(later_key, _, _) -> not (prefixes_overlap key later_key)) rest
       || any (member_exhaustive . snd) members)
      && sound_split rest

    member_exhaustive (L _ (Match { m_grhss = grhss }), suf_pats) =
      all suffix_pat_irrefutable suf_pats && grhssIsExhaustive grhss

    suffix_pat_irrefutable (L _ (ParPat _ p))   = suffix_pat_irrefutable p
    suffix_pat_irrefutable (L _ (BangPat _ p))  = suffix_pat_irrefutable p
    suffix_pat_irrefutable (L _ (AsPat _ _ p))  = suffix_pat_irrefutable p
    suffix_pat_irrefutable (L _ (SigPat _ p _)) = suffix_pat_irrefutable p
    suffix_pat_irrefutable (L _ LazyPat{})      = True
    suffix_pat_irrefutable (L _ InvisPat{})     = True
    suffix_pat_irrefutable (L _ EmbTyPat{})     = True
    suffix_pat_irrefutable (L _ VarPat{})       = True
    suffix_pat_irrefutable (L _ WildPat{})      = True
    suffix_pat_irrefutable _                    = False

    prefixes_overlap ps qs =
      length ps == length qs && and (zipWith shapes_overlap ps qs)

    shapes_overlap ShapeLeaf _ = True
    shapes_overlap _ ShapeLeaf = True
    shapes_overlap ShapeBangLeaf _ = True
    shapes_overlap _ ShapeBangLeaf = True
    shapes_overlap (ShapeCon _ c1 as1) (ShapeCon _ c2 as2) =
      c1 == c2 && length as1 == length as2 && and (zipWith shapes_overlap as1 as2)

    pat_shape :: LPat GhcRn -> Maybe PrefixPatShape
    pat_shape = go False False
      where
        go has_as is_bang p = case unLoc (retainedConPat p) of
          ParPat _ inner       -> go has_as is_bang inner
          BangPat _ inner      -> go has_as True inner
          AsPat _ _ inner      -> go True is_bang inner
          XPat (HsPatExpanded _ inner) -> go has_as is_bang (noLocA inner)
          WildPat{}            -> Just (if is_bang then ShapeBangLeaf else ShapeLeaf)
          VarPat{}             -> Just (if is_bang then ShapeBangLeaf else ShapeLeaf)
          ConPat { pat_con = L _ cn, pat_args = PrefixCon _ subs }
            | not is_bang      -> ShapeCon has_as (unwrapUserRdr cn) <$> traverse pat_shape subs
          _                    -> Nothing

    pat_slots :: LPat GhcRn -> [[(SrcSpanAnnN, Name)]]
    pat_slots = go []
      where
        go as_acc p = case unLoc (retainedConPat p) of
          ParPat _ inner       -> go as_acc inner
          BangPat _ inner      -> go as_acc inner
          AsPat _ (L nloc nm) inner -> go ((nloc, nm) : as_acc) inner
          XPat (HsPatExpanded _ inner) -> go as_acc (noLocA inner)
          WildPat{}            -> [reverse as_acc]
          VarPat _ (L nloc nm) -> [reverse ((nloc, nm) : as_acc)]
          ConPat { pat_args = PrefixCon _ subs } ->
            let con_as = [reverse as_acc | not (null as_acc)]
            in con_as ++ concatMap pat_slots subs
          _                    -> []

    fill_vis_slots :: [Name] -> [LPat GhcRn] -> [LPat GhcRn]
    fill_vis_slots _ [] = []
    fill_vis_slots nms (p : ps)
      | isVisArgLPat p =
          let (nms', p') = fill_pat nms p
          in p' : fill_vis_slots nms' ps
      | otherwise = p : fill_vis_slots nms ps

    fill_pat :: [Name] -> LPat GhcRn -> ([Name], LPat GhcRn)
    fill_pat nms p@(L ploc _) = case unLoc (retainedConPat p) of
      ParPat x inner ->
        let (nms', inner') = fill_pat nms inner
        in (nms', L ploc (ParPat x inner'))
      BangPat x inner ->
        let (nms', inner') = fill_pat nms inner
        in (nms', L ploc (BangPat x inner'))
      AsPat x (L nloc _) inner
        | is_con_inner inner ->
            case nms of
              sh : rest ->
                let (rest', inner') = fill_pat rest inner
                in (rest', L ploc (AsPat x (L nloc sh) inner'))
              [] -> ([], p)
        | otherwise -> fill_pat nms inner
      XPat (HsPatExpanded _ inner) -> fill_pat nms (L ploc inner)
      WildPat{} -> case nms of
        sh : rest -> (rest, L ploc (VarPat noExtField (L (l2l ploc) sh)))
        []        -> ([], p)
      VarPat{} -> case nms of
        sh : rest -> (rest, L ploc (VarPat noExtField (L (l2l ploc) sh)))
        []        -> ([], p)
      cp@ConPat { pat_args = PrefixCon ty_args subs } ->
        let (nms', subs') = fill_pats nms subs
        in (nms', L ploc (cp { pat_args = PrefixCon ty_args subs' }))
      _ -> (nms, p)
      where
        fill_pats ns [] = (ns, [])
        fill_pats ns (q : qs) =
          let (ns1, q')  = fill_pat ns q
              (ns2, qs') = fill_pats ns1 qs
          in (ns2, q' : qs')

        is_con_inner q = case unLoc (retainedConPat q) of
          ParPat _ i             -> is_con_inner i
          AsPat _ _ i            -> is_con_inner i
          XPat (HsPatExpanded _ i) -> is_con_inner (noLocA i)
          ConPat{}               -> True
          _                      -> False

    pat_vars :: LPat GhcRn -> [Name]
    pat_vars p = case unLoc (retainedConPat p) of
      ParPat _ inner     -> pat_vars inner
      BangPat _ inner    -> pat_vars inner
      SigPat _ inner _   -> pat_vars inner
      AsPat _ (L _ nm) inner -> nm : pat_vars inner
      XPat (HsPatExpanded _ inner) -> pat_vars (noLocA inner)
      VarPat _ (L _ nm)  -> [nm]
      ConPat { pat_args = PrefixCon _ subs } -> concatMap pat_vars subs
      _ -> []

{- Note [Two retained columns with logical patterns]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A visible logical binder keeps its mode when the clause tree introduces a
variable for it. The programmatic constructor-equation path cannot do this
for both columns. Route the rows below through the same checking path as
written retained cases.

The generated cases can skip pattern-match checking. Admit only complete
constructor partitions over two closed native data types. At each decision,
either every pattern names a distinct constructor or the column contains
only plain variables and wildcards. A constructor's fields must be plain
variables or wildcards too. Therefore no row is cloned and no constructor
test is inserted in front of an irrefutable pattern. In particular, for
@f _ [] = ...; f t (u : us) = ...@, check the list before either right-hand
side without forcing @t@. A constructor in the first column makes it the
first test. Its branch may omit a second test with one irrefutable pattern.

Keep strict-by-default, guarded, linear, and mixed rows on the old path.
-}

-- | Check source patterns against an expected retained function telescope.
-- See Note [Checked retained lambdas].
tcRetainedMatches :: ExpectedFunTyCtxt -> UserTypeCtxt -> HsMatchContextRn
                  -> VisArity -> [ExpPatType] -> Type
                  -> MatchGroup GhcRn (LHsExpr GhcRn)
                  -> TcM (HsWrapper, MatchGroup GhcTc (LHsExpr GhcTc))
tcRetainedMatches herald ctxt mctxt arity invis_pat_tys ty raw_matches = do
  matches <- normalizeRetainedMatchGroup raw_matches
  mb_split_forall <- splitInteriorForAllMatches arity ty matches
  case mb_split_forall of
    Just (prefix_arity, split_matches) ->
      tcRetainedMatches herald ctxt mctxt prefix_arity invis_pat_tys ty split_matches
    Nothing -> do
      gadt_cols <- compute_indexed_gadt_columns 0 ty
      tc_retained_dispatched gadt_cols matches
  where
    compute_indexed_gadt_columns :: Int -> Type -> TcM [Int]
    compute_indexed_gadt_columns column sigma = case coreFullView sigma of
      DepFunTy DepFunVisible binder body -> do
        is_gadt <- if isNativeIndexId binder || isStrictRetainedRecordId binder
                      || isNativeNewtypeId binder
                   then pure False
                   else do
                     (is_df, dcs) <- lookupMatchDataCons (varType binder)
                     pure (not (null dcs) && (is_df || any isNativeIndexedGadtCon dcs))
        rest <- compute_indexed_gadt_columns (column + 1) body
        pure (if is_gadt then column : rest else rest)
      ForAllTy _ (Bndr _ Required) body -> compute_indexed_gadt_columns (column + 1) body
      ForAllTy _ _ body                 -> compute_indexed_gadt_columns column body
      FunTy af _ _ _ body
        | isVisibleFunArg af -> compute_indexed_gadt_columns (column + 1) body
        | otherwise          -> compute_indexed_gadt_columns column body
      _ -> pure []

    tc_retained_dispatched gadt_cols matches
      | arity == 1
      , DepFunTy (VisibleDepFun mode) binder _ <- coreFullView ty
      , mode == LogicalMode ||
        (not (isNativeIndexId binder || isStrictRetainedRecordId binder
              || isNativeNewtypeId binder) && 0 `elem` gadt_cols)
      = do { (_, constructors) <- lookupMatchDataCons (varType binder)
           ; let names = mkNameSet (map dataConName constructors)
           ; case mg_alts matches of
               L loc rows@(_ : _)
                 | Just (lead_invis, alternatives) <- indexed_rows names rows -> do
                     name <- newSysName (getOccName binder)
                     let pat = L loc (VarPat noExtField (noLocA name))
                         outer_pats = lead_invis ++ [pat]
                         scrutinee = L loc (HsVar noExtField (noLocA (noUserRdr name)))
                         outer = mkSimpleMatch (LamAlt LamSingle) (L loc outer_pats) scrutinee
                         case_group = matches { mg_alts = L loc alternatives }
                         check_case _ result
                           | mode == LogicalMode
                           = tcBody (L loc (HsCase CaseAlt scrutinee case_group)) result
                           | otherwise = do
                               index <- tcLookupId name
                               tcEmitBindingUsage (singleUsageUE index)
                               cases <- tcIndexedCaseMatches index CaseAlt
                                          (Scaled (idMult index) (varType index)) case_group result
                               return (L loc (HsCase CaseAlt (nlHsVar index) cases))
                     tcRetainedVarMatches herald ctxt ty outer_pats $ \pat_tys rhs_ty _ _ ->
                       tcMatches mctxt check_case (invis_pat_tys ++ pat_tys) rhs_ty
                         (matches { mg_alts = L loc [outer] })
               _ -> tc_retained_general gadt_cols matches }
      -- See Note [Two retained columns with logical patterns].
      | arity == 2
      , DepFunTy (VisibleDepFun mode1) index1 rest <- coreFullView ty
      , DepFunTy (VisibleDepFun mode2) index2 result <- coreFullView rest
      , mode1 == LogicalMode || mode2 == LogicalMode
      , isManyTy (idMult index1), isManyTy (idMult index2)
      , Just (result_tc, _) <- splitTyConApp_maybe (coreFullView result)
      , isBoxedDataTyCon result_tc
      , FromSource <- fst (mg_ext matches), FunRhs{} <- mctxt
      , not (null (constructor_columns matches))
      , not (retainedCaseHasQuote matches)
      = do { covered <- runMaybeT (complete_logical_rows (varType index1) (varType index2) matches)
           ; case covered of
               Just () -> tc_retained_clause_tree gadt_cols matches
               Nothing -> tc_retained_general gadt_cols matches }
      | otherwise = tc_retained_general gadt_cols matches

    complete_logical_rows domain1 domain2 (MG { mg_alts = L _ rows }) = do
      strict <- liftMaybeT (xoptM LangExt.Strict)
      guard (not strict)
      cons1 <- domain_cons domain1
      cons2 <- domain_cons domain2
      columns <- forM rows $ \row -> do
        Just (_, [], [p1, p2], _) <- pure (parseDepClauseRow 2 row)
        (,) <$> classify cons1 p1 <*> classify cons2 p2
      if all (isNothing . fst) columns
        then complete cons2 (map snd columns)
        else do
          first <- traverse first_constructor columns
          let groups = groupByDataCon first
          complete cons1 (map (Just . fst) groups)
          forM_ groups $ \(_, pats) -> case pats of
            Nothing :| [] -> pure ()
            _             -> complete cons2 (NE.toList pats)
      where
        domain_cons domain = do
          guard (isNativeClosedIndexType domain)
          (False, cons@(_ : _)) <- liftMaybeT (lookupMatchDataCons domain)
          guard (all isVanillaDataCon cons)
          pure cons
        classify _ pat | isPlainClauseVariable pat = pure Nothing
        classify cons pat = do
          (con, fields) <- clauseConstructorPat (retainedConPat pat)
          guard (con `elem` cons && all isPlainClauseVariable fields)
          pure (Just con)
        first_constructor (Just con, pat) = pure (con, pat)
        first_constructor (Nothing, _)    = mzero
        complete cons pats =
          guard (equalLength cons pats && all (\con -> Just con `elem` pats) cons)

    tc_retained_general gadt_cols matches = do
      in_place <- isJust <$> runMaybeT (leading_witness_rows matches)
      if in_place
        then tcRetainedConArgs herald ctxt arity ty $ \pat_tys plan rhs_ty ->
          case plan of
            [RetainedConIndex index, RetainedConValue] ->
              tcRetainedLaterMatches (0, index) invis_pat_tys pat_tys plan rhs_ty matches
            _ -> function_pattern_error
        else tc_retained_tree gadt_cols matches

    tc_retained_clause_tree gadt_cols matches
      = do { mb_desugared <- desugarDepClauseTree mctxt arity gadt_cols ty matches
           ; case mb_desugared of
               Just (arg_pats, single_group) ->
                 tcRetainedVarMatches herald ctxt ty arg_pats $ \pat_tys rhs_ty boundary names ->
                   do { let L g_loc [L m_loc m0@(Match { m_pats = L p_loc ps0 })] = mg_alts single_group
                            m1 = m0 { m_pats = L p_loc (bindRetainedWildcards names ps0) }
                            prepared = single_group { mg_alts = L g_loc [L m_loc m1] }
                      ; group' <- maybe (pure prepared) (\(prefix, erased, indices) -> splitRetainedSuffix prefix erased indices prepared) boundary
                      ; tcExprMatchesWithWhereFrom id mctxt (invis_pat_tys ++ pat_tys) rhs_ty group' }
               Nothing -> failWithTc (TcRnRetainedQuantificationError RetainedConstructorArguments) }

    -- Keep the source row order when the two columns can be checked in place.
    -- A wildcard on the index contributes no constructor equality. Its
    -- witness can refine the index without first evaluating the index value.
    leading_witness_rows gp@(MG { mg_alts = L _ rows })
      | arity == 2
      , DepFunTy DepFunVisible index body <- coreFullView ty
      , isNativeIndexId index, isManyTy (idMult index)
      , FunTy FTF_T_T _ mult domain _ <- coreFullView body
      , isManyTy mult, anyFreeVarsOfType (== index) domain
      , has_mixed_matrix_wildcards [0] gp
      , not (retainedCaseHasQuote gp)
      = do
          strict <- liftMaybeT (xoptM LangExt.Strict)
          guard (not strict)
          (False, index_cons@(_:_)) <- liftMaybeT (lookupMatchDataCons (varType index))
          (False, witness_cons@(_:_)) <- liftMaybeT (lookupMatchDataCons domain)
          guard (any (not . isVanillaDataCon) witness_cons
                 && all (null . dataConRepArgBinders) witness_cons)
          forM_ rows $ \row -> do
            Just (_, [], [index_pat, witness_pat], _) <- pure (parseDepClauseRow 2 row)
            plain_index_pat index_cons index_pat
            unless (isPlainClauseVariable witness_pat) $ do
              (con, fields) <- clauseConstructorPat witness_pat
              guard (con `elem` witness_cons && all isPlainClauseVariable fields)
      | otherwise = mzero

    plain_index_pat domain pat
      | isPlainClauseVariable pat = pure ()
      | otherwise = do
          (con, fields) <- clauseConstructorPat pat
          guard (con `elem` domain)
          mapM_ (plain_index_pat domain) fields

    tc_retained_tree gadt_cols matches = do
      ref_con_cols <- refining_constructor_columns matches
      tc_retained_tree_with gadt_cols ref_con_cols matches

    refining_constructor_columns gp = do
      let nt_cols = matching_dep_columns isNativeNewtypeId 0 ty
          rows = visible_rows gp
          is_ref_col col
            | col `elem` nt_cols
            , Just dom <- dep_column_domain col ty
            = anyM (\r -> case listToMaybe (drop col r) of
                            Just p  -> isJust <$> tryTcDiscardingErrs (pure Nothing)
                                                    (tcRetainedPatScaled (Scaled ManyTy dom) p)
                            Nothing -> pure False) rows
            | otherwise
            = pure (col `elem` constructor_columns gp)
      filterM is_ref_col (retained_columns 0 ty)

    dep_column_domain target = go 0
      where
        go col sigma = case coreFullView sigma of
          DepFunTy DepFunVisible binder body
            | col == target -> Just (varType binder)
            | otherwise     -> go (col + 1) body
          ForAllTy _ (Bndr _ Required) body -> go (col + 1) body
          ForAllTy _ _ body                 -> go col body
          FunTy af _ _ _ body
            | isVisibleFunArg af -> go (col + 1) body
            | otherwise          -> go col body
          _ -> Nothing

    tc_retained_tree_with gadt_cols ref_con_cols matches
      | arity >= 1
      , all_fun_cols_are_vars matches
      , let non_nt_ret_cols = matching_dep_columns (\b -> isNativeIndexId b || isStrictRetainedRecordId b) 0 ty
            ret_or_gadt = nub (non_nt_ret_cols ++ gadt_cols)
      -- A signed equality proof checks constructor rows as dependent cases.
      -- See Note [Logical equality premises] in GHC.Core.Termination.
      , (logicalProofSignature (const True) ty && not (null (constructor_columns matches)))
        || (plain_visible_arrows_with_req arity ty
            -- See Note [Nested retained constructor patterns].
            && (has_nested_retained_con_matches gadt_cols matches
                || has_multi_arg_indexed_gadt_matches gadt_cols ret_or_gadt matches
                || has_mixed_matrix_wildcards non_nt_ret_cols matches))
      , not (retainedCaseHasQuote matches)
      = tc_retained_clause_tree gadt_cols matches
      | [source_column] <- ref_con_cols
      , source_column > 0
      , all_fun_cols_are_vars matches
      = tcRetainedConArgs herald ctxt arity ty $ \pat_tys plan rhs_ty ->
          let visible = filter (isRetainedSourceArg . snd) (zip [0..] plan)
          in case drop source_column visible of
               (column, RetainedConIndex index) : _
                 | isNativeIndexId index || isStrictRetainedRecordId index
                   || isNativeNewtypeId index
                 -> tcRetainedLaterMatches (column, index) invis_pat_tys
                      pat_tys plan rhs_ty matches
               _ -> function_pattern_error
      | cols@(_ : _ : _) <- ref_con_cols
      , head cols > 0
      , all_fun_cols_are_vars matches
      = tcRetainedConArgs herald ctxt arity ty $ \pat_tys plan rhs_ty ->
          let visible = filter (isRetainedSourceArg . snd) (zip [0..] plan)
              lookup_col c = case drop c visible of
                (idx_col, RetainedConIndex idx) : _
                  | isNativeIndexId idx || isStrictRetainedRecordId idx
                    || isNativeNewtypeId idx -> Just (idx_col, idx)
                _ -> Nothing
          in case traverse lookup_col cols of
               Just mat_cols@(_ : _ : _) ->
                 tcRetainedMatrixMatches False mat_cols
                   invis_pat_tys pat_tys plan rhs_ty matches
               _ -> function_pattern_error
      | has_function_binder ty
      , not (all_fun_cols_are_vars matches)
      = function_pattern_error
      | otherwise
      = case unLoc (mg_alts matches) of
          [L loc match@(Match { m_pats = L pat_loc pats })]
            | null ref_con_cols
            , not (first_retained_constructor pats) || not (null (matching_dep_columns isNativeNewtypeId 0 ty)) ->
              tcRetainedVarMatches herald ctxt ty pats $ \pat_tys rhs_ty boundary names ->
                do { let match' = match { m_pats = L pat_loc (bindRetainedWildcards names pats) }
                         prepared = matches { mg_alts = L (getLoc (mg_alts matches)) [L loc match'] }
                   ; group' <- maybe (pure prepared) (\(prefix, erased, indices) -> splitRetainedSuffix prefix erased indices prepared) boundary
                   ; tcExprMatchesWithWhereFrom (const match) mctxt (invis_pat_tys ++ pat_tys) rhs_ty group' }
          rows@(_ : _ : _)
            | plain_visible_arrows arity ty
            , null ref_con_cols
            , any row_discriminates rows
            , all (variable_retained_patterns ty . filter isVisArgLPat . hsLMatchPats) rows ->
              tcRetainedVarGroupMatches herald ctxt mctxt arity invis_pat_tys ty matches
          _ | (case coreFullView ty of { DepFunTy DepFunVisible _ _ -> True; _ -> starts_with_req_then_retained ty })
            , arity >= 1 ->
              tcRetainedConArgs herald ctxt arity ty $ \pat_tys plan rhs_ty ->
                tcRetainedConEntry invis_pat_tys pat_tys plan rhs_ty matches
            | otherwise -> failWithTc $
                TcRnRetainedQuantificationError RetainedConstructorCoverage

    leading_req_count :: Type -> Int
    leading_req_count sigma = case coreFullView sigma of
      ForAllTy _ (Bndr _ Required) body -> 1 + leading_req_count body
      _                                 -> 0

    starts_with_req_then_retained sigma
      | ForAllTy _ (Bndr _ Required) body <- coreFullView sigma = req_body body
      | otherwise = False
      where
        req_body t = case coreFullView t of
          ForAllTy _ (Bndr _ Required) b -> req_body b
          DepFunTy DepFunVisible _ _     -> True
          _                              -> False

    row_discriminates (L _ Match { m_pats = L _ ps, m_grhss = grhss })
      = any (not . isRetainedVarPat) (filter isVisArgLPat ps)
        || not (is_unguarded_grhss grhss)

    is_unguarded_grhss (GRHSs { grhssGRHSs = L _ (GRHS _ [] _) :| [] }) = True
    is_unguarded_grhss _                                                = False

    -- See Note [Equations over an indexed retained argument].
    indexed_rows names rs
      | Just parsed <- traverse split_invis rs
      , let invis_cols = map fst parsed
      , all null invis_cols
        || (not (retainedCaseHasQuote (MG { mg_alts = noLocA rs, mg_ext = (Generated OtherExpansion SkipPmc, noAnn) }))
            && same_len invis_cols
            && all (all is_simple_invis_pat) invis_cols)
      , let (lead_invis, vis_rows) = unify_invis parsed
      = (lead_invis,) <$> match_vis_rows vis_rows
      | otherwise = Nothing
      where
        split_invis (L loc row@Match { m_pats = L pats_loc raw_pats })
          | (invis_ps, [source]) <- span (not . isVisArgLPat) raw_pats
          , isVisArgLPat source
          = Just (invis_ps, L loc (row { m_pats = L pats_loc [source] }))
        split_invis _ = Nothing

        same_len []       = True
        same_len (x : xs) = all (equalLength x) xs

        is_simple_invis_pat (L _ (InvisPat _ (HsTP _ (L _ HsTyVar{}))))    = True
        is_simple_invis_pat (L _ (InvisPat _ (HsTP _ (L _ HsWildCardTy{})))) = True
        is_simple_invis_pat _ = False

        invis_pat_nm (L _ (InvisPat _ (HsTP _ (L _ (HsTyVar _ _ (L _ wn)))))) = Just (unwrapUserRdr wn)
        invis_pat_nm _ = Nothing

        unify_invis [] = ([], [])
        unify_invis parsed@((first_invis, _) : _)
          | all (null . fst) parsed = ([], map snd parsed)
          | otherwise =
              let by_col = transpose (map fst parsed)
                  chosen = [ fromMaybe (head col) (find (isJust . invis_pat_nm) col)
                           | col <- by_col ]
                  chosen_nms = map invis_pat_nm chosen
                  ren_row (ips, r) =
                    let ren = [ (old, tgt)
                              | (ip, Just tgt) <- zip ips chosen_nms
                              , Just old <- [invis_pat_nm ip]
                              , old /= tgt ]
                    in if null ren then r else renameRetainedMatch ren r
              in (if null first_invis then [] else chosen, map ren_row parsed)

        match_vis_rows vrs
          | Just con_rows <- traverse (indexed_row names) vrs
          = Just con_rows
          | not (null (init vrs))
          , Just init_rows <- traverse (indexed_row names) (init vrs)
          , L loc row@Match { m_pats = L pats_loc [source] } <- last vrs
          , let pat = stripParPat source
          , isRetainedVarPat pat
          = Just (init_rows ++ [L loc (row { m_pats = L pats_loc [pat] })])
          | otherwise = Nothing

    indexed_row names (L loc row@Match { m_pats = L pats_loc [source] })
      | let pat = stripParPat source
      , Just cname <- indexed_con_name pat
      , cname `elemNameSet` names
      = Just (L loc (row { m_pats = L pats_loc [pat] }))
    indexed_row _ _ = Nothing

    indexed_con_name (L _ (ParPat _ p))   = indexed_con_name p
    indexed_con_name (L _ (BangPat _ p))  = indexed_con_name p
    indexed_con_name (L _ (AsPat _ _ p))  = indexed_con_name p
    indexed_con_name (L _ (SigPat _ p _)) = indexed_con_name p
    indexed_con_name (L _ (ConPat { pat_con = L _ con })) = Just (unwrapUserRdr con)
    indexed_con_name _ = Nothing

    plain_visible_arrows_with_req 0 _ = True
    plain_visible_arrows_with_req n sigma = case coreFullView sigma of
      ForAllTy _ (Bndr _ Required) body -> plain_visible_arrows_with_req (n - 1) body
      _                                 -> plain_visible_arrows n sigma

    plain_visible_arrows 0 _ = True
    plain_visible_arrows n sigma = case coreFullView sigma of
      DepFunTy DepFunVisible _ body -> plain_visible_arrows (n - 1) body
      FunTy af _ mult _ body
        | isVisibleFunArg af, isManyTy mult -> plain_visible_arrows (n - 1) body
      _ -> False

    unguarded_row (L _ Match { m_grhss = GRHSs { grhssGRHSs = L _ (GRHS _ [] _) :| [] } }) = True
    unguarded_row _ = False

    has_nested_retained_con_matches :: [Int] -> MatchGroup GhcRn (LHsExpr GhcRn) -> Bool
    has_nested_retained_con_matches ret_cols (MG { mg_alts = L _ rows })
      = all unguarded_row rows
        && any (\r -> any isNestedRetainedConPat
                        [p | (col, p) <- zip [0 :: Int ..] (filter isVisArgLPat (hsLMatchPats r)), col `elem` ret_cols])
               rows

    -- Detect multi-column matrices where column 0 is a retained index mixing
    -- variables and constructors across equations (e.g. stepPN a Zero /
    -- stepPN Zero (Succ b), or tgt x LeRefl / tgt (Succ n) LeStep), routing
    -- them to Maranget specialization in 'desugarDepClauseTree'.
    has_mixed_matrix_wildcards :: [Int] -> MatchGroup GhcRn (LHsExpr GhcRn) -> Bool
    has_mixed_matrix_wildcards ret_cols gp@(MG { mg_alts = L _ rows })
      | 0 `elem` ret_cols
      , 0 : later@(_ : _) <- constructor_columns gp
      , length rows >= 2
      , all unguarded_row rows
      , let vis_rs = map (filter isVisArgLPat . hsLMatchPats) rows
            non_fb = case reverse vis_rs of
              last_ps : rev_init
                | all (\c -> maybe False isRetainedVarPat (listToMaybe (drop c last_ps))) (0 : later)
                -> reverse rev_init
              _ -> vis_rs
            col0_pats = [p | ps <- non_fb, p : _ <- [ps]]
            -- When no later constructor column is retained (only ordinary GADT
            -- columns follow), tcRetainedConMatches already handles all-con
            -- rows followed by trailing var rows via one shared fail join point
            -- without cloning the trailing row across unreachable constructors.
            has_var_before_con =
              any isRetainedConPat (dropWhile (not . isRetainedVarPat) col0_pats)
      = any isRetainedVarPat col0_pats && any isRetainedConPat col0_pats
        && (any (`elem` ret_cols) later || has_var_before_con)
      | otherwise = False

    has_multi_arg_indexed_gadt_matches :: [Int] -> [Int] -> MatchGroup GhcRn (LHsExpr GhcRn) -> Bool
    has_multi_arg_indexed_gadt_matches gadt_cols all_ret_cols gp@(MG { mg_alts = L _ rows })
      = arity >= 2
        && all unguarded_row rows
        && not (null c_cols)
        && any (`elem` gadt_cols) c_cols
      where
        c_cols = constructor_columns gp
        _ = all_ret_cols

    function_pattern_error = failWithTc $ TcRnRetainedQuantificationError RetainedFunctionPatterns

    constructor_columns gp =
      [ column
      | (column, pats) <- zip [0..] (transpose (visible_rows gp))
      , any isRetainedConPat pats ]
    visible_rows gp = map (filter isVisArgLPat . hsLMatchPats) (unLoc (mg_alts gp))

    matching_dep_columns :: (Id -> Bool) -> Int -> Type -> [Int]
    matching_dep_columns keep column sigma = case coreFullView sigma of
      DepFunTy DepFunVisible binder body
        | keep binder -> column : matching_dep_columns keep (column + 1) body
        | otherwise   -> matching_dep_columns keep (column + 1) body
      ForAllTy _ (Bndr _ Required) body -> matching_dep_columns keep (column + 1) body
      ForAllTy _ _ body                 -> matching_dep_columns keep column body
      FunTy af _ _ _ body
        | isVisibleFunArg af -> matching_dep_columns keep (column + 1) body
        | otherwise          -> matching_dep_columns keep column body
      _ -> []

    retained_columns = matching_dep_columns (\b -> isNativeIndexId b || isStrictRetainedRecordId b || isNativeNewtypeId b)

    -- See Note [Function-valued retained binders] in GHC.Core.Type.
    has_function_binder :: Type -> Bool
    has_function_binder ty = case coreFullView ty of
      DepFunTy _ binder body -> isNativeIndexFunctionId binder || has_function_binder body
      ForAllTy _ _ body -> has_function_binder body
      FunTy _ _ _ _ body -> has_function_binder body
      _ -> False

    all_fun_cols_are_vars :: MatchGroup GhcRn (LHsExpr GhcRn) -> Bool
    all_fun_cols_are_vars gp =
      let fun_cols = matching_dep_columns isNativeIndexFunctionId 0 ty
      in null fun_cols
         || all (\r -> all (\c -> maybe True isRetainedVarPat (listToMaybe (drop c r))) fun_cols)
                (visible_rows gp)

    variable_retained_patterns :: Type -> [LPat GhcRn] -> Bool
    variable_retained_patterns _ [] = True
    variable_retained_patterns ty (pat : pats) = case coreFullView ty of
      DepFunTy DepFunVisible _ body ->
        isRetainedVarPat pat && variable_retained_patterns body pats
      ForAllTy _ (Bndr _ Required) body -> variable_retained_patterns body pats
      FunTy af _ _ _ body
        | isVisibleFunArg af -> variable_retained_patterns body pats
        | otherwise -> variable_retained_patterns body (pat : pats)
      ForAllTy _ binder body
        | isInvisibleForAllTyFlag (binderFlag binder) ->
            variable_retained_patterns body (pat : pats)
      _ -> False

    first_retained_constructor pats
      | DepFunTy DepFunVisible _ _ <- coreFullView ty
      = maybe False isRetainedConPat (listToMaybe (filter isVisArgLPat pats))
      | starts_with_req_then_retained ty
      = maybe False isRetainedConPat (listToMaybe (drop (leading_req_count ty) (filter isVisArgLPat pats)))
      | otherwise = False

{- Note [Equations over an indexed retained argument]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
When a single-argument function matches prefix constructors of an indexed GADT
retained binder, 'tcRetainedMatches' binds one shared runtime variable and
checks the equations via 'tcIndexedCaseMatches', preserving guard order and
source error contexts. Multi-argument unguarded clauses over indexed GADT
retained binders lower via 'desugarDepClauseTree' to nested @case@ expressions
that likewise dispatch to 'tcIndexedCaseMatches'.
-}

{- Note [Checked retained lambdas]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
'tcRetainedMatches' checks both signed function bindings and checked lambdas
against an expected dependent @Pi@ telescope (GHC Proposal #281; Goguen,
McBride & McKinna 2006):
- Preserve the source lambda variant, visible arity, and outer skolemised
  binders ('invis_pat_tys'). Usage scaling stays at the caller.
- Select the constructor-matrix path only when the leading expected argument is
  a visible 'DepFunTy'; ordinary leading constructor patterns before a retained
  result use 'tcRetainedVarMatches' without eta-expanding the result.
- Keep leading required @forall@ wrappers outside any runtime value pattern.
-}

-- | Find a retained binder after ordinary arrows and erased foralls.
hasRetainedFunTy :: Type -> Bool
hasRetainedFunTy ty = case coreFullView ty of
  DepFunTy (VisibleDepFun _) _ _ -> True
  ForAllTy _ binder result
    | isInferredForAllTyFlag (binderFlag binder)
    , DepFunTy DepFunInvisible _ _ <- coreFullView result -> True
    | otherwise -> hasRetainedFunTy result
  FunTy _ _ _ _ result -> hasRetainedFunTy result
  _ -> False

-- | Lexical bindings installed inside each branch of a motive-checked @case@:
-- an optional @(scrutinee_names, motive_id)@ pair plus @(capture_names, shared_name)@
-- aliases resolved against the pattern-bound @Id@s of that branch.
type MotiveLexEnv = (Maybe ([Name], Id), [([Name], Name)])

noMotiveLexEnv :: MotiveLexEnv
noMotiveLexEnv = (Nothing, [])

data DepCaseSpec
  = DepVarScrut  Bool Mult Id TcCoercionN TcType (Bag EvBind)
  | DepCallScrut Type Id [Type] Type (LHsExpr GhcTc)

-- | Elaborate a checked dependent @case@ on a local variable through a shared
-- motive telescope. See Note [Source retained case refinement].
tcRetainedCase :: Bool -> Mult -> Id -> MatchGroup GhcRn (LHsExpr GhcRn) -> ExpRhoType
               -> TcM (Maybe (HsExpr GhcTc))
tcRetainedCase dependent scrut_mult index
  = tcDependentCaseWithMotive (DepVarScrut dependent scrut_mult index (mkNomReflCo domain) domain emptyBag)
  where
    domain = varType index

-- | Elaborate a checked dependent @case@ on a local variable whose domain
-- normalises via a nominal coercion to a supported algebraic index domain.
-- See Note [Normalising open-family dependent case scrutinees].
tcRetainedCaseWithDomain
  :: Bool -> Mult -> Id -> TcCoercionN -> TcType -> Bag EvBind
  -> MatchGroup GhcRn (LHsExpr GhcRn) -> ExpRhoType
  -> TcM (Maybe (HsExpr GhcTc))
tcRetainedCaseWithDomain dependent scrut_mult index fam_co norm_domain ev_binds
  = tcDependentCaseWithMotive (DepVarScrut dependent scrut_mult index fam_co norm_domain ev_binds)

-- | Normalise a scrutinee variable's type to a supported algebraic or strict
-- retained record domain via family axioms and lexical nominal Givens.
-- Returns 'Nothing' when the type is already normalised or does not reduce to
-- a supported domain.
-- See Note [Normalising open-family dependent case scrutinees].
tcNormaliseRetainedScrutineeDomain :: Id -> TcM (Maybe (TcCoercionN, TcType, Bag EvBind))
tcNormaliseRetainedScrutineeDomain index = do
  ty0 <- liftZonkM (zonkTcType (varType index))
  if not (isNativeOpaqueValueType ty0)
    then pure Nothing
    else if isNativeIndexType ty0 || isStrictRetainedRecordType ty0 || isNativeNewtypeDomain ty0
      then pure (Just (mkNomReflCo ty0, ty0, emptyBag))
      else case tcSplitTyConApp_maybe (coreFullView ty0) of
        Just (tc, _) | isTypeFamilyTyCon tc -> do
          ct_loc <- getCtLocM PatCheckOrigin Nothing
          Reduction co1 ty1 <- runTcSEqualities (rewriteFamilyAxioms ct_loc ty0)
          if isNativeIndexType ty1 || isStrictRetainedRecordType ty1 || isNativeNewtypeDomain ty1
            then pure (Just (co1, ty1, emptyBag))
            else refine_with_givens ct_loc co1 ty1
        _ -> pure Nothing
  where
    refine_with_givens ct_loc co1 ty1 = case tcSplitTyConApp_maybe (coreFullView ty1) of
      Just (tc, args) | isTypeFamilyTyCon tc -> do
        givens <- filter (nominal_eq . varType) <$> getLexicalGivens
        if null givens
          then pure Nothing
          else do
            let given_loc = mkGivenLoc (ctLocLevel ct_loc) (getSkolemInfo unkSkol) (ctLocEnv ct_loc)
            (Reduction co2 ty2, ev_binds) <- runTcS $ do
              solveSimpleGivens (mkGivens given_loc givens)
              Reduction ca ty_mid <- rewriteTyConAppArgsNom ct_loc tc args
              Reduction cf ty_end <- rewriteFamilyAxioms ct_loc ty_mid
              pure (Reduction (mkTransCo ca cf) ty_end)
            if not (ty1 `tcEqType` ty2)
               && isNativeOpaqueValueType ty2
               && (isNativeIndexType ty2 || isStrictRetainedRecordType ty2 || isNativeNewtypeDomain ty2)
              then pure (Just (mkTransCo co1 co2, ty2, evBindMapBinds ev_binds))
              else pure Nothing
      _ -> pure Nothing

    nominal_eq p
      | not (isFamFreeTy p) = False
      | Just (Nominal, _, _) <- getEqPredTys_maybe p = True
      | Just (cls, _) <- getClassPredTys_maybe p = cls == eqClass || cls == heqClass
      | otherwise = False

-- | Elaborate a checked dependent @case@ on an opaque call through a strict
-- alias and shared motive telescope. See Note [Source opaque call refinement].
tcRetainedCallCase :: Type -> LHsExpr GhcTc
                   -> MatchGroup GhcRn (LHsExpr GhcRn) -> ExpRhoType
                   -> TcM (Maybe (HsExpr GhcTc))
tcRetainedCallCase call_ty@(nativeCallSpine_maybe -> Just (fun, indices, domain)) scrut matches exp_ty
  = tcDependentCaseWithMotive (DepCallScrut call_ty fun indices domain scrut) matches exp_ty
tcRetainedCallCase call_ty@(TyConApp table indices) scrut matches exp_ty
  | Just fun <- source_head scrut
  , sourceTableTermOcc (nameOccName (tyConName table)) == Just (nameOccName (idName fun))
  , nameModule_maybe (tyConName table) == nameModule_maybe (idName fun)
  = tcDependentCaseWithMotive (DepCallScrut call_ty fun indices (typeKind call_ty) scrut) matches exp_ty
  where
    source_head (L _ e) = case e of
      HsApp _ f _                  -> source_head f
      HsAppType _ f _              -> source_head f
      HsPar _ f                    -> source_head f
      HsPragE _ (HsPragSCC{}) f    -> source_head f
      XExpr (WrapExpr _ f)         -> source_head (noLocA f)
      HsVar _ (L _ f)              -> Just f
      _                            -> Nothing
tcRetainedCallCase _ _ _ _ = pure Nothing

-- | Unified motive-abstracting dependent @case@ checker for variable and
-- opaque-call scrutinees, using lexical 'TcLclEnv' bindings, 'tcl_source_let_views',
-- and nominal constructor Givens instead of SYB branch-AST rewriting.
-- See Note [Source retained case refinement] and Note [Source opaque call refinement].
tcDependentCaseWithMotive
  :: DepCaseSpec -> MatchGroup GhcRn (LHsExpr GhcRn) -> ExpRhoType
  -> TcM (Maybe (HsExpr GhcTc))
tcDependentCaseWithMotive _ (MG { mg_alts = L _ [] }) _ = pure Nothing
tcDependentCaseWithMotive DepVarScrut{} (MG { mg_ext = (Generated DepClauseForce SkipPmc, _) }) _
  = pure Nothing
tcDependentCaseWithMotive DepVarScrut{} (MG { mg_ext = (Generated DepClauseNewtype _, _) }) _
  = pure Nothing
tcDependentCaseWithMotive DepVarScrut{} (MG { mg_ext = (Generated OtherExpansion SkipPmc, _)
                                          , mg_alts = L _ [L _ Match{m_pats = L _ [pat]}] }) _
  | isRetainedVarPat pat, hasClausePatBang pat = pure Nothing
  -- See Note [Dependent clause-tree compilation with join points].
tcDependentCaseWithMotive spec raw_matches exp_ty@(Check _)
  = normalizeRetainedMatchGroup raw_matches >>= tcDependentCaseWithMotiveNorm spec exp_ty
tcDependentCaseWithMotive _ _ _ = pure Nothing

tcDependentCaseWithMotiveNorm
  :: DepCaseSpec -> ExpRhoType -> MatchGroup GhcRn (LHsExpr GhcRn)
  -> TcM (Maybe (HsExpr GhcTc))
tcDependentCaseWithMotiveNorm _ _ (MG { mg_alts = L _ [] }) = pure Nothing
tcDependentCaseWithMotiveNorm spec (Check result_ty) matches@(MG { mg_alts = L loc alternatives }) =
  case spec of
    DepVarScrut dependent scrut_mult index fam_co domain ev_binds -> do
      -- See Note [Kind-dependent variables of a dependent case] and
      -- Note [Normalising open-family dependent case scrutinees].
      let domain0    = varType index
          has_fam_co = not (isReflCo fam_co)
          kind_dependent = mentionsKindDependentTyVar index
          depends ty = anyFreeVarsOfType (== index) ty && not (kind_dependent ty)
          lookup_case_names = do
            let nms = nameSetElemsStable (retainedCaseNames matches)
            catMaybes <$> forM nms (\nm -> do
              thing <- tcLookupLcl_maybe nm
              pure $ case thing of
                Just (ATcId { tct_id = v }) | isLocalId v, not (isCoVar v) -> Just (nm, v)
                _ -> Nothing)
          -- See Note [Kind-dependent variables of a dependent case].
          anchored_of resolved all_gs = do
            tyvar_tys <- fmap catMaybes $ forM (nameSetElemsStable (retainedCaseNames matches)) $ \nm -> do
              thing <- tcLookupLcl_maybe nm
              case thing of
                Just (ATyVar _ tv) -> Just <$> liftZonkM (zonkTcType (mkTyVarTy tv))
                _                  -> pure Nothing
            let kd_tys = [result_ty | kind_dependent result_ty]
                         ++ [varType v | (_, v) <- resolved, kind_dependent (varType v)]
                         ++ [varType g | g <- all_gs, kind_dependent (varType g)]
                         ++ [ty | ty <- tyvar_tys, kind_dependent ty]
                free_local_ids ty =
                  [ f | f <- tyCoVarsOfTypeList ty
                  , isId f, not (isCoVar f), isLocalId f, f /= index ]
                seed = mkVarSet (concatMap free_local_ids kd_tys)
                close acc =
                  let more =
                        [ u
                        | (_, v) <- resolved
                        , v /= index
                        , v `elemVarSet` acc || anyFreeVarsOfType (`elemVarSet` acc) (varType v)
                        , u <- v : free_local_ids (varType v)
                        , not (u `elemVarSet` acc) ]
                        ++ [ u
                           | ty <- map varType all_gs ++ [result_ty]
                           , anyFreeVarsOfType (`elemVarSet` acc) ty
                           , u <- free_local_ids ty
                           , not (u `elemVarSet` acc) ]
                  in if null more then acc else close (extendVarSetList acc more)
            pure (close seed)
          dep_givens anchored all_gs =
            let ok_g g = depends (varType g) && not (anyFreeVarsOfType (`elemVarSet` anchored) (varType g))
            in filter ok_g all_gs
          dep_captures anchored resolved gs =
            let anchored_ty ty = anyFreeVarsOfType (`elemVarSet` anchored) ty
                ok_cap v = depends (varType v) && not (v `elemVarSet` anchored) && not (anchored_ty (varType v))
                named = nub [v | (_, v) <- resolved, ok_cap v]
                types = [result_ty | depends result_ty && not (anchored_ty result_ty)] ++ map varType (gs ++ named)
                extra = [ v | v <- tyCoVarsOfTypesList types, isId v, not (isCoVar v)
                        , isLocalId v, ok_cap v, v `notElem` named ]
            in scopedSort (named ++ extra)
          use_application = do
            has_dep <- if dependent then pure True else tcHasDepImports
            if not has_dep || not (dependent || isNativeIndexId index || isStrictRetainedRecordId index || isNativeNewtypeId index)
              then pure False
              else do
                let retained_worker_ty ty = case coreFullView ty of
                      DepFunTy DepFunVisible b body ->
                        (varType b `eqType` domain
                         || varType b `eqType` domain0
                         || (dependent && anyFreeVarsOfType (const True) (varType b)))
                        && anyFreeVarsOfType (== b) body
                      ForAllTy _ _ body
                        | dependent -> retained_worker_ty body
                      FunTy { ft_af = af, ft_res = res }
                        | dependent, not (isVisibleFunArg af) -> retained_worker_ty res
                      DepDictTy _ body
                        | dependent -> retained_worker_ty body
                      _ -> False
                    retained_worker (ATcId { tct_id = w }) = retained_worker_ty (varType w)
                    retained_worker _                      = False
                    strip_head (HsPar _ e)       = strip_head (unLoc e)
                    strip_head (HsAppType _ f _) = strip_head (unLoc f)
                    strip_head e                 = e
                    known_local_app (HsApp _ fn arg)
                      | HsVar _ (L _ (WithUserRdr _ w_nm)) <- strip_head (unLoc fn)
                      , HsVar _ (L _ (WithUserRdr _ a_nm)) <- unLoc (stripParensLHsExpr arg) = do
                          mb_a <- tcLookupLcl_maybe a_nm
                          case mb_a of
                            Just (ATcId { tct_id = av }) | av == index -> do
                              mb_lcl <- tcLookupLcl_maybe w_nm
                              case mb_lcl of
                                Just thing -> pure (retained_worker thing)
                                Nothing
                                  | dependent, isVarName w_nm, isExternalName w_nm -> do
                                      mb_id <- tcLookupIdMaybe w_nm
                                      pure (maybe False (retained_worker_ty . varType) mb_id)
                                  | otherwise -> pure False
                            _ -> pure False
                    known_local_app _ = pure False
                worker_in_scope <- if dependent
                                   then pure True
                                   else anyNameEnv retained_worker <$> getLclTypeEnv
                if not worker_in_scope
                  then pure False
                  else do
                    complete <- completeRetainedCaseRows domain alternatives
                    known <- if complete then hasRetainedApplication known_local_app matches else pure False
                    if not known
                      then pure False
                      else if dependent then pure True
                           else do
                             resolved_app <- lookup_case_names
                             gs_app <- dep_givens emptyVarSet <$> getNativeGivens
                             pure (null (dep_captures emptyVarSet resolved_app gs_app) && null gs_app)
      (resolved_nms0, all_native_givens, anchored) <-
        if dependent
        then do
          res    <- lookup_case_names
          all_gs <- getNativeGivens
          anc    <- anchored_of res all_gs
          pure (res, all_gs, anc)
        else pure ([], [], emptyVarSet)
      let givens   = if dependent then dep_givens anchored all_native_givens else []
          captures = if dependent then dep_captures anchored resolved_nms0 givens else []
          mentions_anchored ty = anyFreeVarsOfType (`elemVarSet` anchored) ty
          anchored_prevented =
            any (\(_, v) -> depends (varType v) && (v `elemVarSet` anchored || mentions_anchored (varType v)))
                resolved_nms0
            || (depends result_ty && mentions_anchored result_ty)
      need_eqv0 <- if dependent
                   then (|| anchored_prevented) <$> case_mentions kind_dependent
                   else pure False
      has_let_view <- if dependent
                      then (index `elemVarEnv`) . tcl_source_let_views . tcl_lcl_ctxt <$> getLclEnv
                      else pure False
      let explicit0 = dependent && (not (null captures) || not (null givens) || depends result_ty
                                    || need_eqv0)
          grhss_list = map (m_grhss . unLoc) alternatives
      -- Trigger branch refinement when a branch type annotation names the
      -- scrutinee, or when the scrutinee has an in-scope source-let equality,
      -- if the alternatives form a supported constructor match.
      ty_ann <- if dependent && not explicit0
                   && isLiftedTypeKind (typeKind result_ty)
                   && (has_let_view || hasVarTypeAnnotation (idName index) grhss_list)
                then isJust <$> tryTcDiscardingErrs (pure Nothing)
                       (Just <$> resolve_case_rows (Scaled (idMult index) domain) True True)
                else pure False
      let explicit = explicit0 || ty_ann
          need_eqv = need_eqv0 || has_let_view
      application <- if explicit || not (isTauTy result_ty)
                        || not (isLiftedTypeKind (typeKind result_ty))
                        || anyFreeVarsOfType (const True) result_ty
                     then pure False
                     else use_application
      unbanged_nt_case <-
        if isNativeNewtypeDomain domain && not (null alternatives)
        then allM (\case
                     L _ (Match { m_pats = L _ [pat] }) -> isUnbangedNewtypePat domain pat
                     _ -> pure False) alternatives
        else pure False
      if not (explicit || application) || unbanged_nt_case
        then pure Nothing
        else setSrcSpanA loc $ do
          check_common_preconditions
          let idx_mult = idMult index
          tcEqMult (OccurrenceOf (idName index)) scrut_mult idx_mult
          -- Nested constructor patterns are checked in place.
          -- See Note [Nested retained constructor patterns].
          resolved_nms <- if dependent then pure resolved_nms0 else lookup_case_names
          constructors <- resolve_case_rows (Scaled idx_mult domain) (not application) True
          motive_idx   <- setVarTermMode (varTermMode index) <$>
                          newSysLocalId (occNameFS (getOccName index)) idx_mult domain
          -- When the scrutinee domain needed zonking or family reduction,
          -- zonk the index metadata and dependent types so TermVarTy kinds
          -- match fam_co during motive substitution.
          let need_zonk = has_fam_co || not (domain0 `eqType` domain)
          (index_ty_var, result_ty_z, cap_tys_z, given_tys_z) <-
            if need_zonk
              then liftZonkM $ do
                iz  <- zonkId index
                rz  <- zonkTcType result_ty
                czs <- mapM (zonkTcType . varType) captures
                gzs <- mapM (zonkTcType . varType) givens
                pure (iz, rz, czs, gzs)
              else pure (index, result_ty, map varType captures, map varType givens)
          let in_scope = mkInScopeSetList
                (motive_idx : tyCoVarsOfCoList fam_co
                  ++ tyCoVarsOfTypesList (result_ty_z : varType index_ty_var : given_tys_z ++ cap_tys_z))
              motive_expr
                | has_fam_co = Cast (Var motive_idx) (SubCo (mkSymCo fam_co))
                | otherwise  = Var motive_idx
              subst0   = Subst.mkIdSubst in_scope (unitVarEnv index motive_expr)
              used_as_idx v = any (anyFreeVarsOfType (== v)) (result_ty_z : cap_tys_z ++ given_tys_z)
              bind_cap scope (v, v_ty) = do
                nm <- newSysName (nameOccName (idName v))
                let sh = mkLocalId nm (idMult v) (Subst.substTy scope v_ty)
                pure (extendIdSubstWithClone scope v sh, sh)
          (cap_subst, shared) <- mapAccumLM bind_cap subst0 (zip captures cap_tys_z)
          let generalize = Subst.substTy cap_subst
          dictionaries <- newEvVars (map generalize given_tys_z)
          -- The scrutinee is equal to the motive index. Each branch gets this
          -- equality at its constructor.
          -- See Note [Kind-dependent variables of a dependent case].
          let motive_cast = mkCastTy (TermVarTy motive_idx) (mkSymCo fam_co)
          eqv <- if need_eqv
                 then Just <$> newEvVar (mkNomEqPred (TermVarTy index_ty_var) motive_cast)
                 else pure Nothing
          let all_dicts    = dictionaries ++ maybeToList eqv
              shared_names = map idName shared
              aliases_of v = nub (idName v : [nm | (nm, u) <- resolved_nms, u == v])
              lex_env      = ( Just (aliases_of index, motive_idx)
                             , [(aliases_of c, sh_nm) | (c, sh_nm) <- zip captures shared_names] )
              matches'     = prepare_motive_alts Nothing application shared_names constructors
              arg_tys      = map (\v -> mkCheckExpFunPatTy (Scaled (idMult v) (varType v)))
                                 (motive_idx : shared ++ all_dicts)
              cap_plan v b = if used_as_idx v then RetainedConIndex b else RetainedConValue
              plan         = RetainedConIndex motive_idx
                             : zipWith cap_plan captures shared
                             ++ map RetainedConDict all_dicts
          checked <- maybe id (const (withMotiveScrutinee index)) eqv $
                     tcRetainedConEntryWithEnv lex_env [] arg_tys plan
                       (mkCheckExpType (if kind_dependent result_ty_z || mentions_anchored result_ty_z
                                        then result_ty_z
                                        else generalize result_ty_z)) matches'
          mapM_ (\v -> tcEmitBindingUsage (scaleUE (idMult v) (singleUsageUE v))) captures
          -- The checked alternatives keep their contexts. LamCases makes
          -- the pattern-match checker treat them as case alternatives.
          -- See Note [Refuting absurd foreach branches via GADT indices].
          let fun     = HsLam noAnn LamCases checked
              idx_arg = noLocA (mkHsWrap (mkWpCastN fam_co) (HsVar noExtField (noLocA index)))
              args    = map (noLocA . HsVar noExtField . noLocA) captures
              applied = foldl' (\f a -> HsApp noExtField (noLocA f) a)
                               (HsApp noExtField (noLocA fun) idx_arg) args
              evidence = map (EvExpr . evId) givens
                         ++ [evCoercion (mkNomReflCo (TermVarTy index_ty_var)) | isJust eqv]
              ev_wrap  = if isEmptyBag ev_binds then idHsWrapper else mkWpLet (EvBinds ev_binds)
          pure (Just (mkHsWrap (ev_wrap <.> mkWpEvApps evidence) applied))

    DepCallScrut call_ty fun indices domain scrut -> do
      let call_ids = filter (\v -> isId v && not (isCoVar v)) (tyCoVarsOfTypeList call_ty)
          family_view ty = do
            ty' <- liftZonkM (zonkTcType ty)
            ct_loc <- getCtLocM PatCheckOrigin Nothing
            runTcSEqualities (rewriteFamilyAxioms ct_loc ty')
          -- See Note [Kind-dependent variables of a dependent case].
          kind_dependent ty = any (\v -> retainedCallOccurs call_ty (varType v))
                                  (tyCoVarsOfTypeList ty)
          depends ty
            | kind_dependent ty = pure False
            | retainedCallOccurs call_ty ty = pure True
            | all (\v -> anyFreeVarsOfType (== v) ty) call_ids
            = retainedCallOccurs call_ty . (\(Reduction _ v) -> v) <$> family_view ty
            | otherwise = pure False
      let call_nms = nameSetElemsStable (retainedCaseNames matches)
      resolved_call_all <- fmap catMaybes $ forM call_nms $ \nm -> do
        thing <- tcLookupLcl_maybe nm
        pure $ case thing of
          Just (ATcId { tct_id = v }) | isLocalId v, not (isCoVar v) -> Just (nm, v)
          _ -> Nothing
      call_tyvar_tys <- fmap catMaybes $ forM call_nms $ \nm -> do
        thing <- tcLookupLcl_maybe nm
        case thing of
          Just (ATyVar _ tv) -> Just <$> liftZonkM (zonkTcType (mkTyVarTy tv))
          _                  -> pure Nothing
      all_call_givens <- getNativeGivens
      let call_kd_tys = [result_ty | kind_dependent result_ty]
                        ++ [varType v | (_, v) <- resolved_call_all, kind_dependent (varType v)]
                        ++ [varType g | g <- all_call_givens, kind_dependent (varType g)]
                        ++ [ty | ty <- call_tyvar_tys, kind_dependent ty]
          call_free_local_ids ty =
            [ f | f <- tyCoVarsOfTypeList ty
            , isId f, not (isCoVar f), isLocalId f ]
          call_anc_seed = mkVarSet (concatMap call_free_local_ids call_kd_tys)
          close_call_anc acc =
            let more =
                  [ u
                  | (_, v) <- resolved_call_all
                  , v `elemVarSet` acc || anyFreeVarsOfType (`elemVarSet` acc) (varType v)
                  , u <- v : call_free_local_ids (varType v)
                  , not (u `elemVarSet` acc) ]
                  ++ [ u
                     | ty <- map varType all_call_givens ++ [result_ty]
                     , anyFreeVarsOfType (`elemVarSet` acc) ty
                     , u <- call_free_local_ids ty
                     , not (u `elemVarSet` acc) ]
            in if null more then acc else close_call_anc (extendVarSetList acc more)
          anchored_call = close_call_anc call_anc_seed
          mentions_call_anchored ty = anyFreeVarsOfType (`elemVarSet` anchored_call) ty
      resolved_caps_info <- forM resolved_call_all $ \(nm, v) -> do
        dep <- depends (varType v)
        if not dep
          then pure (Nothing, False)
          else if v `elemVarSet` anchored_call || mentions_call_anchored (varType v)
          then pure (Nothing, True)
          else do
            unless (isManyTy (idMult v)) $
              failWithTc (TcRnRetainedQuantificationError (RetainedPatternType (varType v)))
            pure (Just (nm, v), False)
      let resolved_caps = catMaybes (map fst resolved_caps_info)
          anchored_call_cap_prevented = or (map snd resolved_caps_info)
          captures = nub (map snd resolved_caps)
          -- Refine a complete case on a dependent call when a branch uses a
          -- GADT or retained constructor and the result or a referenced local
          -- mentions the call's variables (for example Sorted cmp (x : y : ys)
          -- containing NotGT (cmp x y) inside SCons).
          gadt_call_trigger = do
            if not (isLiftedTypeKind (typeKind result_ty)
                    && isTauTy result_ty
                    && (isNativeIndexType domain || isStrictRetainedRecordType domain || isNativeNewtypeDomain domain))
              then pure False
              else do
                let nms = nameSetElemsStable (retainedCaseNames matches)
                uses_gadt <- anyM is_indexed_con_name nms
                if not uses_gadt
                  then pure False
                  else if null call_ids || any (\v -> anyFreeVarsOfType (== v) result_ty) call_ids
                       then pure True
                       else anyM (local_mentions_call_ids call_ids) nms
          is_indexed_con_name nm
            | isDataOcc (nameOccName nm) = do
                mb_cl <- tryTcDiscardingErrs (pure Nothing) (Just <$> tcLookupGlobal nm)
                pure $ case mb_cl of
                  Just (AConLike (RealDataCon dc)) ->
                    not (isVanillaDataCon dc) || not (null (dataConRepArgBinders dc))
                  _ -> False
            | otherwise = pure False
          local_mentions_call_ids cids nm = do
            thing <- tcLookupLcl_maybe nm
            pure $ case thing of
              Just (ATcId { tct_id = v })
                | isLocalId v, not (isCoVar v)
                -> any (\c -> anyFreeVarsOfType (== c) (varType v)) cids
              _ -> False
      givens <- filterM (\g ->
        if mentions_call_anchored (varType g) then pure False else depends (varType g)) all_call_givens
      result_depends <- depends result_ty
      kind_trigger <- case_mentions kind_dependent
      let anchored_call_prevented =
            anchored_call_cap_prevented || (result_depends && mentions_call_anchored result_ty)
          existing_trigger = not (null captures) || not (null givens) || kind_trigger
                             || anchored_call_prevented
                             || result_depends || hasCallTypeAnnotation fun indices matches
      metadata_trigger <- if existing_trigger
                          then pure False
                          else do
                            complete <- completeRetainedCaseRows domain alternatives
                            if complete
                              then do
                                worker_hit <- hasRetainedApplication (namedCallWorkerApp domain depends) matches
                                if worker_hit
                                  then pure True
                                  else gadt_call_trigger
                              else pure False
      unbanged_nt_case <-
        if isNativeNewtypeDomain domain && not (null alternatives)
        then allM (\case
                     L _ (Match { m_pats = L _ [pat] }) -> isUnbangedNewtypePat domain pat
                     _ -> pure False) alternatives
        else pure False
      if not (existing_trigger || metadata_trigger) || unbanged_nt_case
        then pure Nothing
        else do
          -- Record the source table before emitting NativeCaseAlias so
          -- pruneUnusedIndexedLookups retains the local table and its owner's
          -- SourceTableId, and reject rule-rewritten tables cleanly.
          table_ok <- case call_ty of
            TyConApp table args
              | isJust (sourceTableTermOcc (nameOccName (tyConName table)))
              -> if existing_trigger
                   then True <$ setSrcSpanA loc (sourceTableFamilyAppUse table args)
                   else tryTcDiscardingErrs (pure False)
                          (True <$ setSrcSpanA loc (sourceTableFamilyAppUse table args))
            _ -> pure True
          let transport proof ty = do
                Reduction fam_co fam_ty <- family_view ty
                let alias_co = mkSymCo (mkCoVarCo proof)
                mkTransCo fam_co <$> tcRetainedCallCoercion call_ty alias_co fam_ty
              new_alias = do
                alias <- newSysLocalId (fsLit "call_index") ManyTy domain
                proof <- newEvVar (mkNomEqPred (TermVarTy alias) call_ty)
                pure (alias, proof)
              use_indexed_case = case call_ty of
                TyConApp table _ | isJust (sourceTableTermOcc (nameOccName (tyConName table))) ->
                  result_depends && not kind_trigger && null captures && null givens
                  && maybe False (isBoxedDataTyCon . fst) (splitTyConApp_maybe (coreFullView result_ty))
                  && single_existential_match domain alternatives
                _ -> False
          if not table_ok
            then pure Nothing
            else if use_indexed_case
            then setSrcSpanA loc $ do
              check_common_preconditions
              (alias, proof) <- new_alias
              result_co <- transport proof result_ty
              let alias_result = pSnd (coercionKind result_co)
              (binds, checked) <- tcExtendIdEnv [alias] $
                checkConstraints (SigTypeSkol GenSigCtxt) [] [proof] $
                  tcIndexedCaseMatches alias CaseAlt (Scaled ManyTy domain)
                    matches (mkCheckExpType alias_result)
              let branch = HsCase CaseAlt (nlHsVar alias) checked
                  transported = mkHsWrap (mkWpEvLams [proof] <.> mkWpLet binds)
                                  (mkHsWrapCo (mkSymCo result_co) branch)
                  match = Match noExtField (LamAlt LamSingle)
                            (noLocA [noLocA (VarPat noExtField (noLocA alias))])
                            (unguardedGRHSs (locA loc) (noLocA transported) noAnn)
                  motive = HsLam noAnn LamSingle (MG
                    { mg_ext = MatchGroupTc [Scaled ManyTy domain] (mkLamType proof result_ty)
                                 (Generated OtherExpansion SkipPmc)
                    , mg_alts = noLocA [noLocA match] })
                  applied_ty = mkPhiTy [mkNomEqPred call_ty call_ty] result_ty
                  applied = XExpr (RetainedAppTc DepFunVisible applied_ty (noLocA motive) scrut)
              pure (Just (mkHsWrap (mkWpEvApps [evCoercion (mkNomReflCo call_ty)]) applied))
            else setSrcSpanA loc $ do
              check_common_preconditions
              constructors <- resolve_case_rows (Scaled ManyTy domain) False False
              (alias, proof) <- new_alias
              result_co   <- if kind_dependent result_ty || mentions_call_anchored result_ty
                             then pure (mkNomReflCo result_ty)
                             else transport proof result_ty
              capture_cos <- mapM (transport proof . varType) captures
              given_cos   <- mapM (transport proof . varType) givens
              motive_idx  <- newSysLocalId (fsLit "call_motive") ManyTy domain
              motive_proof <- newEvVar (mkNomEqPred (TermVarTy motive_idx) call_ty)
              let in_scope = mkInScopeSetList
                    (alias : motive_idx : proof : motive_proof
                      : concatMap tyCoVarsOfCoList (result_co : given_cos ++ capture_cos)
                      ++ tyCoVarsOfTypesList
                           (call_ty : result_ty : map varType (givens ++ captures)))
                  subst0     = Subst.extendCvSubst
                                 (Subst.mkIdSubst in_scope (unitVarEnv alias (Var motive_idx)))
                                 proof (mkCoVarCo motive_proof)
                  generalize = Subst.substTy subst0 . pSnd . coercionKind
              old_dictionaries <- newEvVars (map generalize given_cos)
              shared_names     <- mapM (newSysName . nameOccName . idName) captures
              let dictionaries = motive_proof : old_dictionaries
                  aliases_of c = nub (idName c : [nm | (nm, u) <- resolved_caps, u == c])
                  lex_env      = (Nothing, [(aliases_of c, sh_nm) | (c, sh_nm) <- zip captures shared_names])
                  matches'     = prepare_motive_alts (Just (fun, indices)) False shared_names constructors
                  pat_tys      = map (mkCheckExpFunPatTy . Scaled ManyTy)
                                   (domain : map varType dictionaries ++ map generalize capture_cos)
                  plan         = RetainedConIndex motive_idx
                                 : map RetainedConDict dictionaries
                                 ++ map (const RetainedConValue) captures
              checked <- tcRetainedConEntryWithEnv lex_env [] pat_tys plan
                           (mkCheckExpType (generalize result_co)) matches'
              strict <- xoptM LangExt.Strict
              mapM_ (tcEmitBindingUsage . singleUsageUE) captures
              let protect_row (L rloc row@(Match { m_pats = L ploc (first : rest) }))
                    = L rloc (row { m_pats = L ploc (first : map (noLocA . LazyPat noExtField) rest) })
                  protect_row row = row
                  checked' | strict, MG { mg_alts = L gloc rows } <- checked
                           = checked { mg_alts = L gloc (map protect_row rows) }
                           | otherwise = checked
                  motive     = HsLam noAnn LamCases checked'
                  alias_arg  = noLocA (HsVar noExtField (noLocA alias))
                  ev_args    = zipWith (\g co -> if isCoVar g
                                                 then evCoercion (mkCoCast (mkCoVarCo g) (mkSubCo co))
                                                 else evCast (Var g) (mkSubCo co))
                                       givens given_cos
                  with_ev    = mkHsWrap (mkWpEvApps (evCoercion (mkCoVarCo proof) : ev_args))
                                 (HsApp noExtField (noLocA motive) alias_arg)
                  cap_args   = zipWith (\v co -> mkLHsWrapCo co (noLocA (HsVar noExtField (noLocA v))))
                                       captures capture_cos
                  applied    = foldl' (\f a -> HsApp noExtField (noLocA f) a) with_ev cap_args
                  transported = mkHsWrapCo (mkSymCo result_co) applied
              pure (Just (XExpr (NativeCaseAlias scrut alias proof result_ty (noLocA transported))))
  where
    -- Select the existing indexed case checker for a single existential row.
    -- See Note [Source opaque call refinement].
    single_existential_match domain [L _ Match{m_pats = L _ [pat], m_grhss = grhss}]
      | Just (tc, _) <- splitTyConApp_maybe (coreFullView domain)
      , [con] <- runtimeTyConDataCons tc
      , (_, _ : _, [], [], _, _) <- dataConFullSig con
      , null (dataConRepArgBinders con), isNativeIndexedGadtCon con
      , ConPat{pat_con = L _ (WithUserRdr _ name), pat_args = PrefixCon _ fields} <- unLoc (retainedConPat pat)
      = name == dataConName con && grhssIsExhaustive grhss && all isRetainedVarPat fields
    single_existential_match _ _ = False

    -- Does the case use a value or a type variable whose type satisfies p,
    -- or is the result type such a type?
    -- See Note [Kind-dependent variables of a dependent case].
    case_mentions p = do
      let nms = nameSetElemsStable (retainedCaseNames matches)
      tys <- fmap catMaybes $ forM nms $ \nm -> do
        thing <- tcLookupLcl_maybe nm
        case thing of
          Just (ATcId { tct_id = v }) | isLocalId v, not (isCoVar v) -> pure (Just (varType v))
          Just (ATyVar _ tv) -> Just <$> liftZonkM (zonkTcType (mkTyVarTy tv))
          _ -> pure Nothing
      pure (any p (result_ty : tys))

    case_error :: TcM a
    case_error = failWithTc (TcRnRetainedQuantificationError RetainedCasePatterns)
    incomplete_generated_case :: TcM a
    incomplete_generated_case = case mg_ext matches of
      (Generated (DepClauseMissingOuter source_span fun missing) SkipPmc, _) ->
        setSrcSpan source_span $
          failWithTc (TcRnRetainedQuantificationError (RetainedCaseMissingOuter fun missing))
      _ -> case_error
    generated_case = case mg_ext matches of
      (Generated {}, _) -> True
      _                 -> False

    check_common_preconditions = do
      unless (isLiftedTypeKind (typeKind result_ty)) $
        failWithTc (TcRnRetainedQuantificationError (RetainedResultKind result_ty))

    resolve_case_rows (Scaled r_mult domain) allow_fb allow_empty_dom = do
      let domain_cons = maybe [] (runtimeTyConDataCons . fst) (splitTyConApp_maybe (coreFullView domain))
          has_fb
            | allow_fb, not (null (init alternatives))
            , L _ (Match { m_pats = L _ [fb_p], m_grhss = fb_grhss }) <- last alternatives
            , grhssIsExhaustive fb_grhss
            = isRetainedVarPat (stripParPat fb_p)
            | otherwise = False
          resolve_alt (L mloc (Match { m_pats = L _ [pat], m_grhss = grhss }))
            = setSrcSpanA mloc $ do
                expanded <- expandRetainedPat pat
                unless (is_simple_con_pat expanded) case_error
                rpm <- tcRetainedPatScaled (Scaled r_mult domain) expanded >>= maybe case_error pure
                pure (rpm, grhssIsExhaustive grhss && is_flat_rpm rpm expanded)
          resolve_alt (L mloc _) = setSrcSpanA mloc case_error
          is_flat_rpm (RetainedNewtypeBangMatch _ _) _ = True
          is_flat_rpm (RetainedConMatch nts _ _) expanded
            | Just inner <- peelNewtypeLPat (length nts) expanded
            , ConPat { pat_args = PrefixCon _ fs } <- unLoc (retainedConPat inner)
            = all isRetainedVarPat fs
            | otherwise = False
          is_simple_con_pat pat = case unLoc (retainedConPat pat) of
            ParPat _ inner    -> is_simple_con_pat inner
            BangPat _ inner   -> is_simple_con_pat inner
            AsPat _ _ inner   -> is_simple_con_pat inner
            SigPat _ inner _  -> is_simple_con_pat inner
            ConPat { pat_args = PrefixCon _ fs } -> all isValidDepSubPat fs
            _ -> False
          check_no_dup _ [] = True
          check_no_dup exhausted ((rpm, exh) : rest)
            | let dc = retainedPatCon rpm
            , dc `elem` exhausted = False
            | exh                 = check_no_dup (retainedPatCon rpm : exhausted) rest
            | otherwise           = check_no_dup exhausted rest
      raw_cons <- if has_fb
                  then (\cs -> map Just cs ++ [Nothing]) <$> mapM resolve_alt (init alternatives)
                  else map Just <$> mapM resolve_alt alternatives
      let alt_pairs    = [t | Just t <- raw_cons]
          rpms         = map fst alt_pairs
          cons         = map retainedPatCon rpms
          unique_cons  = nub cons
          constructors = [fst <$> mb | mb <- raw_cons]
          valid_rpm (RetainedNewtypeBangMatch _ _) = True
          valid_rpm (RetainedConMatch [] dc _)     = dc `elem` domain_cons
          valid_rpm (RetainedConMatch (_ : _) _ _) = True
          expected_cons = case rpms of
            RetainedNewtypeBangMatch _ _ : _ -> [retainedPatCon (head rpms)]
            RetainedConMatch (_ : _) dc _ : _ -> runtimeTyConDataCons (dataConTyCon dc)
            _ -> domain_cons
      -- The pattern-match checker decides the coverage of a written case.
      -- A generated node of a lowered nested case keeps the full check.
      -- See Note [Refuting absurd foreach branches via GADT indices].
      unless (all valid_rpm rpms) case_error
      -- TODO: remove this second coverage path together with the lowering.
      -- See Note [Nested retained constructor patterns].
      when generated_case $ do
        unless (check_no_dup [] alt_pairs) case_error
        if has_fb
          then unless (length unique_cons < length expected_cons) case_error
          else unless ((allow_empty_dom || not (null unique_cons))
                       && unique_cons `equalLength` expected_cons) incomplete_generated_case
      pure constructors

    prepare_motive_alts mb_call_spec keep_case_ctxt shared_names constructors =
      matches { mg_alts = L loc (zipWith add_args alternatives constructors) }
      where
        extra = map (noLocA . VarPat noExtField . noLocA) shared_names
        add_args (L mloc m@(Match { m_pats = L ploc pats })) mb_con =
          let subject_pats = maybe (map stripParPat pats)
                                   (\rpm -> map (bindRetainedPatFields rpm) pats) mb_con
              ctxt = if keep_case_ctxt then m_ctxt m else LamAlt LamSingle
              m1   = case (mb_call_spec, mb_con) of
                       (Just (c_fun, c_idxs), Just (RetainedConMatch [] con fs)) ->
                         rewriteCallTypeAnnotation c_fun c_idxs con fs m
                       _ -> m
          in L mloc (m1 { m_ctxt = ctxt, m_pats = L ploc (subject_pats ++ extra) })
tcDependentCaseWithMotiveNorm _ _ _ = pure Nothing

-- | Does the type mention a type variable or coercion variable whose
-- kind/type mentions the index?
-- The free variables include the variables in kinds and coercion types, so a
-- variable whose kind or type mentions such a variable also counts.
-- See Note [Kind-dependent variables of a dependent case].
mentionsKindDependentTyVar :: Id -> Type -> Bool
mentionsKindDependentTyVar index ty
  = any (\v -> isTyCoVar v && anyFreeVarsOfType (== index) (varType v))
        (tyCoVarsOfTypeList ty)

{- Note [Logical fields of a retained case]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A retained logical argument denotes a finite constructor tree. In a
constructor alternative each field of that tree is finite. Make this
premise available at occurrences of the actual pattern binders while
checking the branch. A case on a programmatic argument supplies no such
premise. The generated motive takes its scrutinee at the original mode,
so Core Lint can derive the field facts from the enclosing case. For a
single logical argument, constructor equations use the same case checker.
-}

{- Note [Kind-dependent variables of a dependent case]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A dependent case on a retained index n abstracts n in a motive with its own
index m. Consider

  g :: foreach (n :: Nat) -> forall (t :: Tag n). Q n t -> Int
  g n @t q = case n of
    Z   -> case (q :: Q Z t) of MkQ -> 0
    S _ -> 1

The motive replaces n by m in the types of the captured values and in the
result type. The type variable t was bound before the case, so its kind Tag n
still mentions n. The copy of q would get the ill-kinded type Q m t.

Thus the motive does not abstract a value, a Given or a result type that
mentions a type variable or coercion variable whose kind or type mentions n
('mentionsKindDependentTyVar'; the free variables include the variables in
kinds and coercion types). For example, an indexed GADT branch proof
@m ~# ('Here |> sym (In co))@ mentions a coercion variable @co@ whose type
mentions @n@; abstracting @n@ without abstracting @co@ would make the two
sides of @~#@ disagree in kind. Such a value or Given keeps its original type
over @n@, and a branch refines it through a Given about @n@:

* When the case uses such a value or type variable, the motive is built,
  also if it captures nothing else. It gets the evidence eqv :: n ~# m as
  its last argument, applied to Refl. Each branch transports its dictionaries
  along m ~# 'Z ('withRetainedRowGivens'), so the branch Z has the Givens
  n ~# 'Z and m ~# 'Z. This is the case rule of Pico, Eisenberg's thesis
  §5.6.5, rule Alt_Match (Figure 5.6): each alternative has an assumption
  that relates the scrutinee to the constructor form.
* In a branch, the name n means m. The signature Q Z t needs Tag n ~ Tag Z,
  which n ~# 'Z solves. The signature Q n t needs n ~ m, which the solver
  proves through 'Z. See Note [Paths through a constructor] in
  GHC.Tc.Solver.Irred.
* Any local variable that appears free in an unabstracted kind-dependent type
  (a mentioned local, Given, type variable, or result type) stays anchored to
  the outer index too, closed undirectedly over free local identifiers of any
  local, Given, or result type that mentions an anchored variable. Capturing
  that local into a fresh motive copy would sever its identity from the
  unabstracted value in the branch body. When anchoring prevents a capture,
  emit @eqv :: n ~# m@ so the branch still receives the outer index equality.
* The kind of t still mentions the outer n, whose name the motive rebinds.
  'withMotiveScrutinee' records n, and check_retained_index in
  GHC.Tc.Validity accepts the occurrence of n only for such a scrutinee.
  Another index whose name is not in scope stays an error.

A dependent case on a call f xs ('DepCallScrut') has the same problem for a
type or coercion variable whose kind mentions f xs. It does not abstract such
values or locals anchored by them either, and its motive proof m ~# f xs
already gives the branch Given. Generalising the transported types in
'DepCallScrut' substitutes both @alias -> motive_idx@ and
@proof -> motive_proof@ in 'CvSubstEnv' so any cast lifted along @proof@
keeps matching kinds in the motive.

A branch does not rewrite a type family call such as plus n m in such a type
with the Given, because the Given is irreducible. The type checker still
reduces a Wanted with it ('tryRetainedFamilyEquality'), but the pattern-match
checker only has Givens, so it can report a missing alternative that the
branch cannot reach.

A cast of t along eqv does not work in the motive: the copy of a captured type
moves to each branch along m ~# 'Z, and that transport does not support a cast
whose evidence depends on m. See Note [Transport through a retained index] in
GHC.Tc.Utils.Unify.

Alternative. The motive could abstract each such type variable as well, with
a fresh t' :: Tag m and an invisible type pattern in each alternative, as Agda
does (Cockx and Abel, ICFP 2018: abstract everything that depends on the split
variable). A retained match group takes an erased column after its index only
through the interior forall split of a function equation, so this needs a
second form of the motive. The per-branch assumption above is the rule of the
thesis, and it is a smaller change.
-}

-- | Detect whether a renamed AST contains a type annotation naming @target@.
hasVarTypeAnnotation :: Data a => Name -> a -> Bool
hasVarTypeAnnotation target = go
  where
    go :: Data b => b -> Bool
    go thing
      | Just HsTypedBracket{}   <- (cast thing :: Maybe (HsExpr GhcRn)) = False
      | Just HsUntypedBracket{} <- (cast thing :: Maybe (HsExpr GhcRn)) = False
      | Just ty <- (cast thing :: Maybe (HsType GhcRn))
      = target `elemNameSet` retainedCaseNames ty
      | Just _ <- (cast thing :: Maybe Name)    = False
      | Just _ <- (cast thing :: Maybe NameSet) = False
      | Just _ <- (cast thing :: Maybe Type)    = False
      | otherwise = or (gmapQ go thing)

-- | Detect whether a renamed AST contains a type annotation spelling the exact
-- checked opaque call @fun indices@.
hasCallTypeAnnotation :: Data a => Id -> [Type] -> a -> Bool
hasCallTypeAnnotation fun indices = go
  where
    go :: Data b => b -> Bool
    go thing
      | Just HsTypedBracket{}   <- (cast thing :: Maybe (HsExpr GhcRn)) = False
      | Just HsUntypedBracket{} <- (cast thing :: Maybe (HsExpr GhcRn)) = False
      | Just ty <- (cast thing :: Maybe (HsType GhcRn))
      , matchExactCallType fun indices ty                               = True
      | Just _ <- (cast thing :: Maybe Name)    = False
      | Just _ <- (cast thing :: Maybe NameSet) = False
      | Just _ <- (cast thing :: Maybe Type)    = False
      | otherwise = or (gmapQ go thing)

-- | Rewrite exact @fun indices@ type annotations in a branch to the branch's
-- promoted constructor application so local signatures refine with the branch.
rewriteCallTypeAnnotation :: Data a => Id -> [Type] -> DataCon -> [Id] -> a -> a
rewriteCallTypeAnnotation fun indices con fields = go
  where
    call_names = idName fun : [idName v | idx <- indices, v <- tyCoVarsOfTypeList idx, isId v]
    con_type :: HsType GhcRn
    con_type = foldl' (\f a -> HsAppTy noExtField (noLocA f) a)
      (HsTyVar noAnn IsPromoted (noLocA (noUserRdr (dataConName con))))
      (map (noLocA . HsTyVar noAnn NotPromoted . noLocA . noUserRdr . idName) fields)
    go :: Data b => b -> b
    go thing
      | Just ty <- (cast thing :: Maybe (HsType GhcRn))
      , matchExactCallType fun indices ty
      = fromMaybe thing (cast con_type)
      | Just names <- (cast thing :: Maybe NameSet)
      , all (`elemNameSet` names) call_names
      = fromMaybe thing (cast (names `unionNameSet` mkNameSet (dataConName con : map idName fields)))
      | Just _ <- (cast thing :: Maybe Name) = thing
      | Just _ <- (cast thing :: Maybe Type) = thing
      | otherwise = gmapT go thing

matchExactCallType :: Id -> [Type] -> HsType GhcRn -> Bool
matchExactCallType fun indices ty =
  let (head_ty, args) = split_apps [] ty
  in is_name (idName fun) head_ty && indices `equalLength` args
     && and (zipWith is_index indices args)
  where

    is_name nm (HsParTy _ ty) = is_name nm (unLoc ty)
    is_name nm (HsTyVar _ NotPromoted (L _ (WithUserRdr _ actual))) = nm == actual
    is_name _ _ = False

    is_index idx (HsParTy _ ty) = is_index idx (unLoc ty)
    is_index (TermVarTy var) ty = is_name (idName var) ty
    is_index (TyConApp tc args) ty
      | Just con <- isPromotedDataCon_maybe tc
      , (HsTyVar _ _ (L _ (WithUserRdr _ nm)), src_args) <- split_apps [] ty
      , let idx_args = drop (length (dataConUnivTyVars con)) args
      = nm == dataConName con && idx_args `equalLength` src_args
        && and (zipWith is_index idx_args src_args)
    is_index _ _ = False

    split_apps args (HsParTy _ ty)        = split_apps args (unLoc ty)
    split_apps args (HsAppTy _ fn arg)    = split_apps (unLoc arg : args) (unLoc fn)
    split_apps args (HsOpTy _ l op r)     = split_apps (unLoc l : unLoc r : args) (unLoc op)
    split_apps args (HsExplicitListTy _ _ [])
      = (HsTyVar noAnn IsPromoted (noLocA (noUserRdr (dataConName nilDataCon))), args)
    split_apps args ty = (ty, args)

-- | Metadata probe checking whether a local retained worker application in a
-- branch produces a residual type that mentions the scrutinized opaque call.
namedCallWorkerApp :: Type -> (Type -> TcM Bool) -> HsExpr GhcRn -> TcM Bool
namedCallWorkerApp _ depends expr
  | Just (name, args) <- spine [] expr = do
      thing <- tcLookupLcl_maybe name
      case thing of
        Just (ATcId { tct_id = worker }) -> consume False (varType worker) args
        _ -> pure False
  | otherwise = pure False
  where
    spine args (HsPar _ e)          = spine args (unLoc e)
    spine args (HsApp _ fn arg)     = spine (arg : args) (unLoc fn)
    spine args (OpApp _ l op r)     = spine (l : r : args) (unLoc op)
    spine args (ExplicitList _ [])  = Just (dataConName nilDataCon, args)
    spine args (HsVar _ (L _ (WithUserRdr _ nm))) = Just (nm, args)
    spine _ _ = Nothing

    consume _ ty _ | DepFunTy DepFunInvisible _ _ <- coreFullView ty = pure False
    consume consumed ty args
      | DepFunTy DepFunVisible binder _ <- coreFullView ty
      = case args of
          arg : rest -> do
            actual <- if isNativeIndexFunctionId binder
                      then do
                        mb_v <- local_var (unLoc arg)
                        pure $ case mb_v of
                          Just v | isNativeIndexFunctionId v, varType v `eqType` varType binder -> Just (Var v)
                          _ -> Nothing
                      else scalar_arg (varType binder) (unLoc arg)
            maybe (pure False) (\val -> consume True (applyTypeToArgs ty [val]) rest) actual
          [] -> pure False
      | otherwise = if consumed && isTauTy ty then depends ty else pure False

    scalar_arg expected (HsPar _ arg) = scalar_arg expected (unLoc arg)
    scalar_arg expected e
      | Just (nm, args) <- spine [] e, isDataOcc (nameOccName nm) = do
          cl <- tcLookupConLike (noUserRdr nm)
          case cl of
            RealDataCon con
              | Just ty_args <- nativeIndexDataConTyArgs expected con
              , args `lengthIs` dataConSourceArity con
              -> scalar_fields expected (foldl' App (Var (dataConWorkId con)) (map Type ty_args)) args
              | Just ty_args <- nativeNewtypeConTyArgs expected con
              , args `lengthIs` 1
              -> scalar_fields expected (foldl' App (Var (dataConWrapId con)) (map Type ty_args)) args
            _ -> pure Nothing
      | HsVar{} <- e = do
          mb_v <- local_var e
          pure $ case mb_v of
            Just v | isNativeOpaqueValueId v, varType v `eqType` expected -> Just (Var v)
            _ -> Nothing
      | otherwise = pure Nothing

    scalar_fields expected worker [] = pure $ do
      idx <- exprToNativeIndex worker
      guard (typeKind idx `eqType` expected)
      pure worker
    scalar_fields expected worker (arg : args)
      | let sigma = exprType worker
      , Just dom <- case coreFullView sigma of
          DepFunTy DepFunVisible b _ -> Just (varType b)
          _ -> (\(_, _, _, inp, _) -> inp) <$> splitFunTy_maybe sigma
      = scalar_arg dom (unLoc arg) >>= maybe (pure Nothing) (\v -> scalar_fields expected (App worker v) args)
      | otherwise = pure Nothing

    local_var (HsPar _ e) = local_var (unLoc e)
    local_var (HsVar _ (L _ (WithUserRdr _ nm))) = do
      thing <- tcLookupLcl_maybe nm
      pure $ case thing of
        Just (ATcId { tct_id = v }) | isLocalId v, not (isExternalName (idName v)) -> Just v
        _ -> Nothing
    local_var _ = pure Nothing

-- | Decline unsupported ordinary cases without adding a new diagnostic.
completeRetainedCaseRows :: Type -> [LMatch GhcRn (LHsExpr GhcRn)] -> TcM Bool
completeRetainedCaseRows domain alternatives
  = do { rows <- mapM row_constructor alternatives
       ; case sequence rows of
           Just rpms@(_ : _) ->
             let expected = case rpms of
                   RetainedNewtypeBangMatch _ _ : _ -> [retainedPatCon (head rpms)]
                   RetainedConMatch (_ : _) dc _ : _ -> runtimeTyConDataCons (dataConTyCon dc)
                   _ -> maybe [] (runtimeTyConDataCons . fst) (splitTyConApp_maybe (coreFullView domain))
                 cons = map retainedPatCon rpms
             in pure (cons `equalLength` expected && all (`elem` cons) expected)
           _ -> pure False }
  where
    row_constructor (L _ (Match { m_pats = L _ [pat]
                                , m_grhss = GRHSs { grhssGRHSs = L _ (GRHS _ [] _) :| [] } }))
      | not (isNativeNewtypeDomain domain)
      = case unLoc (stripParPat (retainedConPat pat)) of
          ConPat { pat_args = PrefixCon _ fields }
            | all isRetainedVarPat fields ->
                fmap (\(dc, fs) -> RetainedConMatch [] dc fs) <$>
                  tryTcDiscardingErrs (pure Nothing) (tcRetainedCon domain pat)
          _ -> pure Nothing
      | otherwise
      = do { mb <- tryTcDiscardingErrs (pure Nothing) (tcRetainedPat domain pat)
           ; case mb of
               Just rpm@(RetainedNewtypeBangMatch _ _) -> pure (Just rpm)
               Just rpm@(RetainedConMatch nts _ _)
                 | Just inner <- peelNewtypeLPat (length nts) (retainedConPat pat)
                 , ConPat { pat_args = PrefixCon _ fields } <- unLoc (stripParPat (retainedConPat inner))
                 , all isRetainedVarPat fields -> pure (Just rpm)
               _ -> pure Nothing }
    row_constructor _ = pure Nothing

-- | Inspect existing checked worker types without elaborating source values.
hasRetainedApplication :: Data a => (HsExpr GhcRn -> TcM Bool) -> a -> TcM Bool
hasRetainedApplication check thing
  | Just expr <- (cast thing :: Maybe (HsExpr GhcRn))
  = case expr of
      HsTypedBracket{}   -> pure False
      HsUntypedBracket{} -> pure False
      HsTypedSplice{}    -> pure False
      HsUntypedSplice{}  -> pure False
      XExpr{}            -> pure False
      HsApp{}            -> do { ok <- check expr; if ok then pure True else children }
      _                  -> children
  | Just _ <- (cast thing :: Maybe Name)    = pure False
  | Just _ <- (cast thing :: Maybe NameSet) = pure False
  | Just _ <- (cast thing :: Maybe Type)    = pure False
  | otherwise = children
  where
    children = anyM id (gmapQ (hasRetainedApplication check) thing)

-- | Collect resolved names that are typechecked in a dependent case branch.
-- Typed quotations and pending splices inside untyped quotations are typechecked
-- in the branch environment; un-typechecked untyped quote bodies are skipped.
-- See Note [Dependent case refinement and Template Haskell quotations].
retainedCaseNames :: Data a => a -> NameSet
retainedCaseNames thing
  | Just (HsUntypedBracket ps _) <- (cast thing :: Maybe (HsExpr GhcRn))
  = retainedCaseNames ps
  | Just name <- cast thing                                         = unitNameSet name
  | Just _ <- (cast thing :: Maybe NameSet)                         = emptyNameSet
  | Just _ <- (cast thing :: Maybe Type)                            = emptyNameSet
  | otherwise = unionNameSets (gmapQ retainedCaseNames thing)

-- | Detect quotations before SYB renaming rewrites a match group.
retainedCaseHasQuote :: Data a => a -> Bool
retainedCaseHasQuote = isJust . retainedMatchQuotation

-- | Rename resolved row Names and free-name sets after checking quotations.
renameRetainedMatch :: Data a => [(Name, Name)] -> a -> a
renameRetainedMatch [] thing = thing
renameRetainedMatch names thing0 = go thing0
  where
    rename name = fromMaybe name (lookup name names)
    go :: Data b => b -> b
    go thing
      | Just name <- (cast thing :: Maybe Name)
      = fromMaybe thing (cast (rename name))
      | Just free <- (cast thing :: Maybe NameSet)
      = fromMaybe thing (cast (mkNameSet (map rename (nameSetElemsStable free))))
      | Just _ <- (cast thing :: Maybe Type) = thing
      | otherwise = gmapT go thing

-- | Find a quotation's source span without traversing compiler type graphs.
retainedMatchQuotation :: Data a => a -> Maybe SrcSpan
retainedMatchQuotation thing
  | Just (L loc expr) <- (cast thing :: Maybe (LHsExpr GhcRn))
  , is_quote expr = Just (locA loc)
  | Just _ <- (cast thing :: Maybe Name)    = Nothing
  | Just _ <- (cast thing :: Maybe NameSet) = Nothing
  | Just _ <- (cast thing :: Maybe Type)    = Nothing
  | otherwise = msum (gmapQ retainedMatchQuotation thing)
  where
    is_quote :: HsExpr GhcRn -> Bool
    is_quote HsTypedBracket{}   = True
    is_quote HsUntypedBracket{} = True
    is_quote _                  = False

{- Note [Dependent case refinement and Template Haskell quotations]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
'tcDependentCaseWithMotive', 'tcRetainedVarGroupMatches', and
'checkRetainedRows' refine and alias branch bindings lexically through
'TcLclEnv' ('MotiveLexEnv' and 'tcExtendIdEnv2') instead of rewriting
branch right-hand sides with SYB. Consequently, quotations inside dependent
case branches and retained constructor equations do not suffer AST name
corruption:

* 'retainedCaseNames' traverses 'HsTypedBracket' and the 'PendingRnSplice'
  list of 'HsUntypedBracket' (which carries both explicit splices and implicit
  cross-stage lifts) so captured locals mentioned inside quotations receive
  branch-refined types in 'MotiveLexEnv'.
* Un-typechecked untyped quote bodies (such as name quotes @''Int@) are
  skipped by 'retainedCaseNames' and left untouched.
* 'tcRetainedVarGroupMatches', 'check_row', and 'group_linear_rows' rewrite
  only the pattern binder slots to the shared column 'Name's and install
  lexical aliases ('tcExtendIdEnv2') for the original user 'Name's across
  subsequent patterns and right-hand sides, leaving quotation ASTs intact.
-}

{- Note [Source retained case refinement]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
'tcDependentCaseWithMotive' elaborates a dependent @case@ on a local variable
@x@ by abstracting the expected result type, dependent local captures (sorted
in dependency order), and dependent lexical Givens over a fresh motive index
@m@ (Goguen, McBride & McKinna 2006; GHC Proposal #281).

Rather than rewriting branch ASTs with SYB, 'checkRetainedRows' installs a
lexical 'MotiveLexEnv' around each branch's 'tcGRHSs':
- @(idName x, m)@ binds in 'TcLclEnv' under 'tcCheckUsage', while
  'tcWithSourceLetView' records @m -> 'K fields@ for 'GHC.Tc.Gen.App.tcSourceLetHead'
  and 'withRetainedRowGivens' scopes @cv :: TermVarTy m ~# 'K fields@ over the
  branch ('tcRetainedDeclaredTypeView', 'tcRetainedResultCoercion', and
  'GHC.Tc.Gen.HsType.tcRetainedAmbientIndices').
- Each captured local's source 'Name' aliases its branch-refined pattern 'Id'
  in 'TcLclEnv', preserving 'bind_fvs' and source spans without AST mutation.
The checked motive lambda is then applied to @x@, the captured locals, and the
enclosing Given evidence.
-}

{- Note [Normalising open-family dependent case scrutinees]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A local variable bound by a polymorphic constructor pattern can have an
unnormalized type-family domain, such as @p :: SCarrier (ProdSetoid a b)@
where a type family instance reduces @SCarrier (ProdSetoid a b)@ to
@(SCarrier a, SCarrier b)@. Its raw type is not yet an algebraic index
domain, so 'isNativeIndexId' returns 'False'.

'tcNormaliseRetainedScrutineeDomain' zonks the variable's type and reduces
leading type-family applications with 'rewriteFamilyAxioms' (falling back to
lexical nominal Givens when needed). When the reduced type @norm_dom@ is a
supported algebraic index domain or strict retained record domain, the nominal
coercion @fam_co :: dom0 ~N norm_dom@ bridges the motive and the scrutinee:

1. The motive binder @motive_idx@ has type @norm_dom@.
2. Motive abstraction replaces occurrences of @TermVarTy index@ in captures,
   Givens, and the result type by @CastTy (TermVarTy motive_idx) (Sym fam_co)@
   (represented in the substitution by @Cast (Var motive_idx) (SubCo (Sym fam_co))@).
   Because @fam_co@ does not mention @motive_idx@, 'abstractNativeIndices'
   transports that cast through each branch proof @motive_idx ~# 'K fields@.
3. The motive is applied to @Cast (Var index) (SubCo fam_co)@. Its retained
   argument index is @CastTy (TermVarTy index) fam_co@, so substituting
   @motive_idx@ collapses @CastTy (CastTy (TermVarTy index) fam_co) (Sym fam_co)@
   back to @TermVarTy index@ via 'mkCastTy'.
4. Any lexical Given evidence bindings used by @fam_co@ wrap the whole motive
   application via 'mkWpLet'.

See Note [Nominal native index casts] in GHC.Core.
-}

{- Note [Source opaque call refinement]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
For a checked opaque call scrutinee @f xs@ ('DepCallScrut'),
'tcDependentCaseWithMotive' introduces a strict case alias @r@ with nominal
proof @proof :: TermVarTy r ~# f xs@ ('NativeCaseAlias'), generalizes exact
occurrences of @f xs@ (after family reduction where all call dependencies are
present) across the result, captures, and incoming Givens via
'tcRetainedCallCoercion', and passes @motive_proof :: TermVarTy m ~# f xs@ into
the shared motive telescope.

The call can also be a saturated call of a function with a source table,
such as @add n m@ for a certified @add@. Its index is the checked family
application @T:add n m@ (see Note [Source calls in retained arguments] in
GHC.Core), and the same alias, motive and transport apply. The head is
uniform: every head with a source table refines, as a retained function
variable does. 'GHC.Core.exprToNativeCaseIndex' reads the same index back from
the scrutinee, so Core Lint and CorePrep check the alias proof.

Inside each branch @K fields@, 'withRetainedRowGivens' transports @motive_proof@
along @cv :: TermVarTy m ~# 'K fields@ to provide @'K fields ~# f xs@ as a
lexical Given across local bindings, type signatures, and the RHS, while
captured locals alias their pattern-bound @Id@s lexically via 'MotiveLexEnv'.
Under @-XStrict@, generated evidence and capture patterns are wrapped in
'LazyPat' so only the constructor pattern forces the alias.

A source-table call can also return a single-constructor existential.
Apply a retained lambda to the call and pass its nominal identity proof.
The lambda uses 'tcIndexedCaseMatches' to force the argument and prove
that it is the constructor with the actual existential and field binders.
The result coercion transports the checked case back to the original
result. This path has no dependent captures or incoming dependent Givens.
It requires a boxed data result. For a function result, eta expansion can
move the match under a returned lambda and delay the scrutinee's demand.
-}

-- | Introduce runtime index identities before checking the remaining patterns.
-- See Note [Erased suffixes in retained matches].
tcRetainedVarMatches :: ExpectedFunTyCtxt -> UserTypeCtxt -> Type
                     -> [LPat GhcRn]
                     -> ([ExpPatType] -> ExpRhoType -> Maybe (Int, [ExpPatType], [Id]) -> [Maybe Name] -> TcM a)
                     -> TcM (HsWrapper, a)
tcRetainedVarMatches herald ctxt initial_ty source_pats = go [] initial_ty initial_pats
  where
    initial_pats = filter isVisArgLPat source_pats
    trailing_erased = not (null initial_pats) && not (isVisArgLPat (last source_pats))

    finish acc rhs_ty boundary thing_inside =
      do { let args = reverse acc
         ; result <- thing_inside (map fst args) rhs_ty boundary
                       [name | (pat_ty, name) <- args, isVisibleExpPatType pat_ty]
         ; return (idHsWrapper, result) }

    go acc ty pats thing_inside
      | (theta, _) <- tcSplitPhiTy ty, not (null theta)
      = split_suffix acc ty pats RetainedContextPattern thing_inside
      | ForAllTy{} <- coreFullView ty
      , not (leading_required ty acc)
      , not (null pats) || trailing_erased
      = split_suffix acc ty pats RetainedResultWrapper thing_inside
    go acc ty [] thing_inside = finish acc (mkCheckExpType ty) Nothing thing_inside
    go acc ty (pat : pats) thing_inside
      | DepFunTy (VisibleDepFun mode) binder _ <- coreFullView ty
      = setSrcSpanA (getLoc pat) $
        do { let extract_var (L _ (ParPat _ p))   = extract_var p
                 extract_var (L _ (BangPat _ p))  = extract_var p
                 extract_var (L _ (LazyPat _ p))
                   | inner@(L _ VarPat{}) <- stripParPat p = extract_var inner
                   | inner@(L _ WildPat{}) <- stripParPat p = extract_var inner
                 extract_var (L _ (SigPat _ p _)) = extract_var p
                 extract_var (L _ (AsPat _ (L _ nm) p))
                   | isRetainedVarPat p = Just (Right (nm, [nm2 | L _ (VarPat _ (L _ nm2)) <- [stripParPat p], nm2 /= nm]))
                 extract_var (L _ (VarPat _ (L _ name))) = Just (Right (name, []))
                 extract_var (L _ (XPat (HsPatExpanded (VarPat _ (L _ tv_nm)) (VarPat _ (L _ name)))))
                   | isTyVarName tv_nm = Just (Right (name, [tv_nm]))
                 extract_var (L _ WildPat{}) = Just (Left ())
                 extract_var _ = Nothing
           ; (name, extra_aliases) <- case extract_var pat of
               Just (Right (nm, extras)) -> pure (nm, extras)
               Just (Left ())            -> (, []) <$> newSysName (getOccName binder)
               Nothing -> do
                 is_lazy_nt <- if mode /= LogicalMode
                               then isUnbangedNewtypePat (varType binder) pat
                               else pure False
                 if is_lazy_nt
                   then case outer_as_name pat of
                          Just nm -> pure (nm, [])
                          Nothing -> (, []) <$> newSysName (getOccName binder)
                   else failWithTc (TcRnRetainedQuantificationError RetainedVariablePattern)
           -- Keep the retained index checks here. 'tcLogicalPat' also
           -- checks ordinary logical parameters, which can use a bang.
           ; when (mode == LogicalMode) $
               do { strict <- xoptM LangExt.Strict
                  ; when strict $
                      failWithTc (TcRnLogicalArrowRestriction LogicalArrowWrapper)
                  ; case stripParPat pat of
                      L _ BangPat{} -> failWithTc (TcRnLogicalArrowRestriction LogicalArrowBinder)
                      _ -> pure () }
           ; let index = setVarTermMode mode (mkLocalId name (idMult binder) (varType binder))
                 pat_ty = ExpFunPatTy mode (Scaled (idMult binder) (mkCheckExpType (varType binder)))
                 extend_tv act = foldr (\al m ->
                   tcExtendIdEnv1 al index $
                   if isTyVarName al
                   then updLclCtxt (\c -> c { tcl_rdr = extendLocalRdrEnvWithAlias (tcl_rdr c) (nameOccName name) al }) m
                   else m) act extra_aliases
           ; (wrap, result) <- tcExtendTermScopeBinders [index] $
                               extend_tv $
                               go ((pat_ty, Just name) : acc)
                                  (applyTypeToArgs ty [Var index]) pats thing_inside
           ; return (liftRetainedLambdaWrap index wrap, result) }
      | FunTy { ft_af = af } <- coreFullView ty
      = do { (ma_co, mode, arg_ty, rhs_ty) <- setSrcSpanA (getLoc pat) $
                  matchRetainedLambdaArrow herald (length initial_pats, initial_ty) ty
           ; let Scaled mult dom = arg_ty
                 pat_ty = ExpFunPatTy mode (Scaled mult (mkCheckExpType dom))
           ; (wrap, result) <- go ((pat_ty, Nothing) : acc) rhs_ty pats thing_inside
           ; wrap' <- liftOrdinaryLambdaWrap af ma_co arg_ty rhs_ty wrap
           ; return (wrap', result) }
      | otherwise
      = do { (wrap, (rest_wrap, result)) <- matchExpectedFunTys herald ctxt 1 (mkCheckExpType ty) $
               \pat_tys rhs_ty ->
                 do { rhs_ty <- readExpType rhs_ty
                    ; go (map (, Nothing) (reverse pat_tys) ++ acc) rhs_ty pats thing_inside }
           ; unless (isIdHsWrapper wrap || leading_required ty acc) $
               failWithTc (TcRnRetainedQuantificationError RetainedResultWrapper)
           ; return (wrap <.> rest_wrap, result) }

    leading_required ty acc
      | ForAllTy _ (Bndr _ Required) _ <- coreFullView ty
      = not (any (isExpFunPatType . fst) acc)
      | otherwise = False

    split_suffix acc ty pats err thing_inside
      = do { strict <- xoptM LangExt.Strict
           ; let visible = filter isVisibleExpPatType (map fst (reverse acc))
                 can_split ty pat = not (isExpFunPatType ty) || nonforcing_prefix strict pat
           ; unless (null pats || and (zipWith can_split visible initial_pats)) $
               failWithTc (TcRnRetainedQuantificationError err)
           ; let (erased, indices, co) = expose_suffix ty
           ; (wrap, result) <- finish acc (mkCheckExpType (coercionLKind co))
                                 (Just (length visible, erased, indices)) thing_inside
           ; return (mkWpCastR co <.> wrap, result) }

    -- The erased binders before the exposed ones keep their @pat patterns.
    -- See Note [Erased suffixes in retained matches].
    expose_suffix ty
      | (indices@(_:_), co) <- exposeInvisibleRetained ty
      = ([], indices, co)
      | ForAllTy ma binder body <- coreFullView ty
      , isInvisibleForAllTyFlag (binderFlag binder)
      , (erased, indices@(_:_), co) <- expose_suffix body
      = (ExpForAllPatTy ma binder : erased, indices, mkHomoForAllCos [(mkNomReflCo ma, binder)] co)
      | otherwise = ([], [], mkRepReflCo ty)

    nonforcing_prefix strict pat
      | not strict = nonforcing_pattern pat
      -- Strict removes one outer tilde. See Note [decideBangHood]
      -- in GHC.HsToCore.Utils.
      | L _ (LazyPat _ inner) <- stripParPat pat = nonforcing_pattern inner
      | otherwise = False

    nonforcing_pattern (L _ pat) = case pat of
      VarPat{} -> True
      WildPat{} -> True
      LazyPat{} -> True
      ParPat _ inner -> nonforcing_pattern inner
      AsPat _ _ inner -> nonforcing_pattern inner
      SigPat _ inner _ -> nonforcing_pattern inner
      -- A retained @n pattern binds a variable. See tyPatToRetainedPat.
      XPat (HsPatExpanded _ VarPat{}) -> True
      _ -> False

    outer_as_name (L _ (ParPat _ p))          = outer_as_name p
    outer_as_name (L _ (SigPat _ p _))        = outer_as_name p
    outer_as_name (L _ (AsPat _ (L _ nm) _))  = Just nm
    outer_as_name _                           = Nothing

-- | Check an ordinary arrow consumed by a new runtime lambda.
-- See Note [Ordinary arrows in retained matches].
matchRetainedLambdaArrow :: ExpectedFunTyCtxt -> (VisArity, Type) -> Type
                         -> TcM (TcCoercionN, TerminationMode, Scaled TcSigmaTypeFRR, TcSigmaType)
matchRetainedLambdaArrow herald arity ty
  = do { (arg_co, mode, ma, arg_ty, rhs_ty) <- matchActualFunTyWithMode herald Nothing arity ty
       ; let Scaled mult dom = arg_ty
       ; when (mode == LogicalMode && not (isLogicalProofArrow dom rhs_ty mult ma)) $
           failWithTc (TcRnLogicalArrowRestriction LogicalArrowWrapper)
       ; unless (isReflCo arg_co) $
           failWithTc (TcRnRetainedQuantificationError RetainedResultWrapper)
       ; ma_co <- unifyType Nothing unmatchableDataConTy ma
       ; return (ma_co, mode, arg_ty, rhs_ty) }

-- | Lift a result cast through a retained runtime binder.
liftRetainedLambdaWrap :: Id -> HsWrapper -> HsWrapper
liftRetainedLambdaWrap index (WpCast co) =
  mkWpCastR (mkDepFunCo index co)
liftRetainedLambdaWrap _ wrap = wrap

-- | Build the cast for an ordinary runtime lambda and its result.
liftOrdinaryLambdaWrap :: FunTyFlag -> TcCoercionN -> Scaled TcSigmaTypeFRR
                       -> TcSigmaType -> HsWrapper -> TcM HsWrapper
liftOrdinaryLambdaWrap af ma_co (Scaled mult arg_ty) res_ty wrap
  | isReflCo ma_co, isIdHsWrapper wrap = return idHsWrapper
  | Just res_co <- hsWrapperCast_maybe wrap =
      let body_co = case res_co of
            MRefl -> mkRepReflCo res_ty
            MCo co -> co
          co = mkFunCo Representational af ma_co (mkNomReflCo mult)
                 (mkRepReflCo arg_ty) body_co
      in return (mkWpCastR co)
  | otherwise = failWithTc (TcRnRetainedQuantificationError RetainedResultWrapper)

{- Note [Ordinary arrows in retained matches]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Core Lam introduces an ordinary arrow with unmatchable metadata. Check
that metadata when a value pattern consumes an ordinary arrow in a
retained telescope. This uses the same equality as matchExpectedFunTys.
Let the solver resolve the equality in its original scope. A matchability
variable introduced at the call can be untouchable inside an erased forall.

Require reflexive argument representation. Carry the matchability proof in a
result cast. Lift it through the preceding binders without introducing another
lambda or moving any pattern match. A preceding erased binder uses its existing
wrapper outside this cast. In a constructor group, build the cast while
collecting shared arguments, before entering the scope of any pattern evidence.
A Given introduced by a pattern cannot justify the arrow for that pattern.
An arrow with no corresponding pattern keeps its complete type, so an
existing matchable function can pass through as the result.
-}

-- | Give each retained wildcard its column's internal Name.
-- See Note [Wildcard retained binders].
bindRetainedWildcards :: [Maybe Name] -> [LPat GhcRn] -> [LPat GhcRn]
bindRetainedWildcards (name : names) (pat : pats)
  | isVisArgLPat pat = maybe pat (`bindRetainedWildcard` pat) name
                       : bindRetainedWildcards names pats
  | otherwise = pat : bindRetainedWildcards (name : names) pats
bindRetainedWildcards _ pats = pats

{- Note [Wildcard retained binders]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
When an equation discards a retained parameter with @_@, later argument and
result types still refer to that runtime argument. 'tcRetainedVarMatches'
allocates a fresh system 'Name' (preserving the signature binder's 'OccName')
and 'bindRetainedWildcards' rewrites the 'WildPat' to a 'VarPat' so
'selectMatchVar' shares the exact runtime 'Id' without exposing a user binding
in error contexts. Multi-equation constructor rows likewise bind column
wildcards to that column's shared index 'Name'.
-}

-- | Check an erased suffix as an expression inside its runtime prefix.
-- See Note [Erased suffixes in retained matches].
splitRetainedSuffix :: Int -> [ExpPatType] -> [Id] -> MatchGroup GhcRn (LHsExpr GhcRn)
                     -> TcM (MatchGroup GhcRn (LHsExpr GhcRn))
splitRetainedSuffix prefix erased indices group@(MG { mg_alts = L loc [L match_loc match]
                                     , mg_ext = ext })
  = do { let Match { m_pats = L pats_loc pats } = match
             (before, after) = split_prefix prefix pats
             inner = match { m_ctxt = LamAlt LamSingle, m_pats = L pats_loc after }
       ; inner' <- alignInvisibleRetainedPatterns True erased indices (L match_loc inner)
       ; let lambda = L match_loc (HsLam noAnn LamSingle
                        (MG { mg_alts = L loc [inner'], mg_ext = ext }))
             outer = match { m_pats = L pats_loc before
                           , m_grhss = unguardedGRHSs (locA match_loc) lambda noAnn }
       ; pure (group { mg_alts = L loc [L match_loc outer] }) }
  where
    split_prefix 0 ps = ([], ps)
    split_prefix n (pat : ps)
      = let (before, after) = split_prefix (if isVisArgLPat pat then n-1 else n) ps
        in (pat : before, after)
    split_prefix n [] = pprPanic "splitRetainedSuffix: missing prefix" (ppr n)
splitRetainedSuffix _ _ _ _ = panic "splitRetainedSuffix: multiple equations"

{- Note [Erased suffixes in retained matches]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Because 'MatchGroupTc' cannot interleave type or evidence lambdas between
runtime value arguments, 'tcRetainedVarMatches' splits a single-equation match
at an interior @forall@ or constraint context into an inner 'HsLam' checked at
the suffix polytype, exposing any trailing invisible retained @Type@ binders
via 'alignInvisibleRetainedPatterns'. The erased binders before the exposed
ones, as forall a in foreach n. forall a. foreach m., keep their @pat
patterns there, so @m still meets the binder m. If value patterns follow the
split, each preceding value pattern must be nonforcing. With Strict, each
preceding value pattern must have the outer tilde that prevents the implicit
bang, and the pattern below it must be nonforcing. Thus the split preserves
the demand of a partial application (GHC Proposal #281).
-}

-- | Distinguish transported payloads from shared evidence, runtime indices,
-- and leading erased @forall a ->@ type patterns.
data RetainedConArg
  = RetainedConValue
  | RetainedConDict EvVar
  | RetainedConIndex Id
  | RetainedConErasedType

-- | Test whether the argument occupies a written column.
isRetainedSourceArg :: RetainedConArg -> Bool
isRetainedSourceArg RetainedConDict{} = False
isRetainedSourceArg _ = True

-- | Test whether the argument occupies a runtime value slot in 'MatchGroupTc'.
isRetainedRuntimeArg :: RetainedConArg -> Bool
isRetainedRuntimeArg RetainedConErasedType = False
isRetainedRuntimeArg _ = True

-- | Collect shared binders in telescope order without counting evidence as values.
-- Run the continuation inside the skolem scope introduced by leading required
-- @forall@ binders so their skolems do not escape 'matchExpectedFunTys'.
tcRetainedConArgs :: ExpectedFunTyCtxt -> UserTypeCtxt -> Int -> Type
                  -> ([ExpPatType] -> [RetainedConArg] -> ExpRhoType -> TcM a)
                  -> TcM (HsWrapper, a)
tcRetainedConArgs herald ctxt = go [] []
  where
    go acc argument_plan n ty thing_inside
      | (theta, tau) <- tcSplitPhiTy ty, not (null theta)
      = do { givens <- newEvVars theta
           ; let pat_tys = map (mkCheckExpFunPatTy . Scaled ManyTy . varType) givens
           ; (wrap, result) <- go (reverse pat_tys ++ acc)
                (reverse (map RetainedConDict givens) ++ argument_plan) n tau thing_inside
           ; let wrap' = case wrap of
                   WpCast co -> mkWpCastR (foldr (mkFunResCo Representational unmatchableDataConTy) co givens)
                   _ -> wrap
           ; return (wrap', result) }
      | n == 0
      = do { result <- thing_inside (reverse acc) (reverse argument_plan) (mkCheckExpType ty)
           ; return (idHsWrapper, result) }
      | ForAllTy _ (Bndr _ Required) _ <- coreFullView ty
      , not (any isRetainedRuntimeArg argument_plan)
      = do { (wrap, (inner_wrap, result)) <- matchExpectedFunTys herald ctxt 1 (mkCheckExpType ty) $
               \pat_tys rhs_ty -> do
                 rhs_ty' <- readExpType rhs_ty
                 let plan_entries = [RetainedConErasedType | p <- pat_tys, isVisibleExpPatType p]
                 go (reverse pat_tys ++ acc) (reverse plan_entries ++ argument_plan) (n - 1) rhs_ty' thing_inside
           ; return (wrap <.> inner_wrap, result) }
      | ForAllTy _ binder _ <- coreFullView ty
      , isInvisibleForAllTyFlag (binderFlag binder)
      = failWithTc (TcRnRetainedQuantificationError RetainedResultWrapper)
      | DepFunTy DepFunVisible binder _ <- coreFullView ty
      = do { name <- newSysName (nameOccName (idName binder))
           ; let index = mkLocalId name (idMult binder) (varType binder)
                 pat_ty = mkCheckExpFunPatTy (Scaled (idMult binder) (varType binder))
           ; (wrap, result) <- go (pat_ty : acc) (RetainedConIndex index : argument_plan) (n-1)
                                  (applyTypeToArgs ty [Var index]) thing_inside
           ; return (liftRetainedLambdaWrap index wrap, result) }
      | FunTy { ft_af = af } <- coreFullView ty
      = do { (ma_co, mode, arg_ty, rhs_ty) <- matchRetainedLambdaArrow herald (n, ty) ty
           ; when (mode == LogicalMode) $
               failWithTc (TcRnLogicalArrowRestriction LogicalArrowWrapper)
           ; (wrap, result) <- go (mkCheckExpFunPatTy arg_ty : acc) (RetainedConValue : argument_plan) (n-1) rhs_ty thing_inside
           ; wrap' <- liftOrdinaryLambdaWrap af ma_co arg_ty rhs_ty wrap
           ; return (wrap', result) }
      | otherwise
      = do { (wrap, (inner_wrap, result)) <- matchExpectedFunTys herald ctxt 1 (mkCheckExpType ty) $
               \pat_tys rhs_ty ->
                 do { rhs_ty <- readExpType rhs_ty
                    ; go (reverse pat_tys ++ acc)
                         (map (const RetainedConValue) pat_tys ++ argument_plan) (n-1) rhs_ty thing_inside }
           ; unless (isIdHsWrapper wrap) $
               failWithTc (TcRnRetainedQuantificationError RetainedResultWrapper)
           ; return (wrap <.> inner_wrap, result) }

{- Note [Retained argument telescopes]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Retained telescopes mix visible 'DepFunTy' binders, ordinary 'FunTy' arrows,
and constraint contexts (GHC Proposal #281; Goguen, McBride & McKinna 2006).
'tcRetainedVarMatches' and 'tcRetainedConArgs' walk the telescope in source
order, instantiating each 'DepFunTy' codomain with its runtime 'Id' before
inspecting subsequent argument types, and using 'matchActualFunTy' on ordinary
arrows so trailing constraint contexts are not skolemised prematurely across
later retained binders.
-}

-- | Names shared by the visible runtime index columns of constructor equations.
retainedColumnNames :: [RetainedConArg] -> [Maybe Name]
retainedColumnNames = foldr column []
  where
    column (RetainedConIndex index) rest = Just (idName index) : rest
    column RetainedConValue rest = Nothing : rest
    column RetainedConErasedType rest = Nothing : rest
    column RetainedConDict{} rest = rest

-- | Bind implicit dictionaries in their original argument positions.
insertRetainedDictionaries :: [RetainedConArg] -> [LPat GhcRn] -> [LPat GhcRn]
insertRetainedDictionaries [] pats = pats
insertRetainedDictionaries (RetainedConDict dict : rest) pats
  = noLocA (VarPat noExtField (noLocA (idName dict))) : insertRetainedDictionaries rest pats
insertRetainedDictionaries plan@(_ : rest) (pat : pats)
  | isVisArgLPat pat = pat : insertRetainedDictionaries rest pats
  | otherwise = pat : insertRetainedDictionaries plan pats
insertRetainedDictionaries _ [] = panic "insertRetainedDictionaries: missing source argument"

-- | Check one equation with its constructor proofs and transported dictionaries.
withRetainedRowGivens :: SkolemInfoAnon -> [EvVar] -> [RetainedConArg] -> [TcCoercionN]
                      -> TcM a -> TcM (TcEvBinds, a)
withRetainedRowGivens origin proofs plan arg_cos action
  = do { let dictionary_cos = [(dict, co) | (RetainedConDict dict, co) <- zip plan arg_cos]
             domain_cos = [co | (RetainedConIndex _, co) <- zip plan arg_cos
                              , not (isReflCo co)]
       ; refined_givens <- newEvVars (map (pSnd . coercionKind . snd) dictionary_cos)
       ; domain_givens <- newEvVars (map coercionType domain_cos)
       ; (ev_binds, result) <-
           checkConstraints origin []
             (proofs ++ refined_givens ++ domain_givens) action
       ; let given_binds = zipWith (\given (dict, co) ->
                               mkGivenEvBind given
                                 (if isCoVar dict
                                  then evCoercion (mkCoCast (mkCoVarCo dict) (mkSubCo co))
                                  else evCast (Var dict) (mkSubCo co)))
                             refined_givens dictionary_cos
                          ++ zipWith (\given co -> mkGivenEvBind given (evCoercion co))
                                     domain_givens domain_cos
       ; branch_binds <- case ev_binds of
           TcEvBinds binds -> do { mapM_ (addTcEvBind binds) given_binds
                                 ; addNeededEvIds binds (mkVarSet (refined_givens ++ domain_givens))
                                 ; return ev_binds }
           EvBinds binds -> return (EvBinds (listToBag given_binds `unionBags` binds))
       ; return (branch_binds, result) }

-- | Check a multi-equation function or lambda whose @foreach@ columns use only
-- variable or wildcard patterns while ordinary GADT columns discriminate.
-- See Note [Refuting absurd foreach branches via GADT indices].
tcRetainedVarGroupMatches
  :: ExpectedFunTyCtxt -> UserTypeCtxt -> HsMatchContextRn
  -> VisArity -> [ExpPatType] -> Type
  -> MatchGroup GhcRn (LHsExpr GhcRn)
  -> TcM (HsWrapper, MatchGroup GhcTc (LHsExpr GhcTc))
tcRetainedVarGroupMatches herald ctxt mctxt arity invis_pat_tys ty
                          group@(MG { mg_alts = L loc rows }) = do
  let dep_cols = collect_dep_cols 0 arity ty
      vis_rows = map (filter isVisArgLPat . hsLMatchPats) rows
      col_pats = transpose vis_rows
  shared_spec <- forM [0 .. arity - 1] $ \c ->
    case lookup c dep_cols of
      Nothing -> pure (Nothing, nlWildPatName)
      Just binder -> do
        let mb_usr = listToMaybe
                       [ (locA vloc, nameOccName nm)
                       | p <- fromMaybe [] (listToMaybe (drop c col_pats))
                       , (vloc, nm) <- pat_var_locs p ]
        nm <- case mb_usr of
                Just (vspan, occ) -> newNameAt occ vspan
                Nothing           -> newSysName (if isManyTy (idMult binder) then mkVarOcc "_" else getOccName binder)
        pure (Just nm, nlVarPat nm)
  let shared_names  = map fst shared_spec
      template_pats = map snd shared_spec
  (prepared_rows, row_col_aliases) <- fmap unzip $ forM rows $ \(L rloc rm) -> do
    let Match { m_pats = L ploc1 rpats } = rm
        vis_rpats = filter isVisArgLPat rpats
        col_aliases =
          [ (col, prs)
          | (col, Just shared_nm, p) <- zip3 [0 :: Int ..] shared_names vis_rpats
          , let prs = [ (old_nm, shared_nm)
                      | (_, old_nm) <- pat_var_locs p
                      , old_nm /= shared_nm ]
          , not (null prs) ]
        rpats2 = rewrite_vis shared_names rpats
    pure (L rloc (rm { m_pats = L ploc1 rpats2 }), col_aliases)
  let row_col_hook :: forall r. [(Int, [(Name, Name)])] -> Int -> TcM r -> TcM r
      row_col_hook aliases col act = case lookup col aliases of
        Just prs@(_ : _) -> do
          env_prs <- forM prs $ \(old_nm, sh_nm) -> do
            bndr <- tcLookupId sh_nm
            let restored = mkInternalName (nameUnique (idName bndr)) (nameOccName old_nm) (nameSrcSpan old_nm)
            pure (old_nm, setVarName bndr restored)
          let sh_prs = case reverse env_prs of
                         (_, b) : _ -> [(idName b, b)]
                         []         -> []
          tcExtendIdEnv2 (sh_prs ++ env_prs) act
        _ -> act
  tcRetainedVarMatches herald ctxt ty template_pats $ \pat_tys rhs_ty _ _ ->
    tcMatchesFromWithRowEnv row_col_hook (\_ act -> act) row_col_aliases
      (const (map unLoc rows)) mctxt tcBody
      (invis_pat_tys ++ pat_tys) rhs_ty (group { mg_alts = L loc prepared_rows })
  where
    pat_var_locs (L _ (ParPat _ p))           = pat_var_locs p
    pat_var_locs (L _ (BangPat _ p))          = pat_var_locs p
    pat_var_locs (L _ (SigPat _ p _))         = pat_var_locs p
    pat_var_locs (L _ (AsPat _ (L l nm) p))   = (l, nm) : pat_var_locs p
    pat_var_locs (L _ (VarPat _ (L l nm)))    = [(l, nm)]
    pat_var_locs _                            = []

    collect_dep_cols _ 0 _ = []
    collect_dep_cols c n sigma = case coreFullView sigma of
      DepFunTy DepFunVisible b body -> (c, b) : collect_dep_cols (c + 1) (n - 1) body
      FunTy af _ mult _ body
        | isVisibleFunArg af, isManyTy mult -> collect_dep_cols (c + 1) (n - 1) body
      _ -> []

    rewrite_vis [] ps = ps
    rewrite_vis spec (p : ps)
      | not (isVisArgLPat p) = p : rewrite_vis spec ps
      | Just shared_nm : rest <- spec =
          rewrite_one shared_nm p : rewrite_vis rest ps
      | Nothing : rest <- spec = p : rewrite_vis rest ps
    rewrite_vis _ [] = []

    rewrite_one shared_nm (L l (ParPat x inner))  = L l (ParPat x (rewrite_one shared_nm inner))
    rewrite_one shared_nm (L l (BangPat x inner)) = L l (BangPat x (rewrite_one shared_nm inner))
    rewrite_one shared_nm (L l (SigPat x inner s)) = L l (SigPat x (rewrite_one shared_nm inner) s)
    rewrite_one shared_nm (L _ (AsPat _ _ inner)) = rewrite_one shared_nm inner
    rewrite_one shared_nm (L vloc (VarPat x (L nloc _))) = L vloc (VarPat x (L nloc shared_nm))
    rewrite_one shared_nm w = bindRetainedWildcard shared_nm w

{- Note [Refuting absurd foreach branches via GADT indices]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
In single-column and N-column @foreach@ pattern matrices (GHC Proposal #281;
Goguen, McBride & McKinna 2006; Cockx, Devriese & Piessens, ICFP 2014 / JFP
2016), an omitted constructor tuple such as @('Zero, 'Succ k)@ can make a later
GADT or propositional equality parameter uninhabited (for example @Fin 'Zero@
or @'Zero :~: 'Succ k@), either directly after family reduction or under
declared equality Givens such as @(n ~ sourceLength xs) => Fin n %1 -> a@.

The type checker does not decide the coverage of these matrices. It checks
only the equations that the program writes. A missing equation is ordinary
partiality, as in Eisenberg's thesis (Def. E.25, make_exhaustive): the
pattern-match checker reports it with -Wincomplete-patterns, and the
desugarer adds the usual failure branch, which keeps Core alternatives
exhaustive. A partial function gets no checked equations. So a call of a
type-returning partial function is an opaque head in a type. Closed
evaluation still reduces a value-returning call on an input that an equation
covers, because it runs the real code (thesis §3.3.3). The pattern-match
checker also refutes the omitted tuples. See
Note [Retained constructor values in the type oracle] in
GHC.HsToCore.Pmc.Solver. When no equation matches, the desugarer first
forces the inspected value arguments. See Note [Implicit absurd clauses of
retained matches] in GHC.HsToCore.Pmc.Utils.

A dependent case elaborates to a lambda that is applied to the index. The
lambda is a LamCases lambda, so that the pattern-match checker reports a
missing alternative with -Wincomplete-patterns, as for a case. Only the
generated nodes of a case tree from 'desugarDepClauseTree' still need one
alternative for each constructor ('resolve_case_rows'). For a single indexed
GADT column with flat patterns, the checker can report coverage of the
original equations from the generated case. See Note [Coverage of lowered
foreach equations].

When all @foreach@ columns use variable or wildcard patterns and only later
GADT columns discriminate, 'tcRetainedVarGroupMatches' shares one runtime 'Id'
per @foreach@ binder across equations while 'GHC.HsToCore.Pmc.Solver' closes
nominal 'TermVarTy' Givens to refute impossible GADT combinations.
-}

-- | Dispatch a leading retained-index match group into the unified N-column
-- dependent pattern matrix checker.
tcRetainedConEntry :: [ExpPatType] -> [ExpPatType] -> [RetainedConArg] -> ExpRhoType
                   -> MatchGroup GhcRn (LHsExpr GhcRn)
                   -> TcM (MatchGroup GhcTc (LHsExpr GhcTc))
tcRetainedConEntry = tcRetainedConEntryWithEnv noMotiveLexEnv

tcRetainedConEntryWithEnv
  :: MotiveLexEnv -> [ExpPatType] -> [ExpPatType] -> [RetainedConArg] -> ExpRhoType
  -> MatchGroup GhcRn (LHsExpr GhcRn)
  -> TcM (MatchGroup GhcTc (LHsExpr GhcTc))
tcRetainedConEntryWithEnv lex_env invis_pat_tys pat_tys plan rhs_ty group
  | (prefix, RetainedConIndex index : rest_plan) <- span (not . isRetainedRuntimeArg) plan
  = do { let offset = length prefix
       ; later0 <- retainedMatrixColumnsOffset (offset + 1) rest_plan group
       ; let later    = [(col + offset + 1, idx) | (col, idx) <- later0]
             is_split = offset == 0 && lengthIs later 1 && isSplitFinal rest_plan (unLoc (mg_alts group))
             cols | is_split  = [(offset, index)]
                  | otherwise = (offset, index) : later
       ; tcRetainedMatrixMatchesWithEnv lex_env is_split cols invis_pat_tys pat_tys plan rhs_ty group }
  | otherwise = panic "tcRetainedConEntryWithEnv: missing leading RetainedConIndex"

retainedMatrixColumnsOffset :: Int -> [RetainedConArg] -> MatchGroup GhcRn (LHsExpr GhcRn) -> TcM [(Int, Id)]
retainedMatrixColumnsOffset drop_vis rest_plan (MG { mg_alts = L _ rows })
  = do { let cols =
               [ (column, shared, pats)
               | ((column, RetainedConIndex shared), pats) <-
                   zip (filter (isRetainedSourceArg . snd) (zip [0..] rest_plan))
                       (transpose [drop drop_vis (filter isVisArgLPat (hsLMatchPats r)) | r <- rows]) ]
       ; matched <- filterM (\(_, shared, pats) ->
                      if isNativeNewtypeId shared
                        then anyM (fmap isJust . tryTcDiscardingErrs (pure Nothing)
                                     . tcRetainedPatScaled (Scaled (idMult shared) (varType shared))) pats
                        else pure (any isRetainedConPat pats)) cols
       ; pure (nubBy (\(c1, _) (c2, _) -> c1 == c2) [(c, sh) | (c, sh, _) <- matched]) }

-- | Test whether a two-index match group has distinct simple constructors in
-- column 0 and mixes variable and simple constructor patterns in column 1.
isSplitFinal :: [RetainedConArg] -> [LMatch GhcRn (LHsExpr GhcRn)] -> Bool
isSplitFinal [RetainedConIndex _] matches
  | Just (first, second) <- unzip <$> traverse split_cols matches
  , sizeUniqSet (mkNameSet first) == length first
  = any isNothing second && any isJust second
  where
    split_cols (L _ Match { m_pats = L _ pats })
      | second : prefix <- reverse pats
      , isVisArgLPat second
      , [first] <- filter isVisArgLPat prefix
      = do { con <- simpleRetainedCon first
           ; later <- if isRetainedVarPat second
                      then Just Nothing else Just <$> simpleRetainedCon second
           ; pure (unwrapUserRdr con, later) }
      | otherwise = Nothing
isSplitFinal _ _ = False

simpleRetainedCon :: LPat GhcRn -> Maybe (WithUserRdr Name)
simpleRetainedCon pat = case unLoc (retainedConPat (stripRetainedCasePat pat)) of
  ConPat { pat_con = L _ name, pat_args = PrefixCon _ fields }
    | all isRetainedVarPat fields -> Just name
  _ -> Nothing

stripRetainedCasePat :: LPat GhcRn -> LPat GhcRn
stripRetainedCasePat (L _ (ParPat _ inner)) = stripRetainedCasePat inner
stripRetainedCasePat pat@(L _ TuplePat{})   = pat
stripRetainedCasePat pat                    = retainedConPat pat

-- | Check a 1-to-N column retained constructor matrix in left-to-right order.
-- See Note [Retained constructor matrices] and Note [Retained constructor matches].
tcRetainedMatrixMatches :: Bool -> [(Int, Id)] -> [ExpPatType] -> [ExpPatType]
                        -> [RetainedConArg] -> ExpRhoType
                        -> MatchGroup GhcRn (LHsExpr GhcRn)
                        -> TcM (MatchGroup GhcTc (LHsExpr GhcTc))
tcRetainedMatrixMatches = tcRetainedMatrixMatchesWithEnv noMotiveLexEnv

tcRetainedMatrixMatchesWithEnv
  :: MotiveLexEnv -> Bool -> [(Int, Id)] -> [ExpPatType] -> [ExpPatType]
  -> [RetainedConArg] -> ExpRhoType
  -> MatchGroup GhcRn (LHsExpr GhcRn)
  -> TcM (MatchGroup GhcTc (LHsExpr GhcTc))
tcRetainedMatrixMatchesWithEnv lex_env is_split cols invis_pat_tys pat_tys plan rhs_ty
                        group@(MG { mg_alts = L loc matches })
  = setSrcSpanA loc $
    do { rows <- zipWithM constructors [1..] matches
       ; let exh_flags      = [grhssIsExhaustive (m_grhss (unLoc m)) | m <- matches]
             has_fallback   = or [isNothing r && exh | (r, exh) <- zip rows exh_flags]
             one_col_all    = [rpm | Just [Just (rpm, _)] <- rows]
             valid_rpm (RetainedNewtypeBangMatch _ _) = True
             valid_rpm (RetainedConMatch [] dc _)     = dc `elem` domain_cons (snd (head cols))
             valid_rpm (RetainedConMatch (_ : _) _ _) = True
       ; when is_one_col $
           unless (all valid_rpm one_col_all) coverage_error
       ; let row_columns Nothing = []
             row_columns (Just cells) =
               concat [ (col_idx, idx_id, rpm)
                        : [(col_idx, field, sub) | (field, sub) <- nested]
                      | ((col_idx, idx_id), Just (rpm, nested)) <- zip cols cells ]
             allow_linear = is_one_col && not has_fallback
       ; checkRetainedRows lex_env allow_linear is_one_col is_split (length matches)
           invis_pat_tys pat_tys plan rhs_ty group
           (zip (map row_columns rows) matches) [] }
  where
    is_one_col   = lengthIs cols 1
    is_two_col   = lengthIs cols 2
    source_cols  = [length (filter isRetainedSourceArg (take c plan)) | (c, _) <- cols]
    col_indices  = map snd cols

    domain_cons index = case splitTyConApp_maybe (coreFullView (varType index)) of
      Just (tc, _) -> runtimeTyConDataCons tc
      _ -> []

    coverage_error, pattern_error :: TcM a
    coverage_error
      | is_one_col = failWithTc (TcRnRetainedQuantificationError RetainedConstructorCoverage)
      | otherwise  = failWithTc (TcRnRetainedQuantificationError RetainedMatrixCoverage)
    pattern_error
      | is_one_col = coverage_error
      | otherwise  = failWithTc (TcRnRetainedQuantificationError RetainedMatrixPattern)

    row_patterns (Match { m_pats = L _ pats }) =
      case traverse (\sc -> listToMaybe (drop sc visible)) source_cols of
        Just ps -> pure ps
        Nothing -> pattern_error
      where
        visible = filter isVisArgLPat pats

    fallback_pattern :: LPat GhcRn -> Bool
    fallback_pattern p | not is_two_col = isRetainedVarPat p
    fallback_pattern (L _ (ParPat _ p))  = fallback_pattern p
    fallback_pattern (L _ (BangPat _ p)) = fallback_pattern p
    fallback_pattern (L _ (SigPat _ p _)) = fallback_pattern p
    fallback_pattern (L _ (AsPat _ _ p)) = fallback_pattern p
    fallback_pattern (L _ VarPat{})      = True
    fallback_pattern (L _ WildPat{})     = True
    fallback_pattern _                   = False

    resolve index pat = setSrcSpanA (getLoc pat) $
      do { mb <- tcRetainedPatScaled (Scaled (idMult index) (varType index)) pat
         ; rpm <- maybe (refinement_error index) pure mb
         ; nested <- nestedRetainedCons rpm pat
         ; pure (rpm, nested) }

    -- If a constructor of a type with retained constructors prevents any
    -- refinement, name it. Otherwise the equations are the cause.
    -- See Note [Opaque evidence for retained constructors] in GHC.Core.DataCon.
    refinement_error index
      | is_one_col
      , let ty = varType index
            cons = domain_cons index
      , not (isNativeIndexType ty || isStrictRetainedRecordType ty || isNativeNewtypeDomain ty)
      , any (not . null . dataConRepArgBinders) cons
      , dc : _ <- filter (not . refinable_con) cons
      = failWithTc (TcRnRetainedQuantificationError
                      (RetainedConstructorRefinement (dataConName dc) (getName (dataConTyCon dc))))
      | otherwise = pattern_error
      where
        refinable_con dc
          = isNativeOpaquePlainCon dc
            || isNativeIndexedRetainedCon dc
            || (null (dataConRepArgBinders dc) && isNativeIndexedGadtCon dc)

    constructors position (L match_loc match@(Match { m_grhss = grhss }))
      = setSrcSpanA match_loc $
        do { ps <- row_patterns match
           ; let exh = grhssIsExhaustive grhss
           ; if is_one_col
             then case ps of
               [p] | not is_split && (not exh || (length matches >= 2 && position == length matches))
                   , isRetainedVarPat (stripRetainedCasePat p)
                   -> if exh || length matches >= 2
                      then pure Nothing
                      else coverage_error
                   | otherwise -> (\c -> Just [Just c]) <$> resolve (head col_indices) p
               _ -> coverage_error
             else if all fallback_pattern ps
             then do { unless (not exh || position == length matches) $
                         case ps of
                           first : _ -> setSrcSpanA (getLoc first) $
                             failWithTc (TcRnRetainedQuantificationError RetainedMatrixFallback)
                           [] -> coverage_error
                     ; pure Nothing }
             else Just <$> zipWithM (\idx p -> if fallback_pattern p
                                               then pure Nothing
                                               else Just <$> resolve idx p)
                                    col_indices ps }

-- | Refine one later retained column without moving the ordinary patterns.
tcRetainedLaterMatches :: (Int, Id) -> [ExpPatType] -> [ExpPatType]
                       -> [RetainedConArg] -> ExpRhoType
                       -> MatchGroup GhcRn (LHsExpr GhcRn)
                       -> TcM (MatchGroup GhcTc (LHsExpr GhcTc))
tcRetainedLaterMatches (column, index) invis_pat_tys pat_tys plan rhs_ty
                       group@(MG { mg_alts = L _ matches })
  = do { rows <- forM matches $ \match -> (,match) <$> constructors match
       ; checkRetainedRows noMotiveLexEnv True False False (length matches)
           invis_pat_tys pat_tys plan rhs_ty group rows [] }
  where
    source_column = length (filter isRetainedSourceArg (take column plan))
    constructors (L match_loc (Match { m_pats = L _ pats })) =
      case drop source_column (filter isVisArgLPat pats) of
        pat : _ | isRetainedVarPat pat -> pure []
        pat : _ -> setSrcSpanA (getLoc pat) $
          do { mb <- tcRetainedPatScaled (Scaled (idMult index) (varType index)) pat
             ; case mb of
                 Nothing -> failWithTc (TcRnRetainedQuantificationError RetainedLaterConstructorPattern)
                 Just rpm -> do
                   -- See Note [Nested retained constructor patterns].
                   nested <- nestedRetainedCons rpm pat
                   pure ((column, index, rpm) : [(column, field, sub) | (field, sub) <- nested]) }
        [] -> setSrcSpanA match_loc $
          failWithTc (TcRnRetainedQuantificationError RetainedConstructorArguments)

-- | Constructor tree of a single-column retained pattern, used to group and
-- validate multi-row nested patterns before linear operands.
-- See Note [Nested retained constructor patterns].
data LinearPatTree
  = LinearWild
  | LinearCon DataCon [LinearPatTree]
  deriving Eq

-- | True when two constructor trees split cleanly in left-to-right pattern
-- compilation without creating a shared failure continuation: at the first
-- field where the trees differ, both must match distinct constructors.
linearTreesDisjoint :: LinearPatTree -> LinearPatTree -> Bool
linearTreesDisjoint t1 t2 = go t1 t2 == Just True
  where
    go LinearWild LinearWild = Nothing
    go (LinearCon dc1 ps1) (LinearCon dc2 ps2)
      | dc1 /= dc2 = Just True
      | otherwise  = go_list ps1 ps2
    go _ _ = Just False

    go_list [] [] = Nothing
    go_list (a : as) (b : bs) = case go a b of
      Nothing -> go_list as bs
      res     -> res
    go_list _ _ = Just False

-- | Check source and synthesized rows under their nominal constructor proofs.
-- See Note [Retained constructor matrices] and Note [Retained constructor matches].
checkRetainedRows
  :: MotiveLexEnv -> Bool -> Bool -> Bool -> Int
  -> [ExpPatType] -> [ExpPatType] -> [RetainedConArg] -> ExpRhoType
  -> MatchGroup GhcRn (LHsExpr GhcRn)
  -> [([(Int, Id, RetainedPatMatch)], LMatch GhcRn (LHsExpr GhcRn))]
  -> [([(Int, Id, RetainedPatMatch)], LMatch GhcRn (LHsExpr GhcRn))]
  -> TcM (MatchGroup GhcTc (LHsExpr GhcTc))
checkRetainedRows (mb_motive_alias, capture_aliases) allow_linear allow_empty is_split source_count
                  invis_pat_tys pat_tys plan rhs_ty
                  group@(MG { mg_alts = L loc _, mg_ext = (origin, ext_ann) })
                  written_rows synthesized
  = tcExtendTermScopeBinders [idx | RetainedConIndex idx <- plan] $
    maybe id (\(_, mid) -> tcCheckUsage (idName mid) ManyTy) mb_motive_alias $
    do { let rt_plan_tys = [(col, arg, pty) | (col, (arg, pty)) <- zip [0..] (zip plan pat_tys), isRetainedRuntimeArg arg]
       ; arg_tys <- mapM (\(_, _, pty) -> argument_type pty) rt_plan_tys
       ; result_ty <- readExpType rhs_ty >>= liftZonkM . zonkTcType
       ; strict <- xoptM LangExt.Strict
       ; grouped_written <-
           if allow_linear && any (not . isManyTy . scaledMult) (drop 1 arg_tys)
           then do { -- See Note [Nested retained constructor patterns].
                     let one_row = isSingleton written_rows && null synthesized
                         is_nt_bang (_, _, RetainedNewtypeBangMatch{}) = True
                         is_nt_bang _                                  = False
                   ; when (not one_row) $ do
                       has_untracked <- anyM (\(r, L _ (Match { m_pats = L _ ps })) ->
                                                 row_has_untracked_subpat r ps) written_rows
                       when has_untracked argument_error
                   ; when (not one_row && any (\r -> has_nested r || any is_nt_bang r) (map fst written_rows)) $
                       check_nested_linear_rows written_rows
                   ; group_linear_rows written_rows }
           else pure [(r, m, Nothing) | (r, m) <- written_rows]
       ; let all_rows = grouped_written ++ [(r, m, Just ([], [], [])) | (r, m) <- synthesized]
       ; (usages, checked) <- mapAndUnzipM
           (\(row, m, ops) -> do
              (ue, m') <- tcCollectingUsage (check_row strict ops row rt_plan_tys arg_tys result_ty m)
              -- In a constructor branch, the scrutinee is already consumed by
              -- pattern matching; a non-Many motive scrutinee must not also be
              -- referenced directly via its lexical alias.
              case mb_motive_alias of
                Just (_, mid)
                  | not (null row)
                  , not (isManyTy (idMult mid))
                  , MUsage _ <- lookupUE ue mid
                  -> tcSubMult (OccurrenceOf (idName mid)) ManyTy (idMult mid)
                _ -> pure ()
              pure (ue, m'))
           all_rows
       ; tcEmitBindingUsage (supUEs usages)
       ; case (allow_empty && source_count == 0, [arg | (_, arg, _) <- rt_plan_tys], arg_tys) of
           (True, RetainedConIndex index : rest_plan, index_ty : rest_tys) ->
             empty_matches index index_ty rest_plan rest_tys result_ty
           _ -> pure (MG { mg_alts = L loc checked
                         , mg_ext  = MatchGroupTc arg_tys result_ty origin }) }
  where
    dictionaries   = [d | RetainedConDict d <- plan]
    argument_error = failWithTc (TcRnRetainedQuantificationError RetainedConstructorArguments)
    -- A nested entry has the column of its parent.
    has_nested row = let columns = [c | (c, _, _) <- row] in columns /= nub columns

    row_tree :: [(Int, Id, RetainedPatMatch)] -> Maybe (Int, LinearPatTree)
    row_tree ((col0, _, rpm0) : rest)
      | all (\(c, _, _) -> c == col0) rest
      = (col0,) <$> build rpm0
      where
        sub_map = [(fld, srpm) | (_, fld, srpm) <- rest]
        build (RetainedNewtypeBangMatch _ _) = Nothing
        build (RetainedConMatch nts con fields) = do
          sub_trees <- mapM (\f -> maybe (Just LinearWild) build (lookup f sub_map)) fields
          Just (foldr (\(nt, _) acc -> LinearCon nt [acc]) (LinearCon con sub_trees) nts)
    row_tree _ = Nothing

    -- Reject any untracked non-variable subpattern (such as a lazy unbanged
    -- newtype subpattern mapped to 'LinearWild' in 'row_tree') in multi-row
    -- linear matches so grouping never drops inner bindings and disjointness
    -- never misses a constructor group boundary.
    row_has_untracked_subpat :: [(Int, Id, RetainedPatMatch)] -> [LPat GhcRn] -> TcM Bool
    row_has_untracked_subpat ((col0, _, rpm0) : rest) pats
      | let erased_k = length (filter (not . isRetainedRuntimeArg) (take col0 plan))
      , Just con_pat <- listToMaybe (drop erased_k (filter isVisArgLPat pats))
      = go rpm0 con_pat
      where
        sub_map = [(fld, srpm) | (_, fld, srpm) <- rest]
        go (RetainedNewtypeBangMatch _ _) _ = pure False
        go (RetainedConMatch nts _ fields) pat = do
          expanded <- expandRetainedPat pat
          case peelNewtypeLPat (length nts) expanded of
            Just inner
              | ConPat { pat_args = PrefixCon _ subs } <- unLoc (stripClausePatWrappers inner)
              , subs `equalLength` fields
              -> anyM check_field (zip fields subs)
            _ -> pure False
        check_field (fld, sub) = case lookup fld sub_map of
          Just srpm -> go srpm sub
          Nothing   -> pure (not (isRetainedVarPat sub))
    row_has_untracked_subpat _ _ = pure False

    has_bang_pat :: LPat GhcRn -> Bool
    has_bang_pat (L _ (BangPat _ _)) = True
    has_bang_pat (L _ (ParPat _ p)) = has_bang_pat p
    has_bang_pat (L _ (AsPat _ _ p)) = has_bang_pat p
    has_bang_pat (L _ (SigPat _ p _)) = has_bang_pat p
    has_bang_pat (L _ (ConPat { pat_args = details })) = any has_bang_pat (hsConPatArgs details)
    has_bang_pat (L _ (TuplePat _ ps _)) = any has_bang_pat ps
    has_bang_pat (L _ (ListPat _ ps)) = any has_bang_pat ps
    has_bang_pat _ = False

    -- Admit multi-row nested retained patterns before linear operands when
    -- every row uses plain algebraic constructors in the leading column and
    -- distinct constructor trees split cleanly left to right.
    check_nested_linear_rows rows = do
      unless (null synthesized) argument_error
      trees <- forM rows $ \(row, L _ (Match { m_pats = L _ pats })) ->
        case row_tree row of
          Just (col0, tree)
            | all (not . isRetainedRuntimeArg) (take col0 plan)
            , all (\(_, _, rpm) -> case rpm of
                     RetainedConMatch _ dc _ ->
                       null (dataConRepArgBinders dc)
                       && not (dataConInStrictRetainedRecord dc)
                     RetainedNewtypeBangMatch{} -> False) row
            , let erased_k = length (filter (not . isRetainedRuntimeArg) (take col0 plan))
            , Just con_pat <- listToMaybe (drop erased_k (filter isVisArgLPat pats))
            , not (has_bang_pat con_pat)
            -> pure tree
          _ -> argument_error
      let unique_trees = nub trees
          pairs [] = []
          pairs (t : ts) = [(t, u) | u <- ts] ++ pairs ts
      unless (all (uncurry linearTreesDisjoint) (pairs unique_trees)) argument_error

    argument_type (ExpFunPatTy _ ty)
      = do { Scaled mult t <- readScaledExpType ty
           ; unless (allow_linear || isManyTy mult) argument_error
           ; Scaled mult <$> liftZonkM (zonkTcType t) }
    argument_type _ = argument_error

    empty_matches index index_ty rest_plan rest_tys result_ty = do
      arguments <- zipWithM (\arg (Scaled mult ty) -> case arg of
                                RetainedConValue      -> newSysLocalId (fsLit "retained_arg") mult ty
                                RetainedConDict dict  -> pure dict
                                RetainedConIndex sh   -> pure sh
                                RetainedConErasedType -> panic "empty_matches: RetainedConErasedType")
                            rest_plan rest_tys
      let empty_case = MG { mg_alts = L loc []
                          , mg_ext  = MatchGroupTc [index_ty] result_ty origin }
          rhs   = L (noAnnSrcSpan (locA loc)) (HsCase CaseAlt (nlHsVar index) empty_case)
          pats  = map (noLocA . VarPat noExtField . noLocA) (index : arguments)
          match = mkSimpleMatch (LamAlt LamSingle) (noLocA pats) rhs
      pure (MG { mg_alts = L loc [match]
               , mg_ext  = MatchGroupTc (index_ty : rest_tys) result_ty
                             (Generated OtherExpansion SkipPmc) })

    group_linear_rows [] = pure []
    group_linear_rows (cur@(row@((col0, _, rpm0) : _), L row_loc first@Match { m_pats = L pats_loc pats }) : rest)
      | all (not . isRetainedRuntimeArg) (take col0 plan)
      , Just (_, tree) <- row_tree row
      = do { let same_tree (r', _) = fmap snd (row_tree r') == Just tree
                 (same, others) = partition same_tree rest
                 erased_k = length (filter (not . isRetainedRuntimeArg) (take col0 plan))
                 nested_fields field = lookup field [(i, r) | (_, i, r) <- row]
                 shared_fields = concat [retainedPatFields r | (_, _, r) <- row]
           ; combined <- case same of
               [] -> pure (row, L row_loc first, Nothing)
               _ | (erased_ps, con_pat : args@(first_arg : _)) <- splitAt erased_k pats
                 , let written_args = filter isRetainedSourceArg (drop (col0 + 1) plan)
                 , all (\a -> case a of { RetainedConValue -> True; _ -> False }) written_args
                 , args `equalLength` written_args
                 -> do { names <- mapM (const (newSysName (mkVarOcc "arg"))) args
                       ; let ctxt = case args of [_] -> CaseAlt; _ -> LamAlt LamCases
                       ; (alts, alt_aliases) <- mapAndUnzipM (value_alt (erased_k + 1) shared_fields ctxt) (cur : same)
                       ; let cases = group { mg_alts = L loc alts }
                             body = case names of
                               [n] -> L (getLoc first_arg) (HsCase CaseAlt (nlHsVar n) cases)
                               _   -> L row_loc (HsLam noAnn LamCases cases)
                             -- The inner dispatch forces the first operand at
                             -- once when the first row matches it with a
                             -- constructor. Show this with a bang, so that the
                             -- failure of the outer group forces it too.
                             -- See Note [Implicit absurd clauses of retained
                             -- matches] in GHC.HsToCore.Pmc.Utils.
                             operand_pat i nm
                               | i == (0 :: Int), isRetainedConPat first_arg
                               = noLocA (BangPat noExtField (nlVarPat nm))
                               | otherwise = nlVarPat nm
                             outer = first { m_pats  = L pats_loc (erased_ps ++ bindRetainedPatFieldsNested nested_fields rpm0 con_pat : zipWith operand_pat [0..] names)
                                           , m_grhss = unguardedGRHSs (locA row_loc) body noAnn }
                       ; pure (row, L row_loc outer, Just (names, map (unLoc . snd) (cur : same), alt_aliases)) }
               _ -> setSrcSpanA row_loc argument_error
           ; (combined :) <$> group_linear_rows others }
    group_linear_rows ((row, m) : rest) = ((row, m, Nothing) :) <$> group_linear_rows rest

    value_alt drop_k shared ctxt (own_row, L row_loc source@Match { m_pats = L pats_loc pats })
      | length pats >= drop_k
      , let own_fields = concat [retainedPatFields r | (_, _, r) <- own_row]
      , own_fields `equalLength` shared
      = let names = [(idName own, idName common) | (own, common) <- zipEqual own_fields shared, own /= common]
        in pure (L row_loc (source { m_ctxt = ctxt, m_pats = L pats_loc (drop drop_k pats) }), names)
    value_alt _ _ _ (_, L row_loc _) = setSrcSpanA row_loc argument_error

    split_second_col [domain_co] match@(Match { m_pats = L pats_loc pats, m_grhss = grhss })
      | second : prefix <- reverse pats
      , Just cname <- simpleRetainedCon second
      = setSrcSpanA (getLoc second) $
        do { con_like <- tcLookupConLike cname
           ; domain <- liftZonkM (zonkTcType (pSnd (coercionKind domain_co)))
           ; ct_loc <- getCtLocM PatCheckOrigin Nothing
           ; Reduction _ dom <- runTcSEqualities (rewriteFamilyAxioms ct_loc domain)
           ; case (con_like, splitTyConApp_maybe (coreFullView dom)) of
               (RealDataCon con, Just (tc, args))
                 | tc == dataConTyCon con
                 , let possible = filter (not . dataConCannotMatch args) (runtimeTyConDataCons tc)
                 -> case possible of
                      [only] | only == con -> pure ()
                      _ | missing@(_ : _) <- filter (/= con) possible ->
                            failWithTc (TcRnRetainedQuantificationError
                              (RetainedUncoveredConstructors (dataConName con) (map dataConName missing)))
                        | otherwise -> failWithTc (TcRnRetainedQuantificationError RetainedMatrixCoverage)
               _ -> failWithTc (TcRnRetainedQuantificationError RetainedMatrixCoverage)
           ; vname <- newSysName (mkVarOcc "retained_case")
           ; let arg_pat = L (getLoc second) (VarPat noExtField (noLocA vname))
                 guarded = L (getLoc second) (HsMultiIf noExtField (grhssGRHSs grhss))
                 inner_grhss
                   | all unguarded (grhssGRHSs grhss) = grhss
                   | otherwise = grhss { grhssGRHSs = noLocA (GRHS noAnn [] guarded) :| [] }
                 alt = L (getLoc second)
                     (match { m_ctxt = CaseAlt, m_pats = L pats_loc [stripRetainedCasePat second]
                            , m_grhss = inner_grhss })
                 scrut = noLocA (HsVar noExtField (noLocA (noUserRdr vname)))
                 cases = MG { mg_ext  = (Generated OtherExpansion SkipPmc, ext_ann)
                            , mg_alts = L loc [alt] }
                 body = L (getLoc second) (HsCase CaseAlt scrut cases)
           ; pure (match { m_pats  = L pats_loc (reverse prefix ++ [arg_pat])
                         , m_grhss = unguardedGRHSs (getLocA second) body noAnn }) }
    split_second_col _ match = pure match

    check_row strict operands row rt_plan_tys arg_tys result_ty (L match_loc source_match)
      = setSrcSpanA match_loc $
        tcExtendTermScopeBinders [f | (_, _, rpm) <- row, f <- retainedPatFields rpm] $
        do { row_cvs <- forM row $ \(column, index, rpm) ->
               case rpm of
                 RetainedConMatch [] con fields
                   | Just ty_args <- strictRetainedRecordDataConTyArgs (varType index) con
                   , witness_slots@(_ : _) <- retainedRecordWitnessSlots con -> do
                       w_cvs <- forM witness_slots $ \(fl, src_idx, _) ->
                         case drop src_idx fields of
                           witness : _ -> do
                             sel_id <- tcLookupId (flSelector fl)
                             case sourceTableId_maybe sel_id of
                               Just fam ->
                                 newEvVar (mkNomEqPred (mkTyConApp fam (ty_args ++ [TermVarTy index]))
                                                       (TermVarTy witness))
                               Nothing -> pprPanic "check_row: missing strict retained record witness family" (ppr con <+> ppr fl)
                           [] -> pprPanic "check_row: missing strict retained record witness field" (ppr con <+> ppr fl)
                       pure (column, (index, rpm, w_cvs))
                 _ -> do
                   cv <- newEvVar (retainedPatProofPred index rpm)
                   pure (column, (index, rpm, [cv]))
           ; ct_loc <- getCtLocM PatCheckOrigin Nothing
           ; let cvs = [(col, (idx, rpm, cv)) | (col, (idx, rpm, cs)) <- row_cvs, cv <- cs]
                 rt_plan = [arg | (_, arg, _) <- rt_plan_tys]
                 reduce_fams co
                   | null cvs || isReflCo co = pure co
                   | let cur = pSnd (coercionKind co)
                   , not (isFamFreeTy cur)
                   = do { Reduction fam_co _ <- runTcSEqualities (rewriteFamilyAxioms ct_loc cur)
                        ; pure (mkTransCo co fam_co) }
                   | otherwise = pure co
                 -- Compose ordinary nested algebraic and newtype proofs within
                 -- each column into a single nominal coercion on the column
                 -- root so 'transport' lifts dependent term-variable kinds in
                 -- one step instead of embedding intermediate field coercions
                 -- inside 'CastTy's.
                 -- See Note [Nested retained constructor patterns].
                 transport_steps = compose_transport_steps cvs
                 compose_transport_steps entries =
                   [ (idx, co)
                   | (_, (idx, rpm, cv)) <- entries
                   , not (cv `elemVarSet` absorbed_cvs)
                   , let co = fromMaybe (retainedPatForwardCo rpm cv)
                                        (lookupVarEnv composed_by_cv cv)
                   ]
                   where
                     (_, composed_by_cv, absorbed_cvs) =
                       foldr compose_one (emptyVarEnv, emptyVarEnv, emptyVarSet) entries
                     unwrap_nt ty (nt_con, nt_tys)
                       | [Scaled _ fty] <- dataConInstOrigArgTys nt_con nt_tys = fty
                       | otherwise = ty
                     compose_one (_, (idx, rpm, cv)) (child_env, by_cv, abs_cvs) =
                       let base_co = retainedPatForwardCo rpm cv
                       in case rpm of
                         RetainedConMatch nts dc fields
                           | not (dataConInStrictRetainedRecord dc) ->
                               let (co', used_cvs)
                                     | null (dataConRepArgBinders dc)
                                     , let inner_dom = foldl' unwrap_nt (varType idx) nts
                                     , Just ty_args <- nativeIndexDataConTyArgs inner_dom dc
                                     , any (`elemVarEnv` child_env) fields
                                     = let field_co f = maybe (mkNomReflCo (TermVarTy f)) snd
                                                              (lookupVarEnv child_env f)
                                           ma_cos = map mkNomReflCo (promotedDataConMatchabilityArgs dc)
                                           con_co = mkTyConAppCo Nominal (promoteDataCon dc)
                                                      (ma_cos ++ map mkNomReflCo ty_args ++ map field_co fields)
                                           used = [c | f <- fields, Just (c, _) <- [lookupVarEnv child_env f]]
                                       in (mkTransCo base_co (liftPromotedNewtypeCo nts con_co), used)
                                     | otherwise = (base_co, [])
                               in ( extendVarEnv child_env idx (cv, co')
                                  , extendVarEnv by_cv cv co'
                                  , extendVarSetList abs_cvs used_cvs )
                         RetainedNewtypeBangMatch nts field ->
                           let (co', used_cvs) = case lookupVarEnv child_env field of
                                 Just (c, f_co) -> (mkTransCo base_co (liftPromotedNewtypeCo nts f_co), [c])
                                 Nothing        -> (base_co, [])
                           in ( extendVarEnv child_env idx (cv, co')
                              , extendVarEnv by_cv cv co'
                              , extendVarSetList abs_cvs used_cvs )
                         _ -> (child_env, by_cv, abs_cvs)
                 transport ty = foldM apply (mkNomReflCo ty) transport_steps
                 apply co (index, branch_co) =
                   let cur = pSnd (coercionKind co)
                       lhs = coercionLKind branch_co
                   in case lhs of
                        TyConApp{}
                          | retainedCallOccurs lhs cur
                          -> mkTransCo co <$> tcRetainedCallCoercion lhs branch_co cur
                          | otherwise -> pure co
                        _ | anyFreeVarsOfType (== index) cur
                          -> mkTransCo co <$> tcRetainedCoercion index branch_co cur
                          | otherwise -> pure co
           ; raw_arg_cos <- mapM (transport . scaledThing) arg_tys
           ; arg_cos <- zipWithM (\arg co -> case arg of
                                     RetainedConValue -> reduce_fams co
                                     _                -> pure co)
                                 rt_plan raw_arg_cos
           ; result_co <- transport result_ty
           ; match@(Match { m_pats = L renamed_loc pats }) <-
               if is_split then split_second_col (drop 1 arg_cos) source_match else pure source_match
           ; let row_cols = [column | (column, _, _) <- row]
           ; col_names <- check_columns row_cols 0 plan (filter isVisArgLPat pats)
           ; let refined_rt_domains = zipWith3 (\argument (Scaled mult ty) co ->
                                   Scaled mult (case argument of
                                     RetainedConValue -> pSnd (coercionKind co)
                                     _                -> ty))
                                 rt_plan arg_tys arg_cos
                 rt_dom_map = [(col, dom) | ((col, _, _), dom) <- zip rt_plan_tys refined_rt_domains]
                 refined_args = [ case lookup col rt_dom_map of
                                    Just dom -> mkCheckExpFunPatTy dom
                                    Nothing  -> pty
                                | (col, pty) <- zip [0..] pat_tys ]
                 renamed_pats = rewrite_retained_pats row_cols 0 plan pats
                 constructor_columns =
                   [(length (filter isRetainedSourceArg (take column plan)), rpm)
                   | (column, _, rpm) <- row]
                 nested_fields field = lookup field [(i, rpm) | (_, i, rpm) <- row]
                 prepared = match
                   { m_pats = L renamed_loc
                       (insertRetainedDictionaries plan $ retainedConPats nested_fields constructor_columns $
                        bindRetainedWildcards (retainedColumnNames plan) renamed_pats)
                   , m_ctxt = case operands of
                       Just (_ : _ : _, _, _) -> LamAlt LamSingle
                       _                      -> m_ctxt match }
                 wrap_field_aliases :: forall r. [(Name, Name)] -> TcM r -> TcM r
                 wrap_field_aliases [] act = act
                 wrap_field_aliases prs act = do
                   env_prs <- forM prs $ \(orig_nm, sh_nm) -> do
                     bndr <- tcLookupId sh_nm
                     let restored = mkInternalName (nameUnique (idName bndr)) (nameOccName orig_nm) (nameSrcSpan orig_nm)
                     pure (orig_nm, setVarName bndr restored)
                   tcExtendIdEnv2 env_prs act
                 check_body (L body_loc (HsCase CaseAlt _ cases)) expected
                   | Just ([lin_name], originals, alt_aliases) <- operands
                   , [Scaled mult dom] <- [d | (RetainedConValue, d) <- drop 1 (zip rt_plan refined_rt_domains)] = do
                       scrut' <- tcScalingUsage mult (tcBody (nlHsVar lin_name) (mkCheckExpType dom))
                       checked_cases <- tcMatchesFromWithRowEnv (\_ _ act -> act) wrap_field_aliases alt_aliases
                                          (const originals) CaseAlt tcBody
                                          [mkCheckExpFunPatTy (Scaled mult dom)] expected cases
                       pure (L body_loc (HsCase CaseAlt scrut' checked_cases))
                 check_body (L body_loc (HsLam _ LamCases cases)) expected
                   | Just (lin_names@(_ : _ : _), originals, alt_aliases) <- operands = do
                       let domains = [dom | (RetainedConValue, dom) <- drop 1 (zip rt_plan refined_rt_domains)]
                       checked_cases <- tcMatchesFromWithRowEnv (\_ _ act -> act) wrap_field_aliases alt_aliases
                                          (const originals) (LamAlt LamCases) tcBody
                                          (map mkCheckExpFunPatTy domains) expected cases
                       args <- zipWithM (\nm (Scaled mult ty) ->
                                  tcScalingUsage mult (tcBody (nlHsVar nm) (mkCheckExpType ty)))
                                  lin_names domains
                       pure (mkHsApps (L body_loc (HsLam noAnn LamCases checked_cases)) args)
                 check_body body expected = tcBody body expected
                 original = case operands of
                   Just (_, first : _, _) -> first
                   _                      -> source_match
                 lookup_lcl nm def = do
                   mb <- tcLookupLcl_maybe nm
                   pure $ case mb of
                     Just (ATcId { tct_id = v }) -> v
                     _                           -> def
                 bind_col_aliases :: forall r. Int -> TcM r -> TcM r
                 bind_col_aliases col act =
                   case [(orig_nm, sh_nm) | (c, orig_nm, sh_nm) <- col_names, c == col] of
                     []  -> act
                     prs -> do
                       env_prs <- forM prs $ \(orig_nm, sh_nm) -> do
                         let def_bndr = fromMaybe (pprPanic "check_row: missing shared" (ppr sh_nm))
                                          (find ((== sh_nm) . idName) [idx | RetainedConIndex idx <- plan])
                         bndr <- lookup_lcl sh_nm def_bndr
                         let restored_nm = mkInternalName (nameUnique (idName bndr)) (nameOccName orig_nm) (nameSrcSpan orig_nm)
                         pure (orig_nm, setVarName bndr restored_nm)
                       let sh_prs = case reverse env_prs of
                                      (_, b) : _ -> [(idName b, b)]
                                      []         -> []
                       tcExtendIdEnv2 (sh_prs ++ env_prs) act
                 wrap_grhss :: forall r. TcM r -> TcM r
                 wrap_grhss act = do
                   let bind_view (_, idx_id, rpm) inner_act
                         | RetainedConMatch [] dc _ <- rpm, dataConInStrictRetainedRecord dc = inner_act
                         | otherwise = do
                             let fields = retainedPatFields rpm
                             actual_fs <- mapM (\f -> lookup_lcl (idName f) f) fields
                             let actual_rpm = case rpm of
                                   RetainedConMatch nts dc _ -> RetainedConMatch nts dc actual_fs
                                   RetainedNewtypeBangMatch nts _ ->
                                     RetainedNewtypeBangMatch nts (head actual_fs)
                             -- See Note [Logical fields of a retained case].
                             let with_fields
                                   | varTermMode idx_id == LogicalMode
                                   = tcExtendIdEnv2 [(idName f, setVarTermMode LogicalMode v)
                                                    | (f,v) <- zip fields actual_fs]
                                   | otherwise = id
                             tcWithSourceLetView idx_id (retainedPatIndex (varType idx_id) actual_rpm) $
                               with_fields inner_act
                   cap_prs <- fmap concat $ forM capture_aliases $ \(orig_nms, sh_nm) -> do
                     bndr <- tcLookupId sh_nm
                     pure [(nm, bndr) | nm <- orig_nms]
                   motive_prs <- case mb_motive_alias of
                     Nothing -> pure []
                     Just (src_nms, mid) -> do
                       actual_mid <- lookup_lcl (idName mid) mid
                       pure [(nm, actual_mid) | nm <- nub (idName mid : src_nms)]
                   let all_prs  = motive_prs ++ cap_prs
                       with_ids = if null all_prs then id else tcExtendIdEnv2 all_prs
                   foldr bind_view (with_ids act) row
                 fallback_binds = null cvs && not (null dictionaries)
                 -- See Note [Shared proofs for nested retained constructor fields].
                 nested_proof_env = mkNameEnv
                   [ (idName field, cv)
                   | (col, (field, _, [cv])) <- row_cvs
                   , Just (root_idx, _, _) <- [lookup col row_cvs]
                   , field /= root_idx ]
           ; bound_nested_ref <- newTcRef ([] :: [EvVar])
           ; ev_binds_ref <- newTcRef ([] :: [(Int, (EvVar, TcEvBinds))])
           ; fb_binds_ref <- newTcRef emptyTcEvBinds
           ; let col_hook :: forall r. Int -> TcM r -> TcM r
                 col_hook col act = bind_col_aliases col $ case row of
                   (_, _, first_rpm) : _ -> do
                     bound_nested <- readTcRef bound_nested_ref
                     let col_cvs = [cv | (c, (_, _, cv)) <- cvs, c == col, cv `notElem` bound_nested]
                     if null col_cvs
                       then act
                       else let skol = PatSkol (RealDataCon (retainedPatCon first_rpm)) (m_ctxt match)
                            in setSrcSpanA match_loc $
                               if col == fst (last cvs)
                                 then do
                                   (eb, r) <- withRetainedRowGivens skol col_cvs rt_plan arg_cos act
                                   updTcRef ev_binds_ref ((col, (last col_cvs, eb)) :)
                                   pure r
                                 else do
                                   (eb, r) <- checkConstraints skol [] col_cvs act
                                   updTcRef ev_binds_ref ((col, (last col_cvs, eb)) :)
                                   pure r
                   _ -> act
                 wrap_grhss_ev :: forall r. TcM r -> TcM r
                 wrap_grhss_ev act
                   | fallback_binds = do
                       (eb, r) <- checkConstraints (SigTypeSkol GenSigCtxt) [] dictionaries (wrap_grhss act)
                       writeTcRef fb_binds_ref eb
                       pure r
                   | otherwise = wrap_grhss act
           ; clause <- if source_count == 1
               then prepareUnguardedWhere (mkCheckExpType (pSnd (coercionKind result_co)))
                      (L match_loc prepared)
               else pure (L match_loc prepared)
           ; L checked_loc checked <-
               tcMatchWithColHookAndProofs col_hook wrap_grhss_ev
                 (Just (nested_proof_env, bound_nested_ref))
                 check_body (invis_pat_tys ++ refined_args)
                 (mkCheckExpType (pSnd (coercionKind result_co))) original clause
           ; ev_binds_map <- readTcRef ev_binds_ref
           ; bound_nested <- readTcRef bound_nested_ref
           ; fb_ev_binds  <- readTcRef fb_binds_ref
           ; let Match { m_pats = L pats_loc checked_pats, m_grhss = grhss } = checked
                 -- A banged operand is forced at once by the inner dispatch.
                 -- See Note [Implicit absurd clauses of retained matches] in
                 -- GHC.HsToCore.Pmc.Utils.
                 generated pat@(L l _) | strict && isJust operands, not (banged pat)
                                       = L l (LazyPat noExtField pat)
                                       | otherwise = pat
                 banged (L l (XPat (CoPat _ p _))) = isBangedLPat (L l p)
                 banged p                          = isBangedLPat p
                 -- Each retained column binds the evidence captured for the
                 -- columns and body following it on its last proof pattern, or
                 -- after all fields of the outer constructor when a nested
                 -- retained field already bound its proof during pattern checking.
                 -- Columns before the first retained proof emit evidence to the
                 -- enclosing scope so they remain in scope before matching.
                 -- See Note [Nested retained constructor patterns] and
                 -- Note [Shared proofs for nested retained constructor fields].
                 wrap_column (column, argument, _) co (Scaled _ ty) pat@(L pat_loc inner)
                   | Just (index, rpm, proof_cvs) <- lookup column row_cvs
                   , let col_nested_cvs = [cv' | (c, (field, _, cv')) <- cvs, c == column, field /= index]
                         has_bound_nested = any (`elem` bound_nested) col_nested_cvs
                         col_ev_binds = fromMaybe emptyTcEvBinds (snd <$> lookup column ev_binds_map)
                         binds_for cv' = case lookup column ev_binds_map of
                                           Just (owner, eb) | not has_bound_nested, owner == cv' -> eb
                                           _ -> emptyTcEvBinds
                         outer_binds
                           | has_bound_nested = col_ev_binds
                           | otherwise = case lookup column ev_binds_map of
                                           Just (owner, eb) | owner `elem` proof_cvs -> eb
                                           _ -> emptyTcEvBinds
                         nested = [ (field, (sub_rpm, cv', binds_for cv'))
                                  | (c, (field, sub_rpm, [cv'])) <- row_cvs, c == column, field /= index
                                  , cv' `notElem` bound_nested ]
                   = L pat_loc (AsPat noExtField (L (noAnnSrcSpan generatedSrcSpan) index)
                       (L pat_loc (addNestedRetainedProofs nested
                                     (addRetainedPatProof has_bound_nested rpm proof_cvs outer_binds inner))))
                   | RetainedConValue <- argument
                   = generated (L pat_loc (XPat (CoPat (mkWpCastN co) inner ty)))
                   | otherwise = pat
                 checked_pats' = zipWith4 wrap_column rt_plan_tys arg_cos arg_tys checked_pats
                 cast_rhs (L rhs_loc (GRHS x guards rhs))
                   = L rhs_loc (GRHS x guards (mkLHsWrapCo (mkSymCo result_co) rhs))
                 where_binds = grhssLocalBinds grhss
                 has_where = case unLoc where_binds of
                   EmptyLocalBinds{} -> False
                   _                 -> True
                 -- Bind fallback dictionary evidence in grhssLocalBinds before
                 -- where-bindings, guards, and RHSs so guards see both.
                 wrap_fallback (L rhs_loc (GRHS x guards rhs))
                   | fallback_binds, has_where
                   = L rhs_loc (GRHS x (L (l2l (getLoc where_binds)) (LetStmt noAnn where_binds) : guards)
                                       (mkLHsWrapCo (mkSymCo result_co) rhs))
                   | otherwise = cast_rhs (L rhs_loc (GRHS x guards rhs))
                 locals | fallback_binds = L (getLoc where_binds) (HsIPBinds noAnn (IPBinds fb_ev_binds []))
                        | otherwise      = where_binds
           ; pure (L checked_loc (checked
               { m_pats  = L pats_loc checked_pats'
               , m_ctxt  = m_ctxt source_match
               , m_grhss = grhss { grhssGRHSs      = fmap wrap_fallback (grhssGRHSs grhss)
                                 , grhssLocalBinds = locals } })) }

    unguarded :: LGRHS GhcRn (LHsExpr GhcRn) -> Bool
    unguarded (L _ (GRHS _ guards _)) = null guards

    check_columns _ _ [] [] = pure []
    check_columns cols column (RetainedConDict _ : args) pats = check_columns cols (column+1) args pats
    check_columns cols column (argument : args) (pat@(L pat_loc _) : pats)
      | RetainedConIndex shared <- argument
      = setSrcSpanA pat_loc $
        let as_aliases (L _ (ParPat _ p))          = as_aliases p
            as_aliases (L _ (BangPat _ p))         = as_aliases p
            as_aliases (L _ (SigPat _ p _))        = as_aliases p
            as_aliases (L _ (AsPat _ (L _ nm) p))  = nm : as_aliases p
            as_aliases _                           = []
            peel_leaf (L _ (ParPat _ p))           = peel_leaf p
            peel_leaf (L _ (BangPat _ p))          = peel_leaf p
            peel_leaf (L _ (SigPat _ p _))         = peel_leaf p
            peel_leaf (L _ (AsPat _ _ p))          = peel_leaf p
            peel_leaf (L _ inner_p)                = inner_p
            outer_as = [(column, nm, idName shared) | nm <- as_aliases pat, nm /= idName shared]
        in case peel_leaf pat of
             VarPat _ (L _ name) ->
               let pairs = outer_as ++ [(column, name, idName shared) | name /= idName shared]
               in (pairs ++) <$> check_columns cols (column+1) args pats
             XPat (HsPatExpanded (VarPat _ (L _ tv_nm)) (VarPat _ (L _ name)))
               | isTyVarName tv_nm -> do
                   let pairs = outer_as ++ [(column, nm, idName shared) | nm <- [name, tv_nm], nm /= idName shared]
                   (pairs ++) <$> check_columns cols (column+1) args pats
             WildPat{} -> (outer_as ++) <$> check_columns cols (column+1) args pats
             _ | column `elem` cols -> (outer_as ++) <$> check_columns cols (column+1) args pats
               | isNativeNewtypeId shared -> do
                   is_lazy_nt <- isUnbangedNewtypePat (varType shared) pat
                   if is_lazy_nt
                     then (outer_as ++) <$> check_columns cols (column+1) args pats
                     else failWithTc (TcRnRetainedQuantificationError RetainedVariablePattern)
               | otherwise -> failWithTc (TcRnRetainedQuantificationError RetainedVariablePattern)
      | otherwise = check_columns cols (column+1) args pats
    check_columns _ _ _ _ = argument_error

    -- Rewrite only the binder slot of each non-constructor retained variable
    -- column to the shared column Name; lexical aliasing in col_hook maps the
    -- original user Name across later patterns and right-hand sides.
    rewrite_retained_pats _ _ [] ps = ps
    rewrite_retained_pats cols column (RetainedConDict _ : args) ps =
      rewrite_retained_pats cols (column + 1) args ps
    rewrite_retained_pats cols column args (p : ps)
      | not (isVisArgLPat p) = p : rewrite_retained_pats cols column args ps
    rewrite_retained_pats cols column (argument : args) (p : ps)
      | RetainedConIndex shared <- argument
      , column `notElem` cols
      = rewrite_var_bndr (idName shared) p : rewrite_retained_pats cols (column + 1) args ps
      | otherwise = p : rewrite_retained_pats cols (column + 1) args ps
    rewrite_retained_pats _ _ _ [] = []

    rewrite_var_bndr sh (L l (ParPat x inner))   = L l (ParPat x (rewrite_var_bndr sh inner))
    rewrite_var_bndr sh (L l (BangPat x inner))  = L l (BangPat x (rewrite_var_bndr sh inner))
    rewrite_var_bndr sh (L l (SigPat x inner s)) = L l (SigPat x (rewrite_var_bndr sh inner) s)
    rewrite_var_bndr sh (L l (AsPat x v inner))  = L l (AsPat x v (rewrite_var_bndr sh inner))
    rewrite_var_bndr sh (L l (VarPat x (L nl _))) = L l (VarPat x (L nl sh))
    rewrite_var_bndr sh (L l (XPat (HsPatExpanded (VarPat x1 (L l1 _)) (VarPat x2 (L l2 _)))))
      = L l (XPat (HsPatExpanded (VarPat x1 (L l1 sh)) (VarPat x2 (L l2 sh))))
    rewrite_var_bndr sh p = bindRetainedWildcard sh p

-- | Give an explicit empty case its checked domain in a retained constructor branch.
-- See Note [Inlining temporary Given coercion bindings] in GHC.Tc.Solver.
tcEmptyRetainedScrutinee :: LHsExpr GhcTc -> Type -> TcM (LHsExpr GhcTc, Type)
tcEmptyRetainedScrutinee scrut ty = do
  givens <- getLexicalGivens
  let retained cv = isCoVar cv && case getEqPredTys_maybe (varType cv) of
        Just (Nominal, TermVarTy v, _) -> isRetainedConstructorProof v (mkCoVarCo cv)
        Just (Nominal, _, TermVarTy v) -> isRetainedConstructorProof v (mkSymCo (mkCoVarCo cv))
        _ -> False
  if not (any retained givens) || isEmptyTy ty then pure (scrut, ty) else do
    mb_refined <- tcNormaliseWithGivens PatCheckOrigin Nothing True
                    (filter (isCoverageEquality . varType) givens) ty
    case mb_refined of
      Just refined | isEmptyTy refined -> do
        co <- unifyType Nothing ty refined
        pure (mkLHsWrapCo co scrut, refined)
      _ -> pure (scrut, ty)

-- | Select the equality assumptions available to the coverage check.
isCoverageEquality :: Type -> Bool
isCoverageEquality ty = isEqClassPred ty || case getEqPredTys_maybe ty of
  Just (Nominal, _, _) -> True
  _ -> False

-- | Install the fields used in the proofs for the selected constructor columns,
-- stripping any user 'AsPat' on uninspected retained variable columns whose
-- alias name was redirected to the column's shared 'Id' by 'check_columns'.
-- See Note [Parameterized retained constructor patterns] in GHC.Tc.Gen.Pat.
retainedConPats :: (Id -> Maybe RetainedPatMatch) -> [(Int, RetainedPatMatch)] -> [LPat GhcRn] -> [LPat GhcRn]
retainedConPats nested columns = go 0
  where
    go _ [] = []
    go column (pat : pats)
      | not (isVisArgLPat pat) = pat : go column pats
      | otherwise = case lookup column columns of
          Just rpm -> bindRetainedPatFieldsNested nested rpm pat : go (column+1) pats
          Nothing -> strip_var_as pat : go (column+1) pats

    strip_var_as orig@(L loc p)
      | isRetainedVarPat orig = case p of
          ParPat x inner    -> L loc (ParPat x (strip_var_as inner))
          BangPat x inner   -> L loc (BangPat x (strip_var_as inner))
          SigPat x inner s  -> L loc (SigPat x (strip_var_as inner) s)
          AsPat _ (L l _) inner | not (isGeneratedSrcSpan (locA l)) -> strip_var_as inner
          _ -> orig
      | otherwise = orig

-- | Resolve the nested retained constructor patterns under the fields of a
-- resolved constructor pattern, in matching order.
-- See Note [Nested retained constructor patterns].
nestedRetainedCons :: RetainedPatMatch -> LPat GhcRn -> TcM [(Id, RetainedPatMatch)]
nestedRetainedCons (RetainedNewtypeBangMatch _ _) _ = pure []
nestedRetainedCons (RetainedConMatch nts _ fields) pat = do
  expanded <- expandRetainedPat pat
  case peelNewtypeLPat (length nts) expanded of
    Just inner
      | ConPat { pat_args = PrefixCon _ subs } <- unLoc (stripClausePatWrappers inner)
      , subs `equalLength` fields -> concat <$> zipWithM nested fields subs
    _ -> pure []
  where
    nested field sub
      | isRetainedVarPat sub = pure []
      | otherwise = setSrcSpanA (getLoc sub) $ do
          mb <- tcRetainedNestedPatScaled (Scaled (idMult field) (varType field)) sub
          case mb of
            Nothing
              | isNativeNewtypeId field -> do
                  is_lazy <- isUnbangedNestedNewtypePat (varType field) sub
                  if is_lazy
                    then pure []
                    else failWithTc (TcRnRetainedQuantificationError RetainedConstructorArguments)
              | otherwise ->
                  failWithTc (TcRnRetainedQuantificationError RetainedConstructorArguments)
            Just sub_rpm -> ((field, sub_rpm) :) <$> nestedRetainedCons sub_rpm sub

-- | Bind the proofs of nested retained constructor patterns on the
-- constructor patterns of their fields.
-- See Note [Nested retained constructor patterns].
addNestedRetainedProofs :: [(Id, (RetainedPatMatch, EvVar, TcEvBinds))] -> Pat GhcTc -> Pat GhcTc
addNestedRetainedProofs [] pat = pat
addNestedRetainedProofs nested pat = go pat
  where
    go (ParPat x (L l p))                = ParPat x (L l (go p))
    go (BangPat x (L l p))               = BangPat x (L l (go p))
    go (SigPat x (L l p) s)              = SigPat x (L l (go p)) s
    go (XPat (CoPat w p ty))             = XPat (CoPat w (go p) ty)
    go (XPat (ExpansionPat orig p))      = XPat (ExpansionPat orig (go p))
    go (AsPat x a@(L _ v) (L l p))
      | Just (rpm, cv, binds) <- lookup v nested
      = AsPat x a (L l (go (addRetainedPatProof False rpm [cv] binds p)))
      | otherwise = AsPat x a (L l (go p))
    go p@(ConPat { pat_args = PrefixCon x args })
      = p { pat_args = PrefixCon x (map (fmap go) args) }
    go p@(ConPat { pat_args = RecCon x rf@(HsRecFields { rec_flds = flds }) })
      = p { pat_args = RecCon x (rf { rec_flds = map (fmap (\f -> f { hfbRHS = fmap go (hfbRHS f) })) flds }) }
    go p = p

{- Note [Retained constructor matrices]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
'tcRetainedMatrixMatches' and 'checkRetainedRows' elaborate 1-to-N column
dependent constructor pattern matrices (GHC Proposal #281; Maranget, ML 2008;
Goguen, McBride & McKinna 2006; Cockx, Devriese & Piessens, ICFP 2014 / JFP
2016) through one unified pipeline:

1. Column Proofs and Left-to-Right Transport. Each matched index column @(c, i)@
   resolves its constructor @K@ and runtime field @Id@s via 'tcRetainedConScaled'
   and introduces a nominal proof @cv_c :: TermVarTy i ~# 'K fields@. Composing
   'tcRetainedCoercion' across @cvs@ in telescope order specializes later
   ordinary value argument types ('RetainedConValue') and the RHS result type
   while keeping later 'RetainedConIndex' binders at their incoming types (with
   non-reflexive domain conversions exposed as branch Givens for on-use casts).
2. Fallbacks, Later Columns, and Split Second Columns. A trailing variable or
   wildcard catch-all row has @cvs = []@ and checks at the unrefined telescope
   types outside any constructor proof. Single-column matches in a later
   position ('tcRetainedLaterMatches') keep preceding value patterns in place.
   When two retained columns have distinct simple constructors in column 0 and
   mix variable and constructor patterns in column 1 ('isSplitFinal'),
   'split_second_col' checks exhaustiveness of the specialized second domain
   and lowers column 1 into a branch-local @HsCase@.
3. Linear Value Columns. When a single-column constructor match is followed by
   linear (@%1@) value arguments across repeated equations for the same
   constructor, 'group_linear_rows' shares one outer constructor branch and
   dispatches the linear operands once into an inner @HsCase@ or @LamCases@
   wrapped in 'LazyPat' under @-XStrict@.
-}

{- Note [Nested retained constructor patterns]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A retained constructor pattern can have nested constructor patterns on its
retained fields:

  h :: foreach (n :: Nat) -> n :~: Succ Zero -> Int
  h (Succ Zero) Refl = 1

The matrix checker types such a row in place:

  * 'nestedRetainedCons' resolves each nested constructor pattern on a field
    f to its constructor K and fresh field Ids. The row gets the entry
    (f, K, fields) after the entry of the parent. The order is the matching
    order: a column, and then its nested patterns from left to right and
    depth first.
  * Each entry gets the proof TermVarTy f ~# 'K fields. Before transporting
    later argument types and the result type, 'compose_transport_steps'
    composes ordinary algebraic and newtype nested proofs within each column
    bottom-up into a single nominal coercion on the column root via
    'mkTyConAppCo' and 'liftPromotedNewtypeCo'. Transporting dependent
    term-variable kinds in one step avoids embedding intermediate field
    coercions inside 'CastTy's that would block subsequent field refinement.
    Non-composable children (under retained-field constructors or strict
    retained records) keep their original sequential transport order.
  * 'bindRetainedConFieldsNested' binds the field f to its nested pattern as
    f@(K ...). 'addNestedRetainedProofs' attaches the proof to that
    constructor pattern. The branch bindings go on the pattern of the last
    proof, because all proofs are in scope only there.

With one row and no synthesized alternatives, the checker keeps the nested
patterns in that row. The ordinary usage check verifies the later linear
operands. Several rows with later linear operands can also use nested retained
constructor patterns when every row matches plain algebraic constructors in
the leading column with no inner bangs: 'group_linear_rows' groups rows that
share the exact same nested constructor tree ('LinearPatTree') into one
branch that dispatches the linear operands once, and 'linearTreesDisjoint'
checks that distinct trees split on distinct constructors at the first field
where they differ so desugaring never creates a shared failure continuation
that captures a linear operand. Overlapping trees (such as a variable paired
with a constructor before any distinguishing constructor) remain rejected.

The pattern-match checker then sees the rows as the program writes them, and
decides their coverage. See Note [Refuting absurd foreach branches via GADT
indices]. A dependent case uses the same checker. An indexed GADT case and
the equations that 'desugarDepClauseTree' handles (multi-argument indexed GADT
matches, and matrices that mix variables and constructors in the first
column) still lower to case trees.
-}

{- Note [Shared proofs for nested retained constructor fields]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A retained matrix row can match a constructor that itself has a retained field,
and match that retained field with a nested constructor pattern:

  data Exists (p :: b -> Type) where
    MkExists :: foreach (y :: b) -> p y -> Exists p

  f :: foreach (e1 :: Exists p) (e2 :: Exists p) -> Factor p r e2 -> Res p e1 e2
  f (MkExists (MkPair x1 y1) w1) (MkExists (MkPair x2 y2) w2) (MkFactor rx) = MkRes

'checkRetainedRows' allocates one nominal proof @cv_field :: field ~# 'MkPair x1 y1@
for the nested constructor pattern and transports later column types with it.
When 'tcDataConPatWithIndex' then checks @MkExists@, 'tc_rep_con_field' checks
the nested pattern on the retained field @y@ and opens an implication for its
nominal proof before checking @w1@ and the column hook.

If 'tc_rep_con_field' allocated a second fresh proof @cv_dup@ on @MkPair@, then:
  1. Evidence solved inside @tc_rep_con_field@ could refer to @cv_dup@.
  2. 'addNestedRetainedProofs' would then overwrite @MkPair@'s 'cpt_dicts' and
     'cpt_binds' with @cv_field@ and the column hook's bindings, dropping
     @cv_dup@ from the desugared Core pattern and causing an out-of-scope
     coercion variable in Core Lint.

Instead, 'checkRetainedRows' passes the pre-allocated nested proofs in
'pe_retained_proofs' together with a 'TcRef' of proofs already bound:
  * 'tc_rep_con_field' looks up the field 'Name' in 'pe_retained_proofs'. When
    the pre-allocated proof has the same nominal equality type, it reuses that
    'EvVar', records it in the ref, and attaches it and its local bindings to
    the inner @ConPat@ as usual.
  * The column hook filters out proofs recorded in the ref so each nested proof
    is introduced once.
  * 'wrap_column' skips those proofs in 'addNestedRetainedProofs' so the inner
    @ConPat@ keeps its 'cpt_dicts' and 'cpt_binds'.
  * Because the column hook runs inside the inner implication, its solved
    bindings can mention both the outer column proof and the nested field proof.
    'addRetainedPatProof' therefore attaches the column hook's bindings to the
    outer constructor's 'cpt_ordered_binds' after all fields of that constructor,
    so 'matchOneConLike' emits them in an 'EqnScope' after all nested field
    patterns have bound their proofs.
-}

{- Note [Retained constructor matches]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Every branch checked by 'checkRetainedRows' preserves the outer 'MatchGroupTc'
argument and result types required by Core desugaring ('GHC.HsToCore.Match'):

1. Pattern Evidence Placement. Each matched index pattern is wrapped in
   @AsPat index (addRetainedPatProof rpm cv binds inner)@ so 'selectMatchVar' picks
   the shared runtime 'Id' across all equations and binds @cv@ inside the
   strict Core alternative ('ConPatTc.cpt_dicts'). Branch implication bindings
   ('withRetainedRowGivens', including transported dictionaries and domain
   equalities) attach to the last matched constructor in the row, where all
   column proofs are in scope.
2. Dictionary and Payload Wrappers. Dictionary parameters ('RetainedConDict')
   bind as bare 'VarPat's at their unrefined outer predicate types while the
   branch receives transported Given copies. Ordinary value payloads
   ('RetainedConValue') receive @CoPat (mkWpCastN co)@ (kept even when @co@ is
   reflexive so type synonyms do not drop retained binders during lambda type
   recovery), and the checked RHS is cast back by @mkSymCo result_co@.
3. Empty Domains. An empty 1-column match group (@\\case {}@) on an uninhabited
   retained domain wraps an explicit empty @HsCase@ inside a single variable
   clause ('empty_matches') so the outer lambda retains its shared index 'Id'
   and dictionary parameters.
-}


funBindPrecondition :: MatchGroup GhcRn (LHsExpr GhcRn) -> Bool
funBindPrecondition (MG { mg_alts = L _ alts })
  = not (null alts) && all is_fun_rhs alts
  where
    is_fun_rhs (L _ (Match { m_ctxt = FunRhs {} })) = True
    is_fun_rhs _                                    = False

tcLambdaMatches :: HsExpr GhcRn -> HsLamVariant
                -> MatchGroup GhcRn (LHsExpr GhcRn)
                -> [ExpPatType]  -- Already skolemised
                -> ExpSigmaType  -- NB can be a sigma-type
                -> TcM (HsWrapper, MatchGroup GhcTc (LHsExpr GhcTc))
tcLambdaMatches e lam_variant source_matches invis_pat_tys source_res_ty
  =  do { source_arity <- checkArgCounts source_matches
            -- Check argument counts since this is also used for \cases
        ; (visibility_wrap, matches, res_ty, arity)
            <- case source_res_ty of
                 Check ty
                   | (indices@(_:_), co) <- exposeInvisibleRetained ty -> do
                       alts' <- traverse (traverse (alignInvisibleRetainedPatterns False invis_pat_tys indices))
                                  (mg_alts source_matches)
                       pure ( mkWpCastR co
                            , source_matches { mg_alts = alts' }
                            , mkCheckExpType (coercionLKind co)
                            , source_arity + length indices )
                 _ -> pure (idHsWrapper, source_matches, source_res_ty, source_arity)
        ; let is_single_uncurried
                | LamSingle <- lam_variant
                , [L _ Match { m_grhss = GRHSs { grhssGRHSs = L _ (GRHS _ [] _) :| [] } }]
                    <- unLoc (mg_alts matches)
                = True
                | otherwise = False
              check_body
                | is_single_uncurried
                , [L _ Match { m_pats = L _ pats }] <- unLoc (mg_alts matches)
                = tcScopedRuntimeBody (collectPatsBinders CollNoDictBinders pats)
                | otherwise = tcBody

        ; (wrapper, r)
            <- case res_ty of
                 Check ty | hasRetainedFunTy ty
                   -> tcRetainedMatches herald GenSigCtxt ctxt arity invis_pat_tys ty matches
                 _ -> matchExpectedFunTys herald GenSigCtxt arity res_ty $ \ pat_tys rhs_ty ->
                        if is_single_uncurried
                        then tcExprMatchesWithWhereFromWith check_body id ctxt (invis_pat_tys ++ pat_tys) rhs_ty matches
                        else tcFunMatchesWithImplicitPackages ctxt (invis_pat_tys ++ pat_tys) rhs_ty matches

        ; return (visibility_wrap <.> wrapper, r) }
  where
    ctxt   = LamAlt lam_variant
    herald = ExpectedFunTyLam lam_variant e
             -- See Note [Herald for matchExpectedFunTys] in GHC.Tc.Utils.Unify

-- | Infer a result within the value scopes that may occur in its type.
-- See Note [Closing an inferred runtime index scope].
tcScopedRuntimeBody :: [Name] -> LHsExpr GhcRn -> ExpRhoType -> TcM (LHsExpr GhcTc)
tcScopedRuntimeBody bound body@(L loc expr) expected
  | not (null bound)
  , Infer ir <- expected
  = do { local <- newInferExpType (ir_inst ir)
       ; checked <- tcBody body local
       ; actual <- readExpType local
       ; Reduction co reduced <- setSrcSpanA loc $
           tcCloseRuntimeScope bound (exprCtOrigin expr) actual
       ; L loc <$> tcWrapResultMono expr (mkHsWrapCo co (unLoc checked)) reduced expected }
  | otherwise = tcBody body expected

-- | Close the result with nominal family evidence before leaving a runtime scope.
tcCloseRuntimeScope :: [Name] -> CtOrigin -> Type -> TcM Reduction
tcCloseRuntimeScope [] _ ty = return (Reduction (mkNomReflCo ty) ty)
tcCloseRuntimeScope bound origin ty
  = do { actual <- liftZonkM (zonkTcType ty)
       ; if anyFreeVarsOfType mentions_local actual
         then do { loc <- getCtLocM origin (Just TypeLevel)
                 ; reduction@(Reduction _ reduced) <- tcRewriteFamilyAxioms loc actual
                 ; case find mentions_local (tyCoVarsOfTypeList reduced) of
                     Just index -> failWithTc $ TcRnRetainedQuantificationError (RetainedIndexOutOfScope index)
                     Nothing -> return reduction }
         else return (Reduction (mkNomReflCo actual) actual) }
  where
    mentions_local var = isId var && not (isCoVar var) && getName var `elem` bound

{- Note [Closing an inferred runtime index scope]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
An inferred result can contain a local runtime variable even when callers
only need the length of a list containing that variable. Reduce the result
with the checked family axioms while the local variable is still in scope.
Insert the nominal result cast inside the scope. For example, a result
Vec Int (sourceLength '[element]) can leave a let scope as Vec Int (S Z).
A result that still refers to element cannot leave.

Use an inner inference result so the outer hole sees only the closed type.
The conversion does not equate distinct field values or look at a binding's
RHS. A checked outer type already sends its evidence to the scoped body.
Keep the usual checking rule in that case.
-}

{-
@tcCaseMatches@ doesn't do the argument-count check because the
parser guarantees that each equation has exactly one argument.
-}

tcCaseMatches :: (AnnoBody body, Outputable (body GhcTc))
              => HsMatchContextRn
              -> TcMatchAltChecker body    -- ^ Typecheck the alternative RHSS
              -> Scaled TcSigmaTypeFRR     -- ^ Type of scrutinee
              -> MatchGroup GhcRn (LocatedA (body GhcRn)) -- ^ The case alternatives
              -> ExpRhoType                               -- ^ Type of the whole case expression
              -> TcM (MatchGroup GhcTc (LocatedA (body GhcTc)))
                -- Translated alternatives
                -- wrapper goes from MatchGroup's ty to expected ty

tcCaseMatches ctxt tc_body (Scaled scrut_mult scrut_ty) matches res_ty
  = tcMatches ctxt tc_body [ExpFunPatTy ProgrammaticMode (Scaled scrut_mult (mkCheckExpType scrut_ty))] res_ty matches

-- | Check case alternatives on expressions, exposing eligible unguarded @where@ bindings.
tcExprCaseMatches :: HsMatchContextRn
                  -> TcMatchAltChecker HsExpr
                  -> Scaled TcSigmaTypeFRR
                  -> MatchGroup GhcRn (LHsExpr GhcRn)
                  -> ExpRhoType
                  -> TcM (MatchGroup GhcTc (LHsExpr GhcTc))
tcExprCaseMatches ctxt tc_body (Scaled scrut_mult scrut_ty) matches res_ty = do
  logical <- xoptM LangExt.LogicalTypes
  if logical
    then do
      prepared <- prepareUnguardedWhereMatches res_ty matches
      let originals = map unLoc (unLoc (mg_alts matches))
          row_pats = map (unLoc . m_pats . unLoc) (unLoc (mg_alts prepared))
      tcMatchesFromWithRowEnv (\pats _ -> withEvaluatedConstructorAlias ctxt pats) (const id)
        row_pats (const originals) ctxt tc_body [pat_ty] res_ty prepared
    else tcExprMatchesWithWhereFromWith tc_body id ctxt [pat_ty] res_ty matches
  where
    pat_ty = ExpFunPatTy ProgrammaticMode (Scaled scrut_mult (mkCheckExpType scrut_ty))

-- | Test whether an indexed @case@ on @index@ has a result type, captured
-- local variable, in-scope native Given, or dependent callee application
-- that mentions @index@.
caseDependsOnIndex :: Id -> ExpRhoType -> MatchGroup GhcRn (LHsExpr GhcRn) -> TcM Bool
caseDependsOnIndex index expected matches = case expected of
  Check result
    | anyFreeVarsOfType (== index) result -> pure True
    | otherwise -> do
        views <- tcl_source_let_views . tcl_lcl_ctxt <$> getLclEnv
        if index `elemVarEnv` views
          then pure True
          else do
            givens <- getNativeGivens
            if any (anyFreeVarsOfType (== index) . varType) givens
              then pure True
              else do
                let nms     = retainedCaseNames matches
                    nm_list = nameSetElemsStable nms
                dep_local <- anyM local_depends nm_list
                if dep_local
                  then pure True
                  else if idName index `elemNameSet` nms
                    then if isManyTy (idMult index)
                            && hasVarTypeAnnotation (idName index)
                                 (map (m_grhss . unLoc) (unLoc (mg_alts matches)))
                           then pure True
                           else anyM dep_fun_name nm_list
                    else pure False
  Infer _ -> pure False
  where
    local_depends nm = do
      thing <- tcLookupLcl_maybe nm
      pure $ case thing of
        Just (ATcId { tct_id = v })
          | v /= index, isLocalId v, not (isCoVar v)
          -> anyFreeVarsOfType (== index) (varType v)
        _ -> False

    dep_fun_name nm
      | not (isVarName nm) = pure False
      | otherwise = do
          mb_lcl <- tcLookupLcl_maybe nm
          case mb_lcl of
            Just (ATcId { tct_id = v }) -> pure (hasNativeDepFunType (varType v))
            Just _                      -> pure False
            Nothing
              | isExternalName nm -> do
                  mb_id <- tcLookupIdMaybe nm
                  pure (maybe False (hasNativeDepFunType . varType) mb_id)
              | otherwise -> pure False

-- | Scope the nominal constructor proof of an indexed @case@ branch over its
-- RHSs and transport any captured unrestricted locals whose types mention the
-- scrutinee (reducing type families such as @G x -> G 'DFT -> Int@).
withIndexedCaseProof
  :: Id -> EvVar -> GRHSs GhcRn (LHsExpr GhcRn)
  -> TcM (GRHSs GhcTc (LHsExpr GhcTc))
  -> TcM (GRHSs GhcTc (LHsExpr GhcTc))
withIndexedCaseProof scrutinee proof raw_grhss check_action = do
  let nms = nameSetElemsStable (retainedCaseNames raw_grhss)
  resolved <- fmap catMaybes $ forM nms $ \nm -> do
    thing <- tcLookupLcl_maybe nm
    pure $ case thing of
      Just (ATcId { tct_id = v })
        | v /= scrutinee, isLocalId v, not (isCoVar v)
        , isManyTy (idMult v)
        , anyFreeVarsOfType (== scrutinee) (varType v)
        -> Just (nm, v)
      _ -> Nothing
  let unique_vars = nub (map snd resolved)
  ct_loc <- getCtLocM PatCheckOrigin Nothing
  let reduce_fams co
        | isReflCo co = pure co
        | let cur = pSnd (coercionKind co)
        , not (isFamFreeTy cur)
        = do { Reduction fam_co _ <- runTcSEqualities (rewriteFamilyAxioms ct_loc cur)
             ; pure (mkTransCo co fam_co) }
        | otherwise = pure co
  caps <- forM unique_vars $ \v -> do
    co0 <- tcRetainedIndexCoercion (TermVarTy scrutinee) (mkCoVarCo proof) (varType v)
    co  <- reduce_fams co0
    v'  <- newSysLocalId (occNameFS (getOccName v)) (idMult v) (pSnd (coercionKind co))
    pure (v, v', co)
  let cap_lookup = [(v, v') | (v, v', _) <- caps]
      cap_env = [ (nm, v') | (nm, v) <- resolved, Just v' <- [lookup v cap_lookup] ]
                ++ [ (idName v, v') | (v, v', _) <- caps ]
  mapM_ (\(v, _, _) -> tcEmitBindingUsage (scaleUE ManyTy (singleUsageUE v))) caps
  -- Evidence bindings for @proof@ are scoped over the whole branch (including
  -- @where@ bindings, guards, and RHSs) by @ConPat@'s @cpt_ordered_binds@ in
  -- GHC.Tc.Gen.Pat. Bind coerced captured locals in scope for all of them too.
  GRHSs ext rhs_list local_binds <-
    (if null cap_env then id else tcExtendIdEnv2 cap_env) check_action
  let val_binds =
        [ noLocA (VarBind { var_ext = noExtField
                          , var_id  = v'
                          , var_rhs = mkLHsWrapCo co (nlHsVar v) })
        | (v, v', co) <- caps ]
  if null val_binds
    then pure (GRHSs ext rhs_list local_binds)
    else do
      let val_local_binds = noLocA (HsValBinds noAnn (XValBindsLR (HsVBG [(NonRecursive, val_binds)] [])))
      case unLoc local_binds of
        EmptyLocalBinds{} ->
          pure (GRHSs ext rhs_list val_local_binds)
        HsValBinds x (XValBindsLR (HsVBG grps sigs)) ->
          pure (GRHSs ext rhs_list (noLocA (HsValBinds x (XValBindsLR (HsVBG ((NonRecursive, val_binds) : grps) sigs)))))
        HsIPBinds x (IPBinds ip_ev ip_binds) ->
          let wrap_ip (L iloc (IPBind ip_id ip_orig e)) =
                L iloc (IPBind ip_id ip_orig (noLocA (HsLet noExtField val_local_binds e)))
              local_binds' = noLocA (HsIPBinds x (IPBinds ip_ev (map wrap_ip ip_binds)))
              let_stmt = noLocA (LetStmt noAnn val_local_binds)
              wrap_g (L gloc (GRHS gx gs rhs)) = L gloc (GRHS gx (let_stmt : gs) rhs)
          in pure (GRHSs ext (fmap wrap_g rhs_list) local_binds')
        _ ->
          let let_stmt = noLocA (LetStmt noAnn val_local_binds)
              wrap_g (L gloc (GRHS gx gs rhs)) = L gloc (GRHS gx (let_stmt : gs) rhs)
          in pure (GRHSs ext (fmap wrap_g rhs_list) local_binds)

-- | Check a dependent case on a named opaque GADT or data-family scrutinee.
tcIndexedCaseMatches :: Id -> HsMatchContextRn -> Scaled TcSigmaTypeFRR
                     -> MatchGroup GhcRn (LHsExpr GhcRn) -> ExpRhoType
                     -> TcM (MatchGroup GhcTc (LHsExpr GhcTc))
tcIndexedCaseMatches index ctxt (Scaled mult ty) matches@(MG { mg_alts = L loc alts }) res_ty = do
  mb_nested <- desugarDepCaseAlts index alts
  case mb_nested of
    Just (plug_alts, Just (fb_rhs, uses)) | uses >= 2 -> do
      r_ty <- expTypeToType res_ty
      let dep_vars = [(True, index) | anyFreeVarsOfType (== index) r_ty]
      (join_binds, join_call) <- mkDepJoinBinds dep_vars [] r_ty fb_rhs
      (binds_tc, inner_mg) <- tcLocalBinds join_binds $ do
        alts' <- plug_alts join_call
        tcIndexedCaseMatches index ctxt (Scaled mult ty)
          (matches { mg_alts = L loc alts' }) (mkCheckExpType r_ty)
      -- The actual discriminator carries the coverage origin. Keep its
      -- source function context after introducing the fallback binding.
      let inner_ctxt
            | Generated DepClauseCoverage{} SkipPmc <- fst (mg_ext matches) = ctxt
            | otherwise = CaseAlt
          body    = noLocA (HsLet noExtField (noLocA binds_tc)
                             (noLocA (HsCase inner_ctxt (nlHsVar index) inner_mg)))
          outer_m = L loc (Match noExtField ctxt (noLocA [noLocA (WildPat ty)])
                             (unguardedGRHSs (locA loc) body noAnn))
      pure (MG { mg_alts = L loc [outer_m]
               , mg_ext  = MatchGroupTc [Scaled mult ty] r_ty (Generated OtherExpansion SkipPmc) })
    Just (plug_alts, mb_fb) -> do
      let fb_leaf = maybe (panic "desugarDepCaseAlts: unused fallback") fst mb_fb
      alts' <- plug_alts fb_leaf
      tcIndexedCaseMatches index ctxt (Scaled mult ty)
        (matches { mg_alts = L loc alts' }) res_ty
    Nothing -> do
      prepared <- prepareUnguardedWhereMatches res_ty matches
      tcMatchesFromWithIndex (Just (index, mkLHsWrapCo . mkSymCo, withIndexedCaseProof index))
        (const (map unLoc alts)) ctxt tcBody
        [ExpFunPatTy ProgrammaticMode (Scaled mult (mkCheckExpType ty))] res_ty prepared

{- Note [Dependent clause-tree compilation with join points]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Nested constructor patterns in indexed GADT @case@ expressions, multi-argument
indexed GADT clauses, and @foreach@ matrices that mix variables and
constructors in the first column lower to flat constructor case trees via
left-to-right column specialization (Maranget, ML 2008, "Compiling Pattern
Matching to Good Decision Trees"; Goguen, McBride & McKinna 2006). See
Note [Nested retained constructor patterns] for the other nested patterns.

To prevent exponential duplication or SYB AST cloning of catch-all fallback
right-hand sides, 'compileDepClauseCols' returns a leaf continuation
@(DepClauseBuilder, Int)@ counting exact fallback leaf uses:
- 0 uses (exhaustive constructor branches): the fallback is dropped.
- 1 use: the fallback RHS is plugged directly into the single leaf.
- 2+ uses: 'mkDepJoinBinds' binds the fallback RHS once in a local @let@ with
  an explicit 'IdSig' join signature and invokes that join binding at each leaf.

The variable-column shortcut replaces a pattern with its aliases. Keep a
bang in the last column of a single row in the ordinary case below. That
case preserves the force when matching reaches the selected row. A generated
case on a bang variable or wildcard adds no constructor equality. Keep the
original index in scope and check the case without motive refinement.

In an earlier variable column, split before the first row with a bang.
Check the rows before it first, then force the argument on fallthrough.
See Note [Grouping equations] in "GHC.HsToCore.Match". Use the same fallback
sharing as for constructor cases. A shared catch-all row can also force its
arguments. Put these forces inside its continuation, in source argument order.

If the earlier rows already force every discriminator and the whole matrix
covers every constructor on those paths, keep one constructor match. The
first earlier row forces the outer tag. At each unary constructor, an earlier
row for that constructor forces its enum field. All other patterns are plain
variables or wildcards. When the prefix fails, these tests have already run.
Force the argument in every suffix RHS, even when the row that wrote the
bang has a different constructor. There is no uncovered path on which
the force could be skipped.

Share a fallback that uses a linear variable by passing that variable as a
linear parameter. A local function that captures the variable would have
multiplicity Many because some paths return without calling that function.
Pass linear source arguments whose columns contain only variables and
wildcards. The clause tree has not consumed those arguments at the call.
Include later parameters whose types depend on a parameter of the fallback.

These generated force cases preserve the original argument and its index
by using a wildcard. This is safe for source arguments known to have
multiplicity Many. A linear argument needs a new binding for subsequent
uses. Reject a bang on a linear retained argument when the shortcut would
discard it. Field columns inherit unrestricted matching from known
unrestricted scrutinees. Restrict this to lifted fields of constructors
without a retained telescope. A newtype constructor match casts the
scrutinee and matches its field. Preserve an explicit bang on that field.
When grouping an outer bang on a lifted newtype constructor, move the bang
to the field as in Note [Bang patterns and newtypes] in GHC.HsToCore.Match.
Keep a complete enum match together when every earlier row already forces
its only discriminator. See Note [Forcing a linear runtime index] in
GHC.HsToCore.Utils.
-}

-- | Test whether a pattern is a nested constructor pattern whose subpatterns
-- are exclusively constructor, variable, or wildcard patterns.
isNestedRetainedConPat :: LPat GhcRn -> Bool
isNestedRetainedConPat pat0
  | ConPat { pat_args = PrefixCon _ subpats } <- unLoc (stripClausePatWrappers (retainedConPat pat0))
  = any (not . isRetainedVarPat) subpats && all isValidDepSubPat subpats
  | otherwise = False

isValidDepSubPat :: LPat GhcRn -> Bool
isValidDepSubPat p
  | isRetainedVarPat p = True
  | ConPat { pat_args = PrefixCon _ subs } <- unLoc (stripClausePatWrappers (retainedConPat p))
  = all isValidDepSubPat subs
  | otherwise = False

stripParPat :: LPat GhcRn -> LPat GhcRn
stripParPat (L _ (ParPat _ p)) = stripParPat p
stripParPat p                  = p

stripClausePatWrappers :: LPat GhcRn -> LPat GhcRn
stripClausePatWrappers (L _ (ParPat _ p))   = stripClausePatWrappers p
stripClausePatWrappers (L _ (BangPat _ p))  = stripClausePatWrappers p
stripClausePatWrappers (L _ (AsPat _ _ p))  = stripClausePatWrappers p
stripClausePatWrappers (L _ (SigPat _ p _)) = stripClausePatWrappers p
stripClausePatWrappers p                    = p

-- | Check for an explicit bang through the wrappers of a clause pattern.
hasClausePatBang :: LPat GhcRn -> Bool
hasClausePatBang (L _ BangPat{}) = True
hasClausePatBang (L _ (ParPat _ p)) = hasClausePatBang p
hasClausePatBang (L _ (AsPat _ _ p)) = hasClausePatBang p
hasClausePatBang (L _ (SigPat _ p _)) = hasClausePatBang p
hasClausePatBang (L _ (XPat (HsPatExpanded _ p))) = hasClausePatBang (noLocA p)
hasClausePatBang _ = False

collectPatAsNames :: LPat GhcRn -> [Name]
collectPatAsNames (L _ (ParPat _ p))          = collectPatAsNames p
collectPatAsNames (L _ (BangPat _ p))         = collectPatAsNames p
collectPatAsNames (L _ (SigPat _ p _))        = collectPatAsNames p
collectPatAsNames (L _ (AsPat _ (L _ nm) p))  = nm : collectPatAsNames p
collectPatAsNames _                           = []

isRetainedConPat :: LPat GhcRn -> Bool
isRetainedConPat p | ConPat{} <- unLoc (stripClausePatWrappers (retainedConPat p)) = True
isRetainedConPat _ = False

groupByDataCon :: [(DataCon, a)] -> [(DataCon, NonEmpty a)]
groupByDataCon [] = []
groupByDataCon ((dc, r) : rest) =
  let (same, others) = partition ((== dc) . fst) rest
  in (dc, r :| map snd same) : groupByDataCon others

parseDepClauseRow :: Int -> LMatch GhcRn (LHsExpr GhcRn) -> Maybe (SrcSpanAnnA, [LPat GhcRn], [LPat GhcRn], LHsExpr GhcRn)
parseDepClauseRow arity (L mloc Match { m_pats = L _ raw_pats
                                      , m_grhss = GRHSs { grhssGRHSs = L _ (GRHS _ [] rhs) :| []
                                                        , grhssLocalBinds = wbinds } })
  | let (invis_pats, vis_pats) = span (not . isVisArgLPat) raw_pats
  , all isVisArgLPat vis_pats
  , vis_pats `lengthIs` arity
  = let full_rhs = case unLoc wbinds of
          EmptyLocalBinds{} -> rhs
          _ -> L (getLoc rhs) (HsLet noExtField wbinds rhs)
    in Just (mloc, invis_pats, vis_pats, full_rhs)
parseDepClauseRow _ _ = Nothing

-- | Bind a multi-use fallback RHS once in a local join @let@ using 'IdSig'.
-- See Note [Dependent clause-tree compilation with join points].
mkDepJoinBinds
  :: [(Bool, Id)] -> [PredType] -> Type -> LHsExpr GhcRn
  -> TcM (HsLocalBinds GhcRn, LHsExpr GhcRn)
mkDepJoinBinds dep_vars raw_preds res_ty fb_rhs = do
  let preds    = [ case getEqPredTys_maybe p of
                     Just (Nominal, l, r) -> mkTyConApp eqTyCon [typeKind l, l, r]
                     _ -> p
                 | p <- raw_preds ]
      in_scope = mkInScopeSetList (tyCoVarsOfTypesList (res_ty : preds ++ map (varType . snd) dep_vars))
      clone_one sub (is_dep, v) = do
        nm <- newSysName (nameOccName (idName v))
        let fv = mkLocalId nm (idMult v) (Subst.substTy sub (varType v))
        pure (extendIdSubstWithClone sub v fv, (is_dep, fv))
  (final_sub, fresh_deps) <- mapAccumLM clone_one (Subst.mkEmptySubst in_scope) dep_vars
  join_nm <- newSysName (mkVarOcc "dep_join")
  let gen     = Subst.substTy final_sub
      preds'  = map gen preds
      res_ty' = gen res_ty
      mk_arr (True, fv)  acc = mkDepFunTyWithVis DepFunVisible fv acc
      mk_arr (False, fv) acc = mkVisFunTyManyU (varType fv) acc
      fb_rhs' = renameRetainedMatch [(idName o, idName f) | ((_, o), (_, f)) <- zip dep_vars fresh_deps] fb_rhs
      (join_sig, pats, rhs_body) = case fresh_deps of
        [] -> (tcMkPhiTy preds' (mkVisFunTyManyU unitTy res_ty'), [nlWildPatName], fb_rhs')
        d1 : ds
          | null preds' || null ds ->
              (foldr mk_arr (tcMkPhiTy preds' res_ty') fresh_deps, map (nlVarPat . idName . snd) fresh_deps, fb_rhs')
          | otherwise ->
              let inner_m = mkSimpleMatch (LamAlt LamSingle) (noLocA (map (nlVarPat . idName . snd) ds)) fb_rhs'
                  lam = wrapGenSpan (HsLam noAnn LamSingle (MG (Generated OtherExpansion SkipPmc, noAnn) (noLocA [inner_m])))
              in (mk_arr d1 (tcMkPhiTy preds' (foldr mk_arr res_ty' ds)), [nlVarPat (idName (snd d1))], lam)
      join_id = mkLocalId join_nm ManyTy join_sig
      bind    = genSimpleFunBind join_nm pats rhs_body
      binds   = HsValBinds noAnn (XValBindsLR (HsVBG [(NonRecursive, [bind])] [wrapGenSpan (XSig (IdSig join_id))]))
      args    = if null dep_vars then [genLHsVar (dataConName unitDataCon)] else [genLHsVar (idName v) | (_, v) <- dep_vars]
  pure (binds, wrapGenSpan (genHsApps join_nm args))

-- | Force a source argument at an already selected clause-tree entry.
forceDepClauseArg :: MatchGroupAnn -> Name -> LHsExpr GhcRn -> LHsExpr GhcRn
forceDepClauseArg ann nm body =
  noLocA (HsCase CaseAlt (nlHsVar nm)
    (MG (Generated DepClauseForce SkipPmc, ann)
        (noLocA [mkSimpleMatch CaseAlt (noLocA [noLocA (BangPat noExtField nlWildPatName)]) body])))

-- | Keep the constructor match intact when earlier rows already force its
-- discriminators. See Note [Dependent clause-tree compilation with join points].
-- Return the omitted outer constructors when the other checks pass.
deferClauseBang
  :: MatchGroupAnn -> [(Bool, Bool, Id)] -> [[LPat GhcRn]]
  -> [([LPat GhcRn], LHsExpr GhcRn)]
  -> TcM (Maybe (Either [DataCon] [([LPat GhcRn], LHsExpr GhcRn)]))
deferClauseBang ann args columns rows = runMaybeT $ do
  guard (args `equalLength` columns)
  let indexed_cols = zip3 [0..] args columns
  [(bang_col, (_, False, flag), bang_pats)] <-
    pure [column | column@(_, _, pats) <- indexed_cols, any hasClausePatBang pats]
  [(con_col, (True, True, index), con_pats)] <-
    pure [column | column@(_, _, pats) <- indexed_cols, any (not . isRetainedVarPat) pats]
  guard (con_col > bang_col && isManyTy (idMult flag))
  guard (all (isPlainClauseVariable . strip_bang) bang_pats)
  guard (all (\(col, _, pats) -> col == bang_col || col == con_col || all isPlainClauseVariable pats) indexed_cols)
  let prefix_len = length (takeWhile (not . hasClausePatBang) bang_pats)
  guard (prefix_len > 0)
  Just (tc, ty_args) <- pure (splitTyConApp_maybe (coreFullView (idType index)))
  guard (isAlgTyCon tc && not (isNewTyCon tc) && not (isAbstractTyCon tc)
         && ty_args `lengthIs` tyConArity tc)
  pat_cons <- traverse constructor_row con_pats
  let reachable_cons = filter (not . dataConCannotMatch ty_args) (runtimeTyConDataCons tc)
      by_con = groupByDataCon
        [(con, (in_prefix, field)) | (in_prefix, (con, field)) <- zip (replicate prefix_len True ++ repeat False) pat_cons]
  guard (any (isJust . snd) pat_cons)
  guard (all ((== tc) . dataConTyCon . fst) by_con
         && all (covers_fields . snd) by_con)
  let present = map fst by_con
      missing = filter (`notElem` present) reachable_cons
      (prefix, suffix) = splitAt prefix_len rows
      force_row (pats, rhs) =
        let (before, at_and_after) = splitAt bang_col pats
            pats' = before ++ case at_and_after of
              p : ps -> strip_bang p : ps
              []     -> []
        in (pats', forceDepClauseArg ann (idName flag) rhs)
  pure $ if null missing then Right (prefix ++ map force_row suffix) else Left missing
  where
    strip_bang pat
      | L _ (BangPat _ inner) <- stripParPat pat = inner
      | otherwise = pat

    constructor_row pat = do
      (con, fields) <- clauseConstructorPat pat
      field <- case fields of
        [] -> pure Nothing
        [p] -> do
          (field_con, []) <- clauseConstructorPat p
          guard (isEnumerationTyCon (dataConTyCon field_con))
          pure (Just field_con)
        _ -> mzero
      pure (con, field)

    covers_fields rows = case NE.head rows of
      (_, Nothing) -> all (isNothing . snd) rows
      (_, Just _) ->
        any fst rows && all (isJust . snd) rows && completeClauseEnum (mapMaybe snd (NE.toList rows))

-- | Whether a clause pattern is a plain variable or a wildcard.
isPlainClauseVariable :: LPat GhcRn -> Bool
isPlainClauseVariable pat = case unLoc (stripParPat pat) of
  VarPat{}  -> True
  WildPat{} -> True
  _         -> False

-- | A resolved positional data constructor and its source fields.
clauseConstructorPat :: LPat GhcRn -> MaybeT TcM (DataCon, [LPat GhcRn])
clauseConstructorPat pat = do
  ConPat { pat_con = name, pat_args = PrefixCon _ fields } <- pure (unLoc (stripParPat pat))
  RealDataCon con <- liftMaybeT (tcLookupConLike (unLoc name))
  guard (fields `lengthIs` dataConSourceArity con)
  pure (con, fields)

-- | Whether the constructor patterns cover a single enumeration.
completeClauseEnum :: [DataCon] -> Bool
completeClauseEnum [] = False
completeClauseEnum cons@(first : _) =
  isEnumerationTyCon tc && all ((== tc) . dataConTyCon) cons
    && all (`elem` cons) (runtimeTyConDataCons tc)
  where
    tc = dataConTyCon first

{- Note [Keep mixed payload patterns together]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Specializing a wildcard into data constructors forces its column. Treating
a newtype pattern as a constructor test can also remove an earlier bang on
the same field: the newtype match itself is a cast.

If every row in an outer constructor branch matches the same ordinary
data constructor in its only field, match that field in one case. There
are no later tests or fallback to move. The usual match compiler keeps the
written row order, including wildcards and bangs. With Strict enabled,
keep the usual treatment of implicit bangs on later arguments.
The surrounding indexed match still checks the outer constructor and
provides its refinements.
-}

-- | Keep the ordered rows of an unrestricted terminal payload match.
keepDepClausePayload
  :: MatchGroupAnn -> Bool -> DataCon
  -> NonEmpty ([LPat GhcRn], LHsExpr GhcRn)
  -> MaybeT TcM (Name, LHsExpr GhcRn)
keepDepClausePayload ann unrestricted outer rows = do
  guard (unrestricted && null (dataConRepArgBinders outer)
         && not (isNewTyCon (dataConTyCon outer)))
  [field] <- pure (dataConOrigArgTys outer)
  guard (isLiftedTypeKind (typeKind (scaledThing field)))
  pats_and_rhss <- traverse single_field rows
  (payload, first_fields) :| rest <- traverse (clauseConstructorPat . fst) pats_and_rhss
  guard (isVanillaDataCon payload && null (dataConRepArgBinders payload)
         && not (isNewTyCon (dataConTyCon payload))
         && all ((== payload) . fst) rest
         && any mixed (transpose (first_fields : map snd rest)))
  mapM_ (mapM_ ordinary_field) (first_fields : map snd rest)
  name <- liftMaybeT (newSysName (mkVarOcc "dep_payload"))
  let alts = [L (getLoc pat) (unLoc (mkSimpleMatch CaseAlt (noLocA [pat]) rhs))
             | (pat, rhs) <- toList pats_and_rhss]
      group = MG (Generated OtherExpansion DoPmc, ann) (noLocA alts)
  pure (name, noLocA (HsCase CaseAlt (nlHsVar name) group))
  where
    single_field ([pat], rhs) = pure (pat, rhs)
    single_field _ = mzero

    -- Keep pattern synonyms and retained constructor fields on their original path.
    ordinary_field pat
      | isRetainedVarPat pat = pure ()
      | otherwise = do
          (con, fields) <- clauseConstructorPat (stripClausePatWrappers (retainedConPat pat))
          guard (null (dataConRepArgBinders con))
          mapM_ ordinary_field fields

    mixed pats = any isRetainedVarPat pats && any isRetainedConPat pats

-- | Lifted fields available for unrestricted matching.
clauseForceableFields :: Bool -> DataCon -> [(Name, Bool)] -> [Name]
clauseForceableFields unrestricted con fields
  | unrestricted, null (dataConRepArgBinders con)
  = [name | ((name, _), field) <- zip fields (dataConOrigArgTys con)
          , isLiftedTypeKind (typeKind (scaledThing field))]
  | otherwise = []

{- Note [Strict and nested newtype patterns]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Strict adds a bang to an outer source pattern. It does not add a bang
inside a constructor pattern. Clause lowering can extract a field and make
its nested pattern the outer pattern of a separate case. For a lifted
unrestricted newtype field, the generated case would then force a value
that the source pattern can match by a cast alone.

Mark these cases with DepClauseNewtype. Keep the written patterns, including
any explicit bangs. Do not mark the source argument match or change how
Strict applies to matches in the right-hand side. Desugaring and the
pattern-match checker both use the origin to skip the implicit bang.
-}

-- | Build a clause tree with the supplied fallback expression.
type DepClauseBuilder = LHsExpr GhcRn -> TcM (LHsExpr GhcRn)

-- | Compile a multi-column pattern matrix into nested @case@ expressions
-- without cloning fallback ASTs.
-- See Note [Dependent clause-tree compilation with join points].
compileDepClauseCols
  :: MatchGroupAnn
  -> GenReason -- ^ Diagnostic origin of generated constructor cases
  -> Maybe (LHsExpr GhcRn -> DepClauseBuilder -> TcM (LHsExpr GhcRn))
  -> NameSet  -- ^ Source arguments known to be unrestricted
  -> NameSet  -- ^ Source arguments known to be linear retained indices
  -> NameSet  -- ^ Original argument names, before field extraction
  -> [(Name, Bool)]
  -> [(([LPat GhcRn], LHsExpr GhcRn), Bool)]
  -> Bool
  -> MaybeT TcM (DepClauseBuilder, Int)
compileDepClauseCols _ _ _ _ _ _ [] (((_, rhs), _) : _) _ = pure (const (pure rhs), 0)
compileDepClauseCols _ _ _ _ _ _ [] [] _ = mzero
compileDepClauseCols mg_ann clause_origin mk_join forceable_args linear_args source_args ((v, can_alias) : vs) cur_rows has_outer_fb
  | not (null vs) || case cur_rows of
      [((p : _, _), _)] -> not (hasClausePatBang p)
      _                 -> False
  , all (isRetainedVarPat . head . fst . fst) cur_rows
  = do
      mapM_ (check_dropped_bang v . head . fst . fst) cur_rows
      case span (not . has_force v . head . fst . fst) cur_rows of
        (_, []) -> recur cur_rows has_outer_fb
        (prefix, banged) -> do
          defer <- if null prefix then pure False else liftMaybeT (isJust <$> runMaybeT complete_enum_tail)
          if defer
            then recur (prefix ++ map force_rhs banged) has_outer_fb
            else do
              (suffix, suffix_uses) <- recur banged has_outer_fb
              let force_suffix leaf = forceDepClauseArg mg_ann v <$> suffix leaf
              case prefix of
                [] -> pure (force_suffix, suffix_uses)
                _  -> do
                  (prior, prior_uses) <- recur prefix True
                  case prior_uses of
                    0 -> pure (prior, 0)
                    1 -> pure (\leaf -> force_suffix leaf >>= prior, suffix_uses)
                    _ -> do
                      share <- maybe mzero pure mk_join
                      pure (\leaf -> do { fb <- force_suffix leaf; share fb prior }, suffix_uses)
  | null vs
  = do { let prep_last ((p : _, rhs), rh) =
               let as_prs = [(old, v) | old <- collectPatAsNames p, old /= v]
                   rhs'   = bind_hole_alias v can_alias rh p (renameRetainedMatch as_prs rhs)
               in (strip_outer_as (stripParPat p), rhs')
             prep_last (([], rhs), _) = (nlWildPatName, rhs)
             pats_rhss = map prep_last cur_rows
             has_fb    = maybe False (isRetainedVarPat . fst) (listToMaybe (reverse pats_rhss))
       ; cons <- liftMaybeT (last_column_cons (map fst pats_rhss))
       ; exhausts <- liftMaybeT (cons_exhaust [dc | (dc, True) <- cons])
       ; let base_alts  = [mkSimpleMatch CaseAlt (noLocA [p]) r | (p, r) <- pats_rhss]
             need_extra = has_outer_fb && not has_fb && not exhausts
             mk_c alts  = noLocA (HsCase CaseAlt (nlHsVar v) (MG (case_origin (map fst cons), mg_ann) (noLocA alts)))
       ; pure $ if need_extra
                then (\leaf -> pure (mk_c (base_alts ++ [mkSimpleMatch CaseAlt (noLocA [nlWildPatName]) leaf])), 1)
                else (const (pure (mk_c base_alts)), 0) }
  | otherwise
  = do { let (init_r, mb_local_fb) = case reverse cur_rows of
               ((ps, rhs), rh) : rev_rest
                 | not (null rev_rest), all isRetainedVarPat ps ->
                     let cols_here = zip ps ((v, can_alias) : vs)
                         pairs = [(old, tgt) | (p, (tgt, _)) <- cols_here, old <- collect_var_and_as p, old /= tgt]
                         wrap_arg (p, (tgt, ca)) body =
                           let aliased = bind_hole_alias tgt ca rh p body
                           in if has_force tgt p then forceDepClauseArg mg_ann tgt aliased else aliased
                         aliased = foldr wrap_arg (renameRetainedMatch pairs rhs) cols_here
                     in (reverse rev_rest, Just (ps, aliased))
               _ -> (cur_rows, Nothing)
             child_has_fb = isJust mb_local_fb || has_outer_fb
       ; groups <- specialize_column init_r
       ; (alt_builders, group_uses) <- mapAndUnzipM (build_group child_has_fb) groups
       ; let cons = map fst groups
       ; exhausts <- liftMaybeT (cons_exhaust cons)
       ; let need_extra = child_has_fb && not exhausts
             total_uses = sum group_uses + (if need_extra then 1 else 0)
             build_case leaf = do
               alts <- traverse ($ leaf) alt_builders
               pure (noLocA (HsCase CaseAlt (nlHsVar v)
                 (MG (case_origin cons, mg_ann)
                     (noLocA (alts ++ [mkSimpleMatch CaseAlt (noLocA [nlWildPatName]) leaf | need_extra])))))
       ; case mb_local_fb of
           Nothing -> pure (build_case, total_uses)
           Just (pats, local_fb) -> do
             when (total_uses > 0) $
               zipWithM_ check_dropped_bang (v : map fst vs) pats
             if total_uses <= 1
               then pure (const (build_case local_fb), 0)
               else do
                 share <- maybe mzero pure mk_join
                 pure (const (share local_fb build_case), 0) }
  where
    check_dropped_bang name pat =
      when (name `elemNameSet` linear_args && hasClausePatBang pat) $
        liftMaybeT $ setSrcSpanA (getLoc pat) $
          failWithTc (TcRnRetainedQuantificationError RetainedLinearClauseBang)

    -- The prior rows already test the only remaining discriminator.
    complete_enum_tail = do
      [column] <- pure [ps | ps <- transpose [rest | (((_ : rest), _), _) <- cur_rows]
                           , not (all isPlainClauseVariable ps)]
      fields <- traverse clauseConstructorPat column
      guard (all (null . snd) fields && completeClauseEnum (map fst fields))

    force_rhs ((pats, rhs), rh) = ((pats, forceDepClauseArg mg_ann v rhs), rh)

    recur rows has_fb = compileDepClauseCols mg_ann clause_origin mk_join forceable_args linear_args source_args vs (map alias_row rows) has_fb

    alias_row ((p : ps, rhs), rh) =
      let old_nms = collect_var_and_as p
          pairs   = [(old, v) | old <- old_nms, old /= v]
      in ((renameRetainedMatch pairs ps, bind_hole_alias v can_alias rh p (renameRetainedMatch pairs rhs)), rh)
    alias_row (([], rhs), rh) = (([], rhs), rh)

    has_force nm pat = nm `elemNameSet` forceable_args && hasClausePatBang pat

    collect_var_and_as p = collectPatAsNames p ++ case unLoc (stripClausePatWrappers p) of
      VarPat _ (L _ nm) -> [nm]
      _                 -> []

    strip_outer_as (L l (ParPat x p))             = L l (ParPat x (strip_outer_as p))
    strip_outer_as (L l (BangPat x p))            = L l (BangPat x (strip_outer_as p))
    strip_outer_as (L l (SigPat x p s))           = L l (SigPat x (strip_outer_as p) s)
    strip_outer_as (L _ (AsPat _ (L al _) p))
      | not (isGeneratedSrcSpan (locA al))        = strip_outer_as p
    strip_outer_as p                              = p

    bind_hole_alias tgt ca row_has_hole pat rhs
      | isGeneratedSrcSpan (nameSrcSpan tgt), ca, row_has_hole
      , L ploc (VarPat x lnm) <- stripClausePatWrappers pat
      = noLocA (HsCase CaseAlt (nlHsVar tgt)
          (MG (Generated OtherExpansion SkipPmc, mg_ann)
            (noLocA [mkSimpleMatch CaseAlt (noLocA [L ploc (VarPat x lnm)]) rhs])))
      | otherwise = rhs

    -- Maranget column specialization S(c, P): when a column mixes constructors
    -- and variables/wildcards across rows, specialize variable rows across all
    -- sibling constructors of the column's TyCon while freshening cloned local
    -- binders.
    specialize_column rows = do
      classified <- traverse classify_head rows
      let present_dcs = [dc | Right (dc, _) <- classified]
          has_wild    = any is_left classified
          is_left Left{}  = True
          is_left Right{} = False
      case present_dcs of
        [] -> mzero
        first_dc : _
          | not has_wild -> pure (groupByDataCon [(dc, item) | Right (dc, item) <- classified])
          | otherwise -> do
              let all_dcs = runtimeTyConDataCons (dataConTyCon first_dc)
                  target_dcs = nub (present_dcs ++ all_dcs)
              forM target_dcs $ \dc -> do
                let cname = noLocA (noUserRdr (dataConName dc))
                    arity_dc = dataConSourceArity dc
                specialized <- fmap catMaybes $ forM (zip [0 :: Int ..] classified) $ \(_, entry) ->
                  case entry of
                    Right (dc', item)
                      | dc' == dc -> pure (Just item)
                      | otherwise -> pure Nothing
                    Left (ps, rhs, rh) -> do
                      (ps', rhs') <- if length target_dcs > 1 && dc /= head target_dcs
                                     then liftMaybeT (freshen_cloned_row ps rhs)
                                     else pure (ps, rhs)
                      pure (Just (cname, replicate arity_dc nlWildPatName, ps', rhs', rh))
                case specialized of
                  s1 : smore -> pure (dc, s1 :| smore)
                  []         -> mzero

    classify_head ((p : ps, rhs), rh)
      | isRetainedVarPat p =
          let pairs = [(old, v) | old <- collect_var_and_as p, old /= v]
              ps'   = renameRetainedMatch pairs ps
              rhs'  = bind_hole_alias v can_alias rh p (renameRetainedMatch pairs rhs)
          in pure (Left (ps', rhs', rh))
      | ConPat { pat_con = cname, pat_args = PrefixCon _ subs }
          <- unLoc (stripClausePatWrappers (retainedConPat p))
      = do { cl <- liftMaybeT (tcLookupConLike (unLoc cname))
           ; case cl of
               RealDataCon dc | subs `lengthIs` dataConSourceArity dc -> do
                 let as_prs = [(old, v) | old <- collectPatAsNames p, old /= v]
                     ps'    = renameRetainedMatch as_prs ps
                     rhs'   = renameRetainedMatch as_prs rhs
                     subs'
                       | v `elemNameSet` forceable_args
                       , isNewTyCon (dataConTyCon dc)
                       , [field] <- dataConOrigArgTys dc
                       , isLiftedTypeKind (typeKind (scaledThing field))
                       , hasClausePatBang p
                       , [sub] <- subs
                       = [L (getLoc p) (BangPat noExtField sub)]
                       | otherwise = subs
                 pure (Right (dc, (cname, subs', ps', rhs', rh)))
               _ -> mzero }
    classify_head _ = mzero

    freshen_cloned_row :: [LPat GhcRn] -> LHsExpr GhcRn -> TcM ([LPat GhcRn], LHsExpr GhcRn)
    freshen_cloned_row ps rhs = do
      let pat_bndrs = collectPatsBinders CollNoDictBinders ps
          rhs_bndrs = collect_local_binders rhs
          all_bndrs = nub (filter isInternalName (pat_bndrs ++ rhs_bndrs))
      pairs <- forM all_bndrs $ \old -> do
        u <- newUnique
        pure (old, mkInternalName u (nameOccName old) (nameSrcSpan old))
      pure (renameRetainedMatch pairs ps, renameRetainedMatch pairs rhs)

    collect_local_binders :: Data a => a -> [Name]
    collect_local_binders thing
      | Just HsTypedBracket{}   <- (cast thing :: Maybe (HsExpr GhcRn)) = []
      | Just HsUntypedBracket{} <- (cast thing :: Maybe (HsExpr GhcRn)) = []
      | Just (p :: LPat GhcRn)  <- cast thing =
          collectPatBinders CollNoDictBinders p ++ concat (gmapQ collect_local_binders thing)
      | Just (b :: HsLocalBinds GhcRn) <- cast thing =
          collectLocalBinders CollNoDictBinders b ++ concat (gmapQ collect_local_binders thing)
      | Just _ <- (cast thing :: Maybe Name)    = []
      | Just _ <- (cast thing :: Maybe NameSet) = []
      | Just _ <- (cast thing :: Maybe Type)    = []
      | otherwise = concat (gmapQ collect_local_binders thing)

    build_group child_fb (dc, (cname1, subs1, rest1, rhs1, rh1) :| more)
      | null more && all isRetainedVarPat subs1 && null (concatMap collectPatAsNames subs1)
      = do { (plug_b, uses_b) <- compileDepClauseCols mg_ann clause_origin mk_join forceable_args linear_args source_args vs [((rest1, rhs1), rh1)] child_fb
           ; pure (fmap (con_alt cname (L (con_pat_loc cname) (ConPat noExtField cname (PrefixCon noExtField (map strip_outer_as subs1))))) . plug_b, uses_b) }
      | otherwise = keep_payload `mplus` split_fields
      where
        keep_payload = do
          guard (v `elemNameSet` source_args)
          strict <- liftMaybeT (xoptM LangExt.Strict)
          guard (not strict)
          guard (not child_fb && all (\(n, _) -> n `elemNameSet` forceable_args) vs
                 && all (all plain_wildcard) (rest1 : [r | (_, _, r, _, _) <- more]))
          (name, body) <- keepDepClausePayload mg_ann (v `elemNameSet` forceable_args)
                            dc ((subs1, rhs1) :| [(s, e) | (_, s, _, e, _) <- more])
          let pat = L (con_pat_loc cname) (ConPat noExtField cname (PrefixCon noExtField [nlVarPat name]))
          pure (const (pure (con_alt cname pat body)), 0)

        plain_wildcard pat = case unLoc (stripParPat pat) of
          WildPat{} -> True
          _         -> False

        split_fields
          = do { sub_specs <- liftMaybeT $ zipWithM chooseSubColName [1 .. length subs1] (transpose (subs1 : [s | (_, s, _, _, _) <- more]))
               ; let all_r = ((subs1 ++ rest1, rhs1), rh1) : [((s ++ r, e), rh) | (_, s, r, e, rh) <- more]
               ; let forceable = extendNameSetList forceable_args
                                   (clauseForceableFields (v `elemNameSet` forceable_args) dc sub_specs)
               ; (plug_b, uses_b) <- compileDepClauseCols mg_ann clause_origin mk_join forceable linear_args source_args (sub_specs ++ vs) all_r child_fb
               ; let cpat = L (con_pat_loc cname) (ConPat noExtField cname (PrefixCon noExtField (map (nlVarPat . fst) sub_specs)))
               ; pure (fmap (con_alt cname cpat) . plug_b, uses_b) }
        -- Use the constructor that the user wrote in a row of this group,
        -- if there is one. The first row can be a copy of a variable row.
        cname = fromMaybe cname1
          (find (isGoodSrcSpan . getLocA) (cname1 : [c | (c, _, _, _, _) <- more]))

    -- A constructor that only column specialization added has no source
    -- span. Mark its alternative and pattern as generated, so that GHC
    -- reports no inaccessible code for them. A constructor that the user
    -- wrote keeps its span and its warnings.
    con_pat_loc cname
      | isGoodSrcSpan (getLocA cname) = l2l (getLoc cname)
      | otherwise                     = noAnnSrcSpan generatedSrcSpan

    con_alt cname cpat rhs
      | isGoodSrcSpan (getLocA cname) = mkSimpleMatch CaseAlt (noLocA [cpat]) rhs
      | otherwise = L (noAnnSrcSpan generatedSrcSpan)
                      (unLoc (mkSimpleMatch CaseAlt (noLocA [cpat]) rhs))

    lifted_field = v `elemNameSet` forceable_args && not (v `elemNameSet` source_args)

    case_origin [] = Generated OtherExpansion SkipPmc
    case_origin (dc : rest)
      | lifted_field
      , isNewTyCon (dataConTyCon dc), all (== dc) rest
      = Generated DepClauseNewtype SkipPmc
      | otherwise = Generated clause_origin SkipPmc

    last_column_cons ps = do
      cls <- forM [ (unLoc cname, flat) | p <- ps
                  , ConPat { pat_con = cname, pat_args = PrefixCon _ subs }
                      <- [unLoc (stripClausePatWrappers (retainedConPat p))]
                  , let flat = all isRetainedVarPat subs
                  , flat || lifted_field ] $ \(cname, flat) -> (, flat) <$> tcLookupConLike cname
      pure [(dc, flat) | (RealDataCon dc, flat) <- cls]

    cons_exhaust []          = pure False
    cons_exhaust (dc : rest) = pure (all (`elem` (dc : rest)) (runtimeTyConDataCons (dataConTyCon dc)))

chooseSubColName :: Int -> [LPat GhcRn] -> TcM (Name, Bool)
chooseSubColName _ sub_col
  | all isRetainedVarPat sub_col
  , (first_loc, first_nm) : rest_vars <- var_locs
  , let first_occ = nameOccName first_nm
  , all ((== first_occ) . nameOccName . snd) rest_vars
  = (\u -> (mkInternalName u first_occ (locA first_loc), False)) <$> newUnique
  | otherwise
  = (\u -> (mkSystemNameAt u (mkVarOcc "_") generatedSrcSpan, False)) <$> newUnique
  where
    var_locs = [(nloc, nm) | L _ (VarPat _ (L nloc nm)) <- map stripClausePatWrappers sub_col]

-- | Desugar one outer constructor layer of nested patterns in an indexed GADT
-- @case@, sharing multi-use fallbacks via 'mkDepJoinBinds'. A dependent
-- @case@ checks nested patterns in place instead.
-- See Note [Nested retained constructor patterns].
desugarDepCaseAlts
  :: Id -> [LMatch GhcRn (LHsExpr GhcRn)]
  -> TcM (Maybe (LHsExpr GhcRn -> TcM [LMatch GhcRn (LHsExpr GhcRn)], Maybe (LHsExpr GhcRn, Int)))
desugarDepCaseAlts scrut_id raw_alts = do
  MG { mg_alts = L _ alts } <- normalizeRetainedMatchGroup
                                 (MG (Generated OtherExpansion SkipPmc, noAnn) (noLocA raw_alts))
  if not (null alts)
     && not (retainedCaseHasQuote alts)
  then case traverse (parseDepClauseRow 1) alts of
    Just parsed0
      | let parsed = [(mloc, p, rhs) | (mloc, [], [p], rhs) <- parsed0]
      , parsed `equalLength` parsed0
      , any (\(_, p, _) -> isNestedRetainedConPat p) parsed -> runMaybeT $ do
          let domain_ty = varType scrut_id
          (_, domain_cons) <- liftMaybeT (lookupMatchDataCons domain_ty)
          let (con_rows0, mb_fb_row) = case reverse parsed of
                (fb_loc, fb_pat, fb_rhs) : rev_init
                  | not (null rev_init), isRetainedVarPat fb_pat ->
                      (reverse rev_init, Just (fb_loc, fb_pat, fb_rhs))
                _ -> (parsed, Nothing)
          guard (not (null domain_cons) && not (null con_rows0))
          grouped <- groupByDataCon <$> traverse (resolve_con domain_cons) con_rows0
          let mb_fb_expr = (\(_, fb_pat, fb_rhs) ->
                              let old_nms = collectPatAsNames fb_pat ++
                                            [v | VarPat _ (L _ v) <- [unLoc (stripClausePatWrappers fb_pat)]]
                              in renameRetainedMatch [(v, idName scrut_id) | v <- old_nms] fb_rhs) <$> mb_fb_row
          (alt_builders, group_uses) <- mapAndUnzipM (build_outer (isJust mb_fb_row)) grouped
          let inner_uses    = sum group_uses
              need_outer_fb = isJust mb_fb_row && (not (all (`elem` map fst grouped) domain_cons) || inner_uses == 0)
              total_uses    = inner_uses + (if need_outer_fb then 1 else 0)
              plug_alts leaf = do
                base_alts <- traverse ($ leaf) alt_builders
                pure (base_alts ++
                  [ L fb_loc (unLoc (mkSimpleMatch CaseAlt (noLocA [nlWildPatName]) leaf))
                  | need_outer_fb, Just (fb_loc, _, _) <- [mb_fb_row] ])
          pure (plug_alts, (, total_uses) <$> mb_fb_expr)
    _ -> pure Nothing
  else pure Nothing
  where
    resolve_con domain_cons (mloc, pat, rhs)
      | ConPat { pat_con = cname, pat_args = PrefixCon _ subpats } <- unLoc (stripClausePatWrappers (retainedConPat pat))
      = do { cl <- liftMaybeT (tcLookupConLike (unLoc cname))
           ; case cl of
               RealDataCon dc
                 | dc `elem` domain_cons
                 , subpats `lengthIs` dataConSourceArity dc, all isValidDepSubPat subpats -> do
                     let as_prs   = [(nm, idName scrut_id) | nm <- collectPatAsNames pat]
                         subpats' = renameRetainedMatch as_prs subpats
                         rhs'     = renameRetainedMatch as_prs rhs
                     pure (dc, (mloc, cname, subpats', rhs'))
               _ -> mzero }
      | otherwise = mzero

    mk_untyped_join local_fb plug = do
      join_nm <- newSysName (mkVarOcc "dep_sub_join")
      let binds = HsValBinds noAnn (XValBindsLR (HsVBG [(NonRecursive, [genSimpleFunBind join_nm [nlWildPatName] local_fb])] []))
      branch <- plug (wrapGenSpan (genHsApps join_nm [genLHsVar (dataConName unitDataCon)]))
      pure (wrapGenSpan (genHsLet (wrapGenSpan binds) branch))

    build_outer has_fb (dc, (mloc, cname, first_subs, first_rhs) :| rest_rows)
      | null rest_rows && all isRetainedVarPat first_subs && null (concatMap collectPatAsNames first_subs)
      = pure (const (pure (L mloc (unLoc (mkSimpleMatch CaseAlt (noLocA [L mloc (ConPat noExtField cname (PrefixCon noExtField first_subs))]) first_rhs)))), 0)
      | dataConSourceArity dc == 0 = mzero
      | otherwise = do
          let raw_rows = (first_subs, first_rhs) : [(subs, r) | (_, _, subs, r) <- rest_rows]
          sub_specs <- liftMaybeT $ zipWithM chooseSubColName [1 .. dataConSourceArity dc] (transpose (map fst raw_rows))
          let forceable = mkNameSet (clauseForceableFields (isManyTy (idMult scrut_id)) dc sub_specs)
          (plug_b, uses_b) <- compileDepClauseCols noAnn OtherExpansion (Just mk_untyped_join) forceable emptyNameSet emptyNameSet sub_specs [(r, False) | r <- raw_rows] has_fb
          let con_pat = L mloc (ConPat noExtField cname (PrefixCon noExtField (map (nlVarPat . fst) sub_specs)))
          pure (fmap (L mloc . unLoc . mkSimpleMatch CaseAlt (noLocA [con_pat])) . plug_b, uses_b)

{- Note [Coverage of lowered foreach equations]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
An unguarded source function can match an indexed GADT in one column and
use variable or wildcard patterns in the other columns. With flat constructor
patterns, the generated case makes the same coverage choices as the source
equations. For the last column, compileDepClauseCols keeps nested
constructor patterns in that same case. For an earlier column, it keeps
one branch for each source constructor and preserves any fallback.
The outer case can report missing constructors. The inner cases still
check the nested patterns.

Give the outer case the original function context and span. In matchWrapper,
the generated match with a scrutinee and a function context reports only
exhaustiveness. The runtime match still uses case context.

A bang in an earlier column can split the lowered rows before they match
the indexed argument. The first indexed case then has only part of the
source column. For example, an unbanged first row can match one constructor
and pass other constructors to a later group with a bang. Check outer
constructors using the whole source column in this case. Mark the first
indexed match with the source constructors and context. Leave its default
PMC mode at SkipPmc, so its smaller set of rows cannot produce a second
diagnostic. The earlier force cases and join bindings stay the same.

This check cannot decide coverage of nested subpatterns in split columns.
With more than one constructor column, keep the existing origin on the
tree until the checker can report coverage of the full source matrix.

If the bang can be deferred except for an omitted outer constructor, record
the source function and omissions on the generated constructor cases. This
requires complete inner fields and only one outer constructor column. If a
generated case then fails the refinement coverage check, report the source
omissions at the span of the equations. The origin only changes that error.
The force cases and written right-hand sides keep their original origins.
-}

-- | Desugar nested constructor patterns in @foreach@ function equations or
-- lambdas into outer argument variables over a Maranget decision tree with
-- join-point fallback sharing.
-- See Note [Dependent clause-tree compilation with join points].
-- See also Note [Coverage of lowered foreach equations].
desugarDepClauseTree
  :: HsMatchContextRn -> VisArity -> [Int] -> Type
  -> MatchGroup GhcRn (LHsExpr GhcRn)
  -> TcM (Maybe ([LPat GhcRn], MatchGroup GhcRn (LHsExpr GhcRn)))
desugarDepClauseTree mctxt arity gadt_cols ty group@(MG { mg_alts = L loc rows })
  | arity >= 1
  , Just parsed0 <- traverse (parseDepClauseRow arity) rows
  , let invis_cols = [ips | (_, ips, _, _) <- parsed0]
  , all null invis_cols || length (nub (map (map invis_var_nm) invis_cols)) <= 1
  = runMaybeT $ do
      let parsed        = [(ps, rhs) | (_, _, ps, rhs) <- parsed0]
          lead_invis    = maybe [] id (listToMaybe invis_cols)
          col_pats_by_c = transpose (map (map stripParPat . fst) parsed)
          col_has_con   = map (any (not . isRetainedVarPat)) col_pats_by_c
      arg_specs <- liftMaybeT $ zipWith3M choose_col_name [1 .. arity] col_pats_by_c (col_ty_infos arity ty)
      let (peeled_args, rhs_ty) = peel_dep_sig (zip arg_specs col_has_con) ty
          forceable_args = mkNameSet [idName arg | (_, _, arg) <- peeled_args, isManyTy (idMult arg)]
          linear_args = mkNameSet [idName arg | (True, _, arg) <- peeled_args, isOneTy (idMult arg)]
          has_leading_req = case coreFullView ty of
            ForAllTy _ (Bndr _ Required) _ -> True
            _                              -> False
          root_ids = [aid | (True, True, aid) <- peeled_args, anyFreeVarsOfType (== aid) rhs_ty]
                  ++ [aid | (True, False, aid) <- peeled_args, isOneTy (idMult aid)]
          dep_vars = select_deps root_ids peeled_args
          select_deps [] _ = []
          select_deps _ [] = []
          select_deps needed ((is_dep, _, aid) : args)
            | aid `elem` needed || anyFreeVarsOfType (`elem` needed) (varType aid)
            = (is_dep, aid) : select_deps (aid : needed) args
            | otherwise = select_deps needed args
          mk_join local_fb plug = do
            (jb, jc) <- mkDepJoinBinds dep_vars [] rhs_ty local_fb
            branch <- plug jc
            pure (wrapGenSpan (genHsLet (wrapGenSpan jb) branch))
      deferred <- liftMaybeT $ deferClauseBang (snd (mg_ext group)) peeled_args col_pats_by_c parsed
      let updated_rows = deferred >>= either (const Nothing) Just
          clause_origin = case deferred of
            Just (Left missing)
              | FromSource <- fst (mg_ext group), FunRhs { mc_fun = L _ fun } <- mctxt
              -> DepClauseMissingOuter (locA loc) (occNameFS (getOccName fun))
                   (map (occNameFS . nameOccName . dataConName) missing)
            _ -> OtherExpansion
      (plug_body, _) <- compileDepClauseCols (snd (mg_ext group)) clause_origin
                          (if has_leading_req then Nothing else Just mk_join) forceable_args linear_args
                          (mkNameSet (map fst arg_specs)) arg_specs
                          [(r, has_hole (snd r)) | r <- fromMaybe parsed updated_rows] False
      body <- liftMaybeT (plug_body (panic "desugarDepClauseTree: no outer fb"))
      let vis_arg_pats = map (nlVarPat . fst) arg_specs
          all_arg_pats = lead_invis ++ vis_arg_pats
          -- See Note [Coverage of lowered foreach equations].
          checked_body
            | FromSource <- fst (mg_ext group), FunRhs{} <- mctxt
            , [(col, ((index, _), pats))] <- filter (any (not . isRetainedVarPat) . snd . snd)
                (zip [0..] (zip arg_specs col_pats_by_c))
            , col `elem` gadt_cols, all isValidDepSubPat pats
            = if has_prior_bang col
              then case traverse constructor_key pats of
                Just cons -> mark_clause_case index (Generated (DepClauseCoverage cons) SkipPmc) body
                Nothing   -> body
              else mark_match index (Generated OtherExpansion DoPmc) body
            | otherwise = body
          has_prior_bang col =
            isNothing updated_rows &&
            or [ index `elemNameSet` forceable_args && any hasClausePatBang ps
               | ((index, _), ps) <- take col (zip arg_specs col_pats_by_c) ]
          outer = mkSimpleMatch mctxt (L loc all_arg_pats) checked_body
      pure (all_arg_pats, group { mg_alts = L loc [outer] })
  | otherwise = pure Nothing
  where
    constructor_key pat
      | ConPat { pat_con = L _ cname } <- unLoc (stripClausePatWrappers (retainedConPat pat))
      = Just (getUnique (unwrapUserRdr cname))
      | otherwise = Nothing

    mark_match index origin expr
      | L _ (HsCase CaseAlt scrut alts) <- expr
      , L _ (HsVar _ (L _ (WithUserRdr _ scrut_nm))) <- scrut
      , scrut_nm == index
      = L (noAnnSrcSpan (locA loc)) (HsCase mctxt scrut
          (alts { mg_ext = (origin, snd (mg_ext alts)) }))
      | otherwise = expr

    mark_clause_case index origin (L l (HsLet ext binds body)) =
      L l (HsLet ext binds (mark_clause_case index origin body))
    mark_clause_case index origin (L l (HsCase CaseAlt scrut alts))
      | L _ (HsVar _ (L _ (WithUserRdr _ scrut_nm))) <- scrut
      , scrut_nm /= index
      , (Generated DepClauseForce SkipPmc, _) <- mg_ext alts
      , L al [L ml m@Match{m_pats = L _ [L _ (BangPat _ (L _ WildPat{}))],
                           m_grhss = rhs@GRHSs{grhssGRHSs = L grl (GRHS gre [] body) :| []}}] <- mg_alts alts
      = let rhs' = rhs { grhssGRHSs = L grl (GRHS gre [] (mark_clause_case index origin body)) :| [] }
        in L l (HsCase CaseAlt scrut (alts { mg_alts = L al [L ml (m { m_grhss = rhs' })] }))
    mark_clause_case index origin expr = mark_match index origin expr

    invis_var_nm (L _ (InvisPat _ (HsTP _ (L _ (HsTyVar _ _ (L _ wn)))))) = Just (unwrapUserRdr wn)
    invis_var_nm _ = Nothing

    has_hole :: Data a => a -> Bool
    has_hole thing
      | Just (HsHole {}) <- (cast thing :: Maybe (HsExpr GhcRn)) = True
      | Just _ <- (cast thing :: Maybe Name)    = False
      | Just _ <- (cast thing :: Maybe NameSet) = False
      | Just _ <- (cast thing :: Maybe Type)    = False
      | otherwise = or (gmapQ has_hole thing)

    col_ty_infos 0 _ = []
    col_ty_infos n sigma = case coreFullView sigma of
      DepFunTy (VisibleDepFun _) b body -> (Just (getOccName b), True, Just (varType b)) : col_ty_infos (n - 1) body
      ForAllTy _ (Bndr tv Required) body -> (Just (getOccName tv), False, Nothing) : col_ty_infos (n - 1) body
      ForAllTy _ _ body -> col_ty_infos n body
      FunTy af _ _ arg_ty body
        | isVisibleFunArg af -> (Nothing, False, Just arg_ty) : col_ty_infos (n - 1) body
        | otherwise          -> col_ty_infos n body
      _ -> replicate n (Nothing, False, Nothing)

    choose_col_name _ col_pats (_, is_dep_bndr, mb_col_ty)
      | all isRetainedVarPat col_pats
      , (first_loc, first_nm) : rest_vars <- var_locs
      , let first_occ = nameOccName first_nm
      , all ((== first_occ) . nameOccName . snd) rest_vars
      = (\u -> (mkInternalName u first_occ (locA first_loc), False)) <$> newUnique
      | otherwise
      = (\u -> (mkSystemNameAt u (mkVarOcc "_") generatedSrcSpan, can_case_alias)) <$> newUnique
      where
        var_locs = [(nloc, nm) | L _ (VarPat _ (L nloc nm)) <- map stripClausePatWrappers col_pats]
        can_case_alias = not is_dep_bndr && maybe False (not . isSigmaTy) mb_col_ty

    peel_dep_sig [] sigma = ([], sigma)
    peel_dep_sig (((col_nm, _), has_con) : rest) sigma = case coreFullView sigma of
      DepFunTy (VisibleDepFun mode) b _ ->
        let aid = setVarTermMode mode (mkLocalId col_nm (idMult b) (varType b))
            (more, res) = peel_dep_sig rest (applyTypeToArgs sigma [Var aid])
        in ((True, has_con, aid) : more, res)
      FunTy af _ mult arg_ty body | isVisibleFunArg af ->
        let aid = mkLocalId col_nm mult arg_ty
            (more, res) = peel_dep_sig rest body
        in ((False, has_con, aid) : more, res)
      _ -> ([], sigma)

-- @tcGRHSsPat@ typechecks @[GRHSs]@ that occur in a @PatMonoBind@.
tcGRHSsPat :: Mult -> GRHSs GhcRn (LHsExpr GhcRn) -> ExpRhoType
           -> TcM (GRHSs GhcTc (LHsExpr GhcTc))
-- Used for pattern bindings
tcGRHSsPat mult grhss res_ty
  = tcScalingUsage mult $ do
      grhss' <- prepareUnguardedWhereGRHSs res_ty grhss
      tcGRHSs PatBindRhs tcBody grhss' res_ty

{- *********************************************************************
*                                                                      *
                tcMatch
*                                                                      *
********************************************************************* -}

-- | Type checker for a body of a match alternative
type TcMatchAltChecker body   -- c.f. TcStmtChecker, also in this module
  =  LocatedA (body GhcRn)
  -> ExpRhoType
  -> TcM (LocatedA (body GhcTc))

type AnnoBody body
  = ( Outputable (body GhcRn)
    , Anno (Match GhcRn (LocatedA (body GhcRn))) ~ SrcSpanAnnA
    , Anno (Match GhcTc (LocatedA (body GhcTc))) ~ SrcSpanAnnA
    , Anno [LocatedA (Match GhcRn (LocatedA (body GhcRn)))] ~ SrcSpanAnnA
    , Anno [LocatedA (Match GhcTc (LocatedA (body GhcTc)))] ~ SrcSpanAnnA
    , Anno (GRHS GhcRn (LocatedA (body GhcRn))) ~ EpAnnCO
    , Anno (GRHS GhcTc (LocatedA (body GhcTc))) ~ EpAnnCO
    , Anno (StmtLR GhcRn GhcRn (LocatedA (body GhcRn))) ~ SrcSpanAnnA
    , Anno (StmtLR GhcTc GhcTc (LocatedA (body GhcTc))) ~ SrcSpanAnnA
    )

-- | Type-check a MatchGroup.
tcMatches :: (AnnoBody body, Outputable (body GhcTc))
          => HsMatchContextRn
          -> TcMatchAltChecker body
          -> [ExpPatType]             -- ^ Expected pattern types.
          -> ExpRhoType               -- ^ Expected result-type of the Match.
          -> MatchGroup GhcRn (LocatedA (body GhcRn))
          -> TcM (MatchGroup GhcTc (LocatedA (body GhcTc)))

tcMatches = tcMatchesFrom id

-- | Reuse expression-let checking for eligible unguarded @where@ bindings.
-- See Note [Unguarded where aliases].
tcExprMatchesWithWhereFrom
  :: (Match GhcRn (LHsExpr GhcRn) -> Match GhcRn (LHsExpr GhcRn))
  -> HsMatchContextRn -> [ExpPatType] -> ExpRhoType
  -> MatchGroup GhcRn (LHsExpr GhcRn)
  -> TcM (MatchGroup GhcTc (LHsExpr GhcTc))
tcExprMatchesWithWhereFrom = tcExprMatchesWithWhereFromWith tcBody

-- | Like 'tcExprMatchesWithWhereFrom', with a custom RHS checker.
tcExprMatchesWithWhereFromWith
  :: TcMatchAltChecker HsExpr
  -> (Match GhcRn (LHsExpr GhcRn) -> Match GhcRn (LHsExpr GhcRn))
  -> HsMatchContextRn -> [ExpPatType] -> ExpRhoType
  -> MatchGroup GhcRn (LHsExpr GhcRn)
  -> TcM (MatchGroup GhcTc (LHsExpr GhcTc))
tcExprMatchesWithWhereFromWith tc_body source ctxt pat_tys exp_ty group = do
  prepared <- prepareUnguardedWhereMatches exp_ty group
  tcMatchesFromWithIndex Nothing (const (map (source . unLoc) (unLoc (mg_alts group))))
    ctxt tc_body pat_tys exp_ty prepared

-- | Prepare all eligible unguarded equations in a 'MatchGroup'.
prepareUnguardedWhereMatches
  :: ExpRhoType -> MatchGroup GhcRn (LHsExpr GhcRn)
  -> TcM (MatchGroup GhcRn (LHsExpr GhcRn))
prepareUnguardedWhereMatches exp_ty group@MG { mg_alts = L loc matches } = do
  prepared <- mapM (prepareUnguardedWhere exp_ty) matches
  return (group { mg_alts = L loc prepared })

-- | Move one eligible where group into its expression RHS without changing patterns.
-- See Note [Unguarded where aliases].
prepareUnguardedWhere :: ExpRhoType -> LMatch GhcRn (LHsExpr GhcRn)
                     -> TcM (LMatch GhcRn (LHsExpr GhcRn))
prepareUnguardedWhere exp_ty (L match_loc match) = do
  grhss' <- prepareUnguardedWhereGRHSs exp_ty (m_grhss match)
  return (L match_loc (match { m_grhss = grhss' }))

-- | Move an eligible unguarded @where@ clause into a @let@ wrapping the single RHS.
prepareUnguardedWhereGRHSs :: ExpRhoType -> GRHSs GhcRn (LHsExpr GhcRn)
                          -> TcM (GRHSs GhcRn (LHsExpr GhcRn))
prepareUnguardedWhereGRHSs (Check expected) original@GRHSs
  { grhssGRHSs = L rhs_loc (GRHS ext [] rhs) :| []
  , grhssLocalBinds = binds@(L binds_loc
      (HsValBinds _ (XValBindsLR (HsVBG groups sigs)))) }
  | hasNativeDependentExpr (Type expected)
    || (isTauTy expected && not (anyFreeVarsOfType (\v -> isTyVar v && isMetaTyVar v) expected))
  , not (null groups), all nonrecursive_function groups, all isTypeLSig sigs
  = do { enabled <- xoptM LangExt.DependentTypes
       ; strict <- xoptM LangExt.Strict
       ; if enabled && not strict
         then let body = wrapGenSpan' (combineSrcSpans (getLocA rhs) (locA binds_loc))
                          (HsLet noExtField binds rhs)
                  local = L binds_loc (EmptyLocalBinds noExtField)
              in return (original
                   { grhssGRHSs = L rhs_loc (GRHS ext [] body) :| []
                   , grhssLocalBinds = local })
         else return original }
  where
    nonrecursive_function (NonRecursive, [L _ FunBind{}]) = True
    nonrecursive_function _ = False
prepareUnguardedWhereGRHSs _ grhss = return grhss

{- Note [Unguarded where aliases]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
One unguarded equation can put its where declarations in a let around its
RHS. The patterns and the local declarations keep their original identities.
Check the let in the pattern scope. Mark only the new let as generated
and use the original equation for errors.
This reuses checked expression aliases without checking any declaration twice.
Keep inferred or mutable result types on the ordinary path. Keep Strict and
extension-off checking unchanged.

Do not move guarded or multiple equations. Their local declarations scope over
guards, and guard failure can continue with another equation. A let in each
RHS would lose that scope and sharing. A multi-way if would change fallthrough.
The generic tcGRHSs path also checks commands and remains unchanged.
-}

-- | Check prepared clauses and report errors against their source equations.
tcMatchesFrom :: (AnnoBody body, Outputable (body GhcTc))
              => (Match GhcRn (LocatedA (body GhcRn)) -> Match GhcRn (LocatedA (body GhcRn)))
              -> HsMatchContextRn -> TcMatchAltChecker body -> [ExpPatType] -> ExpRhoType
              -> MatchGroup GhcRn (LocatedA (body GhcRn))
              -> TcM (MatchGroup GhcTc (LocatedA (body GhcTc)))
tcMatchesFrom source = tcMatchesFromWithIndex Nothing (map (source . unLoc))

tcMatchesFromWithRowEnv
  :: (AnnoBody body, Outputable (body GhcTc))
  => (forall r. row -> Int -> TcM r -> TcM r)
  -> (forall r. row -> TcM r -> TcM r)
  -> [row]
  -> ([LMatch GhcRn (LocatedA (body GhcRn))] -> [Match GhcRn (LocatedA (body GhcRn))])
  -> HsMatchContextRn -> TcMatchAltChecker body -> [ExpPatType] -> ExpRhoType
  -> MatchGroup GhcRn (LocatedA (body GhcRn))
  -> TcM (MatchGroup GhcTc (LocatedA (body GhcTc)))
tcMatchesFromWithRowEnv col_hook wrap_row row_infos source ctxt tc_body pat_tys exp_ty
                        group@(MG { mg_alts = L l matches, mg_ext = (origin, _) })
  | null matches
  = tcMatchesFromWithIndex Nothing source ctxt tc_body pat_tys exp_ty group
  | otherwise
  = do { let exp_ty' = adjustExpTypeForCaseBranches exp_ty matches
             tc_match (row_info, original, match) = tcCollectingUsage $
               wrap_row row_info $
                 tcMatchWithColHookAndEnv (col_hook row_info) id tc_body pat_tys exp_ty' original match
       ; (usages, matches') <- mapAndUnzipM tc_match (zip3 row_infos (source matches) matches)
       ; tcEmitBindingUsage $ supUEs usages
       ; pat_tys' <- mapM readScaledExpType [t | ExpFunPatTy _ t <- pat_tys]
       ; rhs_ty   <- readExpType exp_ty
       ; return (MG { mg_alts = L l matches'
                    , mg_ext  = MatchGroupTc pat_tys' rhs_ty origin }) }

tcMatchesFromWithIndex :: (AnnoBody body, Outputable (body GhcTc))
                       => Maybe ( Id
                                , TcCoercion -> LocatedA (body GhcTc) -> LocatedA (body GhcTc)
                                , EvVar -> GRHSs GhcRn (LocatedA (body GhcRn))
                                  -> TcM (GRHSs GhcTc (LocatedA (body GhcTc)))
                                  -> TcM (GRHSs GhcTc (LocatedA (body GhcTc))) )
                       -> ([LMatch GhcRn (LocatedA (body GhcRn))] -> [Match GhcRn (LocatedA (body GhcRn))])
                       -> HsMatchContextRn -> TcMatchAltChecker body -> [ExpPatType] -> ExpRhoType
                       -> MatchGroup GhcRn (LocatedA (body GhcRn))
                       -> TcM (MatchGroup GhcTc (LocatedA (body GhcTc)))
tcMatchesFromWithIndex index source ctxt tc_body pat_tys exp_ty (MG { mg_alts = L l matches
                                                     , mg_ext = (origin, _) })
  | null matches  -- Deal with case e of {}
    -- Since there are no branches, no one else will fill in exp_ty
    -- when in inference mode, so we must do it ourselves,
    -- here, using expTypeToType
  = do { when (any isLogicalExpPatType pat_tys) $
           failWithTc (TcRnLogicalArrowRestriction LogicalArrowBinder)
       ; tcEmitBindingUsage bottomUE
         -- See Note [Pattern types for EmptyCase]
       ; let vis_pat_tys = filter isVisibleExpPatType pat_tys
       ; pat_ty <- case vis_pat_tys of
           [ExpFunPatTy _ t]      -> scaledExpTypeToType t
           [ExpForAllPatTy ma tvb] -> failWithTc $ TcRnEmptyCase ctxt (EmptyCaseForall (ma,tvb))
           []                   -> panic "tcMatches: no arguments in EmptyCase"
           _t1:(_t2:_ts)        -> panic "tcMatches: multiple arguments in EmptyCase"
       ; rhs_ty <- expTypeToType exp_ty
       ; return (MG { mg_alts = L l []
                    , mg_ext = MatchGroupTc [pat_ty] rhs_ty origin
                    }) }

  | otherwise
  = do { let exp_ty' = adjustExpTypeForCaseBranches exp_ty matches
             tc_match (original, match) = tcCollectingUsage $
                              tcMatchWithIndex index tc_body pat_tys exp_ty' original match
       ; (usages, matches') <- mapAndUnzipM tc_match (zipEqual (source matches) matches)
       ; tcEmitBindingUsage $ supUEs usages
       ; pat_tys  <- mapM readScaledExpType (filter_out_forall_pat_tys pat_tys)
       ; rhs_ty   <- readExpType exp_ty
       ; traceTc "tcMatches" (ppr matches' $$ ppr pat_tys $$ ppr rhs_ty)
       ; return (MG { mg_alts   = L l matches'
                    , mg_ext    = MatchGroupTc pat_tys rhs_ty origin
                    }) }
  where
    -- We filter out foralls because we have no use for them in HsToCore.
    filter_out_forall_pat_tys :: [ExpPatType] -> [Scaled ExpSigmaTypeFRR]
    filter_out_forall_pat_tys = mapMaybe match_fun_pat_ty
      where
        match_fun_pat_ty (ExpFunPatTy _ t)  = Just t
        match_fun_pat_ty ExpForAllPatTy{} = Nothing

-- | An ordinary parameter with the logical operand judgment.
isLogicalExpPatType :: ExpPatType -> Bool
isLogicalExpPatType (ExpFunPatTy LogicalMode _) = True
isLogicalExpPatType _ = False

{- Note [Pattern types for EmptyCase]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
In tcMatches, we might encounter an empty list of matches if the user wrote
`case x of {}` or `\case {}`.

* First of all, both `case x of {}` and `\case {}` match on exactly one visible
  argument, which follows from

    checkArgCounts :: MatchGroup GhcRn ... -> TcM VisArity
    checkArgCounts (MG { mg_alts = L _ [] })
      = return 1
    ...

  So we expect vis_pat_tys to be a singleton list [pat_ty] and panic otherwise.

  Multi-case `\cases {}` can't violate this assumption in `tcMatches` because it
  must have been rejected earlier in `rnMatchGroup`.

  Other MatchGroup contexts (function equations `f x = ...`, lambdas `\a b -> ...`,
  etc) are not considered here because there is no syntax to construct them with
  an empty list of alternatives.

* With lambda-case, we run the risk of trying to match on a type argument:

    f :: forall (xs :: Type) -> ()
    f = \case {}

  This is not valid and it used to trigger a panic in pmcMatches (#25004).
  We reject it by inspecting the expected pattern type:

    ; pat_ty <- case vis_pat_tys of
        [ExpFunPatTy _ t]      -> ...    -- value argument, ok
        [ExpForAllPatTy tvb] -> ...    -- type argument, error!

  Test case: typecheck/should_fail/T25004
-}

-- | Scope the logical judgment for an alias whose pattern matches every field.
-- See Note [Evaluated constructor aliases].
withEvaluatedConstructorAlias :: HsMatchContextRn -> [LPat GhcRn] -> TcM a -> TcM a
withEvaluatedConstructorAlias CaseAlt [pat] inside
  | L _ (AsPat _ (L _ name) con_pat) <- strip_parens pat
  = do entry <- tcLookupLcl_maybe name
       case entry of
         Just local@ATcId { tct_id = alias } -> do
           ty <- liftZonkM (zonkTcType (idType alias))
           case splitTyConApp_maybe ty of
             Just (tc, _) | isNativeClosedIndexType ty -> do
               matched <- evaluated_con con_pat
               case matched of
                 Just con | dataConTyCon con == tc ->
                   let logical = local { tct_id = setVarTermMode LogicalMode alias }
                   in updLclCtxt (tcExtendLocalTypeEnv [(name, logical)]) inside
                 _ -> inside
             _ -> inside
         _ -> inside
  where
    evaluated_con p
      | L _ ConPat { pat_con = L _ con_name
                   , pat_args = PrefixCon _ fields } <- strip_parens p
      = do con_like <- tcLookupConLike con_name
           case con_like of
             RealDataCon con
               | isVanillaDataCon con, Nothing <- dataConWrapId_maybe con -> do
               fields_matched <- traverse evaluated_con fields
               pure (con <$ sequence fields_matched)
             _ -> pure Nothing
      | otherwise = pure Nothing

    strip_parens (L _ (ParPat _ inner)) = strip_parens inner
    strip_parens other = other
withEvaluatedConstructorAlias _ _ inside = inside

{- Note [Evaluated constructor aliases]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
See Chris Casinghino, Vilhelm Sjöberg and Stephanie Weirich,
"Combining Proofs and Programs in a Dependently Typed Language"
(POPL 2014), §3.3, rule TMVAL, and Lemma 6.
https://doi.org/10.1145/2535838.2535883

Zombie uses call-by-value evaluation. TMVAL admits programmatic values of
mobile types to the logical fragment. In lazy Haskell, a variable can name
a thunk. A successful match on a nullary constructor of a closed enumeration
fixes the value of the alias x in x@C. The same holds for a constructor
pattern that matches every field with such a pattern. A wildcard, variable,
lazy pattern or view pattern supplies no evidence for a field.

Give the branch's type environment a logical view of the existing Id. The
desugarer matches the original value and binds the same Id to the constructor
tree on success. See Note [Desugaring evaluated constructor aliases] in
GHC.HsToCore.Match. The whole-case check still requires a finite scrutinee.
-}

-------------
-- | Check a rewritten equation with its original source in the error context.
tcMatchWithColHookAndEnv
  :: (AnnoBody body)
  => (forall r. Int -> TcM r -> TcM r)
  -> (forall r. TcM r -> TcM r)
  -> TcMatchAltChecker body
  -> [ExpPatType]
  -> ExpRhoType
  -> Match GhcRn (LocatedA (body GhcRn))
  -> LMatch GhcRn (LocatedA (body GhcRn))
  -> TcM (LMatch GhcTc (LocatedA (body GhcTc)))
tcMatchWithColHookAndEnv col_hook wrap_grhss =
  tcMatchWithIndexAndEnv col_hook wrap_grhss Nothing Nothing

-- | Like 'tcMatchWithColHookAndEnv', also passing pre-allocated nominal proofs
-- for nested retained constructor fields.
-- See Note [Shared proofs for nested retained constructor fields].
tcMatchWithColHookAndProofs
  :: (AnnoBody body)
  => (forall r. Int -> TcM r -> TcM r)
  -> (forall r. TcM r -> TcM r)
  -> Maybe (NameEnv EvVar, TcRef [EvVar])
  -> TcMatchAltChecker body
  -> [ExpPatType]
  -> ExpRhoType
  -> Match GhcRn (LocatedA (body GhcRn))
  -> LMatch GhcRn (LocatedA (body GhcRn))
  -> TcM (LMatch GhcTc (LocatedA (body GhcTc)))
tcMatchWithColHookAndProofs col_hook wrap_grhss proofs =
  tcMatchWithIndexAndEnv col_hook wrap_grhss proofs Nothing

tcMatchWithIndex :: AnnoBody body
                 => Maybe ( Id
                          , TcCoercion -> LocatedA (body GhcTc) -> LocatedA (body GhcTc)
                          , EvVar -> GRHSs GhcRn (LocatedA (body GhcRn))
                            -> TcM (GRHSs GhcTc (LocatedA (body GhcTc)))
                            -> TcM (GRHSs GhcTc (LocatedA (body GhcTc))) )
                 -> TcMatchAltChecker body -> [ExpPatType] -> ExpRhoType
                 -> Match GhcRn (LocatedA (body GhcRn))
                 -> LMatch GhcRn (LocatedA (body GhcRn))
                 -> TcM (LMatch GhcTc (LocatedA (body GhcTc)))
tcMatchWithIndex = tcMatchWithIndexAndEnv (\_ act -> act) id Nothing

tcMatchWithIndexAndEnv :: AnnoBody body
                       => (forall r. Int -> TcM r -> TcM r)
                       -> (forall r. TcM r -> TcM r)
                       -> Maybe (NameEnv EvVar, TcRef [EvVar])
                       -> Maybe ( Id
                                , TcCoercion -> LocatedA (body GhcTc) -> LocatedA (body GhcTc)
                                , EvVar -> GRHSs GhcRn (LocatedA (body GhcRn))
                                  -> TcM (GRHSs GhcTc (LocatedA (body GhcTc)))
                                  -> TcM (GRHSs GhcTc (LocatedA (body GhcTc))) )
                       -> TcMatchAltChecker body -> [ExpPatType] -> ExpRhoType
                       -> Match GhcRn (LocatedA (body GhcRn))
                       -> LMatch GhcRn (LocatedA (body GhcRn))
                       -> TcM (LMatch GhcTc (LocatedA (body GhcTc)))
tcMatchWithIndexAndEnv col_hook wrap_grhss proofs index tc_body pat_tys rhs_ty source_match match
  = do { (L loc r) <- wrapLocMA (tc_match pat_tys rhs_ty) match
       ; return (L loc r) }
  where
    tc_match pat_tys rhs_ty
             (Match { m_ctxt = ctxt, m_pats = L l pats, m_grhss = grhss })
      = add_match_ctxt $
        do { (pats', grhss') <- case index of
               Nothing -> tcMatchPatsWithColHookAndProofs ctxt col_hook proofs pats pat_tys (wrap_grhss (tcGRHSs ctxt tc_body grhss rhs_ty))
               Just (scrutinee, wrap_rhs, wrap_proof) ->
                 tcMatchPatsWithIndex scrutinee ctxt pats pat_tys (wrap_grhss . check_grhss scrutinee wrap_rhs wrap_proof)

             -- NB: pats' are just the /value/ patterns
             -- See Note [tcMatchPats] in GHC.Tc.Gen.Pat

           ; return (Match { m_ext   = noExtField
                           , m_ctxt  = ctxt
                           , m_pats  = L l pats'
                           , m_grhss = grhss' }) }
      where
        -- For (\x -> e), tcExpr has already said "In the expression \x->e"
        --     so we don't want to add "In the lambda abstraction \x->e"
        -- But for \cases with many alternatives, it is helpful to say
        --     which particular alternative we are looking at
        check_grhss scrutinee wrap_rhs wrap_proof (Just proof)
          | Check ty <- rhs_ty
          = do { co0 <- tcRetainedIndexCoercion (TermVarTy scrutinee) (mkCoVarCo proof) ty
               ; co <- if isReflCo co0 || isFamFreeTy (pSnd (coercionKind co0))
                       then pure co0
                       else do { ct_loc <- getCtLocM PatCheckOrigin Nothing
                               ; Reduction fam_co _ <- runTcSEqualities (rewriteFamilyAxioms ct_loc (pSnd (coercionKind co0)))
                               ; pure (mkTransCo co0 fam_co) }
               ; let check_rhs body rhs = wrap_rhs co <$> tc_body body rhs
               ; wrap_proof proof grhss $
                   tcGRHSs ctxt check_rhs grhss (mkCheckExpType (pSnd (coercionKind co))) }
        check_grhss _ _ _ _ = tcGRHSs ctxt tc_body grhss rhs_ty

        add_match_ctxt thing_inside = case ctxt of
            LamAlt LamSingle -> thing_inside
            StmtCtxt (HsDoStmt{}) -> thing_inside -- this is an expanded do stmt
            RecUpd -> thing_inside -- record update is Expanded out so ignore it
            _          -> addErrCtxt (MatchInCtxt source_match) thing_inside

-------------
tcGRHSs :: AnnoBody body
        => HsMatchContextRn
        -> TcMatchAltChecker body
        -> GRHSs GhcRn (LocatedA (body GhcRn))
        -> ExpRhoType
        -> TcM (GRHSs GhcTc (LocatedA (body GhcTc)))
-- Notice that we pass in the full res_ty, so that we get
-- good inference from simple things like
--      f = \(x::forall a.a->a) -> <stuff>
-- We used to force it to be a monotype when there was more than one guard
-- but we don't need to do that any more
tcGRHSs ctxt tc_body (GRHSs _ grhss (L l binds)) res_ty
  = do  { (binds', grhss') <- tcLocalBinds binds $ do
                                       tcGRHSNE ctxt tc_body grhss res_ty
        ; return (GRHSs emptyComments grhss' (L l binds')) }

tcGRHSNE :: forall body. AnnoBody body
           => HsMatchContextRn -> TcMatchAltChecker body
           -> NonEmpty (LGRHS GhcRn (LocatedA (body GhcRn))) -> ExpRhoType
           -> TcM (NonEmpty (LGRHS GhcTc (LocatedA (body GhcTc))))
tcGRHSNE ctxt tc_body grhss res_ty
   = do { (usages, grhss') <- unzip <$> traverse (wrapLocSndMA tc_alt) grhss
        ; tcEmitBindingUsage $ supUEs usages
        ; return grhss' }
   where
     stmt_ctxt = PatGuard ctxt

     tc_alt :: GRHS GhcRn (LocatedA (body GhcRn))
            -> TcM (UsageEnv, GRHS GhcTc (LocatedA (body GhcTc)))
     tc_alt (GRHS _ guards rhs)
       = tcCollectingUsage $
         do  { (guards', rhs')
                   <- tcStmtsAndThen stmt_ctxt tcGuardStmt guards res_ty $
                      tc_body rhs
             ; return (GRHS noAnn guards' rhs') }

{-
************************************************************************
*                                                                      *
\subsection{@tcDoStmts@ typechecks a {\em list} of do statements}
*                                                                      *
************************************************************************
-}

tcDoStmts :: HsDoFlavour
          -> LocatedA [LStmt GhcRn (LHsExpr GhcRn)]
          -> ExpRhoType
          -> TcM (HsExpr GhcTc)          -- Returns a HsDo
tcDoStmts ListComp (L l stmts) res_ty
  = do  { res_ty <- expTypeToType res_ty
        ; (co, elt_ty) <- matchExpectedListTy res_ty
        ; let list_ty = mkListTy elt_ty
        ; stmts' <- tcStmts (HsDoStmt ListComp) (tcLcStmt listTyCon) stmts
                            (mkCheckExpType elt_ty)
        ; return $ mkHsWrapCo co (HsDo list_ty ListComp (L l stmts')) }

tcDoStmts MonadComp (L l stmts) res_ty
  = do  { stmts' <- tcStmts (HsDoStmt MonadComp) tcMcStmt stmts res_ty
        ; res_ty <- readExpType res_ty
        ; return (HsDo res_ty MonadComp (L l stmts')) }


tcDoStmts doExpr@(DoExpr _) (L l stmts) res_ty
  = do { stmts' <- tcStmts (HsDoStmt doExpr) tcDoStmt stmts res_ty
       ; res_ty <- readExpType res_ty
       ; return (HsDo res_ty doExpr (L l stmts')) }

-- NB: ghcistmts should fail, MDoExpr is handled by expansions
tcDoStmts ctxt _ _ = pprPanic "tcDoStmts" (pprHsDoFlavour ctxt)

tcBody :: LHsExpr GhcRn -> ExpRhoType -> TcM (LHsExpr GhcTc)
tcBody body res_ty
  = do  { traceTc "tcBody" (ppr res_ty)
        ; tcPolyLExpr body res_ty
        }

{-
************************************************************************
*                                                                      *
\subsection{tcStmts}
*                                                                      *
************************************************************************
-}

type TcExprStmtChecker = TcStmtChecker HsExpr ExpRhoType
type TcCmdStmtChecker  = TcStmtChecker HsCmd  TcRhoType

type TcStmtChecker body rho_type
  =  forall thing. HsStmtContextRn
                -> Stmt GhcRn (LocatedA (body GhcRn))
                -> rho_type                 -- Result type for comprehension
                -> (rho_type -> TcM thing)  -- Checker for what follows the stmt
                -> TcM (Stmt GhcTc (LocatedA (body GhcTc)), thing)

tcStmts :: (AnnoBody body) => HsStmtContextRn
        -> TcStmtChecker body rho_type   -- NB: higher-rank type
        -> [LStmt GhcRn (LocatedA (body GhcRn))]
        -> rho_type
        -> TcM [LStmt GhcTc (LocatedA (body GhcTc))]
tcStmts ctxt stmt_chk stmts res_ty
  = do { (stmts', _) <- tcStmtsAndThen ctxt stmt_chk stmts res_ty $
                        const (return ())
       ; return stmts' }

tcStmtsAndThen :: (AnnoBody body) => HsStmtContextRn
               -> TcStmtChecker body rho_type    -- NB: higher-rank type
               -> [LStmt GhcRn (LocatedA (body GhcRn))]
               -> rho_type
               -> (rho_type -> TcM thing)
               -> TcM ([LStmt GhcTc (LocatedA (body GhcTc))], thing)

-- Note the higher-rank type.  stmt_chk is applied at different
-- types in the equations for tcStmts

tcStmtsAndThen _ _ [] res_ty thing_inside
  = do  { thing <- thing_inside res_ty
        ; return ([], thing) }

-- LetStmts are handled uniformly, regardless of context
tcStmtsAndThen ctxt stmt_chk (L loc (LetStmt x (L l binds)) : stmts)
                                                             res_ty thing_inside
  = do  { (binds', (stmts',thing)) <- tcLocalBinds binds $
              tcStmtsAndThen ctxt stmt_chk stmts res_ty thing_inside
        ; return (L loc (LetStmt x (L l binds')) : stmts', thing) }

-- Don't set the error context for an ApplicativeStmt.  It ought to be
-- possible to do this with a popErrCtxt in the tcStmt case for
-- ApplicativeStmt, but it did something strange and broke a test (ado002).
tcStmtsAndThen ctxt stmt_chk (L loc stmt : stmts) res_ty thing_inside
  | XStmtLR ApplicativeStmt{} <- stmt
  = do  { (stmt', (stmts', thing)) <-
             stmt_chk ctxt stmt res_ty $ \ res_ty' ->
               tcStmtsAndThen ctxt stmt_chk stmts res_ty'  $
                 thing_inside
        ; return (L loc stmt' : stmts', thing) }

  -- For the vanilla case, handle the location-setting part
  | otherwise
  = do  { (stmt', (stmts', thing)) <-
                setSrcSpanA loc                             $
                addErrCtxt (StmtErrCtxt ctxt (L loc stmt))  $
                stmt_chk ctxt stmt res_ty                   $ \ res_ty' ->
                popErrCtxt                                  $
                tcStmtsAndThen ctxt stmt_chk stmts res_ty'  $
                thing_inside
        ; return (L loc stmt' : stmts', thing) }

---------------------------------------------------
--              Pattern guards
---------------------------------------------------

tcGuardStmt :: TcExprStmtChecker
tcGuardStmt _ (BodyStmt _ guard _ _) res_ty thing_inside
  = do  { guard' <- tcScalingUsage ManyTy $ tcCheckMonoExpr guard boolTy
          -- Scale the guard to Many (see #19120 and #19193)
        ; thing  <- thing_inside res_ty
        ; return (BodyStmt boolTy guard' noSyntaxExpr noSyntaxExpr, thing) }

tcGuardStmt ctxt (BindStmt _ pat rhs) res_ty thing_inside
  = do  { -- The Many on the next line and the unrestricted on the line after
          -- are linked. These must be the same multiplicity. Consider
          --   x <- rhs -> u
          --
          -- The multiplicity of x in u must be the same as the multiplicity at
          -- which the rhs has been consumed. When solving #18738, we want these
          -- two multiplicity to still be the same.
          (rhs', rhs_ty) <- tcScalingUsage ManyTy $
                            tcInferRhoFRRNC FRRBindStmtGuard rhs
                                   -- Stmt has a context already
        ; (pat', thing)  <- tcCheckPat_O (StmtCtxt ctxt) (lexprCtOrigin rhs)
                                         pat (unrestricted rhs_ty) $
                            thing_inside res_ty
        ; return (mkTcBindStmt pat' rhs', thing) }

tcGuardStmt _ stmt _ _
  = pprPanic "tcGuardStmt: unexpected Stmt" (ppr stmt)


---------------------------------------------------
--           List comprehensions
--               (no rebindable syntax)
---------------------------------------------------

-- Dealt with separately, rather than by tcMcStmt, because
--   a) We have special desugaring rules for list comprehensions,
--      which avoid creating intermediate lists.  They in turn
--      assume that the bind/return operations are the regular
--      polymorphic ones, and in particular don't have any
--      coercion matching stuff in them.  It's hard to avoid the
--      potential for non-trivial coercions in tcMcStmt

{-
Note [List comprehension isn't linear]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The usefulness of list comprehension in conjunction with linear types is dubious.
After all, statements are made to be run many times, for instance in

[u | y <- [0,1], stmts]

both u and stmts are going to be run several times.

In principle, though, there are some positions in a monad comprehension
expressions which could be considered linear. We could try and make it so that
these positions are considered linear by the typechecker, but in practice the
desugarer doesn't take enough care to ensure that these are indeed desugared to
linear sites. We tried in the past, and it turned out that we'd miss a
desugaring corner case (#25772).

Until there's a demand for this very specific improvement, let's instead be
conservative, and consider list comprehension to be completely non-linear.

Here are the case where list comprehension could be linear, together with the
known challenges.

(LCL1) [ y | () <- xs, y <- [0,1]] could be linear in `xs`.
But, the way the desugaring works, we get something like

case xs of
  () : xs ' -> letrec next_stmt = … xs' …

In the current typing rules for letrec in Core, next_stmt is necessarily of
multiplicity Many and so is every free variable, including xs'. Which, in turns,
requires xs to be of multiplicity Many.

Rodrigo Mesquita worked out, in his master thesis, how to make letrecs having
non-Many multiplicities. But it's a fair bit of work to implement.

Since nobody actually cares about [ y | () <- xs, y <- [0,1]] being linear, then
we just conservatively make it unrestricted instead.

If we're to change that, we have to be careful that [ y | _ <- xs, y <- [0,1]]
isn't linear in `xs` since the elements of `xs` are ignored. So we'd still have
to call `tcScalingUsage` on `xs` in `tcLcStmt`, we'd just have to create a fresh
multiplicity variable. We'd also use the same multiplicity variable in the call
to `tcCheckPat` instead of `unrestricted`.

(LCL2) [ y | b, y <- [0,1]] could be linear in `b`. This actually works fine
with -O0 (as far as anybody knows), but -O and higher desugar list comprehension
using the `build` combinator (this was the cause of #25772). But `build` isn't
defined to be linear. The consequences of making `build` linear are
unknown. It's not worth trying until a real need arises.

(LCL3) [ x | ] could be linear in x. But it's unclear why anybody would want to
write this instead of [ x ]. Besides, this syntax is currently rejected by the
parser. The `build` obstacle of (LCL2) applies here too.
-}

tcLcStmt :: TyCon       -- The list type constructor ([])
         -> TcExprStmtChecker

tcLcStmt _ _ (LastStmt x body noret _) elt_ty thing_inside
  = do { -- see (LCL3) in Note [List comprehension isn't linear]
         body' <- tcScalingUsage ManyTy $ tcMonoLExprNC body elt_ty
       ; thing <- thing_inside (panic "tcLcStmt: thing_inside")
       ; return (LastStmt x body' noret noSyntaxExpr, thing) }

-- A generator, pat <- rhs
tcLcStmt m_tc ctxt (BindStmt _ pat rhs) elt_ty thing_inside
 = do   { pat_ty <- newFlexiTyVarTy liftedTypeKind
          -- see (LCL1) in Note [List comprehension isn't linear]
        ; rhs'   <- tcScalingUsage ManyTy $ tcCheckMonoExpr rhs (mkTyConApp m_tc [pat_ty])
        ; (pat', thing)  <- tcCheckPat (StmtCtxt ctxt) pat (unrestricted pat_ty) $
                            tcScalingUsage ManyTy $
                            thing_inside elt_ty
        ; return (mkTcBindStmt pat' rhs', thing) }

-- A boolean guard
tcLcStmt _ _ (BodyStmt _ rhs _ _) elt_ty thing_inside
  = do  { -- Regarding the `tcScalingUsage ManyTy` on the `rhs`,
          -- see (LCL2) in Note [List comprehension isn't linear]
          rhs'  <- tcScalingUsage ManyTy $ tcCheckMonoExpr rhs boolTy
        ; thing <- tcScalingUsage ManyTy $ thing_inside elt_ty
        ; return (BodyStmt boolTy rhs' noSyntaxExpr noSyntaxExpr, thing) }

-- ParStmt: See notes with tcMcStmt and Note [Scoping in parallel list comprehensions]
tcLcStmt m_tc ctxt (ParStmt _ bndr_stmts_s _ _) elt_ty thing_inside
  = tcScalingUsage ManyTy $ -- parallel list comprehension never desugars to something linear.
    do  { env <- getLocalRdrEnv
        ; (pairs', thing) <- loop env [] bndr_stmts_s
        ; return (ParStmt unitTy pairs' noExpr noSyntaxExpr, thing) }
  where
    loop
     :: LocalRdrEnv -> [Name] -> NonEmpty (ParStmtBlock GhcRn GhcRn)
     -> TcM (NonEmpty (ParStmtBlock GhcTc GhcTc), _)
    -- Invariant: on entry to `loop`, the LocalRdrEnv is set to
    --            origEnv, the LocalRdrEnv for the entire comprehension
    loop origEnv priorBinds (ParStmtBlock x stmts names _ :| pairs)
      = do { (stmts', (ids, pairs', thing))
                <- tcStmtsAndThen ctxt (tcLcStmt m_tc) stmts elt_ty $ \ _elt_ty' ->
                   do { ids <- tcLookupLocalIds names
                      ; (pairs', thing) <- setLocalRdrEnv origEnv $
                            loop1 origEnv (names ++ priorBinds) pairs
                      ; return (ids, pairs', thing) }
           ; return ( ParStmtBlock x stmts' ids noSyntaxExpr :| pairs', thing ) }

    loop1
     :: LocalRdrEnv -> [Name] -> [ParStmtBlock GhcRn GhcRn]
     -> TcM ([ParStmtBlock GhcTc GhcTc], _)
    -- matching in the branches
    loop1 _ binds [] = [ ([], a) | a <- bindLocalNames binds (thing_inside elt_ty) ]
    loop1 env binds (x:xs) = [ (toList ys, a) | (ys, a) <- loop env binds (x:|xs) ]

tcLcStmt m_tc ctxt (TransStmt { trS_form = form, trS_stmts = stmts
                              , trS_bndrs =  bindersMap
                              , trS_by = by, trS_using = using }) elt_ty thing_inside
  = tcScalingUsage ManyTy $ -- Transform statements are too complex: just make everything multiplicity Many
    do { let (bndr_names, n_bndr_names) = unzip bindersMap
             unused_ty = pprPanic "tcLcStmt: inner ty" (ppr bindersMap)
             -- The inner 'stmts' lack a LastStmt, so the element type
             --  passed in to tcStmtsAndThen is never looked at
       ; (stmts', (bndr_ids, by'))
            <- tcStmtsAndThen (TransStmtCtxt ctxt) (tcLcStmt m_tc) stmts unused_ty $ \_ -> do
               { by' <- traverse tcInferRho by
               ; bndr_ids <- tcLookupLocalIds bndr_names
               ; return (bndr_ids, by') }

       ; let m_app ty = mkTyConApp m_tc [ty]

       --------------- Typecheck the 'using' function -------------
       -- using :: ((a,b,c)->t) -> m (a,b,c) -> m (a,b,c)       (ThenForm)
       --       :: ((a,b,c)->t) -> m (a,b,c) -> m (m (a,b,c)))  (GroupForm)

         -- n_app :: Type -> Type   -- Wraps a 'ty' into '[ty]' for GroupForm
       ; let n_app = case form of
                       ThenForm -> (\ty -> ty)
                       _        -> m_app

             by_arrow :: Type -> Type     -- Wraps 'ty' to '(a->t) -> ty' if the By is present
             by_arrow = case by' of
                          Nothing       -> \ty -> ty
                          Just (_,e_ty) -> \ty -> (alphaTy `mkVisFunTyManyU` e_ty) `mkVisFunTyManyU` ty

             tup_ty        = mkBigCoreVarTupTy bndr_ids
             poly_arg_ty   = m_app alphaTy
             poly_res_ty   = m_app (n_app alphaTy)
             using_poly_ty = mkInfForAllTy unmatchableDataConTy alphaTyVar $
                             by_arrow $
                             poly_arg_ty `mkVisFunTyManyU` poly_res_ty

       ; using' <- tcCheckPolyExpr using using_poly_ty
       ; let final_using = fmap (mkHsWrap (WpTyApp tup_ty)) using'

             -- 'stmts' returns a result of type (m1_ty tuple_ty),
             -- typically something like [(Int,Bool,Int)]
             -- We don't know what tuple_ty is yet, so we use a variable
       ; let mk_n_bndr :: Name -> TcId -> TcId
             mk_n_bndr n_bndr_name bndr_id = mkLocalId n_bndr_name ManyTy (n_app (idType bndr_id))

             -- Ensure that every old binder of type `b` is linked up with its
             -- new binder which should have type `n b`
             -- See Note [TransStmt binder map] in GHC.Hs.Expr
             n_bndr_ids  = zipWith mk_n_bndr n_bndr_names bndr_ids
             bindersMap' = bndr_ids `zip` n_bndr_ids

       -- Type check the thing in the environment with
       -- these new binders and return the result
       ; thing <- tcExtendIdEnv n_bndr_ids (thing_inside elt_ty)

       ; return (TransStmt { trS_stmts = stmts', trS_bndrs = bindersMap'
                           , trS_by = fmap fst by', trS_using = final_using
                           , trS_ret = noSyntaxExpr
                           , trS_bind = noSyntaxExpr
                           , trS_fmap = noExpr
                           , trS_ext = unitTy
                           , trS_form = form }, thing) }

tcLcStmt _ _ stmt _ _
  = pprPanic "tcLcStmt: unexpected Stmt" (ppr stmt)


---------------------------------------------------
--           Monad comprehensions
--        (supports rebindable syntax)
---------------------------------------------------

tcMcStmt :: TcExprStmtChecker

tcMcStmt _ (LastStmt x body noret return_op) res_ty thing_inside
  = do  { (body', return_op')
            <- tcSyntaxOp MCompOrigin return_op [SynRho] res_ty $
               \ [a_ty] [mult]->
               tcScalingUsage mult $ tcCheckMonoExprNC body a_ty
        ; thing      <- thing_inside (panic "tcMcStmt: thing_inside")
        ; return (LastStmt x body' noret return_op', thing) }

-- Generators for monad comprehensions ( pat <- rhs )
--
--   [ body | q <- gen ]  ->  gen :: m a
--                            q   ::   a
--

tcMcStmt ctxt (BindStmt xbsrn pat rhs) res_ty thing_inside
           -- (>>=) :: rhs_ty -> (pat_ty -> new_res_ty) -> res_ty
  = do  { ((rhs_ty, rhs', pat_mult, pat', thing, new_res_ty), bind_op')
            <- tcSyntaxOp MCompOrigin (xbsrn_bindOp xbsrn)
                          [SynRho, SynFun SynAny SynRho] res_ty $
               \ [rhs_ty, pat_ty, new_res_ty] [rhs_mult, fun_mult, pat_mult] ->
               do { rhs' <- tcScalingUsage rhs_mult $ tcCheckMonoExprNC rhs rhs_ty
                  ; (pat', thing) <- tcScalingUsage fun_mult $ tcCheckPat (StmtCtxt ctxt) pat (Scaled pat_mult pat_ty) $
                                     thing_inside (mkCheckExpType new_res_ty)
                  ; return (rhs_ty, rhs', pat_mult, pat', thing, new_res_ty) }

        ; hasFixedRuntimeRep_syntactic (FRRBindStmt MonadComprehension) rhs_ty

        -- If (but only if) the pattern can fail, typecheck the 'fail' operator
        ; fail_op' <- fmap join . forM (xbsrn_failOp xbsrn) $ \fail ->
            tcMonadFailOp (MCompPatOrigin pat) pat' fail new_res_ty

        ; let xbstc = XBindStmtTc
                { xbstc_bindOp = bind_op'
                , xbstc_boundResultType = new_res_ty
                , xbstc_boundResultMult = pat_mult
                , xbstc_failOp = fail_op'
                }
        ; return (BindStmt xbstc pat' rhs', thing) }

-- Boolean expressions.
--
--   [ body | stmts, expr ]  ->  expr :: m Bool
--
tcMcStmt _ (BodyStmt _ rhs then_op guard_op) res_ty thing_inside
  = do  { -- Deal with rebindable syntax:
          --    guard_op :: test_ty -> rhs_ty
          --    then_op  :: rhs_ty -> new_res_ty -> res_ty
          -- Where test_ty is, for example, Bool
        ; ((thing, rhs', rhs_ty, new_res_ty, test_ty, guard_op'), then_op')
            <- tcSyntaxOp MCompOrigin then_op [SynRho, SynRho] res_ty $
               \ [rhs_ty, new_res_ty] [rhs_mult, fun_mult] ->
               do { ((rhs', test_ty), guard_op')
                      <- tcScalingUsage rhs_mult $
                         tcSyntaxOp MCompOrigin guard_op [SynAny]
                                    (mkCheckExpType rhs_ty) $
                         \ [test_ty] [test_mult] -> do
                           rhs' <- tcScalingUsage test_mult $ tcCheckMonoExpr rhs test_ty
                           return $ (rhs', test_ty)
                  ; thing <- tcScalingUsage fun_mult $ thing_inside (mkCheckExpType new_res_ty)
                  ; return (thing, rhs', rhs_ty, new_res_ty, test_ty, guard_op') }

        ; hasFixedRuntimeRep_syntactic FRRBodyStmtGuard test_ty
        ; hasFixedRuntimeRep_syntactic (FRRBodyStmt MonadComprehension 1) rhs_ty
        ; hasFixedRuntimeRep_syntactic (FRRBodyStmt MonadComprehension 2) new_res_ty

        ; return (BodyStmt rhs_ty rhs' then_op' guard_op', thing) }

-- Grouping statements
--
--   [ body | stmts, then group by e using f ]
--     ->  e :: t
--         f :: forall a. (a -> t) -> m a -> m (m a)
--   [ body | stmts, then group using f ]
--     ->  f :: forall a. m a -> m (m a)

-- We type [ body | (stmts, group by e using f), ... ]
--     f <optional by> [ (a,b,c) | stmts ] >>= \(a,b,c) -> ...body....
--
-- We type the functions as follows:
--     f <optional by> :: m1 (a,b,c) -> m2 (a,b,c)              (ThenForm)
--                     :: m1 (a,b,c) -> m2 (n (a,b,c))          (GroupForm)
--     (>>=) :: m2 (a,b,c)     -> ((a,b,c)   -> res) -> res     (ThenForm)
--           :: m2 (n (a,b,c)) -> (n (a,b,c) -> res) -> res     (GroupForm)
--
tcMcStmt ctxt (TransStmt { trS_stmts = stmts, trS_bndrs = bindersMap
                         , trS_by = by, trS_using = using, trS_form = form
                         , trS_ret = return_op, trS_bind = bind_op
                         , trS_fmap = fmap_op }) res_ty thing_inside
  = do { m1_ty   <- newFlexiTyVarTy typeToTypeKind
       ; m2_ty   <- newFlexiTyVarTy typeToTypeKind
       ; tup_ty  <- newFlexiTyVarTy liftedTypeKind
       ; by_e_ty <- newFlexiTyVarTy liftedTypeKind  -- The type of the 'by' expression (if any)

         -- n_app :: Type -> Type   -- Wraps a 'ty' into '(n ty)' for GroupForm
       ; n_app <- case form of
                    ThenForm -> return (\ty -> ty)
                    _        -> do { n_ty <- newFlexiTyVarTy typeToTypeKind
                                   ; return (n_ty `mkAppTy`) }
       ; let by_arrow :: Type -> Type
             -- (by_arrow res) produces ((alpha->e_ty) -> res)     ('by' present)
             --                          or res                    ('by' absent)
             by_arrow = case by of
                          Nothing -> \res -> res
                          Just {} -> \res -> (alphaTy `mkVisFunTyManyU` by_e_ty) `mkVisFunTyManyU` res

             poly_arg_ty  = m1_ty `mkAppTy` alphaTy
             using_arg_ty = m1_ty `mkAppTy` tup_ty
             poly_res_ty  = m2_ty `mkAppTy` n_app alphaTy
             using_res_ty = m2_ty `mkAppTy` n_app tup_ty
             using_poly_ty = mkInfForAllTy unmatchableDataConTy alphaTyVar $
                             by_arrow $
                             poly_arg_ty `mkVisFunTyManyU` poly_res_ty

             -- 'stmts' returns a result of type (m1_ty tuple_ty),
             -- typically something like [(Int,Bool,Int)]
             -- We don't know what tuple_ty is yet, so we use a variable
       ; let (bndr_names, n_bndr_names) = unzip bindersMap
       ; (stmts', (bndr_ids, by', return_op')) <-
            tcStmtsAndThen (TransStmtCtxt ctxt) tcMcStmt stmts
                           (mkCheckExpType using_arg_ty) $ \res_ty' -> do
                { by' <- case by of
                           Nothing -> return Nothing
                           Just e  -> do { e' <- tcCheckMonoExpr e by_e_ty
                                         ; return (Just e') }

                -- Find the Ids (and hence types) of all old binders
                ; bndr_ids <- tcLookupLocalIds bndr_names

                -- 'return' is only used for the binders, so we know its type.
                --   return :: (a,b,c,..) -> m (a,b,c,..)
                ; (_, return_op') <- tcSyntaxOp MCompOrigin return_op
                                       [synKnownType (mkBigCoreVarTupTy bndr_ids)]
                                       res_ty' $ \ _ _ -> return ()

                ; return (bndr_ids, by', return_op') }

       --------------- Typecheck the 'bind' function -------------
       -- (>>=) :: m2 (n (a,b,c)) -> ( n (a,b,c) -> new_res_ty ) -> res_ty
       ; new_res_ty <- newFlexiTyVarTy liftedTypeKind
       ; (_, bind_op')  <- tcSyntaxOp MCompOrigin bind_op
                             [ synKnownType using_res_ty
                             , synKnownType (n_app tup_ty `mkVisFunTyManyU` new_res_ty) ]
                             res_ty $ \ _ _ -> return ()

       --------------- Typecheck the 'fmap' function -------------
       ; fmap_op' <- case form of
                       ThenForm -> return noExpr
                       _ -> fmap unLoc . tcCheckPolyExpr (noLocA fmap_op) $
                            mkInfForAllTy unmatchableDataConTy alphaTyVar $
                            mkInfForAllTy unmatchableDataConTy betaTyVar  $
                            (alphaTy `mkVisFunTyManyU` betaTy)
                            `mkVisFunTyManyU` (n_app alphaTy)
                            `mkVisFunTyManyU` (n_app betaTy)

       --------------- Typecheck the 'using' function -------------
       -- using :: ((a,b,c)->t) -> m1 (a,b,c) -> m2 (n (a,b,c))

       ; using' <- tcCheckPolyExpr using using_poly_ty
       ; let final_using = fmap (mkHsWrap (WpTyApp tup_ty)) using'

       --------------- Building the bindersMap ----------------
       ; let mk_n_bndr :: Name -> TcId -> TcId
             mk_n_bndr n_bndr_name bndr_id = mkLocalId n_bndr_name ManyTy (n_app (idType bndr_id))

             -- Ensure that every old binder of type `b` is linked up with its
             -- new binder which should have type `n b`
             -- See Note [TransStmt binder map] in GHC.Hs.Expr
             n_bndr_ids = zipWithEqual mk_n_bndr n_bndr_names bndr_ids
             bindersMap' = bndr_ids `zip` n_bndr_ids

       -- Type check the thing in the environment with
       -- these new binders and return the result
       ; thing <- tcExtendIdEnv n_bndr_ids $
                  thing_inside (mkCheckExpType new_res_ty)

       ; return (TransStmt { trS_stmts = stmts', trS_bndrs = bindersMap'
                           , trS_by = by', trS_using = final_using
                           , trS_ret = return_op', trS_bind = bind_op'
                           , trS_ext = n_app tup_ty
                           , trS_fmap = fmap_op', trS_form = form }, thing) }

-- A parallel set of comprehensions
--      [ (g x, h x) | ... ; let g v = ...
--                   | ... ; let h v = ... ]
--
-- It's possible that g,h are overloaded, so we need to feed the LIE from the
-- (g x, h x) up through both lots of bindings (so we get the bindLocalMethods).
-- Similarly if we had an existential pattern match:
--
--      data T = forall a. Show a => C a
--
--      [ (show x, show y) | ... ; C x <- ...
--                         | ... ; C y <- ... ]
--
-- Then we need the LIE from (show x, show y) to be simplified against
-- the bindings for x and y.
--
-- It's difficult to do this in parallel, so we rely on the renamer to
-- ensure that g,h and x,y don't duplicate, and simply grow the environment.
-- So the binders of the first parallel group will be in scope in the second
-- group.  But that's fine; there's no shadowing to worry about.
--
-- Note: The `mzip` function will get typechecked via:
--
--   ParStmt [st1::t1, st2::t2, st3::t3]
--
--   mzip :: m st1
--        -> (m st2 -> m st3 -> m (st2, st3))   -- recursive call
--        -> m (st1, (st2, st3))
--
tcMcStmt ctxt (ParStmt _ bndr_stmts_s mzip_op bind_op) res_ty thing_inside
  = do { m_ty   <- newFlexiTyVarTy typeToTypeKind

       ; let mzip_ty  = mkInfForAllTys [(unmatchableDataConTy,tv) | tv <- [alphaTyVar, betaTyVar]] $
                        (m_ty `mkAppTy` alphaTy)
                        `mkVisFunTyManyU`
                        (m_ty `mkAppTy` betaTy)
                        `mkVisFunTyManyU`
                        (m_ty `mkAppTy` mkBoxedTupleTy [alphaTy, betaTy])
       ; mzip_op' <- unLoc `fmap` tcCheckPolyExpr (noLocA mzip_op) mzip_ty

        -- type dummies since we don't know all binder types yet.
       ; tup_tys_and_bndr_stmts_s <- traverse (\ bndr_stmts@(ParStmtBlock _ _ names _) ->
           [ (tup_tys, bndr_stmts)
           | tup_tys <- mkBigCoreTupTy <$> traverse (newOpenFlexiFRRTyVarTy . FRRBinder) names ]) bndr_stmts_s

       -- Typecheck bind:
       ; let tuple_ty = mk_tuple_ty (NE.map fst tup_tys_and_bndr_stmts_s)

       ; (((blocks', thing), inner_res_ty), bind_op')
           <- tcSyntaxOp MCompOrigin bind_op
                         [ synKnownType (m_ty `mkAppTy` tuple_ty)
                         , SynFun (synKnownType tuple_ty) SynRho ] res_ty $
              \ [inner_res_ty] _ ->
              do { stuff <- loop m_ty (mkCheckExpType inner_res_ty) tup_tys_and_bndr_stmts_s
                 ; return (stuff, inner_res_ty) }

       ; return (ParStmt inner_res_ty blocks' mzip_op' bind_op', thing) }

  where
    mk_tuple_ty tys = foldr1 (\tn tm -> mkBoxedTupleTy [tn, tm]) tys

    loop
     :: Type -> ExpRhoType -> NonEmpty (Type, ParStmtBlock GhcRn GhcRn)
     -> TcM (NonEmpty (ParStmtBlock GhcTc GhcTc), _)
    loop m_ty inner_res_ty ((tup_ty_in, ParStmtBlock x stmts names return_op) :| xs)
      = do { let m_tup_ty = m_ty `mkAppTy` tup_ty_in
           ; (stmts', (ids, return_op', pairs', thing))
                <- tcStmtsAndThen ctxt tcMcStmt stmts (mkCheckExpType m_tup_ty) $
                   \m_tup_ty' ->
                   do { ids <- tcLookupLocalIds names
                      ; let tup_ty = mkBigCoreVarTupTy ids
                      ; (_, return_op') <-
                          tcSyntaxOp MCompOrigin return_op
                                     [synKnownType tup_ty] m_tup_ty' $
                                     \ _ _ -> return ()
                      ; (pairs', thing) <- loop1 m_ty inner_res_ty xs
                      ; return (ids, return_op', pairs', thing) }
           ; return (ParStmtBlock x stmts' ids return_op' :| pairs', thing) }

    loop1
     :: Type -> ExpRhoType -> [(Type, ParStmtBlock GhcRn GhcRn)]
     -> TcM ([ParStmtBlock GhcTc GhcTc], _)
    -- matching in the branches
    loop1 _ r [] = [ ([], a) | a <- thing_inside r ]
    loop1 m r (x:xs) = [ (toList ys, a) | (ys, a) <- loop m r (x:|xs) ]

tcMcStmt _ stmt _ _
  = pprPanic "tcMcStmt: unexpected Stmt" (ppr stmt)


---------------------------------------------------
--           Do-notation
--        (supports rebindable syntax)
---------------------------------------------------

tcDoStmt :: TcExprStmtChecker

tcDoStmt _ (LastStmt x body noret _) res_ty thing_inside
  = do { body' <- tcMonoLExprNC body res_ty
       ; thing <- thing_inside (panic "tcDoStmt: thing_inside")
       ; return (LastStmt x body' noret noSyntaxExpr, thing) }
tcDoStmt ctxt (BindStmt xbsrn pat rhs) res_ty thing_inside
  = do  {       -- Deal with rebindable syntax:
                --       (>>=) :: rhs_ty ->_rhs_mult (pat_ty ->_pat_mult new_res_ty) ->_fun_mult res_ty
                -- This level of generality is needed for using do-notation
                -- in full generality; see #1537

          ((rhs_ty, rhs', pat_mult, pat', new_res_ty, thing), bind_op')
            <- tcSyntaxOp DoStmtOrigin (xbsrn_bindOp xbsrn) [SynRho, SynFun SynAny SynRho] res_ty $
                \ [rhs_ty, pat_ty, new_res_ty] [rhs_mult,fun_mult,pat_mult] ->
                do { rhs' <-tcScalingUsage rhs_mult $ tcCheckMonoExprNC rhs rhs_ty
                   ; (pat', thing) <- tcScalingUsage fun_mult $ tcCheckPat (StmtCtxt ctxt) pat (Scaled pat_mult pat_ty) $
                                      thing_inside (mkCheckExpType new_res_ty)
                   ; return (rhs_ty, rhs', pat_mult, pat', new_res_ty, thing) }

        ; hasFixedRuntimeRep_syntactic (FRRBindStmt DoNotation) rhs_ty

        -- If (but only if) the pattern can fail, typecheck the 'fail' operator
        ; fail_op' <- fmap join . forM (xbsrn_failOp xbsrn) $ \fail ->
            tcMonadFailOp (DoPatOrigin pat) pat' fail new_res_ty
        ; let xbstc = XBindStmtTc
                { xbstc_bindOp = bind_op'
                , xbstc_boundResultType = new_res_ty
                , xbstc_boundResultMult = pat_mult
                , xbstc_failOp = fail_op'
                }
        ; return (BindStmt xbstc pat' rhs', thing) }

tcDoStmt _ (BodyStmt _ rhs then_op _) res_ty thing_inside
  = do  {       -- Deal with rebindable syntax;
                --   (>>) :: rhs_ty -> new_res_ty -> res_ty
        ; ((rhs', rhs_ty, new_res_ty, thing), then_op')
            <- tcSyntaxOp DoStmtOrigin then_op [SynRho, SynRho] res_ty $
               \ [rhs_ty, new_res_ty] [rhs_mult,fun_mult] ->
               do { rhs' <- tcScalingUsage rhs_mult $ tcCheckMonoExprNC rhs rhs_ty
                  ; thing <- tcScalingUsage fun_mult $ thing_inside (mkCheckExpType new_res_ty)
                  ; return (rhs', rhs_ty, new_res_ty, thing) }
        ; hasFixedRuntimeRep_syntactic (FRRBodyStmt DoNotation 1) rhs_ty
        ; hasFixedRuntimeRep_syntactic (FRRBodyStmt DoNotation 2) new_res_ty
        ; return (BodyStmt rhs_ty rhs' then_op' noSyntaxExpr, thing) }
tcDoStmt ctxt (RecStmt { recS_stmts = L l stmts, recS_later_ids = later_names
                       , recS_rec_ids = rec_names, recS_ret_fn = ret_op
                       , recS_mfix_fn = mfix_op, recS_bind_fn = bind_op })
         res_ty thing_inside
  = do  { let tup_names = rec_names ++ filterOut (`elem` rec_names) later_names
        ; tup_elt_tys <- mapM (newOpenFlexiFRRTyVarTy . FRRBinder) tup_names
        ; let tup_ids = zipWith (\n t -> mkLocalId n ManyTy t) tup_names tup_elt_tys
                -- Many because it's a recursive definition
              tup_ty  = mkBigCoreTupTy tup_elt_tys

        ; tcExtendIdEnv tup_ids $ do
        { ((stmts', (ret_op', tup_rets)), stmts_ty)
                <- runInferRho $ \ exp_ty ->
                   tcStmtsAndThen ctxt tcDoStmt stmts exp_ty $ \ inner_res_ty ->
                   do { tup_rets <- zipWithM tcCheckId tup_names
                                      (map mkCheckExpType tup_elt_tys)
                             -- Unify the types of the "final" Ids (which may
                             -- be polymorphic) with those of "knot-tied" Ids
                      ; (_, ret_op')
                          <- tcSyntaxOp DoStmtOrigin ret_op [synKnownType tup_ty]
                                        inner_res_ty $ \_ _ -> return ()
                      ; return (ret_op', tup_rets) }

        ; ((_, mfix_op'), mfix_res_ty)
            <- runInferRho $ \ exp_ty ->
               tcSyntaxOp DoStmtOrigin mfix_op
                          [synKnownType (mkVisFunTyManyU tup_ty stmts_ty)] exp_ty $
               \ _ _ -> return ()

        ; ((thing, new_res_ty), bind_op')
            <- tcSyntaxOp DoStmtOrigin bind_op
                          [ synKnownType mfix_res_ty
                          , SynFun (synKnownType tup_ty) SynRho ]
                          res_ty $
               \ [new_res_ty] _ ->
               do { thing <- thing_inside (mkCheckExpType new_res_ty)
                  ; return (thing, new_res_ty) }

        ; let rec_ids = takeList rec_names tup_ids
        ; later_ids <- tcLookupLocalIds later_names
        ; traceTc "tcdo" $ vcat [ppr rec_ids <+> ppr (map idType rec_ids),
                                 ppr later_ids <+> ppr (map idType later_ids)]
        ; return (RecStmt { recS_stmts = L l stmts', recS_later_ids = later_ids
                          , recS_rec_ids = rec_ids, recS_ret_fn = ret_op'
                          , recS_mfix_fn = mfix_op', recS_bind_fn = bind_op'
                          , recS_ext = RecStmtTc
                            { recS_bind_ty = new_res_ty
                            , recS_later_rets = []
                            , recS_rec_rets = tup_rets
                            , recS_ret_ty = stmts_ty} }, thing)
        }}

tcDoStmt ctxt (XStmtLR (ApplicativeStmt _ pairs mb_join)) res_ty thing_inside
  = do  { let tc_app_stmts ty = tcApplicativeStmts ctxt pairs ty $
                                thing_inside . mkCheckExpType
        ; ((pairs', body_ty, thing), mb_join') <- case mb_join of
            Nothing -> (, Nothing) <$> tc_app_stmts res_ty
            Just join_op ->
              second Just <$>
              (tcSyntaxOp DoStmtOrigin join_op [SynRho] res_ty $
               \ [rhs_ty] [rhs_mult] -> tcScalingUsage rhs_mult $ tc_app_stmts (mkCheckExpType rhs_ty))

        ; return (XStmtLR $ ApplicativeStmt body_ty pairs' mb_join', thing) }

tcDoStmt _ stmt _ _
  = pprPanic "tcDoStmt: unexpected Stmt" (ppr stmt)



---------------------------------------------------
-- MonadFail Proposal warnings
---------------------------------------------------

-- The idea behind issuing MonadFail warnings is that we add them whenever a
-- failable pattern is encountered. However, instead of throwing a type error
-- when the constraint cannot be satisfied, we only issue a warning in
-- "GHC.Tc.Errors".

tcMonadFailOp :: CtOrigin
              -> LPat GhcTc
              -> SyntaxExpr GhcRn    -- The fail op
              -> TcType              -- Type of the whole do-expression
              -> TcRn (FailOperator GhcTc)  -- Typechecked fail op
-- Get a 'fail' operator expression, to use if the pattern match fails.
-- This won't be used in cases where we've already determined the pattern
-- match can't fail (so the fail op is Nothing), however, it seems that the
-- isIrrefutableHsPat test is still required here for some reason I haven't
-- yet determined.
tcMonadFailOp orig pat fail_op res_ty = do
    is_strict <- xoptM LangExt.Strict
    comps <- getCompleteMatchesTcM
    if isIrrefutableHsPat is_strict (irrefutableConLikeTc comps) pat
      then return Nothing
      else Just . snd <$> (tcSyntaxOp orig fail_op [synKnownType stringTy]
                            (mkCheckExpType res_ty) $ \_ _ -> return ())

{-
Note [Treat rebindable syntax first]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
When typechecking
        do { bar; ... } :: IO ()
we want to typecheck 'bar' in the knowledge that it should be an IO thing,
pushing info from the context into the RHS.  To do this, we check the
rebindable syntax first, and push that information into (tcLExprNC rhs).
Otherwise the error shows up when checking the rebindable syntax, and
the expected/inferred stuff is back to front (see #3613).

Note [typechecking ApplicativeStmt]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
join ((\pat1 ... patn -> body) <$> e1 <*> ... <*> en)

fresh type variables:
   pat_ty_1..pat_ty_n
   exp_ty_1..exp_ty_n
   t_1..t_(n-1)

body  :: body_ty
(\pat1 ... patn -> body) :: pat_ty_1 -> ... -> pat_ty_n -> body_ty
pat_i :: pat_ty_i
e_i   :: exp_ty_i
<$>   :: (pat_ty_1 -> ... -> pat_ty_n -> body_ty) -> exp_ty_1 -> t_1
<*>_i :: t_(i-1) -> exp_ty_i -> t_i
join :: tn -> res_ty

Note [Scoping in parallel list comprehensions]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
In a parallel list comprehension like [ ebody | a <- blah1; e1 | b <- blah2; e2 ]
we want to ensure that in the lexical environment, tcl_rdr :: LocalRdrEnv, we have
  * 'a' in scope in e1, but not 'b'
  * 'b' in scope in e2, but not 'a'
  * Both in scope in ebody
We don't want too /many/ variables in the LocalRdrEnv, else we make stupid
suggestions for an out-of-scope variable (#22940).

To achieve this we:
  * At the start of each branch, reset the LocalRdrEnv to the outer scope.
  * Before typechecking ebody, add to LocalRdrEnv all the variables bound in
    all branches. This step is done with bindLocalNames.
-}

tcApplicativeStmts
  :: HsStmtContextRn
  -> [(SyntaxExpr GhcRn, ApplicativeArg GhcRn)]
  -> ExpRhoType                         -- rhs_ty
  -> (TcRhoType -> TcM t)               -- thing_inside
  -> TcM ([(SyntaxExpr GhcTc, ApplicativeArg GhcTc)], Type, t)

tcApplicativeStmts ctxt pairs rhs_ty thing_inside
 = do { body_ty <- newFlexiTyVarTy liftedTypeKind
      ; let arity = length pairs
      ; ts <- replicateM (arity-1) $ newInferExpType IIF_DeepRho
      ; exp_tys <- replicateM arity $ newFlexiTyVarTy liftedTypeKind
      ; pat_tys <- replicateM arity $ newFlexiTyVarTy liftedTypeKind
      ; let fun_ty = mkVisFunTysManyU pat_tys body_ty

       -- NB. do the <$>,<*> operators first, we don't want type errors here
       --     i.e. goOps before goArgs
       -- See Note [Treat rebindable syntax first]
      ; let (ops, args) = unzip pairs
      ; ops' <- goOps fun_ty (zip3 ops (ts ++ [rhs_ty]) exp_tys)

      -- Typecheck each ApplicativeArg separately
      -- See Note [ApplicativeDo and constraints]
      ; args' <- mapM (goArg body_ty) (zip3 args pat_tys exp_tys)

      -- Bring into scope all the things bound by the args,
      -- and typecheck the thing_inside
      -- See Note [ApplicativeDo and constraints]
      ; res <- tcExtendIdEnv (concatMap get_arg_bndrs args') $
               thing_inside body_ty

      ; return (zip ops' args', body_ty, res) }
  where
    goOps _ [] = return []
    goOps t_left ((op,t_i,exp_ty) : ops)
      = do { (_, op')
               <- tcSyntaxOp DoStmtOrigin op
                             [synKnownType t_left, synKnownType exp_ty] t_i $
                   \ _ _ -> return ()
           ; t_i <- readExpType t_i
           ; ops' <- goOps t_i ops
           ; return (op' : ops') }

    goArg :: Type -> (ApplicativeArg GhcRn, Type, Type)
          -> TcM (ApplicativeArg GhcTc)

    goArg body_ty (ApplicativeArgOne
                    { xarg_app_arg_one = fail_op
                    , app_arg_pattern = pat
                    , arg_expr = rhs
                    , ..
                    }, pat_ty, exp_ty)
      = setSrcSpan (combineSrcSpans (getLocA pat) (getLocA rhs)) $
        addErrCtxt (StmtErrCtxt ctxt (L (getLoc rhs) $ mkRnBindStmt pat rhs))   $
        do { rhs'      <- tcCheckMonoExprNC rhs exp_ty
           ; (pat', _) <- tcCheckPat (StmtCtxt ctxt) pat (unrestricted pat_ty) $
                          return ()
           ; fail_op' <- fmap join . forM fail_op $ \fail ->
               tcMonadFailOp (DoPatOrigin pat) pat' fail body_ty

           ; return (ApplicativeArgOne
                      { xarg_app_arg_one = fail_op'
                      , app_arg_pattern = pat'
                      , arg_expr        = rhs'
                      , .. }
                    ) }

    goArg _body_ty (ApplicativeArgMany x stmts ret pat ctxt, pat_ty, exp_ty)
      = do { (stmts', (ret',pat')) <-
                tcStmtsAndThen (HsDoStmt ctxt) tcDoStmt stmts (mkCheckExpType exp_ty) $
                \res_ty  -> do
                  { ret'      <- tcExpr ret res_ty
                  ; (pat', _) <- tcCheckPat (StmtCtxt (HsDoStmt ctxt)) pat (unrestricted pat_ty) $
                                 return ()
                  ; return (ret', pat')
                  }
           ; return (ApplicativeArgMany x stmts' ret' pat' ctxt) }

    get_arg_bndrs :: ApplicativeArg GhcTc -> [Id]
    get_arg_bndrs (ApplicativeArgOne { app_arg_pattern = pat }) = collectPatBinders CollNoDictBinders pat
    get_arg_bndrs (ApplicativeArgMany { bv_pattern =  pat })    = collectPatBinders CollNoDictBinders pat

{- Note [ApplicativeDo and constraints]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
An applicative-do is supposed to take place in parallel, so
constraints bound in one arm can't possibly be available in another
(#13242).  Our current rule is this (more details and discussion
on the ticket). Consider

   ...stmts...
   ApplicativeStmts [arg1, arg2, ... argN]
   ...more stmts...

where argi :: ApplicativeArg. Each 'argi' itself contains one or more Stmts.
Now, we say that:

* Constraints required by the argi can be solved from
  constraint bound by ...stmts...

* Constraints and existentials bound by the argi are not available
  to solve constraints required either by argj (where i /= j),
  or by ...more stmts....

* Within the stmts of each 'argi' individually, however, constraints bound
  by earlier stmts can be used to solve later ones.

To achieve this, we just typecheck each 'argi' separately, bring all
the variables they bind into scope, and typecheck the thing_inside.

************************************************************************
*                                                                      *
\subsection{Errors and contexts}
*                                                                      *
************************************************************************
-}

-- | @checkArgCounts@ takes a @[RenamedMatch]@ and decides whether the same
-- number of /required/ (aka visible) args are used in each equation.
-- Returns the arity, the number of required args
-- E.g.  f @a True  y = ...
--       f    False z = ...
--       The MatchGroup for `f` has arity 2, not 3
checkArgCounts :: AnnoBody body
               => MatchGroup GhcRn (LocatedA (body GhcRn))
               -> TcM VisArity
checkArgCounts (MG { mg_alts = L _ [] })
    = return 1 -- See Note [Empty MatchGroups] in GHC.Rename.Bind
               --   case e of {} or \case {}
               -- Both have arity 1

checkArgCounts (MG { mg_alts = L _ (match1:matches) })
    | null matches  -- There was only one match; nothing to check
    = return n_args1

    -- Two or more matches: check that they agree on arity
    | Just bad_matches <- mb_bad_matches
    = failWithTc $ TcRnMatchesHaveDiffNumArgs (m_ctxt (unLoc match1))
                 $ MatchArgMatches match1 bad_matches
    | otherwise
    = return n_args1
  where
    n_args1 = reqd_args_in_match match1
    mb_bad_matches = NE.nonEmpty [m | m <- matches, reqd_args_in_match m /= n_args1]

    reqd_args_in_match :: LocatedA (Match GhcRn body1) -> VisArity
    -- Counts the number of /required/ (aka visible) args in the match
    reqd_args_in_match (L _ (Match { m_pats = L _ pats })) = count isVisArgLPat pats
