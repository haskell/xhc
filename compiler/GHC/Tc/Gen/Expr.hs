{-# LANGUAGE TypeFamilies        #-}
{-# LANGUAGE UndecidableInstances #-} -- Wrinkle in Note [Trees That Grow]
                                      -- in module Language.Haskell.Syntax.Extension
{-# OPTIONS_GHC -Wno-incomplete-uni-patterns   #-}

{-
%
(c) The University of Glasgow 2006
(c) The GRASP/AQUA Project, Glasgow University, 1992-1998

-}

module GHC.Tc.Gen.Expr
       ( tcCheckPolyExpr, tcCheckPolyExprNC,
         tcCheckMonoExpr, tcCheckMonoExprNC,
         tcInferExpr, tcInferSigma,
         tcInferRho, tcInferRhoNC,
         tcMonoLExpr, tcMonoLExprNC,
         tcInferRhoFRR, tcInferRhoFRRNC,
         tcPolyLExpr,  tcPolyLExprSig, tcPolyLExprNC,
         tcPolyExpr, tcExpr, etaExpandLargeElim,
         tcSyntaxOp, tcSyntaxOpGen, SyntaxOpType(..), synKnownType,
         tcCheckId,
         ) where

import GHC.Prelude

import {-# SOURCE #-} GHC.Tc.Gen.Splice
  ( tcTypedSplice, tcTypedBracket, tcUntypedBracket, getUntypedSpliceBody )

import GHC.Hs
import GHC.Hs.Syn.Type
import GHC.Rename.Utils
import GHC.Rename.Env         ( addUsedGRE, getUpdFieldLbls )

import GHC.Tc.Gen.Expand( tcExpand )
import GHC.Tc.Gen.App
import GHC.Tc.Gen.Head
import GHC.Tc.Gen.Do
import GHC.Tc.Gen.SourceTable (sourceTableOccurrence, optionalSourceUses, registerOptionalSourceUses,
                               isLargeElimResultKind, toKindMatchableArrows)
import GHC.Tc.Gen.Bind        ( tcLocalBinds, tcNonRecLets, tcNonRecLetAtType )
import GHC.Tc.Gen.Sig         ( isCompleteHsSig )
import GHC.Tc.Gen.HsType
import GHC.Tc.Gen.Arrow
import GHC.Tc.Gen.Match( tcBody, tcScopedRuntimeBody, tcLambdaMatches, tcExprCaseMatches, tcIndexedCaseMatches, caseDependsOnIndex
                       , tcRetainedCase, tcRetainedCaseWithDomain, tcNormaliseRetainedScrutineeDomain
                       , tcRetainedCallCase, tcEmptyRetainedScrutinee
                       , tcOpenImplicitPackageWith
                       , matchImplicitPayloadPatM
                       , tcGRHSNE, tcDoStmts )
import GHC.Tc.Gen.Pat ( plainTypePatBinder )
import GHC.Tc.Instance.Family ( tcGetFamInstEnvs )
import GHC.Tc.Solver ( tcRewriteFamilyAxioms )
import GHC.Tc.Zonk.TcType
import GHC.Tc.Utils.TcMType
import GHC.Tc.Utils.TcType as TcType
import GHC.Tc.Utils.Monad
import GHC.Tc.Utils.Unify
import GHC.Tc.Utils.Concrete ( hasFixedRuntimeRep_syntactic, hasFixedRuntimeRep )
import GHC.Tc.Utils.Instantiate
import GHC.Tc.Utils.Env
import GHC.Tc.Types.ErrCtxt ( ReportRedundantConstraints(NoRRC) )
import GHC.Tc.Types.Origin
import GHC.Tc.Types.Evidence
import GHC.Tc.Errors.Types hiding (HoleError)

import GHC.Core.Multiplicity
import qualified GHC.Core as Core
import GHC.Core.Dependent ( hasNativeDependentExpr, supportsQuickLookType )
import GHC.Core.Utils (applyTypeToArgs)
import GHC.Core.UsageEnv
import GHC.Core.FamInstEnv    ( FamInstEnvs )
import GHC.Core.Make (mkCoreConApps, pAT_ERROR_ID, rEC_CON_ERROR_ID, tYPE_ERROR_ID)
import GHC.Core.ConLike
import GHC.Core.DataCon
import GHC.Core.Class(classTyCon)
import GHC.Core.TyCon
import GHC.Core.Type
import GHC.Core.TyCo.Rep (Type(AppTy, CastTy, DepDictTy, DepFunTy, ExistsTy, ForAllTy, FunTy, TermAppTy, TermVarTy, TyConApp, TyVarTy))
import GHC.Core.Coercion
import GHC.Core.Reduction ( Reduction(..) )
import GHC.Core.Predicate( decomposeIPPred, getEqPredTys_maybe, mkNomEqPred )

import GHC.Types.Basic
import GHC.Types.Unique.FM
import GHC.Types.Unique.Map
import GHC.Types.Unique.Set
import GHC.Types.Var ( ExistsTyFlag(ImplicitExists), TerminationMode(LogicalMode), VarBndr(Bndr)
                     , forAllTermMode, mkTyVar )
import GHC.Types.Var.Set (TyCoVarSet, elemVarSet, isEmptyVarSet, mkVarSet, sizeVarSet, unionVarSet)
import GHC.Types.Id
import GHC.Types.Id.Info
import GHC.Types.Name
import GHC.Types.Name.Env
import GHC.Types.Name.Reader
import GHC.Types.Name.Set (extendNameSet)
import GHC.Types.SourceText (SourceText(NoSourceText))
import GHC.Types.SrcLoc

import GHC.Types.Var.Env (emptyVarEnv, mkInScopeSetList)

import GHC.Builtin.WiredIn.Types
import GHC.Builtin.KnownKeys
import GHC.Builtin.KnownOccs
import GHC.Builtin.Modules ( mkGhcInternalModule )
import GHC.Builtin.Uniques ( mkBuiltinUnique )
import GHC.Iface.Env ( lookupOrig )

import GHC.Driver.Ppr (showSDoc)
import GHC.Driver.DynFlags

import GHC.Utils.Misc
import GHC.Utils.Outputable as Outputable
import GHC.Utils.Panic

import GHC.Data.Bag (listToBag, unionBags)
import GHC.Data.List.SetOps
import GHC.Data.Maybe
import GHC.Data.FastString (bytesFS, fastStringToShortText, fsLit, mkFastString)

import Control.Monad
import Data.Data (Data, cast, gmapQ)
import Data.List (find, nub, partition)
import qualified Data.List.NonEmpty as NE

import qualified GHC.LanguageExtensions as LangExt

{-
************************************************************************
*                                                                      *
\subsection{Main wrappers}
*                                                                      *
************************************************************************
-}

tcCheckPolyExpr, tcCheckPolyExprNC
  :: LHsExpr GhcRn         -- Expression to type check
  -> TcSigmaType           -- Expected type (could be a polytype)
  -> TcM (LHsExpr GhcTc) -- Generalised expr with expected type

-- tcCheckPolyExpr is a convenient place (frequent but not too frequent)
-- place to add context information.
-- The NC version does not do so, usually because the caller wants
-- to do so themselves.

tcCheckPolyExpr   expr res_ty = tcPolyLExpr   expr (mkCheckExpType res_ty)
tcCheckPolyExprNC expr res_ty = tcPolyLExprNC expr (mkCheckExpType res_ty)

-----------------
-- | Eta-expand an unapplied function whose expected type is a function type
-- that ends in a large-elimination kind, such as Nat -> Type.
-- See Note [Eta-expanding Type-valued definitions].
etaExpandLargeElim :: TcType -> HsExpr GhcRn -> TcM (Maybe (HsExpr GhcRn))
etaExpandLargeElim rho expr
  | Just n <- large_elim_arity rho, n > 0
  , Just (name, n_args) <- app_head 0 expr
  = do { ok <- head_ok name n_args
       ; if not ok then pure Nothing else do
         { names <- replicateM n (newSysName (mkVarOcc "eta"))
         ; let body  = mkHsApps (wrapGenSpan expr) (map genLHsVar names)
               match = genSimpleMatch (LamAlt LamSingle) (map genVarPat names) body
               group = mkMatchGroup (Generated LargeElimEtaExpansion SkipPmc) noAnn (wrapGenSpan [match])
         ; pure (Just (HsLam noAnn LamSingle group)) } }
  | otherwise = pure Nothing
  where
    large_elim_arity :: TcType -> Maybe Int
    large_elim_arity ty
      | isLargeElimResultKind ty = Just 0
      | Just (FTF_T_T, _, mult, _, res) <- splitFunTy_maybe ty
      , isManyTy mult
      = (+ 1) <$> large_elim_arity res
      | otherwise = Nothing

    app_head :: Int -> HsExpr GhcRn -> Maybe (Name, Int)
    app_head k (HsPar _ (L _ e))         = app_head k e
    app_head k (HsApp _ (L _ f) _)       = app_head (k + 1) f
    app_head k (HsAppType _ (L _ f) _)   = app_head k f
    app_head k (HsVar _ lname)           = Just (unLocWithUserRdr lname, k)
    app_head _ _                         = Nothing

    -- A type constructor, or an unapplied function with a type-level reading.
    head_ok name n_args
      | isTcClsNameSpace (occNameSpace (nameOccName name)) = pure True
      | n_args == 0 = do
          { simple <- lookupLocalSimpleFunBind name
          ; mb_id  <- tcLookupIdMaybe name
          ; pure (isJust simple || maybe False (isJust . sourceTableId_maybe) mb_id) }
      | otherwise = pure False

{- Note [Eta-expanding Type-valued definitions]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A signed Type-valued definition can be eta-reduced:

  g1, g2 :: Nat -> Type
  g1 = finSucc
  g2 = Fin

tcFunBindMatches checks these as g1 = \x -> finSucc x and g2 = \x -> Fin x.
It keeps the written RHS as the context of the expansion, so a diagnostic
shows g1 = finSucc. readEmbSpec looks through the expansion.
In the expanded form, the body has type Type, so tcPolyExprCheck reads Fin x
as a type. The source table of g1 also needs the lambda, because readEmbSpec
reads its equations from the checked lambda. Without the expansion, Fin is an illegal
term-level use of a type constructor (GHC-01928), and g1 has no checked
equations (GHC-68947).

Eisenberg's thesis has no eta rule (2016, footnote 80). The expansion does
not need one: unfolding g1 and then a beta step gives finSucc x in both
forms. Agda also treats f and \x -> f x as equal.

Expand only the RHS of a function binding without patterns, guards, or a
where clause. An argument such as ret in routeType ret rest keeps its form,
because a source table reads such an argument as a variable.

The expansion must not change seq. If h2 matches on its first argument,
seq (h2 (error "boom")) diverges, but seq (\x -> h2 (error "boom") x) does
not. So the expansion is a type-level view only. Its lambda has the origin
Generated LargeElimEtaExpansion, and dsExpr eta-reduces the desugared lambda
\x -> f x back to f when x is not free in f and the types agree. The
runtime binding is then the written RHS, whatever the head is. A type
constructor application has no term of its own, so its lambda stays.

The view itself is limited to RHSs whose expansion has a type-level
reading: a type constructor head with any number of arguments, or an
unapplied term head that has a source table or that
lookupLocalSimpleFunBind lists. A partial application such as
h2 (error "boom") and g = undefined keep their form.
-}

-- These versions take an ExpType
tcPolyLExpr, tcPolyLExprNC :: LHsExpr GhcRn -> ExpSigmaType
                            -> TcM (LHsExpr GhcTc)

tcPolyLExpr (L loc expr) res_ty
  = setSrcSpanA loc   $  -- Set the error location context first
    addExprCtxt expr  $  -- Note [Error contexts in generated code]
    do { expr' <- tcPolyExpr expr res_ty
       ; return (L loc expr') }

tcPolyLExprNC (L loc expr) res_ty
  = setSrcSpanA loc    $
    do { expr' <- tcPolyExpr expr res_ty
       ; return (L loc expr') }

-----------------
tcPolyExpr :: HsExpr GhcRn -> ExpSigmaType -> TcM (HsExpr GhcTc)
tcPolyExpr e (Infer inf) = tcExpr e (Infer inf)
tcPolyExpr e (Check ty)  = tcPolyExprCheck e (Left ty)

-----------------
tcPolyLExprSig :: LHsExpr GhcRn -> TcCompleteSig -> TcM (LHsExpr GhcTc)
tcPolyLExprSig (L loc expr) sig
  = setSrcSpanA loc $
    -- No addExprCtxt.  For (e :: ty) we don't want generate
    --    In the expression e
    --    In the expression e :: ty
    -- We have already got an error-context for (e::ty), so when we
    -- get to `e`, just add the location
    do { traceTc "tcPolyLExprSig" (ppr loc $$ ppr expr)
       ; expr' <- tcPolyExprCheck expr (Right sig)
       ; return (L loc expr') }

-----------------
tcPolyExprCheck :: HsExpr GhcRn
                -> Either TcSigmaType TcCompleteSig
                -> TcM (HsExpr GhcTc)
-- tcPolyExpCheck deals with the special case for HsLam, in case the pushed-down
-- type is a forall-type.  E.g.    (\@a -> blah) :: forall b. b -> Int
--
-- The (Either TcSigmaType TcCompleteSig) deals with:
--   Left ty:    (f e) pushes f's argument type `ty` into `e`
--   Right sig:  (e :: sig) pushes `sig` into `e`
-- The Either stuff is entirely local to this function and its immediate callers.
--
-- See Note [Skolemisation overview] in GHC.Tc.Utils.Unify

tcPolyExprCheck expr res_ty
  | logical_callback, bare_variable expr
  = tc_existing_value expr
  | logical_callback
  = do { enabled <- xoptM LangExt.LogicalTypes
       ; if enabled && written_logical_lambda expr
         then tc_skolemise expr
         else reject_callback }
  | Left ty <- res_ty
  , is_lam_expr expr
  , Just (fam, _) <- tcSplitTyConApp_maybe ty
  , isTypeFamilyTyCon fam
  = do { loc_ct <- getCtLocM (exprCtOrigin expr) (Just TypeLevel)
       ; Reduction fam_co fam_ty <- tcRewriteFamilyAxioms loc_ct ty
       ; if not (isReflCo fam_co) && exposes_dep_lam fam_ty
         then mkHsWrap (mkWpCastN (mkSymCo fam_co)) <$> tcPolyExprCheck expr (Left fam_ty)
         else tc_poly_expr_check }
  | otherwise
  = tc_poly_expr_check
  where
    is_lam_expr (HsPar _ (L _ e)) = is_lam_expr e
    is_lam_expr HsLam{}           = True
    is_lam_expr _                 = False

    exposes_dep_lam sigma = case coreFullView sigma of
      DepFunTy{}         -> True
      DepDictTy{}        -> True
      ForAllTy _ _ body  -> exposes_dep_lam body
      FunTy _ _ _ _ body -> exposes_dep_lam body
      _                  -> False

    -- See Note [Reducing type-family heads of dependent applications] in GHC.Tc.Gen.App.
    tc_poly_expr_check
      | any (\(ma, _) -> not (ma `tcEqType` unmatchableDataConTy)) expected_bndrs
      , case res_ty of
          Left{}  -> True
          Right{} -> bare_variable expr
      = tc_existing_value expr
      | otherwise
      = tc_skolemise expr
    expected_ty = case res_ty of
      Left ty   -> ty
      Right sig -> idType (sig_bndr sig)
    (expected_bndrs, expected_body) = splitForAllForAllTyBinders expected_ty

    -- See Note [Passing erased logical callbacks].
    logical_callback = case res_ty of
      Left{} -> any ((== LogicalMode) . forAllTermMode . binderFlag . snd) expected_bndrs
      Right{} -> False

    reject_callback = failWithTc (TcRnErasedLogicalModifierUnavailable ErasedLogicalContext)

    written_logical_lambda :: HsExpr GhcRn -> Bool
    written_logical_lambda (HsPar _ (L _ e)) = written_logical_lambda e
    written_logical_lambda (HsLam _ LamSingle
      (MG { mg_ext = (FromSource, _)
          , mg_alts = L _ [L loc Match { m_pats = L _ [L _ (InvisPat SpecifiedSpec pat)] }] }))
      | [(ma, Bndr tv (InvisibleForAll LogicalMode SpecifiedSpec))] <- expected_bndrs
      = not (isGeneratedSrcSpan (locA loc))
        && isJust (plainTypePatBinder pat)
        && ma `tcEqType` unmatchableDataConTy
        && isNativeClosedIndexType (tyVarKind tv)
        && isTauTy expected_body
    written_logical_lambda _ = False

    -- See Note [Checking existing values at non-U foralls].
    bare_variable (HsPar _ (L _ e)) = bare_variable e
    bare_variable HsVar{} = True
    bare_variable _ = False

    tc_existing_value (HsPar x (L loc e))
      = setSrcSpanA loc $
        do { e' <- tc_existing_value e
           ; return (HsPar x (L loc e')) }
    tc_existing_value (HsUntypedSplice splice_res _)
      = do { body <- getUntypedSpliceBody splice_res
           ; tc_existing_value body }
    tc_existing_value e
      = do { inferred <- tcInferAppHead_maybe e
           ; case inferred of
               Just (e', actual_ty)
                 | logical_callback ->
                     if actual_ty `tcEqType` expected_ty then pure e' else reject_callback
                 | otherwise ->
                     do { wrap <- case res_ty of
                            Left{} -> tcSubTypeSigma (exprCtOrigin e) ctxt actual_ty expected_ty
                            Right sig -> setSrcSpan (sig_loc sig) $
                              tcSubTypeSigma (exprCtOrigin e) ctxt actual_ty expected_ty
                        ; return (mkHsWrap wrap e') }
               Nothing
                 | logical_callback -> reject_callback
                 | otherwise -> tc_skolemise e }

    tc_skolemise expr
      = outer_skolemise res_ty $ \pat_tys rho_ty ->
        let
          -- tc_body is a little loop that looks past parentheses
          tc_body (HsPar x (L loc e))
            = setSrcSpanA loc $
              do { e' <- tc_body e
                 ; return (HsPar x (L loc e')) }

          -- Look through any untyped splices (#24559)
          -- See Note [Type Checking Template Haskell Splices]
          tc_body (HsUntypedSplice splice_res _)
            = do { body <- getUntypedSpliceBody splice_res
                 ; tc_body body }

          -- The special case for lambda: go to tcLambdaMatches, passing pat_tys
          tc_body (HsLam x lam_variant matches)
            = tcLambdaExpr x lam_variant matches pat_tys (mkCheckExpType rho_ty)

          -- The general case: just do deep skolemisation if necessary,
          -- before handing off to tcExpr
          tc_body e = do { ds_flag <- getDeepSubsumptionFlag
                         ; inner_skolemise ds_flag rho_ty $ \rho_ty' ->
                           do { dep <- xoptM LangExt.DependentTypes
                              ; mb_rep <- if dep
                                          then tcTypeRepTarget_maybe rho_ty'
                                          else pure Nothing
                              ; case mb_rep of
                                  Just (rep_kind, _) -> do
                                    { as_ty <- isUnadornedTypeExpr e
                                    ; if as_ty
                                      then do { wc_ty <- expr_to_type_at_kind rep_kind (noLocA e)
                                              ; tcExpr (HsEmbTy noExtField wc_ty) (mkCheckExpType rho_ty') }
                                      else tcExpr e (mkCheckExpType rho_ty') }
                                  Nothing
                                    | dep -> do
                                        { rho_z <- liftZonkM (zonkTcType rho_ty')
                                        ; if isLargeElimResultKind rho_z
                                          then do
                                            { as_ty <- isUnadornedTypeExpr e
                                            ; if as_ty
                                              then do { let res_k = toKindMatchableArrows rho_z
                                                      ; wc_ty <- expr_to_type_at_kind res_k (noLocA e)
                                                      ; tcExpr (HsEmbTy noExtField wc_ty) (mkCheckExpType rho_ty') }
                                              else tcExpr e (mkCheckExpType rho_ty') }
                                          else tcExpr e (mkCheckExpType rho_ty') }
                                    | otherwise -> tcExpr e (mkCheckExpType rho_ty') } }
        in tc_body expr

    -- `outer_skolemise` checks expressions that need runtime abstraction.
    -- It only does shallow skolemisation
    -- It always makes an implication constraint if deferred-errors is on
    outer_skolemise :: Either TcSigmaType TcCompleteSig
                    -> ([ExpPatType] -> TcRhoType -> TcM (HsExpr GhcTc))
                    -> TcM (HsExpr GhcTc)
    outer_skolemise (Left ty) thing_inside
      = do { (wrap, expr') <- tcSkolemiseExpectedType ty thing_inside
           ; traceTc "outer_skol" (vcat [ text "wrap" <+> ppr wrap
                                        , text "expr'" <+> ppr expr'
                                        , text "wrapped" <+> ppr (mkHsWrap wrap expr') ])
           ; return (mkHsWrap wrap expr') }
    outer_skolemise (Right sig) thing_inside
      = do { (wrap, expr') <- tcSkolemiseCompleteSig sig thing_inside
           ; return (mkHsWrap wrap expr') }

    -- inner_skolemise is used when we do not have a lambda
    -- With deep skolemisation we must remember to deeply skolemise
    -- after the (always-shallow) tcSkolemiseCompleteSig
    inner_skolemise :: DeepSubsumptionFlag -> TcRhoType
                    -> (TcRhoType -> TcM (HsExpr GhcTc)) -> TcM (HsExpr GhcTc)
    inner_skolemise Shallow rho_ty thing_inside
      = -- We have already done shallow skolemisation, so nothing further to do
        thing_inside rho_ty
    inner_skolemise deep rho_ty thing_inside
      = -- Try deep skolemisation
        do { (wrap, expr') <- tcSkolemise deep ctxt rho_ty thing_inside
           ; return (mkHsWrap wrap expr') }

    ctxt = case res_ty of
             Left {}   -> GenSigCtxt
             Right sig -> sig_ctxt sig


{- Note [Passing erased logical callbacks]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A directly named callback already has a type with a checked erased logical
binder. Compare the whole sigma type before skolemising. The application
keeps the existing value and creates no wrapper. In particular, do not
instantiate an ordinary or more polymorphic callback at a logical skolem
and then abstract it again. The caller must supply the declared type.

With LogicalTypes, a written lambda `\ @n -> e` can introduce the
single specified logical binder of a known callback type. Check the named
pattern against the logical skolem introduced by tcSkolemiseExpectedType.
Check e against the expected result. The ordinary lambda checker builds
the wrapper. Only the erased index is logical. The callback body can
diverge. At use, the application requires a written, checked type operand.
-}

{- Note [Checking existing values at non-U foralls]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
An existing value can have an M or variable-annotated forall type. Checking
that value does not require a new type lambda. Try inferable application
heads before skolemising a leading forall prefix with a non-U annotation.
Use normal sigma subsumption for any adaptation. Identity subsumption can
then retain an existing value without emitting U-to-annotation obligations.
Lambdas and other expressions keep the runtime abstraction checks.

Look through parentheses and untyped splices. Preserve parenthesis annotations
and source spans. Consume splice finalizers once, including on the fallback
path. Known-U prefixes keep the ordinary checking and Quick Look path.

A complete signature also brings scoped type variables into scope during
skolemisation. Before that step, infer only a bare variable under parentheses.
Other signed expressions keep the existing scoped checking path. In particular,
an inner expression signature can refer to those scoped variables.
-}


{- *********************************************************************
*                                                                      *
        tcExpr: the main expression typechecker
*                                                                      *
********************************************************************* -}

tcInferSigma :: LHsExpr GhcRn -> TcM (LHsExpr GhcTc, TcSigmaType)
tcInferSigma = tcInferExpr IIF_Sigma

tcInferRho, tcInferRhoNC :: LHsExpr GhcRn -> TcM (LHsExpr GhcTc, TcRhoType)
-- Infer a *rho*-type. The return type is always instantiated.
tcInferRho   = tcInferExpr   IIF_DeepRho
tcInferRhoNC = tcInferExprNC IIF_DeepRho

tcInferRhoFRR, tcInferRhoFRRNC :: FixedRuntimeRepContext -> LHsExpr GhcRn -> TcM (LHsExpr GhcTc, TcRhoType)
-- Infer a *rho*-type. The return type is always instantiated.
tcInferRhoFRR   frr = tc_infer_expr    (IFRR_Check frr) IIF_DeepRho
tcInferRhoFRRNC frr = tc_infer_expr_NC (IFRR_Check frr) IIF_DeepRho

tcInferExpr, tcInferExprNC :: InferInstFlag -> LHsExpr GhcRn -> TcM (LHsExpr GhcTc, TcType)
tcInferExpr   = tc_infer_expr    IFRR_Any
tcInferExprNC = tc_infer_expr_NC IFRR_Any

tc_infer_expr, tc_infer_expr_NC :: InferFRRFlag -> InferInstFlag
                                -> LHsExpr GhcRn -> TcM (LHsExpr GhcTc, TcType)
tc_infer_expr ifrr iif (L loc expr)
  = setSrcSpanA loc  $  -- Set the error location context first
    addExprCtxt expr $  -- Note [Error contexts in generated code]
    do { (expr', rho) <- runInfer iif ifrr (tcExpr expr)
       ; return (L loc expr', rho) }

tc_infer_expr_NC ifrr iif (L loc expr)
  = setSrcSpanA loc  $
    do { (expr', rho) <- runInfer iif ifrr (tcExpr expr)
       ; return (L loc expr', rho) }

---------------
tcCheckMonoExpr, tcCheckMonoExprNC
    :: LHsExpr GhcRn     -- Expression to type check
    -> TcRhoType         -- Expected type
                         -- Definitely no foralls at the top
    -> TcM (LHsExpr GhcTc)
tcCheckMonoExpr   expr res_ty = tcMonoLExpr  expr (mkCheckExpType res_ty)
tcCheckMonoExprNC expr res_ty = tcMonoLExprNC expr (mkCheckExpType res_ty)

---------------
tcMonoLExpr, tcMonoLExprNC
    :: LHsExpr GhcRn     -- Expression to type check
    -> ExpRhoType        -- Expected type
                         -- Definitely no foralls at the top
    -> TcM (LHsExpr GhcTc)

tcMonoLExpr (L loc expr) res_ty
  = setSrcSpanA loc   $ -- Set the error location context first
    addExprCtxt expr $  -- Note [Error contexts in generated code]
    do  { expr' <- tcExpr expr res_ty
        ; return (L loc expr') }

tcMonoLExprNC (L loc expr) res_ty
  = setSrcSpanA loc $
    do  { expr' <- tcExpr expr res_ty
        ; return (L loc expr') }

---------------
tcCollectApp :: HsExpr GhcRn -> ExpRhoType -> TcM (HsExpr GhcTc)
tcCollectApp the_app res_ty
  = do { (fun, args) <- splitHsApps the_app
       ; tcApp the_app fun args res_ty }

-- | Peel leading implicit existential binders and qualified pairs on an
-- expected type into 'WpExistsPack' and 'WpQualifiedPack' wrappers before
-- checking an introduction form.
-- See Note [Introducing an implicit existential] and
-- Note [Checking against a qualified pair] in GHC.Tc.Utils.Unify.
peelCheckImplicitExists :: CtOrigin -> ExpType -> TcM (ExpType, HsWrapper)
peelCheckImplicitExists orig expected@(Check orig_ty)
  = do { view0 <- unwrapMetaView orig_ty
       ; mb_pair <- matchQualifiedPair view0
       ; case view0 of
           _ | isJust mb_pair -> peel_checked view0
           ExistsTy ImplicitExists _ _ -> peel_checked view0
           _ -> return (expected, idHsWrapper) }
  where
    peel_checked view0
      = do { schema <- liftZonkM (zonkTcType view0)
           ; (body_ty, wrap) <- peel schema
           ; return (mkCheckExpType body_ty, wrap) }

    peel cur_schema
      | ExistsTy ImplicitExists binder body <- coreFullView cur_schema
      = do { witness <- newFlexiTyVarTy (tyVarKind binder)
           ; let next_schema = substTyWith [binder] [witness] body
           ; (final_body, inner_wrap) <- peel next_schema
           ; return (final_body, mkWpExistsPack cur_schema witness <.> inner_wrap) }
      | otherwise
      = do { mb_pair <- matchQualifiedPair cur_schema
           ; case mb_pair of
               Just (c, a) ->
                 do { ev <- emitWantedEvVar orig c
                    ; (final_body, inner_wrap) <- peel a
                    ; return (final_body, WpQualifiedPack cur_schema (EvExpr (evId ev)) <.> inner_wrap) }
               Nothing -> return (cur_schema, idHsWrapper) }
peelCheckImplicitExists _ expected = return (expected, idHsWrapper)

-- | Check a lambda and introduce an implicit existential package when its
-- payload is a visible function arrow.
-- See Note [Implicit existential lambda payloads].
tcLambdaExpr :: XLam GhcRn -> HsLamVariant -> MatchGroup GhcRn (LHsExpr GhcRn)
             -> [ExpPatType] -> ExpSigmaType -> TcM (HsExpr GhcTc)
tcLambdaExpr x lam_variant matches pat_tys expected
  | Check orig_ty <- expected
  = do { view0 <- unwrapMetaView orig_ty
       ; mb_pair <- matchQualifiedPair view0
       ; case view0 of
           -- See Note [Checking against a qualified pair] in GHC.Tc.Utils.Unify.
           _ | isJust mb_pair
             -> do { (expected', pack_wrap) <- peelCheckImplicitExists (matchesCtOrigin matches) expected
                   ; lam_expr <- tcLambdaExpr x lam_variant matches pat_tys expected'
                   ; return (mkHsWrap pack_wrap lam_expr) }
           ExistsTy ImplicitExists _ _ -> do
             payload_shape <- peel_lambda_shape view0
             case splitVisibleFunTy_maybe payload_shape of
               Just _ -> do
                 { schema <- liftZonkM (zonkTcType view0)
                 ; impred <- xoptM LangExt.ImpredicativeTypes
                 ; ds_flag <- getDeepSubsumptionFlag
                 ; let quick = impred
                               && (case ds_flag of Shallow -> True; Deep{} -> False)
                               && supportsQuickLookType schema
                               && noQuickLookVars schema
                 ; (binders, witnesses, payload_ty, pack_wrap) <- peel_lambda quick schema
                 ; when quick $
                     tcQuickLookLambdaMatches matches binders witnesses payload_ty
                 ; payload_ty' <- if quick then liftZonkM (zonkTcType payload_ty) else pure payload_ty
                 ; lam_expr <- check_lambda (mkCheckExpType payload_ty')
                 ; return (mkHsWrap pack_wrap lam_expr) }
               Nothing -> check_lambda expected
           _ -> check_lambda expected }
  | otherwise = check_lambda expected
  where
    check_lambda expected_ty
      = withAppUnpackState Nothing $
        do { (wrap, matches') <- tcLambdaMatches (HsLam x lam_variant matches)
                                                 lam_variant matches pat_tys expected_ty
           ; return (mkHsWrap wrap (HsLam x lam_variant matches')) }

    peel_lambda_shape ty = case coreFullView ty of
      ExistsTy ImplicitExists _ body -> peel_lambda_shape body
      view -> do
        mb_pair <- matchQualifiedPair view
        case mb_pair of
          Just (_, a) -> peel_lambda_shape a
          Nothing     -> pure view

    peel_lambda quick cur_schema
      | ExistsTy ImplicitExists binder body <- coreFullView cur_schema
      = do { witness <- if quick
                        then newMetaTyVarTyAtLevel QLInstVar (tyVarKind binder)
                        else newFlexiTyVarTy (tyVarKind binder)
           ; let next_schema = substTyWith [binder] [witness] body
           ; (bs, ws, final_body, inner_wrap) <- peel_lambda quick next_schema
           ; return (binder : bs, witness : ws, final_body,
                     mkWpExistsPack cur_schema witness <.> inner_wrap) }
      | otherwise
      = do { mb_pair <- matchQualifiedPair cur_schema
           ; case mb_pair of
               Just (c, a) -> do
                 { ev <- emitWantedEvVar (matchesCtOrigin matches) c
                 ; (bs, ws, final_body, inner_wrap) <- peel_lambda quick a
                 ; return (bs, ws, final_body,
                           WpQualifiedPack cur_schema (EvExpr (evId ev)) <.> inner_wrap) }
               Nothing -> return ([], [], cur_schema, idHsWrapper) }

{- Note [Implicit existential lambda payloads]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
When an expected type starts with 'ExistsTy ImplicitExists' over a visible
function arrow, instantiate the existential binders before checking the lambda
equations and wrap the checked lambda with 'WpExistsPack'; see Eisenberg,
Duboc, Weirich & Lee, "An Existential Crisis Resolved: Type Inference for
First-Class Existential Types", ICFP 2021 (PACMPL 5(ICFP):64), Figs. 6 & 10,
and GHC Proposal #473. Allocating the witness variables outside the lambda's
pattern scope prevents pattern-bound existential or GADT variables from
escaping into the package witness.

With 'ImpredicativeTypes' under shallow subsumption, 'tcQuickLookLambdaMatches'
in GHC.Tc.Gen.App allocates Quick Look instantiation variables for the leading
existential binders and runs Quick Look over the outer-scoped result arms
before 'tcLambdaMatches' enters the pattern scope (Serrano et al., ICFP 2020).
Remaining instantiation variables are monomorphised at the outer level before
checking the matches once. 'WpExistsPack' lowers to 'Core.Pack', which erases
in CoreToStg without forcing the lambda body.
-}

---------------
tcExpr :: HsExpr GhcRn
       -> ExpRhoType   -- DeepSubsumption <=> when checking, this type
                       --                     is deeply skolemised
       -> TcM (HsExpr GhcTc)

-- Use tcApp to typecheck applications, which are treated specially
-- by Quick Look.  Specifically:
--   - HsVar           lone variables, to ensure that they can get an
--                     impredicative instantiation (via Quick Look
--                     driven by res_ty (in checking mode)).
--   - ExprWithTySig   (e :: type)
--   - HsRecSel        overloaded record fields
--   - HsOpApp         operator applications
--   - HsOverLit       overloaded literals
--   - HsApp           value applications
--   - HsAppType       type applications

-- These constructors are the union of
--   - ones taken apart by GHC.Tc.Gen.Head.splitHsApps
--   - ones understood by GHC.Tc.Gen.Head.tcInferAppHead_maybe
-- HsType and HsTypeApp are a little special as
-- before calling tcApp on them we run splitHsApps on the
-- expression and try to break them up further
-- and then call tcApp on the maximal application chain.
-- See Note [Application chains and heads] in GHC.Tc.Gen.App
tcExpr e@(HsVar {})              res_ty = tcApp e e [] res_ty
tcExpr e@(ExprWithTySig {})      res_ty = tcApp e e [] res_ty
tcExpr e@(XExpr (HsRecSelRn{}))  res_ty = tcApp e e [] res_ty
tcExpr e@(HsAppType {})          res_ty = tcCollectApp e res_ty
tcExpr e@(HsApp {})              res_ty = tcCollectApp e res_ty
tcExpr e@(XExpr (ExpandedThingRn (HSE (ExprCtxt HsGetField{}) _))) res_ty
                                        = tcCollectApp e res_ty

-- Typecheck an occurrence of an unbound Id
--
-- Some of these started life as a true expression hole "_".
-- Others might simply be variables that accidentally have no binding site.
tcExpr (HsHole (HoleVar locc@(L _ occ))) res_ty
  = do { ty <- expTypeToType res_ty    -- Allow Int# etc (#12531)
       ; her <- emitNewExprHole occ ty
       ; tcEmitBindingUsage bottomUE   -- Holes fit any usage environment
                                       -- (#18491)
       ; return (HsHole (HoleVar locc, her))
       }
tcExpr (HsHole HoleError) _ =
  panic "GHC.Tc.Gen.Expr: tcExpr: HoleError: Not implemented"

tcExpr e@(HsLit x lit) res_ty
  = do { let lit_ty = hsLitType lit
       ; tcWrapResult e (HsLit x (convertLit lit)) lit_ty res_ty }

tcExpr (HsPar x expr) res_ty
  = do { expr' <- tcMonoLExprNC expr res_ty
       ; return (HsPar x expr') }

tcExpr (HsPragE x prag expr) res_ty
  = do { expr' <- tcMonoLExpr expr res_ty
       ; return (HsPragE x (tcExprPrag prag) expr') }

tcExpr (NegApp x expr neg_expr) res_ty
  = do  { (expr', neg_expr')
            <- tcSyntaxOp NegateOrigin neg_expr [SynAny] res_ty $
               \[arg_ty] [arg_mult] ->
               tcScalingUsage arg_mult $ tcCheckMonoExpr expr arg_ty
        ; return (NegApp x expr' neg_expr') }

tcExpr e@(HsIPVar _ x) res_ty
  = do { ip_ty <- newFlexiTyVarTy liftedTypeKind
          -- Create a unification type variable of kind 'Type'.
          -- (The type of an implicit parameter must have kind 'Type'.)
       ; let ip_name = mkStrLitTy (hsIPNameFS x)
             origin  = IPOccOrigin x
       ; ip_class <- tcLookupKnownKeyClass ipClassKey
       ; let ip_pred = mkClassPred ip_class [ip_name, ip_ty]
       ; ip_dict <- emitWantedEvVar origin ip_pred
       ; let (ip_op, _) = decomposeIPPred ip_pred
             wrap = mkWpEvVarApps [ip_dict] <.> mkWpTyApps [ip_name, ip_ty]
       ; tcWrapResult e
               (mkHsWrap wrap (mkHsVar (noLocA ip_op)))
               ip_ty res_ty }

tcExpr (HsLam x lam_variant matches) res_ty
  = tcLambdaExpr x lam_variant matches [] res_ty

{-
************************************************************************
*                                                                      *
                Overloaded literals
*                                                                      *
************************************************************************
-}

tcExpr e@(HsOverLit _ lit) res_ty
  = -- See Note [Typechecking overloaded literals]
    do { mb_res <- tcShortCutLit lit res_ty
         -- See Note [Short cut for overloaded literals] in GHC.Tc.Utils.TcMType
       ; case mb_res of
           Just lit' -> return (HsOverLit noExtField lit')
           Nothing   -> tcApp e e [] res_ty }
           -- Why go via tcApp? See Note [Typechecking overloaded literals]

{- Note [Typechecking overloaded literals]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Generally speaking, an overloaded literal like "3" typechecks as if you
had written (fromInteger (3 :: Integer)).   But in practice it's a little
tricky:

* Rebindable syntax (see #19154 and !4981). With rebindable syntax we might have
     fromInteger :: Integer -> forall a. Num a => a
  and then we might hope to use a Visible Type Application (VTA) to write
     3 @Int
  expecting it to expand to
     fromInteger (3::Integer) @Int dNumInt
  To achieve that, we need to
    * treat the application using `tcApp` to deal with the VTA
    * treat the overloaded literal as the "head" of an application;
      see `GHC.Tc.Gen.Head.tcInferAppHead`.

* Short-cutting.  If we have
     xs :: [Int]
     xs = [3,4,5,6... ]
  then it's a huge short-cut (in compile time) to just cough up the `Int` literal
  for `3`, rather than (fromInteger @Int d), with a wanted constraint `[W] Num Int`.
  See Note [Short cut for overloaded literals] in GHC.Tc.Utils.TcMType.

  We can only take this short-cut if rebindable syntax is off; see `tcShortCutLit`.
-}

tcExpr e@HsQualLit{} _ = pprPanic "tcExpr: HsQualLit" (ppr e)

{-
************************************************************************
*                                                                      *
                Explicit lists
*                                                                      *
************************************************************************
-}

-- Explicit lists [e1,e2,e3] have been expanded already in the renamer
-- The expansion includes an ExplicitList, but it is always the built-in
-- list type, so that's all we need concern ourselves with here.  See
-- GHC.Rename.Expr. Note [Handling overloaded and rebindable constructs]
tcExpr expr@(ExplicitList _ exprs) res_ty
  = do { anchor <- case res_ty of
             Infer _ -> do { enabled <- xoptM LangExt.DependentTypes
                           ; if enabled then find_native [] exprs
                                        else return Nothing }
             _ -> return Nothing
       ; case anchor of
           Just (before, element, after)
             -> do { (element', elt_ty) <- tcInferRho element
                   ; _ <- setSrcSpanA (getLoc element) $ addExprCtxt (unLoc element) $
                            unifyType Nothing (typeKind elt_ty) liftedTypeKind
                   ; before' <- mapM (`tcCheckPolyExpr` elt_ty) before
                   ; after' <- mapM (`tcCheckPolyExpr` elt_ty) after
                   ; tcWrapResultMono expr
                       (ExplicitList elt_ty (before' ++ (element' : after')))
                       (mkListTy elt_ty) res_ty }
           Nothing
             -- An explicit list introduces an implicit existential package,
             -- as (:) does. See Note [Introducing an implicit existential]
             -- in GHC.Tc.Utils.Unify.
             -- Keep element-level unpacking strictly inside any enclosing
             -- application scope; do not hoist Givens across sibling elements.
             -> do { (res_ty', pack_wrap) <- peelCheckImplicitExists (exprCtOrigin expr) res_ty
                   ; res_ty'' <- expTypeToType res_ty'
                   ; (coi, elt_ty) <- matchExpectedListTy res_ty''
                   ; exprs' <- mapM (tcCheckUnpackableExpr elt_ty) exprs
                   ; return $ mkHsWrap pack_wrap $ mkHsWrapCo coi $ ExplicitList elt_ty exprs' } }
  where
    -- Select a declared type without checking an occurrence or collecting usage.
    find_native :: [LHsExpr GhcRn] -> [LHsExpr GhcRn]
                -> TcM (Maybe ([LHsExpr GhcRn], LHsExpr GhcRn, [LHsExpr GhcRn]))
    find_native before (element : after)
      = do { native <- native_element element
           ; if native then return (Just (reverse before, element, after))
                       else find_native (element : before) after }
    find_native _ [] = return Nothing

    native_element :: LHsExpr GhcRn -> TcM Bool
    native_element (L _ (HsPar _ element)) = native_element element
    native_element (L _ (HsVar _ lname))
      | not (isDataOcc (nameOccName (unLocWithUserRdr lname)))
      = do { mb_id <- tcLookupIdMaybe (unLocWithUserRdr lname)
           ; case mb_id of
               Just var -> do
                 { ty <- liftZonkM (zonkTcType (varType var))
                 ; return (isTauTy ty && hasNativeDependentExpr (Core.Type ty)
                           && typeKind ty `eqType` liftedTypeKind) }
               Nothing -> return False }
    native_element _ = return False

{- Note [Inference of native list elements]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
If vector :: Vec Int n, inferring [vector] must retain that exact element
type. The ordinary list path allocates an element meta-variable first.
It cannot contain the runtime Id n.

Under DependentTypes, an inferred list can use a declared
monomorphic native variable as its element type. Look through parentheses.
Read and zonk its declared type without checking its occurrence or emitting
usage. Do not expand splices or infer an application to select this type.
The type must be a lifted tau type that already contains native syntax.

Infer the selected occurrence once with tcInferRho. This retains its usual
usage and application checks. Check its lifted kind and check all other
elements against its exact inferred type. An earlier bottom element can then
use the same expected type. Keep every typed element in its original position.
This changes no runtime evaluation order and adds no sharing binding.

Use tcWrapResultMono with the original InferResult. Keep its level and
promotion checks. Surrounding application and callback scope checks remain
active. A list does not bind or hide a free runtime index. Do not write a
native type to an element meta-variable. Known expected types, empty lists
and lists without a declared native element keep ordinary list checking.
Polymorphic variables and checking-only expressions do not select this route.
-}

tcExpr expr@(ExplicitTuple x tup_args boxity) res_ty
  | all tupArgPresent tup_args
  = do { as_application <- case res_ty of
             Check expected | Boxed <- boxity -> do
               exp_view <- unwrapMetaView expected
               mb_pair <- matchQualifiedPair exp_view
               return $ case exp_view of
                 ExistsTy ImplicitExists _ _ -> True
                 _                           -> isJust mb_pair
             Infer _ | Boxed <- boxity
               -> snd <$> tcRetainedInferableArg (noLocA expr)
             _ -> return False
       ; if as_application
         then do { checkTupSize (length tup_args)
                 ; let con = wrapGenSpan (mkHsVar
                               (noLocA (dataConName (tupleDataCon Boxed (length tup_args)))))
                       app = foldl' (\fun arg -> wrapGenSpan (HsApp noExtField fun arg))
                                    con [arg | Present _ arg <- tup_args]
                 -- See Note [Inference of native tuple fields].
                 ; tcCollectApp (mkExpandedExpr expr (unLoc app)) res_ty }
         else do
       { let arity  = length tup_args
             tup_tc = tupleTyCon boxity arity
               -- NB: tupleTyCon doesn't flatten 1-tuples
               -- See Note [Don't flatten tuples from HsSyn] in GHC.Core.Make
       ; res_ty' <- expTypeToType res_ty
       ; (coi, arg_tys) <- matchExpectedTyConApp tup_tc res_ty'
                           -- Unboxed tuples have RuntimeRep vars, which we
                           -- don't care about here
                           -- See Note [Unboxed tuple RuntimeRep vars] in GHC.Core.TyCon
       ; let arg_tys' = case boxity of Unboxed -> drop arity arg_tys
                                       Boxed   -> arg_tys
       ; tup_args1 <- tcCheckExplicitTuple [] tup_args arg_tys'
       ; return $ mkHsWrapCo coi (ExplicitTuple x tup_args1 boxity) } }

  | otherwise
  = -- The tup_args are a mixture of Present and Missing (for tuple sections).
    do { (res_ty', pack_wrap) <- peelCheckImplicitExists (exprCtOrigin expr) res_ty
       ; known_tys <- case (boxity, res_ty') of
             (Boxed, Check expected)
               -> do { expected <- liftZonkM (zonkTcType expected)
                     ; let known
                             | hasNativeDependentExpr (Core.Type expected)
                             , Right (_mas, missing, result) <- tcSplitFunTysN
                                 (count (not . tupArgPresent) tup_args) expected
                             , Just (tc, tys) <- tcSplitTyConApp_maybe result
                             , tc == tupleTyCon Boxed (length tup_args)
                             = Just (map scaledMult missing, tys)
                             | otherwise = Nothing
                     ; return known }
             _ -> return Nothing
       ; (tup_args1, arg_tys) <- case known_tys of
             Just (mults, tys)
               -> do { args <- tcCheckExplicitTuple mults tup_args tys
                     ; return (args, tys) }
             Nothing -> tcInferTupArgs boxity tup_args

       ; let expr'       = ExplicitTuple x tup_args1 boxity
             missing_tys = [Scaled mult ty | (Missing (Scaled mult _), ty) <- zip tup_args1 arg_tys]

             -- See Note [Typechecking data constructors] in GHC.Tc.Gen.Head
             -- See Note [Don't flatten tuples from HsSyn] in GHC.Core.Make
             act_res_ty = mkScaledFunTysU missing_tys (mkTupleTy1 boxity arg_tys)

       ; traceTc "ExplicitTuple" (ppr act_res_ty $$ ppr res_ty')

       ; mkHsWrap pack_wrap <$> tcWrapResultMono expr expr' act_res_ty res_ty' }

tcExpr (ExplicitSum _ alt arity expr) res_ty
  = do { let sum_tc = sumTyCon arity
       ; res_ty <- expTypeToType res_ty
       ; (coi, arg_tys) <- matchExpectedTyConApp sum_tc res_ty
       ; -- Drop levity vars, we don't care about them here
         let arg_tys' = drop arity arg_tys
             arg_ty   = arg_tys' `getNth` (alt - 1)
       ; expr' <- tcCheckPolyExpr expr arg_ty
       -- Check the whole res_ty, not just the arg_ty, to avoid #20277.
       -- Example:
       --   a :: TYPE rep (representation-polymorphic)
       --   (# 17# | #) :: (# Int# | a #)
       -- This should cause an error, even though (17# :: Int#)
       -- is not representation-polymorphic: we don't know how
       -- wide the concrete representation of the sum type will be.
       ; hasFixedRuntimeRep_syntactic (FRRUnboxedSum Nothing) res_ty
       ; return $ mkHsWrapCo coi (ExplicitSum arg_tys' alt arity expr' ) }


{-
************************************************************************
*                                                                      *
                Let, case, if, do
*                                                                      *
************************************************************************
-}

tcExpr (HsLet x (L loc (HsValBinds ann (XValBindsLR (HsVBG groups [])))) body) res_ty
  | Check schema <- res_ty
  , ExistsTy ImplicitExists _ _ <- coreFullView schema
  , [(NonRecursive, [binding@(L _ (FunBind { fun_id = L _ name, fun_matches = matches }))])] <- groups
  , Just _ <- lazyLetRhs matches
  , returnsLocal name body
  = withAppUnpackState Nothing $
    do { (checked, body') <- tcNonRecLetAtType name schema binding (tcMonoLExpr body res_ty)
       ; let binds = HsValBinds ann (XValBindsLR (HsVBG [(NonRecursive, checked)] []))
       ; return (HsLet x (L loc binds) body') }

tcExpr original@(HsLet x local_binds@(L loc binds) body) res_ty
  = withAppUnpackState Nothing $
    do { opened <- tcLexicalExistsLet original local_binds body res_ty
       ; case opened of
           Just expr -> return expr
           Nothing -> do
             { enabled <- xoptM LangExt.DependentTypes
             ; expansion <- case res_ty of
                   Check expected | enabled
                                  , hasNativeDependentExpr (Core.Type expected)
                                    || (isTauTy expected && not (anyFreeVarsOfType
                                                  (\v -> isTyVar v && isMetaTyVar v) expected)) ->
                     do { strict <- xoptM LangExt.Strict
                        ; if strict
                          then return Nothing
                          else tcNativeLet original local_binds body expected }
                   _ -> return Nothing
             ; case expansion of
                 Just expr -> return expr
                 Nothing -> do
                   { let names = collectLocalBinders CollNoDictBinders binds
                   ; (binds', body') <- tcLocalBinds binds (tcScopedRuntimeBody names body res_ty)
                   ; return (HsLet x (L loc binds') body') } } }

tcExpr (HsCase ctxt scrut matches) res_ty
  | Check schema <- res_ty
  , ExistsTy ImplicitExists _ _ <- coreFullView schema
  , [L _ Match{ m_pats = L _ [L _ (VarPat _ (L _ name))], m_grhss = grhss }] <- unLoc (mg_alts matches)
  , Just rhs <- unguardedRhs grhss
  , returnsLocal name rhs
  = withAppUnpackState Nothing $
    do { mult <- newMultiplicityVar
       ; scrut' <- tcScalingUsage mult (tcCheckMonoExpr scrut schema)
       ; matches' <- tcExprCaseMatches ctxt tcBody (Scaled mult schema) matches res_ty
       ; return (HsCase ctxt scrut' matches') }

tcExpr expr@(HsCase ctxt scrut matches) res_ty
  = do { head_app <- case unLoc (stripParensLHsExpr scrut) of
           HsApp{} -> split_implicit_head_call 0 id scrut
           _ -> return Nothing
       ; case head_app of
           Just (package, rebuild) -> withAppUnpackState Nothing $ do
             { mult <- newFlexiTyVarTy multiplicityTy
             ; open_call mult package rebuild }
           Nothing -> withAppUnpackState Nothing $ ordinary_case scrut res_ty }
  where
    split_implicit_head_call :: Int -> (LHsExpr GhcRn -> LHsExpr GhcRn)
                             -> LHsExpr GhcRn
                             -> TcM (Maybe (LHsExpr GhcRn, LHsExpr GhcRn -> LHsExpr GhcRn))
    split_implicit_head_call n rebuild (L loc (HsApp x fun operand)) =
      split_implicit_head_call (n + 1) (\f -> rebuild (L loc (HsApp x f operand))) fun
    split_implicit_head_call n rebuild (L loc (HsPar x fun)) =
      split_implicit_head_call n (\f -> rebuild (L loc (HsPar x f))) fun
    split_implicit_head_call n rebuild head_expr
      | n > 0
      , HsVar _ name <- unLoc (strip_ty_apps head_expr)
      , let id_name = unLocWithUserRdr name
      , not (isDataOcc (nameOccName id_name))
      = do { ident <- if isExternalName id_name
                      then discardErrs $ tryTcDiscardingErrs (pure Nothing) (tcLookupIdMaybe id_name)
                      else do
                        local <- tcLookupLcl_maybe id_name
                        pure $ case local of
                          Just (ATcId { tct_id = lid }) -> Just lid
                          Just (AGlobal (AnId gid))     -> Just gid
                          _                             -> Nothing
           ; ident_ty <- traverse (liftZonkM . zonkTcType . varType) ident
           ; case implicit_spine_head <$> ident_ty of
               Just head_ty -> do
                 (payload_ty, peeled) <- peel_pkg_head False head_ty
                 pure $ if peeled && isJust (drop_vis_funs n payload_ty)
                        then Just (head_expr, rebuild)
                        else Nothing
               Nothing -> pure Nothing }
      | otherwise = return Nothing
      where
        peel_pkg_head !peeled ty = case coreFullView ty of
          ExistsTy ImplicitExists _ b -> peel_pkg_head True b
          view -> do
            mb_pair <- matchQualifiedPair view
            case mb_pair of
              Just (_, a) -> peel_pkg_head True a
              Nothing     -> pure (view, peeled)

        strip_ty_apps (L _ (HsAppType _ f _)) = strip_ty_apps f
        strip_ty_apps (L _ (HsPar _ f))       = strip_ty_apps f
        strip_ty_apps e                       = e

        implicit_spine_head ty = case coreFullView ty of
          DepDictTy _ b -> implicit_spine_head b
          view
            | (tvs, theta, b) <- tcSplitSigmaTy view
            , not (null tvs && null theta)
            -> implicit_spine_head b
            | otherwise
            -> view

        drop_vis_funs 0 ty = Just ty
        drop_vis_funs k ty = splitVisibleFunTy_maybe ty >>= drop_vis_funs (k - 1) . snd
    -- See Note [Case on a call with an implicit package head].
    open_call mult package rebuild
      = do { (checked, schema) <- tcScalingUsage mult $ tcInferRho package
           ; result_ty <- expTypeToType res_ty
           ; opened <- tcOpenImplicitPackageWith True ManyTy (getLocA package) schema checked result_ty $ \payload ->
               let ref = nlHsVar (getName payload)
                   source = rebuild (fmap (\head_expr -> mkExpandedLExpr head_expr ref) package)
               in tcExtendIdEnv [payload] $
                    ordinary_case source (mkCheckExpType result_ty)
           ; return (preserve_origin opened) }

    ordinary_case source expected = do
               { mult <- newFlexiTyVarTy multiplicityTy
                -- We used to typecheck the case alternatives first.
               -- The case patterns tend to give good type info to use
               -- when typechecking the scrutinee.  For example
               --   case (map f) of
               --     (x:xs) -> ...
               -- will report that map is applied to too few arguments
               --
               -- But now, in the GADT world, we need to typecheck the scrutinee
               -- first, to get type info that may be refined in the case alternatives
              -- Typecheck the scrutinee.  We use tcInferRho but tcInferSigma
              -- would also be possible (tcCaseMatches accepts sigma-types)
              -- Interesting litmus test: do these two behave the same?
              --     case id        of {..}
              --     case (\v -> v) of {..}
              -- This design choice is discussed in #17790
              ; let infer_case
                      | (Generated DepClauseForce SkipPmc, _) <- mg_ext matches
                      -- An original bang forces the field itself. Keep any
                      -- quantified type and dictionary arguments on the field.
                      = tc_infer_expr (IFRR_Check FRRCase) IIF_Sigma
                      | otherwise = tcInferRhoFRR FRRCase
              ; (operand, operand_ty) <- tcScalingUsage mult $ infer_case source
              -- Clear AppUnpackState before checking alternatives so pattern
              -- binders stay inside their branch while still inheriting Givens
              -- opened by the scrutinee.
              ; withAppUnpackState Nothing $ do
              { (scrut', scrut_ty) <- if null (unLoc (mg_alts matches))
                                       then tcEmptyRetainedScrutinee operand operand_ty
                                       else pure (operand, operand_ty)
            ; dependent <- xoptM LangExt.DependentTypes
            ; is_pkg_scrut <- case coreFullView scrut_ty of
                ExistsTy ImplicitExists _ _ -> pure True
                _ -> isJust <$> matchQualifiedPair scrut_ty
            ; special <- if is_pkg_scrut
                then dot_case scrut' scrut_ty mult expected
                else case unLoc (stripParensLHsExpr scrut') of
                  HsVar _ (L _ index)
                    | not dependent || isNativeIndexId index || isStrictRetainedRecordId index
                      || isNativeNewtypeId index ->
                    tcRetainedCase dependent mult index matches expected
                  HsVar _ (L _ index)
                    | dependent, isNativeOpaqueValueId index -> do
                    mb_norm <- tcNormaliseRetainedScrutineeDomain index
                    mb_ret <- case mb_norm of
                      Just (fam_co, norm_dom, ev_binds) ->
                        tcRetainedCaseWithDomain dependent mult index fam_co norm_dom ev_binds matches expected
                      Nothing -> pure Nothing
                    case mb_ret of
                      Just ret_expr -> pure (Just ret_expr)
                      Nothing       -> non_retained_dep_case scrut' scrut_ty mult matches expected
                  _ | dependent ->
                    non_retained_dep_case scrut' scrut_ty mult matches expected
                  _ -> return Nothing
            ; case special of
                Just expr -> return expr
                Nothing -> do
                  { -- See Note [Unrestricted data family case fields].
                    mb_indexed_case <- case unLoc (stripParensLHsExpr scrut') of
                      HsVar _ (L _ index)
                        | dependent, isNativeOpaqueValueId index
                        , not (isNativeIndexId index)
                        , not (isStrictRetainedRecordId index)
                        -> do { dep <- caseDependsOnIndex index expected matches
                              ; pure (if dep then Just index else Nothing) }
                      _ -> pure Nothing
                  ; case unLoc (stripParensLHsExpr scrut') of
                      HsVar _ (L _ index)
                        | dependent, isNativeOpaqueValueId index, isManyTy (idMult index)
                        , isJust mb_indexed_case
                          || maybe False (isDataFamilyTyCon . fst) (splitTyConApp_maybe scrut_ty) ->
                            tcEqMult (OccurrenceOf (idName index)) mult ManyTy
                      HsVar _ (L _ index)
                        | Just _ <- mb_indexed_case ->
                            tcEqMult (OccurrenceOf (idName index)) mult (idMult index)
                      _ -> return ()
                  ; matches' <- case mb_indexed_case of
                      Just index ->
                        tcIndexedCaseMatches index ctxt (Scaled (idMult index) scrut_ty) matches expected
                      Nothing ->
                        tcExprCaseMatches ctxt tcBody (Scaled mult scrut_ty) matches expected
                  ; return (HsCase ctxt scrut' matches') } } }

    non_retained_dep_case scrut' scrut_ty mult matches expected = do
      mb_ty_case <- case unLoc (stripParensLHsExpr scrut') of
        HsVar _ (L _ index) ->
          fmap (fmap preserve_origin) $
            tcTypeWitnessCase index scrut_ty mult matches expected
        _ -> pure Nothing
      case mb_ty_case of
        Just ty_expr -> pure (Just ty_expr)
        Nothing -> do
          call_index <- checkedNativeCallIndex scrut' scrut_ty
          case call_index of
            Nothing -> return Nothing
            Just index ->
              fmap (fmap preserve_origin) $
                tcRetainedCallCase index scrut' matches expected

    preserve_origin expr' =
      XExpr (ExpandedThingTc (HSE { hse_ctxt = ExprCtxt expr, hse_exp = noLocA expr' }))

    dot_case scrut' schema mult expected = do
      mb_open_qual <- first_payload_alt schema (unLoc (mg_alts matches))
      case mb_open_qual of
        Just open_qual ->
          do { result_ty <- expTypeToType expected
             ; opened <- tcOpenImplicitPackageWith open_qual ManyTy (getLocA scrut) schema scrut' result_ty $ \payload ->
                 do { payload_matches <- tcExprCaseMatches ctxt tcBody
                          (Scaled mult (varType payload)) matches (mkCheckExpType result_ty)
                    ; return (HsCase ctxt (nlHsVar payload) payload_matches) }
             ; return (Just (preserve_origin opened)) }
        Nothing -> return Nothing

    -- See Note [Matching an implicit existential payload].
    first_payload_alt _ [] = pure Nothing
    first_payload_alt schema (L _ Match{m_pats = L _ [pat]} : alts) = do
      mb <- matchImplicitPayloadPatM schema pat
      case mb of
        Just open_qual -> pure (Just open_qual)
        Nothing        -> first_payload_alt schema alts
    first_payload_alt schema (_ : alts) = first_payload_alt schema alts

{- Note [Unrestricted data family case fields]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The selector in `case c of Stored x -> tag (pick x)` can use the
constructor's class Given. Its retained operand needs an unrestricted
field. If the case multiplicity is still a metavariable, the constructor
implication can make it untouchable. The retained operand check cannot
then establish Many with reflexive evidence.

For a checked local data family scrutinee whose binding is already
unrestricted, choose Many before checking the alternatives. The case
can use this variable at Many and scale its fields at Many, regardless
of whether the result names the scrutinee. Keep fresh multiplicity
inference for linear variables and compound scrutinees.
-}

{- Note [Case on a call with an implicit package head]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
In `case builder b of Callback value use -> use value`, builder has type
`exists t. Bool -> Callback t`. The call produces Callback t inside the
opening of builder. The result of the complete case can have a closed type.

Use the same declared call shape as implicit application operands. Check the
package head once. Open it around both the call on its payload and the case
alternatives. Allocate the case result type outside the opening so a field
that mentions the hidden witness cannot escape. Scale the checked head and
the rebuilt application at the original scrutinee multiplicity. The ordinary
case checker keeps the source patterns and their evaluation order.
-}

tcExpr (HsIf x pred b1 b2) res_ty
  = withAppUnpackState Nothing $ do
      pred' <- tcCheckMonoExpr pred boolTy
      let res_ty' = adjustExpTypeForCaseBranches res_ty [b1, b2]
      (u1, b1') <- tcCollectingUsage $ tcMonoLExpr b1 res_ty'
      (u2, b2') <- tcCollectingUsage $ tcMonoLExpr b2 res_ty'
      tcEmitBindingUsage (supUE u1 u2)
      return (HsIf x pred' b1' b2')

{-
Note [MultiWayIf linearity checking]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Suppose we'd like to compute the usage environment for

if | b1 -> e1
   | b2 -> e2
   | otherwise -> e3

and let u1, u2, v1, v2, v3 denote the usage env for b1, b2, e1, e2, e3
respectively.

Since a multi-way if is mere sugar for nested if expressions, the usage
environment should ideally be u1 + sup(v1, u2 + sup(v2, v3)).
However, currently we don't support linear guards (#19193). All variables
used in guards from u1 and u2 will have multiplicity Many.
But in that case, we have equality u1 + sup(x,y) = sup(u1 + x, y),
                      and likewise u2 + sup(x,y) = sup(u2 + x, y) for any x,y.
Using this identity, we can just compute sup(u1 + v1, u2 + v2, v3) instead.
This is simple to do, since we get u_i + v_i directly from tcGRHS.
If we add linear guards, this code will have to be revisited.
Not using 'sup' caused #23814.
-}

tcExpr (HsMultiIf _ alts) res_ty
  = withAppUnpackState Nothing $
    do { alts' <- tcGRHSNE IfAlt tcBody alts res_ty
                  -- See Note [MultiWayIf linearity checking]
       ; res_ty <- readExpType res_ty
       ; return (HsMultiIf res_ty alts') }

tcExpr (HsDo _ do_or_lc stmts) res_ty
  | DoExpr{} <- do_or_lc
  -- ApplicativeDo are typechecked using tcDoStmts
  = withAppUnpackState Nothing $
    do isApplicativeDo <- xoptM LangExt.ApplicativeDo
       if isApplicativeDo
         then tcDoStmts do_or_lc stmts res_ty
         -- Expand expression on the fly otherwise
         -- See Note [Typechecking by expansion: overview]
         else do { hse <- expandDoStmts do_or_lc stmts
                 ; tcHsExpansion hse res_ty }
  | MDoExpr{} <- do_or_lc
  = withAppUnpackState Nothing $
    do hse <- expandDoStmts do_or_lc stmts
       tcHsExpansion hse res_ty
  | otherwise
  -- ListComp and MonadComp are handled by legacy tcDoStmts for now,
  -- The ultimate goal is to handle them via expandDoStmts.
  -- GHCiStmts are handled completely separate
  = withAppUnpackState Nothing $
    tcDoStmts do_or_lc stmts res_ty

tcExpr (HsProc x pat cmd) res_ty
  = do  { (pat', cmd', coi) <- tcProc pat cmd res_ty
        ; return $ mkHsWrapCo coi (HsProc x pat' cmd') }

-- Typechecks the static form and wraps it with a call to 'fromStaticPtr'.
-- See Note [Grand plan for static forms] in GHC.Iface.Tidy.StaticPtrTable for an overview.
-- To type check
--      (static e) :: p a
-- we want to check (e :: a),
-- and wrap (static e) in a call to
--    fromStaticPtr :: IsStatic p => StaticPtr a -> p a

tcExpr (HsStatic free_names expr) res_ty
  = do  { res_ty          <- expTypeToType res_ty
        ; (co, (p_ty, expr_ty)) <- matchExpectedAppTy res_ty
        ; (expr', lie) <- captureConstraints $
                          updLclCtxt (\ctxt -> ctxt { tcl_lexical_givens = emptyLexicalGivens
                                                   , tcl_source_let_views = emptyVarEnv }) $
                          addErrCtxt (StaticFormCtxt expr) $
                          tcCheckPolyExprNC expr expr_ty

        -- Check that the free variables of the static form are top-level defined
        -- It's OK to use nonDetEltsUniqSet here as the only side effects of
        -- checkClosedInStaticForm are error messages.
        -- See (SF2) Note [Grand plan for static forms] in GHC.Iface.Tidy.StaticPtrTable
        ; mapM_ check_free_name (nonDetEltsUniqSet free_names)

        -- Emit an implication that captures the constraints of `expr`,
        -- but with a `ic_info` of StaticFormSkol
        -- See #13499 for an explanation of why this is the right thing to do:
        -- the enclosing skolems must be in scope.
        ; tc_lvl <- getTcLevel  -- No need to bump the level
        ; (implic, ev_binds) <- buildImplicationFor tc_lvl StaticFormSkol [] [] lie
        ; emitImplications implic
        ; let expr'' = mkLHsWrap (mkWpLet ev_binds) expr'

        -- Require the type of the argument to be Typeable.
        ; typeableClass <- tcLookupKnownKeyClass typeableClassKey
        ; typeable_ev <- emitWantedEvVar StaticOrigin $
                         mkTyConApp (classTyCon typeableClass)
                                    [liftedTypeKind, expr_ty]

        -- Wrap the static form with the 'fromStaticPtr' call.
        --   fromStaticPtr :: forall p. (IsStatic p) =>
        --                    forall a. (Typeable a) =>
        --                    StaticPtr a -> p a
        ; fromStaticPtr <- newKnownOccMethod StaticOrigin
                                    fromStaticPtrClassOpOcc [p_ty]
        ; static_ptr_ty_con <- tcLookupKnownOccTyCon staticPtrTyConOcc
        ; let wrap = mkWpEvVarApps [typeable_ev] <.> mkWpTyApps [expr_ty]
              static_expr_ty = mkTyConApp static_ptr_ty_con [expr_ty]
        ; return $ mkHsWrapCo co $
          HsStatic (static_expr_ty, mkHsWrap wrap fromStaticPtr)
                   expr''
        }
  where
    check_free_name :: Name -> TcM ()
    -- Check for free /term/ vars not defined at top level
    -- We use isExternalName as a proxy for top-level-defined
    check_free_name n
      = do { mb_thing <- tcLookupLcl_maybe n
           ; case mb_thing of
               Nothing  -> return ()  -- Imports, tycons, classes allowed
               Just (ATcId {})  -> unless (isExternalName n) $
                                   addErrTc (TcRnStaticFormNotClosed n)

               Just (ATyVar {}) -> return ()  -- Free type variables are allowed
               Just ATcTypeLet{} -> return ()
               Just ATcCaseLet{} -> return ()
               Just AFunExtWitness{} -> addErrTc (TcRnStaticFormNotClosed n)

                   -- Not really expecting these, but we'll get an error from
                   -- elsewhere, so don't produce an error here
               Just (ATcTyCon {})      -> return ()
               Just (APromotionErr {}) -> return ()
               Just (AGlobal {})       -> return () }

-- See Note [Reflecting a checked type operand].
tcExpr expr@(HsEmbTy _ written) expected
  = do { enabled <- xoptM LangExt.DependentTypes
       ; unless enabled $ failWith (TcRnIllegalTypeExpr TypeKeywordSyntax)
       ; case expected of
           Check ty ->
             do { ty' <- liftZonkM (zonkTcType ty)
                ; if isLargeElimResultKind ty'
                  then do
                    { let res_k = toKindMatchableArrows ty'
                    ; checked_ty <- tcCheckEmbeddedTypeAtKind written res_k
                    ; tv_name <- newSysName (mkTyVarOcc "emb")
                    ; let tv = mkTyVar tv_name res_k
                          err_fun = mkHsWrap (mkWpTyApps [liftedRepTy, ty'])
                                             (mkHsVar (noLocA tYPE_ERROR_ID))
                          err_msg = noLocA (HsLit noExtField
                                      (HsStringPrim NoSourceText
                                        (bytesFS (fsLit "evaluated type expression"))))
                          err_call = HsApp noExtField (noLocA err_fun) err_msg
                          wrapped = XExpr (WrapExpr (WpCompose (WpTyApp checked_ty) (WpTyLam tv)) err_call)
                    ; return (XExpr (ExpandedThingTc (HSE (ExprCtxt expr) (noLocA wrapped)))) }
                  else case splitTyConApp_maybe ty' of
                    Just (tc, [kind, _]) ->
                      do { selector <- tcLookupKnownOccId typeRepIdOcc
                         ; let (_, _, rep) = tcSplitSigmaTy (idType selector)
                         ; case splitTyConApp_maybe rep of
                             Just (rep_tc, _) | tc == rep_tc ->
                               do { arg <- tcHsTypeApp written kind
                                  ; let args = [kind, arg]
                                        (theta, actual) = tcSplitPhiTy (piResultTys (idType selector) args)
                                  ; wrap <- instCallWithLocalTypeReps expr written arg args theta
                                  ; let call = mkHsWrap wrap (mkHsVar (noLocA selector))
                                  ; result <- tcWrapResultMono expr call actual expected
                                  ; return (XExpr (ExpandedThingTc (HSE (ExprCtxt expr) (noLocA result)))) }
                             _ -> wrong_context (Just ty) }
                    _ -> wrong_context (Just ty) }
           Infer {} -> wrong_context Nothing }
  where
    is_unadorned_infixexp2 = case unLoc (hswc_body written) of
      HsForEachTy{} -> True
      XHsType HsTypeExistsRn{} -> True
      HsAppTy{} -> True
      _ -> False
    wrong_context mb_ty
      | is_unadorned_infixexp2 = failWith (TcRnUnexpectedTypeSyntaxInTerms ForallTelescopeSyntax)
      | otherwise = failWith (TcRnRetainedQuantificationError (RetainedTypeOperandContext mb_ty))
tcExpr (HsQual _ _ _)     _ = failWith (TcRnIllegalTypeExpr ContextArrowSyntax)
tcExpr (HsForAll _ _ _)   _ = failWith (TcRnIllegalTypeExpr ForallTelescopeSyntax)
tcExpr (HsFunArr _ _ _ _) _ = failWith (TcRnIllegalTypeExpr FunctionArrowSyntax)
tcExpr (HsStar _)         _ = failWith (TcRnIllegalTypeExpr StarKindSyntax)

{- Note [Reflecting a checked type operand]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
In an expression checked against TypeRep t, DependentTypes
allows (type t) and unadorned type arguments to supply the runtime witness.
Check the written type at the expected kind and instantiate the same selector
as typeRep. This requires Typeable t. When the written type references a local
TypeRep witness variable (for example from `foreach (a :: Type)`), wrap that
witness in Typeable's single-method dictionary so compound type arguments such
as `ex5 (Maybe a)` resolve without forcing unused witnesses. An erased forall
binder has no local TypeRep value, so `(type a)` still requires Typeable a.

The ordinary Typeable solver supplies every other part of the witness. It
reduces a type family first, so FT False gives the TypeRep of Int. A type
with no TypeRep, such as Vec n Int for a runtime index n, a stuck family
or a polytype, has no Typeable instance. GHC rejects such an argument at
compile time. It never binds a witness that throws when the program uses it.
Identify TypeRep from the selector's result so that aliases work and a
locally declared type with the same name keeps its ordinary meaning.

The caller can learn the expected witness type from an imported signature.
See Note [Source retained signatures] in GHC.Tc.Gen.HsType.
A required forall argument takes a separate path in GHC.Tc.Gen.App.
It remains erased and requires no Typeable dictionary.
-}

{-
************************************************************************
*                                                                      *
                Record construction and update
*                                                                      *
************************************************************************
-}

tcExpr expr@(RecordCon { rcon_con = L loc qcon@(WithUserRdr _ con_name)
                       , rcon_flds = rbinds }) res_ty
  = do { con_like <- tcLookupConLike qcon
       ; case con_like of
           RealDataCon con
             | not (null (dataConRepArgBinders con)) -> tc_retained_record con
           _ -> tc_ordinary_record con_like }
  where
    orig = OccurrenceOf con_name

    -- Use the dependent application checker in declaration order. Retained
    -- arguments supply the types of the fields that follow them.
    tc_retained_record con = do
      let values = mkNameEnv
            [(unLoc (foLabel (unLoc (hfbLHS field))), hfbRHS field)
            | L _ field <- rec_flds rbinds]
          fields = dataConFieldLabels con
          rep_binders = dataConRepArgBinders con
          supplied fld = lookupNameEnv values (flSelector fld)
          missing_witness field = setSrcSpanA loc $
            failWithTc (TcRnRetainedQuantificationError (RetainedRecordConstruction con_name field))
      forM_ (hsRecFields rbinds) $ \name ->
        unless (any ((== name) . flSelector) fields) $
          failWithTc (badFieldConErr con_name
            (FieldLabelString (fastStringToShortText (occNameFS (nameOccName name)))))
      let missing_ws = [ fld | (fld, Just _) <- zip fields rep_binders
                             , isNothing (supplied fld) ]
      case (fields, missing_ws) of
        ([], _) -> missing_witness Nothing
        (_, w_fld : _) -> missing_witness (Just (flLabel w_fld))
        (_, []) | fields `equalLength` rep_binders -> do
          dflags <- getDynFlags
          site <- getSrcSpanM
          -- See Note [Desugaring record construction] in GHC.HsToCore.Expr.
          let missing fld = wrapGenSpan $ genHsApps (idName rEC_CON_ERROR_ID)
                [genLHsLit (HsStringPrim NoSourceText (bytesFS (mkFastString message)))]
                where message = showSDoc dflags (hcat [ppr site, vbar, ppr (flLabel fld)])
              args = map (\fld -> fromMaybe (missing fld) (supplied fld)) fields
          result <- tcExpr (genHsApps con_name args) res_ty
          checkMissingFields (RealDataCon con) rbinds (dataConOrigArgTys con)
          pure (mkExpandedExprTc expr result)
        _ -> missing_witness Nothing

    tc_ordinary_record con_like
      = do { (res_ty', pack_wrap) <- peelCheckImplicitExists (exprCtOrigin expr) res_ty
        ; (con_expr, con_sigma) <- tcInferConLike con_like
        ; (con_wrap, con_tau)   <- topInstantiate orig con_sigma
              -- a shallow instantiation should really be enough for
              -- a data constructor.
        ; let arity = conLikeArity con_like
              Right (_mas, arg_tys, actual_res_ty) = tcSplitFunTysN arity con_tau

        ; checkTc (conLikeHasBuilder con_like) $
          nonBidirectionalErr (conLikeName con_like)

        ; rbinds' <- tcRecordBinds con_like arg_tys rbinds

        ; let rcon_tc = mkHsWrap con_wrap con_expr
              expr' = RecordCon { rcon_ext = rcon_tc
                                , rcon_con = L loc con_like
                                , rcon_flds = rbinds' }

        ; ret <- mkHsWrap pack_wrap <$> tcWrapResultMono expr expr' actual_res_ty res_ty'

        -- Check for missing fields.  We do this after type-checking to get
        -- better types in error messages (cf #18869).  For example:
        --     data T a = MkT { x :: a, y :: a }
        --     r = MkT { y = True }
        -- Then we'd like to warn about a missing field `x :: True`, rather than `x :: a0`.
        --
        -- NB: to do this really properly we should delay reporting until typechecking is complete,
        -- via a new `HoleSort`.  But that seems too much work.
        ; checkMissingFields con_like rbinds arg_tys

        ; return ret }

-- Record updates via dot syntax are replaced by expanded expressions
-- in the renamer. See Note [Overview of record dot syntax] in
-- GHC.Hs.Expr. This is why we match on 'rupd_flds = Left rbnds' here
-- and panic otherwise.
-- WIP: To be fixed soon expandRecordUpd needs to return HsExpansion and not a separate ds_res_ty
tcExpr expr@(RecordUpd { rupd_expr = record_expr
                       , rupd_flds =
                           RegularRecUpdFields
                             { xRecUpdFields = possible_parents
                             , recUpdFields  = rbnds }
                       })
       res_ty
  = assert (notNull rbnds) $ mkExpandedExprTc expr <$>
    do  { -- Expand the record update. See Note [Record Updates].

        ; (ds_expr, ds_res_ty, err_msg)
            <- expandRecordUpd record_expr possible_parents rbnds res_ty
        ; addErrCtxt err_msg $
          do { -- Typecheck the expanded expression.
               expr' <- tcExpr ds_expr (Check ds_res_ty)
               -- NB: it's important to use ds_res_ty and not res_ty here.
               -- Test case: T18802b.

             ; tcWrapResultMono expr expr' ds_res_ty res_ty
             -- We need to unify the result type of the expanded
             -- expression with the expected result type.
             --
             -- See Note [Unifying result types in tcRecordUpd].
             -- Test case: T10808.
             }
        }

tcExpr e@(RecordUpd { rupd_flds = OverloadedRecUpdFields {}}) _
  = pprPanic "tcExpr: unexpected overloaded-dot RecordUpd" $ ppr e

{-
************************************************************************
*                                                                      *
        Arithmetic sequences                    e.g. [a,b..]
        and their parallel-array counterparts   e.g. [: a,b.. :]

*                                                                      *
************************************************************************
-}

tcExpr (ArithSeq _ witness seq) res_ty
  = tcArithSeq witness seq res_ty

{-
************************************************************************
*                                                                      *
                Template Haskell
*                                                                      *
************************************************************************
-}

-- Here we get rid of it and add the finalizers to the global environment.
-- See Note [Delaying modFinalizers in untyped splices] in GHC.Rename.Splice.
tcExpr (HsTypedSplice ext splice)   res_ty = tcTypedSplice ext splice res_ty
tcExpr e@(HsTypedBracket _ext body) res_ty = tcTypedBracket e body res_ty
tcExpr e@(HsUntypedBracket ps body) res_ty = tcUntypedBracket e body ps res_ty

{-
************************************************************************
*                                                                      *
                Catch-all
*                                                                      *
************************************************************************
-}

-- See Note [Typechecking by expansion: overview]
tcExpr e res_ty
  = do { mb_hse <- tcExpand e
       ; case mb_hse of
           Just hse -> tcHsExpansion hse res_ty
           Nothing  -> pprPanic "tcExpr: unhandled case:" (ppr e) }

{- Note [Runtime Type case refinement via eqTypeRep]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Proposal #378 §4.9 allows runtime pattern matching on a retained
`foreach (a :: Type) ->` binder `a`, whose runtime representation is
`a_rep :: TypeRep @Type a_tv` for a skolem type variable `a_tv :: Type`.

In `case a of { Int -> e1; Bool -> e2; [Char] -> e3; _ -> def }`, each concrete
or in-scope `Typeable` type pattern `PatTy` elaborates to:

  case eqTypeRep @Type @Type @a_tv a_rep (type PatTy) of
    Just HRefl -> e_i
    Nothing    -> <next_branch>

Checking `type PatTy` at `TypeRep @Type beta` reuses `instCallWithLocalTypeReps`
so both standard `Typeable` instances and in-scope `foreach (b :: Type)` witness
variables supply `Typeable` evidence, while matching `Just HRefl` introduces the
nominal equality `a_tv ~ PatTy` on the right-hand side.

The final `<next_branch>` is the catch-all alternative (`_` or a variable
pattern), if there is one. `Type` is an open universe, so a type case without a
catch-all can never be exhaustive. Like any other incomplete match, it is still
accepted: the final `Nothing` branch becomes a `patError` call (the same runtime
failure the desugarer inserts for incomplete `case` expressions), and GHC emits
`TcRnIncompleteTypeCase` under -Wincomplete-patterns. Because the fallback is an
ordinary call to an external error function, the advisory totality check (see
Note [Advisory totality report] in GHC.Tc.Gen.Totality) never
classifies such a binding as checked-structural.
-}

-- | Elaborate a runtime `Type` pattern match on a `foreach (a :: Type)` witness
-- into nested `eqTypeRep` equality checks with an optional final catch-all.
-- See Note [Runtime Type case refinement via eqTypeRep].
tcTypeWitnessCase :: Id -> TcType -> TcType
                  -> MatchGroup GhcRn (LHsExpr GhcRn)
                  -> ExpRhoType
                  -> TcM (Maybe (HsExpr GhcTc))
tcTypeWitnessCase scrut_id scrut_ty mult matches expected = do
  mb_rep <- tcTypeRepTarget_maybe scrut_ty
  case mb_rep of
    Just (scrut_kind, target_ty)
      | tcIsLiftedTypeKind scrut_kind
      , Just a_tv <- getTyVar_maybe target_ty
      , not (isMetaTyVar a_tv) -> do
          let alts = unLoc (mg_alts matches)
          classified <- mapM classify_alt alts
          if not (any is_type_alt classified)
            then pure Nothing
            else case split_type_alts classified of
              Nothing -> failWithTc (TcRnRetainedQuantificationError RetainedCasePatterns)
              Just (ty_alts, mb_catch_match) -> do
                tcEqMult (OccurrenceOf (idName scrut_id)) mult ManyTy
                eq_rep_nm <- lookupOrig
                  (mkGhcInternalModule (fsLit "GHC.Internal.Data.Typeable.Internal"))
                  (mkVarOcc "eqTypeRep")
                hrefl_nm <- lookupOrig
                  (mkGhcInternalModule (fsLit "GHC.Internal.Data.Type.Equality"))
                  (mkDataOcc "HRefl")
                let scrut_var = genLHsVar (idName scrut_id)
                fallback_expr <- case mb_catch_match of
                  Just catch_match ->
                    let fallback_mg = mkMatchGroup (Generated OtherExpansion SkipPmc)
                                        noAnn (wrapGenSpan [catch_match])
                    in pure (wrapGenSpan (HsCase CaseAlt scrut_var fallback_mg))
                  Nothing -> do
                    -- No catch-all: fail at runtime like any incomplete match.
                    -- See Note [Runtime Type case refinement via eqTypeRep].
                    addDiagnosticTc (TcRnIncompleteTypeCase (idName scrut_id))
                    dflags <- getDynFlags
                    site <- getSrcSpanM
                    let message = showSDoc dflags (hcat [ppr site, vbar, text "case"])
                    pure (wrapGenSpan (genHsApps (idName pAT_ERROR_ID)
                      [genLHsLit (HsStringPrim NoSourceText (bytesFS (mkFastString message)))]))
                let mk_branch (pat_loc, pat_wc_ty, grhss) next_expr =
                      let k_ty    = wrapGenSpan (XHsType (HsCoreTyRn scrut_kind))
                          a_ty_rn = wrapGenSpan (XHsType (HsCoreTyRn target_ty))
                          c_k1    = wrapGenSpan (HsAppType Nothing (genLHsVar eq_rep_nm) (HsWC [] k_ty))
                          c_k2    = wrapGenSpan (HsAppType Nothing c_k1 (HsWC [] k_ty))
                          c_a     = wrapGenSpan (HsAppType Nothing c_k2 (HsWC [] a_ty_rn))
                          emb_arg = L pat_loc (HsEmbTy noExtField pat_wc_ty)
                          eq_call = wrapGenSpan (HsApp noExtField
                                      (wrapGenSpan (HsApp noExtField c_a scrut_var)) emb_arg)
                          just_p  = genSimpleConPat justDataConName [genSimpleConPat hrefl_nm []]
                          noth_p  = genSimpleConPat nothingDataConName []
                          just_m  = wrapGenSpan (Match { m_ext = noExtField
                                                       , m_ctxt = CaseAlt
                                                       , m_pats = wrapGenSpan [just_p]
                                                       , m_grhss = grhss })
                          noth_m  = genSimpleMatch CaseAlt [noth_p] next_expr
                          mg      = mkMatchGroup (Generated OtherExpansion SkipPmc)
                                      noAnn (wrapGenSpan [just_m, noth_m])
                      in wrapGenSpan (HsCase CaseAlt eq_call mg)
                    expanded = foldr mk_branch fallback_expr ty_alts
                res_ty' <- expTypeToType expected
                Just <$> tcExpr (unLoc expanded) (mkCheckExpType res_ty')
    _ -> pure Nothing
  where
    classify_alt :: LMatch GhcRn (LHsExpr GhcRn)
                 -> TcM (Either (Maybe (LMatch GhcRn (LHsExpr GhcRn)))
                                (SrcSpanAnnA, LHsWcType GhcRn, GRHSs GhcRn (LHsExpr GhcRn)))
    classify_alt m@(L _ Match { m_pats = L _ [pat@(L ploc _)], m_grhss = grhss })
      | is_catch_all pat = pure (Left (Just m))
      | otherwise = do
          mb_ty <- rn_pat_to_wc_type pat
          case mb_ty of
            Just wc_ty
              | [L _ (GRHS _ [] _)] <- NE.toList (grhssGRHSs grhss)
              -> pure (Right (ploc, wc_ty, grhss))
            _ -> pure (Left Nothing)
    classify_alt _ = pure (Left Nothing)

    is_type_alt Right{} = True
    is_type_alt Left{}  = False

    is_catch_all (L _ (ParPat _ p)) = is_catch_all p
    is_catch_all (L _ WildPat{})    = True
    is_catch_all (L _ VarPat{})     = True
    is_catch_all _                  = False

    -- One or more type alternatives, optionally followed by a single catch-all.
    split_type_alts [Left (Just catch_m)] = Just ([], Just catch_m)
    split_type_alts [] = Just ([], Nothing)
    split_type_alts (Right ty_alt : rest) = do
      (more, catch_m) <- split_type_alts rest
      pure (ty_alt : more, catch_m)
    split_type_alts _ = Nothing

    rn_pat_to_wc_type :: LPat GhcRn -> TcM (Maybe (LHsWcType GhcRn))
    rn_pat_to_wc_type (L _ (EmbTyPat _ (HsTP (HsTPRn wcs _ _) hs_ty))) =
      pure (Just (HsWC wcs hs_ty))
    rn_pat_to_wc_type pat = fmap (HsWC []) <$> rn_pat_to_type pat

    rn_pat_to_type :: LPat GhcRn -> TcM (Maybe (LHsType GhcRn))
    rn_pat_to_type (L l pat) = case pat of
      EmbTyPat _ (HsTP _ hs_ty) -> pure (Just hs_ty)
      ParPat _ inner -> fmap (L l . HsParTy noAnn) <$> rn_pat_to_type inner
      TuplePat _ ps Boxed ->
        fmap (L l . HsTupleTy noAnn HsBoxedOrConstraintTuple) . sequence <$> mapM rn_pat_to_type ps
      ConPat _ (L cl (WithUserRdr rdr nm)) (PrefixCon _ args)
        | nm == dataConName unitDataCon && null args ->
            pure (Just (L l (HsTupleTy noAnn HsBoxedOrConstraintTuple [])))
        | otherwise -> do
            mb_args <- sequence <$> mapM rn_pat_to_type args
            case mb_args of
              Nothing -> pure Nothing
              Just args' -> do
                cl_res <- tcLookupConLike (WithUserRdr rdr nm)
                case cl_res of
                  RealDataCon dc
                    | let tc = dataConTyCon dc
                    , occNameFS (getOccName dc) == occNameFS (getOccName tc) ->
                        let head_ty = L (l2l cl) (HsTyVar noAnn NotPromoted (L cl (WithUserRdr rdr (tyConName tc))))
                        in pure (Just (foldl' (\f a -> L (combineLocsA f a) (HsAppTy noExtField f a)) head_ty args'))
                  _ -> pure Nothing
      _ -> pure Nothing

-- | Open a dot package for one local pattern binding and its body.
-- See Note [Scope for a local erased package pattern].
tcLexicalExistsLet :: HsExpr GhcRn -> LHsLocalBinds GhcRn -> LHsExpr GhcRn
                   -> ExpRhoType -> TcM (Maybe (HsExpr GhcTc))
tcLexicalExistsLet original (L bind_loc (HsValBinds ann (XValBindsLR (HsVBG groups [])))) body expected
  | [(NonRecursive, [L pat_bind_loc binding@PatBind
      { pat_lhs = pat, pat_mods = [], pat_rhs = grhss }])] <- groups
  , GRHSs { grhssGRHSs = L rhs_loc (GRHS rhs_ann [] rhs) NE.:| []
          , grhssLocalBinds = L _ EmptyLocalBinds{} } <- grhss
  = runMaybeT $ do
      dflags <- liftMaybeT getDynFlags
      check_pattern <- if is_strict_let_pat dflags pat
                       then return (return True)
                       else MaybeT (return (lazy_pattern pat))
      (schema, check_schema) <- MaybeT (tcLexicalPackageOperand rhs)
      open_qual <- MaybeT (matchImplicitPayloadPatM schema pat)
      guard =<< liftMaybeT check_pattern
      liftMaybeT $ do
        mult <- newMultiplicityVar
        (checked, actual) <- tcScalingUsage mult $
          if check_schema
            then (, schema) <$> tcCheckMonoExpr rhs schema
            else tcInferRhoFRR FRRPatBind rhs
        result_ty <- expTypeToType expected
        opened <- tcOpenImplicitPackageWith open_qual mult (getLocA rhs) actual checked result_ty $ \payload -> do
          let name = getName payload
              replacement = fmap (\source -> mkExpandedLExpr source (nlHsVar name)) rhs
              binding' = binding
                { pat_ext = extendNameSet (pat_ext binding) name
                , pat_rhs = grhss { grhssGRHSs = L rhs_loc (GRHS rhs_ann [] replacement) NE.:| [] } }
              scope = HsValBinds ann (XValBindsLR (HsVBG [(NonRecursive, [L pat_bind_loc binding'])] []))
          (usage, (decls, body')) <- tcCollectingUsage $
            tcExtendGeneratedIdEnv payload $
              tcLocalBinds scope (tcMonoLExpr body (mkCheckExpType result_ty))
          let (payload_use, body_usage) = popUE usage payload
              rhs_mult = case payload_use of
                MUsage p -> p
                _ -> ManyTy
          tcEqMult (NonLinearPatternOrigin OtherPatternReason pat) rhs_mult mult
          tcEmitBindingUsage body_usage
          return (HsLet noExtField (L bind_loc decls) body')
        return (mkExpandedExprTc original opened)
  where
    lazy_pattern :: LPat GhcRn -> Maybe (TcM Bool)
    lazy_pattern (L _ (ParPat _ nested)) = lazy_pattern nested
    lazy_pattern (L _ (AsPat _ _ nested)) = lazy_pattern nested
    lazy_pattern (L _ (LazyPat _ nested)) = plain_pattern nested
    lazy_pattern p = plain_pattern p

    plain_pattern (L _ (ParPat _ nested)) = plain_pattern nested
    plain_pattern (L _ (AsPat _ _ nested)) = plain_pattern nested
    plain_pattern (L _ (TuplePat _ fields Boxed)) = plain_fields fields
    plain_pattern (L _ (ListPat _ fields)) = plain_fields fields
    plain_pattern (L _ ConPat { pat_con = L _ name, pat_args = args }) = do
      fields_ok <- plain_fields (hsConPatArgs args)
      return $ do
        con_like <- tcLookupConLike name
        case con_like of
          RealDataCon con
            | let tc = dataConTyCon con
            , isBoxedDataTyCon tc || (isNewTyCon tc && isLiftedTypeKind (tyConResKind tc))
            , isVanillaDataCon con
            , null (dataConStupidTheta con)
            , null (dataConRepArgBinders con)
            -> fields_ok
          _ -> return False
    plain_pattern _ = Nothing

    plain_fields fields = do
      checks <- traverse plain_field fields
      return (and <$> sequence checks)

    plain_field (L _ (ParPat _ nested))  = plain_field nested
    plain_field (L _ (AsPat _ _ nested)) = plain_field nested
    plain_field (L _ (LazyPat _ nested)) = plain_field nested
    plain_field (L _ VarPat{}) = Just (return True)
    plain_field (L _ WildPat{}) = Just (return True)
    plain_field pat = plain_pattern pat

    is_strict_let_pat dflags lpat
      | xopt LangExt.Strict dflags = not (is_lazy_strict lpat)
      | otherwise                  = has_outer_bang lpat
      where
        is_lazy_strict (L _ (LazyPat _ _))  = True
        is_lazy_strict (L _ (VarPat _ _))   = True
        is_lazy_strict (L _ (ParPat _ p))   = is_lazy_strict p
        is_lazy_strict (L _ (AsPat _ _ p))  = is_lazy_strict p
        is_lazy_strict (L _ (SigPat _ p _)) = is_lazy_strict p
        is_lazy_strict _                    = False

        has_outer_bang (L _ (BangPat _ _))  = True
        has_outer_bang (L _ (ParPat _ p))   = has_outer_bang p
        has_outer_bang (L _ (AsPat _ _ p))  = has_outer_bang p
        has_outer_bang (L _ (SigPat _ p _)) = has_outer_bang p
        has_outer_bang _                    = False
tcLexicalExistsLet _ _ _ _ = return Nothing

{- Note [Scope for a local erased package pattern]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
In let (value, reader) = package in reader value, the two fields mention
the same witness. Open the declared dot package once. Bind the witness
around the original pattern binding and its body. Replace the original
RHS with the shared payload Id. Then use tcLocalBinds to infer the pattern
binding and check its usage. Include the payload Id in the binding's
free variables, since it carries the local witness. Keep the result type
outside the opening. Keep the generated Id out of relevant bindings in
error messages so the report shows the user's fields and package.

The opening is lazy for every pattern. Keep the source pattern so ordinary
desugaring determines whether the binding forces the tuple before its body.
A source bang or the Strict default forces the tuple to WHNF. A source
tilde keeps it lazy, including under Strict. See Note [decideBangHood]
in GHC.HsToCore.Utils. The type of the complete let cannot mention the
hidden witness in any of these cases.

Allocate the payload multiplicity outside the opening. Use it to scale the
producer and annotate the payload Id. Equate it with the use of the synthetic
RHS from tcLocalBinds without using coercion evidence. This preserves the
ordinary restriction on lazy bindings. A strict match may reuse the payload
Id as its Core case binder
(see matchSinglePat in GHC.HsToCore.Match). Delete the synthetic Id from
the usage environment before leaving the opening.

Restrict this entry to an unsigned singleton nonrecursive binding with
an unguarded RHS. A lazy pattern can match a boxed tuple, an ordinary
list, a vanilla boxed data constructor or a vanilla lifted newtype.
Check each nested pattern in the same way. No constructor in the pattern
can bring its own local evidence into scope.

The payload pattern can fail. In let Just x = p in show x, the package
provides the witness and the dictionary even if the payload is Nothing.
The ordinary pattern binding checks for Just when the body demands x.
Keep that binding intact so an unused x does not force the match.

Open a qualified pair only when the pattern selects its payload.
The Given scopes over this binding and its body. Draft proposal #473's
IGiven rule has a wider scope.
See also Note [Typechecking pattern bindings] in GHC.Tc.Gen.Bind.
-}

-- | Elaborate a nonrecursive index definition through dependent application.
-- See Note [Equality for lazy local definitions].
tcNativeLet :: HsExpr GhcRn -> LHsLocalBinds GhcRn -> LHsExpr GhcRn -> Type
            -> TcM (Maybe (HsExpr GhcTc))
tcNativeLet original (L loc (HsValBinds ann (XValBindsLR (HsVBG groups sigs)))) body expected
  | not (null groups), all isTypeLSig sigs
  , Just bindings <- traverse nonrec_fun groups
  = tcWithLocalTySyns syn_sigs $
    do { direct <- case (bindings, val_sigs) of
           ([L _ FunBind { fun_id = name, fun_matches = matches }], [])
             | Just rhs <- lazyLetRhs matches -> named_argument name rhs
           _ -> return Nothing
       ; case direct of
           Just expr -> return (Just (mkExpandedExprTc original expr))
           Nothing -> do
             -- See Note [Checking the body of a native let].
             { expr <- foldr check_binding (tcPolyLExpr body (Check expected)) bindings
             ; return (Just (mkExpandedExprTc original (unLoc expr))) } }
  where
    (syn_sigs, val_sigs) = partition isLocalTySynLSig sigs

    nonrec_fun (NonRecursive, [binding@(L _ FunBind{})]) = Just binding
    nonrec_fun _ = Nothing

    sigs_for :: Name -> [LSig GhcRn]
    sigs_for target = mapMaybe narrow val_sigs
      where
        narrow (L s_loc (TypeSig x mods names wc_ty))
          | let matching = [l_nm | l_nm@(L _ nm) <- names, nm == target]
          , not (null matching)
          = Just (L s_loc (TypeSig x mods matching wc_ty))
        narrow s@(L _ (XSig (IdSig ident)))
          | idName ident == target
          = Just s
        narrow _ = Nothing

    check_binding :: LHsBind GhcRn -> TcM (LHsExpr GhcTc) -> TcM (LHsExpr GhcTc)
    check_binding binding@(L _ FunBind { fun_id = L _ name }) rest
      | [L s_loc (TypeSig _ [] [_] wc_ty)] <- b_sigs
      , not (isCompleteHsSig wc_ty)
      , HsWC { hswc_body = L _ (HsSig { sig_bndrs = bndrs, sig_body = sig_body }) } <- wc_ty
      , null (hsOuterTyVarNames bndrs)
      , (Nothing, _) <- splitLHsQualTy sig_body
      = do { ambient <- tcRetainedAmbientIndices RetainedLocalSignatureIndex sig_body
           ; if isEmptyNameEnv ambient
             then tcNonRecLets [binding] b_sigs check_group rest
             else do
               { (wcs, wcx, tv_prs, theta, tau, calls) <-
                   setSrcSpanA s_loc $
                     tcHsPartialSigType RejectSigCalls (FunSigCtxt name NoRRC) wc_ty
               ; if isNothing wcx && null tv_prs && null theta && null calls
                 then do
                   { (checked, body') <- tcExtendNameTyVarEnv wcs $
                                           tcNonRecLetAtType name tau binding rest
                   ; let binds = HsValBinds ann (XValBindsLR (HsVBG [(NonRecursive, checked)] []))
                   ; return (L (getLoc body') (HsLet noExtField (L loc binds) body')) }
                 else tcNonRecLets [binding] b_sigs check_group rest } }
      | [] <- b_sigs
      , FunBind { fun_matches = matches } <- unLoc binding
      , Just rhs <- lazyLetRhs matches
      = do { mb_tau <- known_nested_exists_rhs rhs
           ; case mb_tau of
               Just tau -> do
                 { (checked, body') <- tcNonRecLetAtType name tau binding rest
                 ; let binds = HsValBinds ann (XValBindsLR (HsVBG [(NonRecursive, checked)] []))
                 ; return (L (getLoc body') (HsLet noExtField (L loc binds) body')) }
               Nothing -> tcNonRecLets [binding] b_sigs check_group rest }
      | otherwise = tcNonRecLets [binding] b_sigs check_group rest
      where
        b_sigs = sigs_for name

        known_nested_exists_rhs :: LHsExpr GhcRn -> TcM (Maybe TcType)
        known_nested_exists_rhs e = case unLoc (stripParensLHsExpr e) of
          HsVar _ lname -> do
            let nm = unLocWithUserRdr lname
            mb_id <- if isExternalName nm
                     then discardErrs $ tryTcDiscardingErrs (pure Nothing) (tcLookupIdMaybe nm)
                     else do
                       lcl <- tcLookupLcl_maybe nm
                       pure $ case lcl of
                         Just (ATcId { tct_id = v }) -> Just v
                         Just (AGlobal (AnId v))     -> Just v
                         _                           -> Nothing
            case mb_id of
              Just ident -> do
                ty <- liftZonkM (zonkTcType (varType ident))
                pure $ if is_ground_nested_exists ty then Just ty else Nothing
              Nothing -> pure Nothing
          _ -> pure Nothing

        is_ground_nested_exists :: TcType -> Bool
        is_ground_nested_exists ty
          | ExistsTy{} <- coreFullView ty = False
          | otherwise = isFamFreeTy ty
                        && all (\v -> isTyVar v && not (isMetaTyVar v)) (tyCoVarsOfTypeList ty)
                        && has_exists_no_pi [] ty

        has_exists_no_pi :: [TyVar] -> TcType -> Bool
        has_exists_no_pi bound t = case coreFullView t of
          ExistsTy _ b body -> no_pi_or_forall (b : bound) (tyVarKind b)
                               && no_pi_or_forall (b : bound) body
          TyConApp _ args   -> any (has_exists_no_pi bound) args
                               && all (no_pi_or_forall bound) args
          AppTy f a         -> (has_exists_no_pi bound f || has_exists_no_pi bound a)
                               && no_pi_or_forall bound f && no_pi_or_forall bound a
          _                 -> False

        no_pi_or_forall :: [TyVar] -> TcType -> Bool
        no_pi_or_forall bound t = case coreFullView t of
          DepFunTy{}        -> False
          ForAllTy{}        -> False
          ExistsTy _ b body -> no_pi_or_forall (b : bound) (tyVarKind b)
                               && no_pi_or_forall (b : bound) body
          FunTy _ _ m a r   -> all (no_pi_or_forall bound) [m, a, r]
          TyConApp _ args   -> all (no_pi_or_forall bound) args
          AppTy f a         -> no_pi_or_forall bound f && no_pi_or_forall bound a
          TyVarTy v         -> v `elem` bound || not (isMetaTyVar v)
          _                 -> True
    check_binding binding rest = tcNonRecLets [binding] [] check_group rest

    check_group checked rest = do
      refined <- tcOptionalLet checked rest expected
      case refined of
        Just expr -> return (L (noAnnSrcSpan (combineSrcSpans (locA loc) (getLocA body))) expr)
        Nothing -> do
          body' <- rest
          let binds = HsValBinds ann (XValBindsLR (HsVBG [(NonRecursive, checked)] []))
          return (L (getLoc body') (HsLet noExtField (L loc binds) body'))

    named_argument name rhs = runMaybeT $ do
        value <- candidate rhs
        index <- MaybeT (pure (Core.retainedArgIndex value))
        let domain = typeKind index
        guard (isNativeOpaqueValueType domain)
        template_name <- liftMaybeT (newSysName (mkTyVarOcc "let_index"))
        let template = mkTyVar template_name domain
        result <- MaybeT (pure (abstractNativeIndices [(index, template)] expected))
        guard (anyFreeVarsOfType (== template) result)
        liftMaybeT $ do
            (checked, argument, arg_ue) <- tcRetainedArg domain rhs
            tcScalingUsage ManyTy (tcEmitBindingUsage arg_ue)
            let binder = mkLocalId (unLoc name) ManyTy domain
                equality = mkNomEqPred (TermVarTy binder) index
                signature = mkDepFunTy binder (mkPhiTy [equality] expected)
                pat = L (l2l (getLoc name)) (VarPat noExtField name)
                row = genSimpleMatch (LamAlt LamSingle) [pat] body
                matches = mkMatchGroup (Generated OtherExpansion SkipPmc) noAnn (wrapGenSpan [row])
                lambda = wrapGenSpan (HsLam noAnn LamSingle matches)
            fun <- tcWithSourceLetView binder index (tcCheckMonoExprNC lambda signature)
            let result_ty = applyTypeToArgs signature [checked]
                app = XExpr (RetainedAppTc DepFunVisible result_ty fun argument)
            tcWrapResult (unLoc body) app result_ty (Check expected)
    candidate :: LHsExpr GhcRn -> MaybeT TcM Core.CoreExpr
    candidate (L _ expr) = case expr of
      HsPar _ e -> candidate e
      HsApp _ f a -> Core.App <$> candidate f <*> candidate a
      OpApp _ a f b -> Core.mkApps <$> candidate f <*> traverse candidate [a, b]
      HsVar _ lname -> do
        thing <- liftMaybeT (tcLookup (unLocWithUserRdr lname))
        env <- liftMaybeT getGblEnv
        let occurrence var = MaybeT (pure (Core.Var <$> sourceTableOccurrence env var))
        case thing of
          ATcId { tct_id = var } -> occurrence var
          AGlobal (AnId var) -> occurrence var
          AGlobal (AConLike (RealDataCon dc)) -> return (Core.Var (dataConWorkId dc))
          _ -> mzero
      _ -> mzero
tcNativeLet _ _ _ _ = return Nothing

{- Note [Equality for lazy local definitions]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Suppose a result mentions times rows cols, and the body binds
cells = times rows cols. Check the body as a local function with type

  foreach (cells :: Nat) -> (cells ~ times rows cols) => result

Apply it to the original RHS once. The retained application checks the
actual function identities, operands, and domain. Substitution into the
equality makes the evidence argument reflexive. tcWrapResult still asks
the solver to discharge the actual predicate. The evidence argument is
an erased CoVar. The body can use cells twice or ignore it. Mark the
synthetic lambda and its match as generated. Keep the user's spans on
the binder, the RHS, and the body for diagnostics.

Select this rule from the result type and a read-only view of the renamed
RHS. Look up a same-module function in the completed type environment.
An earlier occurrence can lack its source table. The prepass registers no
equation use. The retained argument checker records the selected owners.
Neither the view nor the type match constructs evidence. Leave other
lets to ordinary binding checks, including recursive groups and Strict
bindings. A class selector alone supplies no checked index. Choosing a
global instance here could change the meaning of ordinary multiplication
under a local Num dictionary. Agda's let conversion motivates the equality
(Norell, 2007; GHC Proposal #378, §4.6); the lazy value argument preserves
Haskell sharing.

Note [Checking the body of a native let]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Check the body of a native let with tcPolyLExpr, as tcBody checks an
equation RHS. tcPolyExprCheck reads a body such as Fin x as a type when
the expected type is Type. tcMonoLExpr does not do this. Then Fin x
fails with GHC-01928.

This matters for a where clause too. prepareUnguardedWhere moves the
where clause of one unguarded equation into a let around its RHS. So

  h :: Nat -> Type
  h x = Fin x
    where z = Zero

must check like the same equation without the where clause. The binding
site of Fin must not depend on a local binding (GHC Proposal #378, §4.3,
Lexical Scoping Principle).
-}

-- | Check a local definition in the scope of the preceding definitions.
-- See Note [Optional equality for an overloaded let].
tcOptionalLet :: LHsBinds GhcTc -> TcM (LHsExpr GhcTc) -> Type -> TcM (Maybe (HsExpr GhcTc))
tcOptionalLet checked rest expected
  | Just (binder, ev_binds, rhs_kind) <- case checked of
      [L _ (XHsBindsLR (AbsBinds { abs_tvs = [], abs_ev_vars = [], abs_ev_binds = evs
             , abs_exports = [ABE { abe_poly = public, abe_mono = mono, abe_wrap = WpHole
                                  , abe_prags = SpecPrags [] }], abs_binds = inner }))] ->
          do { (value, rhs_kind) <- binding_rhs inner
             ; guard (value == mono && varType value `tcEqType` varType public)
             ; return (public, evs, rhs_kind) }
      _ -> (\(b, rk) -> (b, [], rk)) <$> binding_rhs checked
  = runMaybeT $ do
      strict <- liftMaybeT (xoptM LangExt.Strict)
      guard (not strict)
      initial <- liftMaybeT (liftZonkM (zonkId binder))
      let mult = idMult initial
          flexible = maybe False isMetaTyVar (getTyVar_maybe mult)
          is_fun = isNativeIndexFunctionId (setIdMult initial ManyTy)
          is_value = not is_fun && isNativeOpaqueValueId (setIdMult initial ManyTy)
      guard ((is_value || is_fun) && (isManyTy mult || flexible))
      if is_value
        then case rhs_kind of
          LazyValueRhs rhs -> do
            (canonical, owners, methods) <- MaybeT (tcOptionalLetOperand rhs)
            index <- MaybeT (pure (Core.retainedArgIndex canonical))
            guard (typeKind index `tcEqType` idType initial)
            step <- prepare_step initial rhs canonical index owners methods
            liftMaybeT (tcSubMult (OccurrenceOf (idName initial)) ManyTy mult)
            value <- liftMaybeT (liftZonkM (zonkId binder))
            guard (isNativeOpaqueValueId value && not (isNativeIndexFunctionId value))
            liftMaybeT (unLoc <$> emit_steps [(value, foldr mkHsDictLet rhs ev_binds, canonical, index, step)] rest)
          LazyUnaryRhs{} -> mzero
        else do
          let (mb_param, target_expr, fallback_rhs) = case rhs_kind of
                LazyValueRhs rhs -> (Nothing, rhs, rhs)
                LazyUnaryRhs param body lam_rhs -> (Just param, body, lam_rhs)
          (intermediates, (canonical, owners, methods)) <-
            MaybeT (tcOptionalLetFunctionOperand mb_param target_expr (idType initial))
          prep_intermediates <- forM intermediates $
            \(tmp, tmp_rhs, tmp_can, tmp_owners, tmp_methods) -> do
              tmp_index <- MaybeT (pure (Core.nativeIndexFunctionArgIndex tmp_can))
              guard (typeKind tmp_index `tcEqType` idType tmp)
              deps <- prepare_step tmp tmp_rhs tmp_can tmp_index tmp_owners tmp_methods
              return (tmp, tmp_rhs, tmp_can, tmp_index, deps)
          index <- MaybeT (pure (Core.nativeIndexFunctionArgIndex canonical))
          guard (typeKind index `tcEqType` idType initial)
          main_deps <- prepare_step initial fallback_rhs canonical index owners methods
          liftMaybeT (tcSubMult (OccurrenceOf (idName initial)) ManyTy mult)
          value <- liftMaybeT (liftZonkM (zonkId binder))
          guard (isNativeIndexFunctionId value)
          liftMaybeT $ unLoc <$>
            emit_steps (prep_intermediates ++ [(value, foldr mkHsDictLet fallback_rhs ev_binds, canonical, index, main_deps)]) rest
  | otherwise = return Nothing
  where
    prepare_step _ _ _ _ owners methods = do
      let uses = [(dfun, sel, target) | (_, dfun, sel, target) <- methods]
          guards = [(wanted, dfun) | (wanted, dfun, _, _) <- methods]
      dependencies <- MaybeT (optionalSourceUses owners uses)
      return (guards, dependencies)

    emit_steps [] action = action
    emit_steps ((value, rhs, canonical, index, (guards, dependencies)) : steps) action = do
      proof <- newEvVar (mkNomEqPred (TermVarTy value) index)
      traceTc "tcOptionalLet" (ppr value <+> dcolon <+> ppr (idType proof) $$ ppr guards)
      (binds, body') <- setSrcSpan (nameSrcSpan (idName value)) $
                        checkSourceLetConstraints (idName value) guards proof $
                        tcWithSourceLetView value index $
                        emit_steps steps action
      registerOptionalSourceUses binds proof dependencies
      return (L (getLoc body') (XExpr (NativeLetAlias rhs (PendingSourceLetRhs binds canonical) value proof expected (mkHsDictLet binds body'))))

    binding_rhs [L bind_loc FunBind { fun_ext = (WpHole, []), fun_id = L _ binder, fun_matches = matches }]
      | Just rhs <- lazyLetRhs matches = Just (binder, LazyValueRhs rhs)
      | MG { mg_alts = L alts_loc [L match_loc match] } <- matches
      , Match { m_ctxt = FunRhs { mc_strictness = NoSrcStrict }
              , m_pats = L _ [pat]
              , m_grhss = grhss } <- match
      , Just param <- lazy_var_pat pat
      , Just body <- unguardedRhs grhss
      = let lam_match = L match_loc (match { m_ctxt = LamAlt LamSingle })
            lam_rhs = L bind_loc (HsLam noAnn LamSingle (matches { mg_alts = L alts_loc [lam_match] }))
        in Just (binder, LazyUnaryRhs param body lam_rhs)
    binding_rhs _ = Nothing

    lazy_var_pat (L _ (ParPat _ pat)) = lazy_var_pat pat
    lazy_var_pat (L _ (VarPat _ (L _ var))) = Just var
    lazy_var_pat _ = Nothing

data LazyBindingRhs
  = LazyValueRhs (LHsExpr GhcTc)
  | LazyUnaryRhs Id (LHsExpr GhcTc) (LHsExpr GhcTc)

{- Note [One-operand local function aliases]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A nonrecursive local function can be an alias of one operand:

  k y = s y          -- s is a retained function
  k   = succN        -- succN has checked equations

'tcOptionalLetFunctionOperand' reads such a body as a chain with one operand,
as it reads k y = s (s y) as a chain with two operands. The canonical RHS of
k is the operand, and the index of k is the index of the operand. The type
of the operand must be the type of k, because the desugarer applies the
retained body to the canonical RHS.

A data constructor such as Succ is not an alias here. Its worker has a
linear arrow, and its Core index is the opaque TermVarTy of the worker, so
h x = Succ x keeps the ordinary let.
-}

{- Note [Repacking through a local binding]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Consider this ordinary function with a checked result of type Packed a:

    swap p = let result = case p of (xs, ys) -> (ys, xs) in result

Inferring the local RHS makes the two hidden lengths escape the inner
case. The result context already supplies the package type. Use it to
check the binding, as for a complete local signature. A single variable
case that returns the variable can use the same input type for its
scrutinee. Keep the original binding or match and its multiplicity checks.

Only the exact returned binder transmits the expected type. The existing
implicit result check packs each witness in the scope that introduced it.
This follows Elab-Gen's scope rule (Eisenberg et al., ICFP 2021; GHC Proposal #473).
No witness enters the binding's type. An inferred result, a recursive or signed
let, and other case patterns keep their ordinary checking rules.
-}

{- Note [Signed and grouped local indices]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Check each dependency-sorted nonrecursive binding together with its own
written type signatures before entering the implication for its remaining
siblings and body. Thus a later local signature or RHS may reference an
earlier local index binding without making that equality available in the
index binding's own definition. When a monomorphic partial signature
references an earlier local index, check its RHS directly at the partial
tau type with tcNonRecLetAtType so wildcard metavariables unify in the
enclosing scope without generalising a retained type.

tcPolyCheck represents a complete signature by an AbsBinds with one export.
The body uses the public Id. Its checked RHS binds a fresh inner Id. Read
the RHS only when the export and equation have identity wrappers and bind
no evidence, type variables or pragmas. A qualified or polymorphic signature
can abstract inside the FunBind wrapper even when the AbsBinds lists are empty.
Use ordinary let bindings for other checked forms.
-}

{- Note [Optional equality for an overloaded let]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
For let cells = rows * cols, check the binding with the ordinary let
generalisation and usage rules. Inspect the checked RHS inside the scope
of the resulting binding. A simple monomorphic RHS can supply both the
dictionary Wanted for the written (*) and a candidate checked product.
An abstracted binding or a binding with wrappers keeps ordinary checking.
A nonrecursive binder can still have a flexible multiplicity. The recovered
RHS uses only unrestricted operands. Set the binder to Many in its original
scope before the body enters an implication. Preserve a rigid One.

Capture the body's constraints under an implication. Let the solver offer
cells ~# times rows cols only if the evidence for the original RHS selects
the dictionary that certifies times. A Given Num Nat can supply a different
method. The program may still use cells at runtime without its equality.
The body can also return a vector built independently at times rows cols.

When the body uses the proof, record the method and equation dependencies
and validate the eventual RULES. Desugaring must discharge that same proof
by retained application at the canonical product. Otherwise desugar the
written RHS once as an ordinary lazy let.
-}

{- Note [Matching an implicit existential payload]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A data constructor for the declared payload type can request an opening
in a case, as an application can request one with its formal domain.
An ordinary case first checks its scrutinee and multiplicity. Open the
checked package around the whole match, with the result type outside
the witness scope. Keep the ordinary case match checker. A constructor
demand, lazy pattern, and GADT refinement keep their ordinary meaning.

A variable or wildcard alone matches the package. A pattern synonym
can also match the package at its declared type. Require a real data
constructor of the payload type before selecting the opening. The
checked dot type is sufficient in a client that imports the schema.
-}

{- Note [Checking a lexical existential case]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A sole Pack alternative opens the package with a fresh type skolem and a
payload. Prepare the result type at the outer level so it cannot mention the
skolem. Use the same implication machinery as constructor patterns for
constraints in the payload match and its right-hand side.

Translate the payload pattern to an ordinary case inside Unpack. A variable
or wildcard does not demand the payload in a lazy module. An ordinary strict
payload pattern, such as Just x, demands it in the usual way. The scope of the
skolem covers the payload pattern and the whole alternative. A wildcard
witness still needs this skolem to type the payload. Only a written witness
name enters the source type environment.

When the scrutinee has dot binders before the bar package, open the dot
binders around the explicit match. Keep the result type outside both
openings. The written Pack pattern still binds the bar witness, and its
payload pattern still determines demand.
-}

-- | Classify an opaque call after ordinary expression and usage checking.
-- See Note [Source opaque call refinement] in GHC.Tc.Gen.Match,
-- Note [Checked source call arguments], and Note [Signed source call beta].
checkedNativeCallIndex :: LHsExpr GhcTc -> Type -> TcM (Maybe Type)
checkedNativeCallIndex expr result_ty
  = do { env <- getGblEnv
       ; case unLoc (strip_parens_and_scc expr) of
           HsApp _ fun _ | local_head env fun -> do
             { mb_core <- tcExprToRetainedCore (RCM_CaseCallArg emptyNameEnv) expr
             ; result_ty <- liftZonkM (zonkTcType result_ty)
             ; return $ do
                 (core, _, _) <- mb_core
                 index <- case source_index env core of
                   Just index -> Just index
                   Nothing    -> Core.exprToNativeCaseIndex core
                 guard (typeKind index `eqType` result_ty)
                 return index }
           _ -> return Nothing }
  where
    strip_parens_and_scc e = case unLoc (stripParensLHsExpr e) of
      HsPragE _ (HsPragSCC{}) inner -> strip_parens_and_scc inner
      _                             -> stripParensLHsExpr e

    -- A head with a source table, or a retained function variable.
    -- See Note [Source opaque call refinement] in GHC.Tc.Gen.Match.
    local_head :: TcGblEnv -> LHsExpr GhcTc -> Bool
    local_head env fun = case unLoc (strip_parens_and_scc fun) of
      XExpr (WrapExpr (WpCast _) inner) -> local_head env (noLocA inner)
      XExpr (WrapExpr _ inner@HsVar{}) -> local_head env (noLocA inner)
      HsApp _ inner _ -> local_head env inner
      HsAppType _ inner _ -> local_head env inner
      HsVar _ (L _ f) -> isNativeIndexFunctionId f || isJust (source_owner env f)
      _ -> False

    -- A function of the current module gets its source table at the end of
    -- the module. Until then, the Id with the table is in tcg_type_env.
    source_owner env f = do
      owner <- sourceTableOccurrence env f
      owner <$ sourceTableId_maybe owner

    source_index env core
      | (Core.Var f, args) <- Core.collectArgs core
      , Just owner <- source_owner env f
      = Core.nativeSourceCallIndex (Core.mkApps (Core.Var owner) args)
      | otherwise = Nothing

{- Note [Signed source call beta]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
When 'RCM_CaseCallArg' in 'GHC.Tc.Gen.App.tcExprToRetainedCore' inspects a call
@((\x -> body) :: A -> A) arg@ with a closed plain @A -> A@ signature, no
@-XStrict@, and a zonked 'ManyTy' index binder @x@, reconstruct a temporary
@Core.App (Core.Lam x core_body) core_arg@ for 'GHC.Core.exprToNativeIndex'
without re-checking or altering execution (Norell, PhD thesis, Chalmers, 2007;
GHC Proposal #378, §4.7). See Note [Source opaque call refinement] in
GHC.Tc.Gen.Match.

Note [Cases on a cast callback result]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
When a case scrutinee casts a partial callback call @f x@ by a representational
coercion before applying @y@ (for example @f :: Bool -> Result 'True@ where
@Result 'True@ reduces to @Bool -> Ordering@), 'tcExprToRetainedCore' follows
nominal family equations on the source type to expose the arrow, unifies it
with the cast target, and builds the nominal cast expected by
'GHC.Core.exprToNativeCaseIndex' (Norell, PhD thesis, Chalmers, 2007; Cockx and
Abel, ICFP 2018). See Note [Checking a cast retained callback] in GHC.Tc.Gen.App.

Note [Checked source call arguments]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
'RCM_CaseCallArg' reconstructs a temporary Core spine from the checked 'HsExpr'
'GhcTc' using 'dataConWrapId' so 'GHC.Core.exprToNativeCaseIndex' validates
constructor wrappers, saturation, and domains without re-running expression or
usage checks. See Note [Source opaque call refinement] in GHC.Tc.Gen.Match.
-}

{-
************************************************************************
*                                                                      *
                Expansion Expressions (XXExprGhcRn)
*                                                                      *
************************************************************************
-}

tcHsExpansion :: HsExpansion GhcRn -> ExpRhoType -> TcM (HsExpr GhcTc)
tcHsExpansion (HSE { hse_ctxt = o, hse_exp = e }) res_ty
   = do { e' <- tcMonoLExpr e res_ty
        ; return $ XExpr $ ExpandedThingTc $
          HSE { hse_ctxt = o, hse_exp = e' } }


{-
************************************************************************
*                                                                      *
                Arithmetic sequences [a..b] etc
*                                                                      *
************************************************************************
-}

tcArithSeq :: Maybe (SyntaxExpr GhcRn) -> ArithSeqInfo GhcRn -> ExpRhoType
           -> TcM (HsExpr GhcTc)

tcArithSeq witness seq@(From expr) res_ty
  = do { (wrap, elt_mult, elt_ty, wit') <- arithSeqEltType witness res_ty
       ; expr' <-tcScalingUsage elt_mult $ tcCheckPolyExpr expr elt_ty
       ; enum_from <- newKnownOccMethod (ArithSeqOrigin seq)
                              enumFromClassOpOcc [elt_ty]
       ; return $ mkHsWrap wrap $
         ArithSeq enum_from wit' (From expr') }

tcArithSeq witness seq@(FromThen expr1 expr2) res_ty
  = do { (wrap, elt_mult, elt_ty, wit') <- arithSeqEltType witness res_ty
       ; expr1' <- tcScalingUsage elt_mult $ tcCheckPolyExpr expr1 elt_ty
       ; expr2' <- tcScalingUsage elt_mult $ tcCheckPolyExpr expr2 elt_ty
       ; enum_from_then <- newKnownOccMethod (ArithSeqOrigin seq)
                              enumFromThenClassOpOcc [elt_ty]
       ; return $ mkHsWrap wrap $
         ArithSeq enum_from_then wit' (FromThen expr1' expr2') }

tcArithSeq witness seq@(FromTo expr1 expr2) res_ty
  = do { (wrap, elt_mult, elt_ty, wit') <- arithSeqEltType witness res_ty
       ; expr1' <- tcScalingUsage elt_mult $ tcCheckPolyExpr expr1 elt_ty
       ; expr2' <- tcScalingUsage elt_mult $ tcCheckPolyExpr expr2 elt_ty
       ; enum_from_to <- newKnownOccMethod (ArithSeqOrigin seq)
                              enumFromToClassOpOcc [elt_ty]
       ; return $ mkHsWrap wrap $
         ArithSeq enum_from_to wit' (FromTo expr1' expr2') }

tcArithSeq witness seq@(FromThenTo expr1 expr2 expr3) res_ty
  = do { (wrap, elt_mult, elt_ty, wit') <- arithSeqEltType witness res_ty
        ; expr1' <- tcScalingUsage elt_mult $ tcCheckPolyExpr expr1 elt_ty
        ; expr2' <- tcScalingUsage elt_mult $ tcCheckPolyExpr expr2 elt_ty
        ; expr3' <- tcScalingUsage elt_mult $ tcCheckPolyExpr expr3 elt_ty
        ; eft <- newKnownOccMethod (ArithSeqOrigin seq)
                              enumFromThenToClassOpOcc [elt_ty]
        ; return $ mkHsWrap wrap $
          ArithSeq eft wit' (FromThenTo expr1' expr2' expr3') }

-----------------
arithSeqEltType :: Maybe (SyntaxExpr GhcRn) -> ExpRhoType
                -> TcM (HsWrapper, Mult, TcType, Maybe (SyntaxExpr GhcTc))
arithSeqEltType Nothing res_ty
  = do { res_ty <- expTypeToType res_ty
       ; (coi, elt_ty) <- matchExpectedListTy res_ty
       ; return (mkWpCastN coi, OneTy, elt_ty, Nothing) }
arithSeqEltType (Just fl) res_ty
  = do { ((elt_mult, elt_ty), fl')
           <- tcSyntaxOp ListOrigin fl [SynList] res_ty $
              \ [elt_ty] [elt_mult] -> return (elt_mult, elt_ty)
       ; return (idHsWrapper, elt_mult, elt_ty, Just fl') }

----------------

-- | Typecheck an explicit tuple @(a,b,c)@ or @(\#a,b,c\#)@.
--
-- The first argument gives missing-field multiplicities in source order.
tcCheckExplicitTuple :: [Mult]
                     -> [HsTupArg GhcRn]
                     -> [TcSigmaType]
                          -- ^ Argument types.
                          -- This function ensures they all have
                          -- a fixed runtime representation.
                     -> TcM [HsTupArg GhcTc]
tcCheckExplicitTuple mults args tys
  = do massert (equalLength args tys)
       checkTupSize (length args)
       go 1 mults args tys
  where
    -- Check fields and consume missing-field multiplicities in source order.
    go :: Int -> [Mult] -> [HsTupArg GhcRn] -> [TcType] -> TcM [HsTupArg GhcTc]
    go _ [] [] [] = return []
    go i (mult : mults) (Missing{} : args) (arg_ty : tys)
      = do { hasFixedRuntimeRep_syntactic (FRRUnboxedTupleSection i) arg_ty
           ; args' <- go (i+1) mults args tys
           ; return (Missing (Scaled mult arg_ty) : args') }
    go i mults (Present x expr : args) (arg_ty : tys)
      = do { expr' <- tcCheckUnpackableExpr arg_ty expr
           ; (co, _) <- hasFixedRuntimeRep (FRRUnboxedTuple i) arg_ty
           ; args' <- go (i+1) mults args tys
           ; return (Present x (mkLHsWrap (mkWpCastN co) expr') : args') }
    go _ _ _ _ = panic "tcCheckExplicitTuple: field or multiplicity count"

-- | Typecheck an explicit tuple or tuple section by performing type inference.
tcInferTupArgs :: Boxity
               -> [HsTupArg GhcRn] -- ^ argument types
               -> TcM ([HsTupArg GhcTc], [TcSigmaTypeFRR])
tcInferTupArgs boxity args
  = do { checkTupSize (length args)
       ; zipWithAndUnzipM tc_infer_tup_arg [1,2..] args }
 where
  tc_infer_tup_arg :: Int -> HsTupArg GhcRn -> TcM (HsTupArg GhcTc, TcSigmaTypeFRR)
  tc_infer_tup_arg i (Missing {})
    = do { mult <- newFlexiTyVarTy multiplicityTy
         ; arg_ty <- new_arg_ty i
         ; return (Missing (Scaled mult arg_ty), arg_ty) }
  tc_infer_tup_arg i (Present x lexpr@(L l expr))
    = do { (expr', arg_ty) <- case boxity of
             Unboxed -> runInferRhoFRR (FRRUnboxedTuple i) (tcPolyExpr expr)
             Boxed   -> do { (inferable, anchor) <- tcRetainedInferableArg lexpr
                           ; if inferable && anchor
                             then do { (expr', arg_ty) <- tcInferRhoFRR (FRRUnboxedTuple i) lexpr
                                     ; _ <- setSrcSpanA l $ addExprCtxt expr $
                                              unifyType Nothing (typeKind arg_ty) liftedTypeKind
                                     ; return (unLoc expr', arg_ty) }
                             else do { arg_ty <- newFlexiTyVarTy liftedTypeKind
                                     ; L _ expr' <- tcCheckPolyExpr lexpr arg_ty
                                     ; return (expr', arg_ty) } }
         ; return (Present x (L l expr'), arg_ty) }

  new_arg_ty :: Int -> TcM TcTypeFRR
  new_arg_ty i =
    case boxity of
      Unboxed -> newOpenFlexiFRRTyVarTy (FRRUnboxedTupleSection i)
      Boxed   -> newFlexiTyVarTy liftedTypeKind

{- Note [Inference of native tuple fields]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
If xs :: Vec Int n, inferring (42, xs) must retain that exact second field
type. The ordinary tuple path first allocates component meta-variables.
Those variables cannot contain a runtime Id such as n.

Expand a complete boxed tuple to its ordinary data constructor when the
result is an InferResult and a field has a native anchor. An ordinary
client can import that anchor. Both `(f x, y)` and `(,) (f x) y` must
use the imported type in the same scope.
See Note [Imported native application contracts] in GHC.Tc.Gen.App.
Use tcRetainedInferableArg to classify the fields
without checking them or running splices. The application checker infers
and caches native fields, chooses their types immutably, and checks the
other fields normally. It retains scope, kind, usage and subsumption checks.

Use the existing expansion wrapper and generated application spans. Keep
the original tuple context and the user-written field spans in diagnostics.
A known expected type still uses component checking, including higher-rank
fields. Unboxed tuples keep their existing paths.

Keep ExplicitTuple for sections. Infer an anchored native present field once
and retain its exact type. Check its lifted kind as well as its fixed runtime
representation. Other present fields and missing-field metas keep ordinary
inference. Missing fields supply no native anchor.

A native expected visible-arrow function with a boxed tuple result supplies
component types and hole multiplicities. Check present fields at those types.
Store a missing field's tuple component type and the corresponding arrow
multiplicity. Reconstruct the whole section function, then use the existing
tcWrapResultMono against the original expected type. It keeps any required
domain and result coercions. A tuple-result cast cannot wrap the section AST,
which denotes a function. Other expected shapes keep the ordinary path.

The existing desugaring creates missing-field lambdas in source order.
Present expressions stay inside their tuple body. Do not add a sharing let
or move an expression outside those lambdas. Named captured values retain
their original sharing. Keep field usage and scope checks unchanged.

The ordinary product does not bind a runtime index. Returning (n, xs) cannot
hide a free callback-local n. Use an explicit package for that purpose; see
GHC Proposal #473 and Eisenberg et al. (ICFP 2021).
-}

---------------------------
-- See TcType.SyntaxOpType also for commentary
tcSyntaxOp :: CtOrigin
           -> SyntaxExprRn
           -> [SyntaxOpType]           -- ^ shape of syntax operator arguments
           -> ExpRhoType               -- ^ overall result type
           -> ([TcSigmaType] -> [Mult] -> TcM a) -- ^ Type check any arguments,
                                                 -- takes a type per hole and a
                                                 -- multiplicity per arrow in
                                                 -- the shape.
           -> TcM (a, SyntaxExprTc)
-- ^ Typecheck a syntax operator
-- The operator is a variable or a lambda at this stage (i.e. renamer
-- output)t
tcSyntaxOp orig expr arg_tys res_ty
  = tcSyntaxOpGen orig expr arg_tys (SynType res_ty)

-- | Slightly more general version of 'tcSyntaxOp' that allows the caller
-- to specify the shape of the result of the syntax operator
tcSyntaxOpGen :: CtOrigin
              -> SyntaxExprRn
              -> [SyntaxOpType]
              -> SyntaxOpType
              -> ([TcSigmaTypeFRR] -> [Mult] -> TcM a)
              -> TcM (a, SyntaxExprTc)
tcSyntaxOpGen orig (SyntaxExprRn op) arg_tys res_ty thing_inside
  = do { (expr, sigma) <- tcInferAppHead (op, noSrcSpan)
             -- Ugh!! But all this code is scheduled for demolition anyway
       ; traceTc "tcSyntaxOpGen" (ppr op $$ ppr expr $$ ppr sigma)
       ; (result, expr_wrap, arg_wraps, res_wrap)
           <- tcSynArgA orig op sigma arg_tys res_ty $
              thing_inside
       ; traceTc "tcSyntaxOpGen" (ppr op $$ ppr expr $$ ppr sigma )
       ; return (result, SyntaxExprTc { syn_expr = mkHsWrap expr_wrap expr
                                      , syn_arg_wraps = arg_wraps
                                      , syn_res_wrap  = res_wrap }) }
tcSyntaxOpGen _ NoSyntaxExprRn _ _ _ = panic "tcSyntaxOpGen"

{-
Note [tcSynArg]
~~~~~~~~~~~~~~~
Because of the rich structure of SyntaxOpType, we must do the
contra-/covariant thing when working down arrows, to get the
instantiation vs. skolemisation decisions correct (and, more
obviously, the orientation of the HsWrappers). We thus have
two tcSynArgs.
-}

-- works on "expected" types, skolemising where necessary
-- See Note [tcSynArg]
tcSynArgE :: CtOrigin
          -> HsExpr GhcRn -- ^ the operator to check (for error messages only)
          -> TcSigmaType
          -> SyntaxOpType                -- ^ shape it is expected to have
          -> ([TcSigmaTypeFRR] -> [Mult] -> TcM a) -- ^ check the arguments
          -> TcM (a, HsWrapper)
           -- ^ returns a wrapper :: (type of right shape) ~~> (type passed in)
tcSynArgE orig op sigma_ty syn_ty thing_inside
  = do { (skol_wrap, (result, ty_wrapper))
           <- tcSkolemise Shallow GenSigCtxt sigma_ty $ \rho_ty ->
              go rho_ty syn_ty
       ; return (result, skol_wrap <.> ty_wrapper) }
    where
    go rho_ty SynAny
      = do { result <- thing_inside [rho_ty] []
           ; return (result, idHsWrapper) }

    go rho_ty SynRho   -- same as SynAny, because we skolemise eagerly
      = do { result <- thing_inside [rho_ty] []
           ; return (result, idHsWrapper) }

    go rho_ty SynList
      = do { (list_co, elt_ty) <- matchExpectedListTy rho_ty
           ; result <- thing_inside [elt_ty] []
           ; return (result, mkWpCastN list_co) }

    go rho_ty (SynFun arg_shape res_shape)
      = do { ( match_wrapper                         -- :: (arg_ty -> res_ty) ~~> rho_ty
             , ( ( (result, arg_ty, res_ty, op_mult)
                 , res_wrapper )                     -- :: res_ty_out ~~> res_ty
               , arg_wrapper1, [], arg_wrapper2 ) )  -- :: arg_ty ~~> arg_ty_out
               <- matchExpectedFunTys herald GenSigCtxt 1 (mkCheckExpType rho_ty) $
                  \ [ExpFunPatTy mode arg_ty] res_ty ->
                  do { when (mode == LogicalMode) $
                         failWithTc (TcRnLogicalArrowRestriction LogicalArrowImplicitApplication)
                     ; arg_tc_ty <- expTypeToType (scaledThing arg_ty)
                     ; res_tc_ty <- expTypeToType res_ty

                         -- another nested arrow is too much for now,
                         -- but I bet we'll never need this
                     ; massertPpr (case arg_shape of
                                   SynFun {} -> False;
                                   _         -> True)
                                  (text "Too many nested arrows in SyntaxOpType" $$
                                   pprCtOrigin orig)

                     ; let arg_mult = scaledMult arg_ty
                     ; tcSynArgA orig op arg_tc_ty [] arg_shape $
                       \ arg_results arg_res_mults ->
                       tcSynArgE orig op res_tc_ty res_shape $
                       \ res_results res_res_mults ->
                       do { result <- thing_inside (arg_results ++ res_results) ([arg_mult] ++ arg_res_mults ++ res_res_mults)
                          ; return (result, arg_tc_ty, res_tc_ty, arg_mult) }}

           ; let fun_wrap = mkWpFun (arg_wrapper2 <.> arg_wrapper1) res_wrapper
                              (EqMultCo $ mkNomReflCo op_mult, arg_ty) res_ty
               -- NB: arg_ty comes from matchExpectedFunTys, so it has a
               -- fixed RuntimeRep, as needed to call mkWpFun.
           ; return (result, match_wrapper <.> fun_wrap) }
      where
        herald = ExpectedFunTySyntaxOp orig op

    go rho_ty (SynType the_ty)
      = do { wrap   <- tcSubTypePat orig GenSigCtxt the_ty rho_ty
           ; result <- thing_inside [] []
           ; return (result, wrap) }

-- works on "actual" types, instantiating where necessary
-- See Note [tcSynArg]
tcSynArgA :: CtOrigin
          -> HsExpr GhcRn -- ^ the operator we are checking (for error messages)
          -> TcSigmaType
          -> [SyntaxOpType]              -- ^ argument shapes
          -> SyntaxOpType                -- ^ result shape
          -> ([TcSigmaTypeFRR] -> [Mult] -> TcM a) -- ^ check the arguments
          -> TcM (a, HsWrapper, [HsWrapper], HsWrapper)
            -- ^ returns a wrapper to be applied to the original function,
            -- wrappers to be applied to arguments
            -- and a wrapper to be applied to the overall expression
tcSynArgA orig op sigma_ty arg_shapes res_shape thing_inside
  = do { (match_wrapper, _mas, arg_tys, res_ty)
           <- matchActualFunTys herald orig (length arg_shapes) sigma_ty
              -- match_wrapper :: sigma_ty ~~> (arg_tys -> res_ty)
       ; ((result, res_wrapper), arg_wrappers)
           <- tc_syn_args_e (map scaledThing arg_tys) arg_shapes $ \ arg_results arg_res_mults ->
              tc_syn_arg    res_ty  res_shape  $ \ res_results ->
              thing_inside (arg_results ++ res_results) (map scaledMult arg_tys ++ arg_res_mults)
       ; return (result, match_wrapper, arg_wrappers, res_wrapper) }
  where
    herald = ExpectedFunTySyntaxOp orig op

    tc_syn_args_e :: [TcSigmaTypeFRR] -> [SyntaxOpType]
                  -> ([TcSigmaTypeFRR] -> [Mult] -> TcM a)
                  -> TcM (a, [HsWrapper])
                    -- the wrappers are for arguments
    tc_syn_args_e (arg_ty : arg_tys) (arg_shape : arg_shapes) thing_inside
      = do { ((result, arg_wraps), arg_wrap)
               <- tcSynArgE     orig  op arg_ty  arg_shape  $ \ arg1_results arg1_mults ->
                  tc_syn_args_e          arg_tys arg_shapes $ \ args_results args_mults ->
                  thing_inside (arg1_results ++ args_results) (arg1_mults ++ args_mults)
           ; return (result, arg_wrap : arg_wraps) }
    tc_syn_args_e _ _ thing_inside = (, []) <$> thing_inside [] []

    tc_syn_arg :: TcSigmaTypeFRR -> SyntaxOpType
               -> ([TcSigmaTypeFRR] -> TcM a)
               -> TcM (a, HsWrapper)
                  -- the wrapper applies to the overall result
    tc_syn_arg res_ty SynAny thing_inside
      = do { result <- thing_inside [res_ty]
           ; return (result, idHsWrapper) }
    tc_syn_arg res_ty SynRho thing_inside
      = do { (inst_wrap, rho_ty) <- topInstantiate orig res_ty
               -- inst_wrap :: res_ty ~~> rho_ty
           ; result <- thing_inside [rho_ty]
           ; return (result, inst_wrap) }
    tc_syn_arg res_ty SynList thing_inside
      = do { (inst_wrap, rho_ty) <- topInstantiate orig res_ty
               -- inst_wrap :: res_ty ~~> rho_ty
           ; (list_co, elt_ty)   <- matchExpectedListTy rho_ty
               -- list_co :: [elt_ty] ~N rho_ty
           ; result <- thing_inside [elt_ty]
           ; return (result, mkWpCastN (mkSymCo list_co) <.> inst_wrap) }
    tc_syn_arg _ (SynFun {}) _
      = pprPanic "tcSynArgA hits a SynFun" (ppr orig)
    tc_syn_arg res_ty (SynType the_ty) thing_inside
      = do { wrap   <- addSubTypeCtxt res_ty the_ty $
                       tcSubType orig GenSigCtxt Nothing res_ty the_ty
           ; result <- thing_inside []
           ; return (result, wrap) }

{-
Note [Push result type in]
~~~~~~~~~~~~~~~~~~~~~~~~~~
Unify with expected result before type-checking the args so that the
info from res_ty percolates to args.  This is when we might detect a
too-few args situation.  (One can think of cases when the opposite
order would give a better error message.)
experimenting with putting this first.

Here's an example where it actually makes a real difference

   class C t a b | t a -> b
   instance C Char a Bool

   data P t a = forall b. (C t a b) => MkP b
   data Q t   = MkQ (forall a. P t a)

   f1, f2 :: Q Char;
   f1 = MkQ (MkP True)
   f2 = MkQ (MkP True :: forall a. P Char a)

With the change, f1 will type-check, because the 'Char' info from
the signature is propagated into MkQ's argument. With the check
in the other order, the extra signature in f2 is reqd.
-}

{- *********************************************************************
*                                                                      *
                 Expanding record update
*                                                                      *
********************************************************************* -}

{- Note [Record Updates]
~~~~~~~~~~~~~~~~~~~~~~~~
To typecheck a record update, we expand it first.  Suppose we have
    data T p q = T1 { x :: Int, y :: Bool, z :: Char }
               | T2 { v :: Char }
               | T3 { x :: Int }
               | T4 { p :: Float, y :: Bool, x :: Int }
               | T5
Then the record update `e { x=e1, y=e2 }` expands as follows

       e { x=e1, y=e2 }
    ===>
       let { x' = e1; y' = e2 } in
       case e of
          T1 _ _ z -> T1 x' y' z
          T4 p _ _ -> T4 p y' x'
T2, T3 and T5 should not occur, so we omit them from the match.
The critical part of expansion is to identify T and then T1/T4.

Wrinkle [Disambiguating fields]

  As explained in Note [Disambiguating record updates] in GHC.Rename.Pat,
  to typecheck a record update we first need to disambiguate the field labels,
  in order to find a parent which has at least one constructor with all of the fields
  being updated.

  As mentioned in Note [Type-directed record disambiguation], we sometimes use
  type-directed disambiguation, although this mechanism is deprecated and
  scheduled for removal via the implementation of GHC proposal #366
  https://github.com/ghc-proposals/ghc-proposals/blob/master/proposals/0366-no-ambiguous-field-access.rst.


All in all, this means that when typechecking a record update via expansion,
we take the following steps:

  (0) Perform a first typechecking pass on the record expression (`e` in the example above),
      to infer the type of the record being updated.
  (1) Disambiguate the record fields (potentially using the type obtained in (0)).
  (2) Expand the record update as described above, using an XXExprGhcRn.
      (a) Create a let-binding to share the record update right-hand sides.
      (b) Expand the record update to a case expression updating all the
          relevant constructors (those that have all of the fields being updated).
  (3) Typecheck the expanded code.

In (0), we call inferRho to infer the type of the record being updated. This returns the
inferred type of the record, together with a typechecked expression (of type HsExpr GhcTc)
and a collection of residual constraints.
We have no need for the latter two, because we will typecheck again in (D3). So, for
the time being (and until GHC proposal #366 is implemented), we simply drop them.

Wrinkle [Using IdSig]

  As noted above, we want to let-bind the updated fields to avoid code duplication:

    let { x' = e1; y' = e2 } in
    case e of
       T1 _ _ z -> T1 x' y' z
       T4 p _ _ -> T4 p y' x'

  However, doing so in a naive way would cause difficulties for type inference.
  For example:

    data R b = MkR { f :: (forall a. a -> a) -> (Int,b), c :: Int }
    foo r = r { f = \ k -> (k 3, k 'x') }

  If we expand to:

    ds_foo r =
      let f' = \ k -> (k 3, k 'x')
      in case r of
        MkR _ b -> MkR f' b

  then we are unable to infer an appropriately polymorphic type for f', because we
  never infer higher-rank types. To circumvent this problem, we proceed as follows:

    1. Obtain general field types by instantiating any of the constructors
       that contain all the necessary fields. (Note that the field type must be
       identical across different constructors of a given data constructor).
    2. Let-bind an 'IdSig' with this type. This amounts to giving the let-bound
       'Id's a partial type signature.

  In the above example, it's as if we wrote:

    ds_foo r =
      let f' :: (forall a. a -> a) -> (Int, _b)
          f' = \ k -> (k 3, k 'x')
      in case r of
        MkR _ b -> MkR f' b

  This allows us to compute the right type for f', and thus accept this record update.

Note [Type-directed record disambiguation]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Deprecation notice:
  The type-directed disambiguation mechanism for record updates described in
  this Note is deprecated, as per GHC proposal #366 (https://github.com/ghc-proposals/ghc-proposals/blob/master/proposals/0366-no-ambiguous-field-access.rst).
  The removal of type-directed disambiguation for record updates is tracked
  in GHC ticket #19461, but progress towards this goal has stalled.

  Why? There are several suggested replacement mechanisms, such as:
    1. using module qualification to disambiguate,
    2. using OverloadedRecordUpdate for type-directed disambiguation
      (as described in Note [Overview of record dot syntax] in GHC.Hs.Expr).
  However, these solutions do not work in all situations:
    1. Module qualification doesn't work for fields defined in the current module,
       nor to disambiguate between constructors of different data family instances
       of a given parent data family TyCon.
    2. OverloadedRecordUpdate does not allow for type-changing record update,
       nor can it deal with fields with existentials or polytypes.
  There are also some avenues to improve the renamer's ability to disambiguate:
    - GHC ticket #23032 suggests using as-patterns to disambiguate in the renamer.
    - GHC proposal https://github.com/ghc-proposals/ghc-proposals/pull/537
      suggests a syntactic form of type-directed disambiguation that could be
      carried out in the renamer.
  Neither of these have been accepted/implemented at the time of writing (Sept 2025).
  This means that removal of type-directed disambiguation is currently stalled.

GHC tries to disambiguate record updates in the renamer, as described in
Note [Disambiguating record updates] in GHC.Rename.Pat. However, if the renamer
is unable to disambiguate, the renamer will defer to the typechecker: see
GHC.Tc.Gen.Expr.disambiguateRecordBinds, and in particular the auxiliary
function identifyParentLabels, which picks a parent for the record update
using the following additional mechanisms:

  (a) Use the type being pushed in, if it is already a TyConApp. The
      following are valid updates at type `R`:

        g :: R -> R
        g x = x { fld1 = 3 }

        g' x = x { fld1 = 3 } :: R

  (b) Use the type signature of the record expression, if it exists and
      is a TyConApp. Thus this is valid update at type `R`:

        h x = (x :: R) { fld1 = 3 }

Note that this type-directed disambiguation mechanism isn't very robust,
as it doesn't properly integrate with the rest of the typechecker.
For example, the following updates will all be rejected as ambiguous:

    let r :: R
        r = blah
    in r { foo = 3 }

    \r. (r { foo = 3 }, r :: R)

Record updates which require constraint-solving should instead use the
-XOverloadedRecordUpdate extension, as described in Note [Overview of record dot syntax].

Note [Unifying result types in tcRecordUpd]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
After expanding and typechecking a record update in the way described in
Note [Record Updates], we must take care to unify the result types.

Example:

  type family F (a :: Type) :: Type where {}
  data D a = MkD { fld :: F a }

  f :: F Int -> D Bool -> D Int
  f i r = r { fld = i }

This record update expands to:

  let x :: F alpha -- metavariable
      x = i
  in case r of
    MkD _ -> MkD x

Because the type family F is not injective, our only hope for unifying the
metavariable alpha is through the result type of the record update, which tells
us that we should unify alpha := Int.

Test case: T10808.

Wrinkle [GADT result type in tcRecordUpd]

  When dealing with a GADT, we want to be careful about which result type we use.

  Example:

    data G a b where
      MkG :: { bar :: F a } -> G a Int

    g :: F Int -> G Float b -> G Int b
    g i r = r { bar = i }

    We **do not** want to use the result type from the constructor MkG, which would
    leave us with a result type "G alpha Int". Instead, we should use the result type
    from the GADT header, instantiating as above, to get "G alpha beta" which will get
    unified withy "G Int b".

    Test cases: T18809, HardRecordUpdate.

-}

-- | Expands a record update @record_expr { fld1 = e1, fld2 = e2 }@ into a case expression
-- that matches on the constructors of the record @r@, as described in
-- Note [Record Updates].
--
-- Returns a renamed but not-yet-typechecked expression, together with the
-- result type of this expanded record update.
expandRecordUpd :: LHsExpr GhcRn
                      -- ^ @record_expr@: expression to which the record update is applied
                 -> NE.NonEmpty (HsRecUpdParent GhcRn)
                      -- ^ Possible parent 'TyCon'/'PatSyn's for the record update,
                      -- with the associated constructors and field labels
                 -> [LHsRecUpdField GhcRn GhcRn]
                      -- ^ the record update fields
                 -> ExpRhoType
                      -- ^ the expected result type of the record update
                 -> TcM ( HsExpr GhcRn
                           -- Expanded record update expression
                        , TcType
                           -- result type of expanded record update
                        , HsCtxt
                           -- error context to push when typechecking
                           -- the expanded code
                        )
expandRecordUpd record_expr@(L lspan _) possible_parents rbnds res_ty
  = do {  -- STEP 0: typecheck the record_expr, the record to be updated.
          --
          -- Until GHC proposal #366 is implemented, we still use the type of
          -- the record to disambiguate its fields, so we must infer the record
          -- type here before we can expand. See Wrinkle [Disambiguating fields]
          -- in Note [Record Updates].
       ; ((_, record_rho), _lie) <- captureConstraints    $ -- see (1) below
                                    tcScalingUsage ManyTy $ -- see (2) below
                                    tcInferRho record_expr

            -- (1)
            -- Note that we capture, and then discard, the constraints.
            -- This `tcInferRho` is used *only* to identify the data type,
            -- so we can deal with field disambiguation.
            -- Then we are going to generate a expanded record update, including `record_expr`,
            -- and typecheck it from scratch.  We don't want to generate the constraints twice!

            -- (2)
            -- Record update drops some of the content of the record (namely the
            -- content of the field being updated). As a consequence, unless the
            -- field being updated is unrestricted in the record, we need an
            -- unrestricted record. Currently, we simply always require an
            -- unrestricted record.
            --
            -- Consider the following example:
            --
            -- data R a = R { self :: a }
            -- bad :: a ⊸ ()
            -- bad x = let r = R x in case r { self = () } of { R x' -> x' }
            --
            -- This should definitely *not* typecheck.

       -- STEP 1: disambiguate the record update by computing a single parent
       --         which has a constructor with all of the fields being updated.
       --
       -- See Note [Disambiguating record updates] in GHC.Rename.Pat.
       ; (cons, rbinds)
           <- disambiguateRecordBinds record_expr record_rho possible_parents rbnds res_ty
       ; let sel_ids = map (unLoc . foLabel . unLoc . hfbLHS . unLoc) rbinds
             relevant_cons@(relevant_con NE.:| _) =
              case NE.nonEmpty $ nonDetEltsUniqSet cons of
                Just rel_cons -> rel_cons
                Nothing -> pprPanic "desugarRecordUpd: no relevant constructors" $
                              vcat [ text "record_expr:" <+> ppr record_expr ]
             retained_record (RealDataCon con) = not (null (dataConRepArgBinders con))
             retained_record _ = False
             supplied = mkNameEnv (zip (map idName sel_ids) rbinds)

       ; case traverse (\c -> case c of { RealDataCon dc -> Just dc; _ -> Nothing }) relevant_cons of
           Just dcons@(con0 NE.:| _)
             | all retained_record relevant_cons || isMixedRetainedRecordTyCon (dataConTyCon con0)
             -> expandRetainedRecordUpdate dcons (zip sel_ids rbinds) supplied record_expr res_ty
           _ | any retained_record relevant_cons
             -> failWithTc (TcRnRetainedQuantificationError RetainedRecordUpdate)
           _ -> expand_ordinary relevant_cons (map idName sel_ids) rbinds }
  where

    expand_ordinary relevant_cons@(relevant_con NE.:| _) upd_fld_names rbinds = do {

      -- STEP 2: expand the record update.
      --
      --  (a) Create new variables for the fields we are updating,
      --      so that we can share them across constructors.
      --
      --      Example:
      --
      --          e { x=e1, y=e2 }
      --
      --        We want to let-bind variables to `e1` and `e2`:
      --
      --          let x' :: Int
      --              x' = e1
      --              y' :: Bool
      --              y' = e2
      --          in ...

         -- Instantiate the type variables of any relevant constuctor
         -- with metavariables to obtain a type for each 'Id'.
         -- This will allow us to have 'Id's with polymorphic types
         -- by using 'IdSig'. See Wrinkle [Using IdSig] in Note [Record Updates].
         let (univ_tvs, ex_tvs, eq_spec, _, _, arg_tys, con_res_ty) = conLikeFullSig relevant_con
       ; (subst, tc_tvs) <- newMetaTyVars (univ_tvs ++ ex_tvs)
       ; let (actual_univ_tys, _actual_ex_tys) = splitAtList univ_tvs $ map mkTyVarTy tc_tvs

             -- See Wrinkle [GADT result type in tcRecordUpd]
             -- for an explanation of the following.
             ds_res_ty = case relevant_con of
               RealDataCon con
                 | not (null eq_spec) -- We only need to do this if we have actual GADT equalities.
                 -> mkFamilyTyConApp (dataConTyCon con) actual_univ_tys
               _ -> substTy subst con_res_ty

       -- Gather pairs of let-bound Ids and their right-hand sides,
       -- e.g. (x', e1), (y', e2), ...
       ; let mk_upd_id :: Name -> LHsFieldBind GhcTc fld (LHsExpr GhcRn) -> TcM (Name, (TcId, LHsExpr GhcRn))
             mk_upd_id fld_nm (L _ rbind)
               = do { let Scaled _ arg_ty = lookupNameEnv_NF arg_ty_env fld_nm
                          nm_occ = rdrNameOcc . nameRdrName $ fld_nm
                          actual_arg_ty = substTy subst arg_ty
                          rhs = hfbRHS rbind
                    ; (_co, actual_arg_ty) <- hasFixedRuntimeRep (FRRRecordUpdate fld_nm (unLoc rhs)) actual_arg_ty
                      -- We get a better error message by doing a (redundant) representation-polymorphism check here,
                      -- rather than delaying until the typechecker typechecks the let-bindings,
                      -- because the let-bound Ids have internal names.
                      -- (As we will typecheck the let-bindings later, we can drop this coercion here.)
                      -- See RepPolyRecordUpdate test.
                    ; nm <- newNameAt nm_occ generatedSrcSpan
                    ; let id = mkLocalId nm ManyTy actual_arg_ty
                      -- NB: create fresh names to avoid any accidental shadowing
                      -- occurring in the RHS expressions when creating the let bindings:
                      --
                      --  let x1 = e1; x2 = e2; ...
                      --
                      -- Above, we use multiplicity Many rather than the one associated to arg_ty.
                      -- Normally, there shouldn't be a difference, since it's a let binding.
                      -- But -XStrict can convert the let to a case, and this causes issues
                      -- in test LinearRecUpd. Since we don't support linear record updates,
                      -- using Many is simple and safe.
                    ; return (fld_nm, (id, rhs))
                    }
             arg_ty_env = mkNameEnv
                        $ zipWith (\ lbl arg_ty -> (flSelector lbl, arg_ty))
                            (conLikeFieldLabels relevant_con)
                            arg_tys

       ; traceTc "tcRecordUpd" $
           vcat [ text "upd_fld_names:" <+> ppr upd_fld_names
                , text "relevant_cons:" <+> ppr relevant_cons ]

       ; upd_ids <- zipWithM mk_upd_id upd_fld_names rbinds
       ; let updEnv :: UniqMap Name (Id, LHsExpr GhcRn)
             updEnv = listToUniqMap $ upd_ids

             make_pat :: ConLike -> LMatch GhcRn (LHsExpr GhcRn)
             -- As explained in Note [Record Updates], to expand
             --
             --   e { x=e1, y=e2 }
             --
             -- we generate a case statement, with an equation for
             -- each constructor of the record. For example, for
             -- the constructor
             --
             --   T1 :: { x :: Int, y :: Bool, z :: Char } -> T p q
             --
             -- we let-bind x' = e1, y' = e2 and generate the equation:
             --
             --   T1 _ _ z -> T1 x' y' z
             make_pat conLike = mkSimpleMatch RecUpd (noLocA [pat]) rhs
               where
                 (lhs_con_pats, rhs_con_args)
                    = zipWithAndUnzip mk_con_arg [1..] con_fields
                 pat = genSimpleConPat con lhs_con_pats
                 rhs = wrapGenSpan $ genHsApps con rhs_con_args
                 con = conLikeName conLike
                 con_fields = conLikeFieldLabels conLike

             mk_con_arg :: Int
                        -> FieldLabel
                        -> ( LPat GhcRn
                              -- LHS constructor pattern argument
                           , LHsExpr GhcRn )
                              -- RHS constructor argument
             mk_con_arg i fld_lbl =
               -- The following generates the pattern matches of the expanded `case` expression.
               -- For fields being updated (for example `x`, `y` in T1 and T4 in Note [Record Updates]),
               -- wildcards are used to avoid creating unused variables.
               case lookupUniqMap updEnv $ flSelector fld_lbl of
                 -- Field is being updated: LHS = wildcard pattern, RHS = appropriate let-bound Id.
                 Just (upd_id, _) -> (genWildPat, genLHsVar (idName upd_id))
                 -- Field is not being updated: LHS = variable pattern, RHS = that same variable.
                 _  -> let fld_nm = mkInternalName (mkBuiltinUnique i)
                                      (nameOccName $ flSelector $ fld_lbl)
                                      generatedSrcSpan
                       in (genVarPat fld_nm, genLHsVar fld_nm)

       -- STEP 2 (b): expand to HsCase, as per Note [Record Updates]
       ; let ds_expr :: HsExpr GhcRn
             ds_expr = HsLet noExtField (noLocA let_binds) (wrapGenSpan case_expr)

             case_expr :: HsExpr GhcRn
             case_expr = HsCase RecUpd (wrapGenSpan' (locA lspan) (unLoc record_expr))
                       $ mkMatchGroup (Generated OtherExpansion DoPmc) noAnn (wrapGenSpan matches)
             matches :: [LMatch GhcRn (LHsExpr GhcRn)]
             matches = map make_pat (NE.toList relevant_cons)

             let_binds :: HsLocalBindsLR GhcRn GhcRn
             let_binds = HsValBinds noAnn $ XValBindsLR
                       $ HsVBG upd_ids_lhs (map mk_idSig upd_ids)
             upd_ids_lhs :: [(RecFlag, LHsBindsLR GhcRn GhcRn)]
             upd_ids_lhs = [ (NonRecursive, [genSimpleFunBind (idName id) [] rhs])
                           | (_, (id, rhs)) <- upd_ids ]
             mk_idSig :: (Name, (Id, LHsExpr GhcRn)) -> LSig GhcRn
             mk_idSig (_, (id, _)) = wrapGenSpan (XSig $ IdSig id)
               -- We let-bind variables using 'IdSig' in order to accept
               -- record updates involving higher-rank types.
               -- See Wrinkle [Using IdSig] in Note [Record Updates].

        ; traceTc "expandRecordUpd" $
            vcat [ text "relevant_con:" <+> ppr relevant_con
                 , text "res_ty:" <+> ppr res_ty
                 , text "ds_res_ty:" <+> ppr ds_res_ty
                 , text "ds_expr:" <+> ppr ds_expr
                 ]
        ; return (ds_expr, ds_res_ty, RecordUpdCtxt relevant_cons upd_fld_names ex_tvs) }

-- | Expand a record update on one or more retained constructors, handling
-- witness-updating, parameterized witness-preserving, and monomorphic retained
-- projection updates.
-- See Note [Updating a retained record payload],
-- Note [Replacing a retained record witness], and
-- Note [Parameterized retained record updates].
expandRetainedRecordUpdate
  :: NE.NonEmpty DataCon
  -> [(Id, LHsRecUpdField GhcTc GhcRn)]
  -> NameEnv (LHsRecUpdField GhcTc GhcRn)
  -> LHsExpr GhcRn
  -> ExpRhoType
  -> TcM (HsExpr GhcRn, TcType, HsCtxt)
expandRetainedRecordUpdate cons_ne@(con0 NE.:| _) fields supplied record_expr res_ty
  | Just canon_ws <- canonical_witnesses
  , Just rel_infos <- traverse (align_con_fields canon_ws) rel_cons
  = let witness_sel_set = mkNameEnv [(flSelector w_fl, ()) | (w_fl, _, _) <- canon_ws]
        written_ws =
          [ (w_fl, w_id, w_orig_ty, w_bind)
          | (w_fl, w_id, w_orig_ty) <- canon_ws
          , Just w_bind <- [lookupNameEnv supplied (flSelector w_fl)] ]
        kept_ws =
          [ (w_fl, w_id, w_orig_ty)
          | (w_fl, w_id, w_orig_ty) <- canon_ws
          , not (flSelector w_fl `elemNameEnv` supplied) ]
        non_witness_fields_rel = dedup_fields emptyNameEnv
          [ (fld, ty)
          | (_, f_infos) <- rel_infos
          , (fld, ty, _) <- f_infos
          , not (flSelector fld `elemNameEnv` witness_sel_set) ]
        payload_ty_env = mkNameEnv
          [ (flSelector fld, ty) | (fld, ty) <- non_witness_fields_rel ]
    in case written_ws of
      _ : _ -> do
        let supplied_payloads =
              [ (sel, b) | (sel, b) <- fields, not (idName sel `elemNameEnv` witness_sel_set) ]
            omitted_payloads =
              [ (fld, ty) | (fld, ty) <- non_witness_fields_rel
                          , not (flSelector fld `elemNameEnv` supplied) ]
        checked_written_ws <- forM written_ws $ \(w_fl, w_id, w_orig_ty, w_bind) -> do
          let dep_for_w =
                [ (fld, ty) | (fld, ty) <- omitted_payloads
                            , anyFreeVarsOfType (== w_id) ty ]
              written = hfbRHS (unLoc w_bind)
          if null dep_for_w
            then pure (w_fl, w_id, w_orig_ty, written, False)
            else do
              dom_ty <- if isEmptyVarSet (tyCoVarsOfType (idType w_id))
                          then pure (idType w_id)
                          else do { (sub, _) <- newMetaTyVars univ_tvs
                                  ; pure (substTy sub (idType w_id)) }
              mb_ok <- checkRetainedRecordWitness dom_ty w_fl record_expr written
              ok_rhs <- maybe (setSrcSpanA (getLoc (hfbLHS (unLoc w_bind))) $
                                 failWithTc (TcRnRetainedQuantificationError
                                   (RetainedRecordUpdateWitness (dataConName con0) (flLabel w_fl)
                                     (map (flLabel . fst) dep_for_w))))
                              pure mb_ok
              pure (w_fl, w_id, w_orig_ty, ok_rhs, True)
        let written_w_ids = [w_id | (_, w_id, _, _, _) <- checked_written_ws]
            dep_omitted =
              [ (fld, ty) | (fld, ty) <- omitted_payloads
                          , any (\w_id -> anyFreeVarsOfType (== w_id) ty) written_w_ids ]
            untouched_tys =
              [ w_orig_ty | (_, _, w_orig_ty) <- kept_ws ]
              ++ [ w_orig_ty | (_, _, w_orig_ty, _, True) <- checked_written_ws ]
              ++ [ scaledThing orig_t
                 | (_, f_infos) <- rel_infos
                 , (fld, _, orig_t) <- f_infos
                 , not (flSelector fld `elemNameEnv` witness_sel_set)
                 , not (flSelector fld `elemNameEnv` supplied) ]
        (in_tvs, extra_out_tvs, out_subst, out_tys) <-
          instantiateRetainedRecordUnivs univ_tvs (closeUnivKinds univ_tvs (tyCoVarsOfTypes untouched_tys))
        kept_w_tables <- forM kept_ws $ \(w_fl, _, _) -> do
          w_sel <- tcLookupId (flSelector w_fl)
          maybe (failWithTc (TcRnRetainedQuantificationError RetainedRecordUpdate))
                pure (sourceTableId_maybe w_sel)
        receiver    <- mkSysLocalM (fsLit "record") ManyTy (mkTyConApp tc (mkTyVarTys in_tvs))
        written_nms <- mapM (\(w_fl, _, _, _, _) -> newSysName (nameOccName (flSelector w_fl))) checked_written_ws
        upd_names   <- mapM (newSysName . nameOccName . idName . fst) supplied_payloads
        dep_names   <- mapM (newSysName . nameOccName . flSelector . fst) dep_omitted
        let in_rec_ty  = mkTyConApp tc (mkTyVarTys in_tvs)
            out_rec_ty = mkTyConApp tc out_tys
            written_w_ids' =
              [ setIdType w_id (substTy out_subst (idType w_id))
              | (_, w_id, _, _, _) <- checked_written_ws ]
            all_w_subst =
              [ (w_id, TermVarTy w_id')
              | ((_, w_id, _, _, _), w_id') <- zip checked_written_ws written_w_ids' ]
              ++ [ (w_id, mkTyConApp w_tbl (mkTyVarTys in_tvs ++ [TermVarTy receiver]))
                 | ((_, w_id, _), w_tbl) <- zip kept_ws kept_w_tables ]
            inst_payload ty = substTy out_subst (instRetainedFieldType all_w_subst ty)
            param_env = mkNameEnv $
              [ (flSelector w_fl, nm) | ((w_fl, _, _, _, _), nm) <- zip checked_written_ws written_nms ]
              ++ [ (idName sel, nm) | ((sel, _), nm) <- zip supplied_payloads upd_names ]
              ++ [ (flSelector fld, nm) | ((fld, _), nm) <- zip dep_omitted dep_names ]
            param_pats =
              map genVarPat upd_names
              ++ [ wrapGenSpan (LazyPat noExtField (genVarPat nm)) | nm <- dep_names ]
            param_args =
              [ hfbRHS (unLoc b) | (_, b) <- supplied_payloads ]
              ++ [ wrapGenSpan (genHsApps (flSelector fld) [record_expr]) | (fld, _) <- dep_omitted ]
            written_vals = [ rhs | (_, _, _, rhs, _) <- checked_written_ws ]
        upd_tys <- maybe (failWithTc (TcRnRetainedQuantificationError RetainedRecordUpdate)) pure $
          traverse (\(sel, _) -> inst_payload <$> lookupNameEnv payload_ty_env (idName sel)) supplied_payloads
        let dep_tys = map (inst_payload . snd) dep_omitted
            need_dep_receiver = any (anyFreeVarsOfType (== receiver)) (upd_tys ++ dep_tys)
            sig = mkSpecForAllTys (map (unmatchableDataConTy,) (in_tvs ++ extra_out_tvs)) $
                    (if need_dep_receiver then mkDepFunTy receiver else mkVisFunTyManyU in_rec_ty) $
                    foldr mkDepFunTy
                      (mkVisFunTysManyU (upd_tys ++ dep_tys) out_rec_ty)
                      written_w_ids'
            mk_con_eqn con = do
              let mk_f fld = case lookupNameEnv param_env (flSelector fld) of
                    Just nm -> pure (genWildPat, genLHsVar nm)
                    Nothing -> (\nm -> (genVarPat nm, genLHsVar nm)) <$> newSysName (nameOccName (flSelector fld))
              (f_pats, f_args) <- mapAndUnzipM mk_f (dataConFieldLabels con)
              let con_pat = genSimpleConPat (dataConName con) f_pats
                  con_rhs = genHsApps (dataConName con) f_args
              pure (con_pat : map genVarPat written_nms ++ param_pats, con_rhs)
        eqns <- mapM mk_con_eqn rel_cons
        ds_res_ty <- retainedRecordUpdResTy tc univ_tvs res_ty
        expanded  <- genRetainedRecordUpd sig eqns (record_expr : written_vals ++ param_args)
        pure (expanded, ds_res_ty, RecordUpdCtxt (fmap RealDataCon cons_ne) (map (idName . fst) fields) [])

      [] | not (null fields) -> do
        witness_tables <- forM canon_ws $ \(w_fl, _, _) -> do
          w_sel <- tcLookupId (flSelector w_fl)
          maybe (failWithTc (TcRnRetainedQuantificationError RetainedRecordUpdate))
                pure (sourceTableId_maybe w_sel)
        let untouched_tys =
              [ w_orig_ty | (_, _, w_orig_ty) <- canon_ws ]
              ++ [ scaledThing orig_t
                 | (_, f_infos) <- rel_infos
                 , (fld, _, orig_t) <- f_infos
                 , not (flSelector fld `elemNameEnv` witness_sel_set)
                 , not (flSelector fld `elemNameEnv` supplied) ]
        (in_tvs, extra_out_tvs, out_subst, out_tys) <-
          instantiateRetainedRecordUnivs univ_tvs (closeUnivKinds univ_tvs (tyCoVarsOfTypes untouched_tys))
        receiver <- mkSysLocalM (fsLit "record") ManyTy (mkTyConApp tc (mkTyVarTys in_tvs))
        let witness_pairs =
              [ (w_id, mkTyConApp w_tbl (mkTyVarTys in_tvs ++ [TermVarTy receiver]))
              | ((_, w_id, _), w_tbl) <- zip canon_ws witness_tables ]
            field_ty_env = mkNameEnv
              [ (flSelector fld, substTy out_subst (instRetainedFieldType witness_pairs ty))
              | (fld, ty) <- non_witness_fields_rel ]
        replacements <- maybe (failWithTc (TcRnRetainedQuantificationError RetainedRecordUpdate)) pure $
          traverse (\(sel, L _ f) -> (\t -> (idName sel, t, hfbRHS f)) <$> lookupNameEnv field_ty_env (idName sel)) fields
        ds_res_ty <- retainedRecordUpdResTy tc univ_tvs res_ty
        finish_keep_witness (in_tvs ++ extra_out_tvs) receiver (mkTyConApp tc out_tys) ds_res_ty replacements

      [] -> failWithTc (TcRnRetainedQuantificationError RetainedRecordUpdate)

  | (first_sel, _) : _ <- fields
  , DepFunTy DepFunVisible receiver _ <- coreFullView (idType first_sel)
  , Just replacements <- traverse (mono_field receiver) fields
  = finish_keep_witness [] receiver (idType receiver) (idType receiver) replacements

  | otherwise
  = failWithTc (TcRnRetainedQuantificationError RetainedRecordUpdate)
  where
    tc          = dataConTyCon con0
    all_tc_cons = tyConDataCons tc
    rel_cons    = NE.toList cons_ne
    (univ_tvs, _, _, _, _, _) = dataConFullSig con0

    canonical_witnesses = do
      let witness_lbls = nub
            [ flLabel fl
            | con <- all_tc_cons
            , (fl, Just _) <- zip (dataConFieldLabels con) (dataConRepArgBinders con) ]
          mixed_ok = isMixedRetainedRecordTyCon tc
          con_ok con =
            (isJust (promotedRetainedRecordFields con) || (mixed_ok && null (dataConRepArgBinders con)))
            && let fls = map flLabel (dataConFieldLabels con)
               in all (`elem` fls) witness_lbls
      guard (not (null witness_lbls) && all con_ok all_tc_cons)
      forM witness_lbls $ \w_lbl -> do
        (w_con, w_fl, w_id) <- find (\(_, fl, _) -> flLabel fl == w_lbl)
          [ (con, fl, w)
          | con <- all_tc_cons
          , (fl, Just w) <- zip (dataConFieldLabels con) (dataConRepArgBinders con) ]
        let align = if w_con == con0
                      then id
                      else substTyWith (dataConUnivTyVars w_con) (mkTyVarTys univ_tvs)
            w_ty  = align (varType w_id)
        pure (w_fl, setIdType w_id w_ty, w_ty)

    align_con_fields canon_ws con = do
      let fls = dataConFieldLabels con
          (con_univs, _, _, _, con_orig_tys, _) = dataConFullSig con
          rep_bndrs = case dataConRepArgBinders con of
            [] -> replicate (length con_orig_tys) Nothing
            bs -> bs
          align = if con == con0 then id else substTyWith con_univs (mkTyVarTys univ_tvs)
          w_subst =
            [ (w_local, TermVarTy canon_w)
            | (fl, Just w_local) <- zip fls rep_bndrs
            , (c_fl, canon_w, _) <- canon_ws
            , flLabel fl == flLabel c_fl ]
          align_ty t = align (instRetainedFieldType w_subst t)
      guard (fls `equalLength` con_orig_tys)
      pure (con, [ (fl, align_ty (scaledThing st), mapScaledType align st)
                 | (fl, st) <- zip fls con_orig_tys ])

    dedup_fields _ [] = []
    dedup_fields seen (entry@(fld, _) : rest)
      | flSelector fld `elemNameEnv` seen = dedup_fields seen rest
      | otherwise = entry : dedup_fields (extendNameEnv seen (flSelector fld) ()) rest

    mono_field receiver (sel, L _ f)
      | DepFunTy DepFunVisible b _ <- coreFullView (idType sel)
      , idType b `tcEqType` idType receiver
      = Just (idName sel, applyTypeToArgs (idType sel) [Core.Var receiver], hfbRHS f)
      | otherwise = Nothing

    finish_keep_witness qtvs receiver out_rec_ty ds_res_ty replacements = do
      let (upd_fields, upd_tys, values) = unzip3 replacements
      names <- mapM (newSysName . nameOccName) upd_fields
      let updated = mkNameEnv (zip upd_fields names)
          mk_fld fld = case lookupNameEnv updated (flSelector fld) of
            Just nm -> pure (genWildPat, genLHsVar nm)
            Nothing -> (\nm -> (genVarPat nm, genLHsVar nm)) <$> newSysName (nameOccName (flSelector fld))
          mk_con_eqn con = do
            (pats, args) <- mapAndUnzipM mk_fld (dataConFieldLabels con)
            pure (genSimpleConPat (dataConName con) pats : map genVarPat names,
                  genHsApps (dataConName con) args)
      eqns <- mapM mk_con_eqn rel_cons
      let need_dep_receiver = any (anyFreeVarsOfType (== receiver)) upd_tys
          sig = mkSpecForAllTys (map (unmatchableDataConTy,) qtvs) $
                  (if need_dep_receiver then mkDepFunTy receiver else mkVisFunTyManyU (idType receiver))
                    (mkVisFunTysManyU upd_tys out_rec_ty)
      expanded <- genRetainedRecordUpd sig eqns (record_expr : values)
      pure (expanded, ds_res_ty, RecordUpdCtxt (fmap RealDataCon cons_ne) upd_fields [])

-- | Use a matching expected result type directly when available; otherwise allocate metavariables.
retainedRecordUpdResTy :: TyCon -> [TyVar] -> ExpRhoType -> TcM TcType
retainedRecordUpdResTy tc univ_tvs res_ty = do
    mb_exp <- readExpType_maybe res_ty
    case mb_exp >>= tcSplitTyConApp_maybe of
      Just (exp_tc, exp_args) | exp_tc == tc, equalLength exp_args univ_tvs ->
        pure (mkTyConApp tc exp_args)
      _ -> do
        (_, meta_out_tvs) <- newMetaTyVars univ_tvs
        pure (mkTyConApp tc (mkTyVarTys meta_out_tvs))

-- | Close a set of universal record type variables over their kinds.
closeUnivKinds :: [TyVar] -> TyCoVarSet -> TyCoVarSet
closeUnivKinds univ_tvs = go
  where
    go s =
      let s' = s `unionVarSet` tyCoVarsOfTypes [tyVarKind tv | tv <- univ_tvs, tv `elemVarSet` s]
      in if sizeVarSet s' == sizeVarSet s then s else go s'

-- | Allocate input and output universal binders for a retained record update.
-- Pinned type parameters share their input binder; unpinned parameters receive fresh output binders.
-- See Note [Parameterized retained record updates].
instantiateRetainedRecordUnivs :: [TyVar] -> TyCoVarSet -> TcM ([TyVar], [TyVar], Subst, [TcType])
instantiateRetainedRecordUnivs univ_tvs pinned_tvs = do
    (_, rev_in_tvs) <- foldM alloc_in (mkEmptySubst (mkInScopeSetList univ_tvs), []) univ_tvs
    let in_tvs = reverse rev_in_tvs
    (out_subst, out_tys, extra_out_tvs) <-
      foldM alloc_out (mkEmptySubst (mkInScopeSetList (univ_tvs ++ in_tvs)), [], [])
            (zip univ_tvs in_tvs)
    pure (in_tvs, reverse extra_out_tvs, out_subst, reverse out_tys)
  where
    alloc_in (sub, acc) tv = do
      nm <- newSysName (nameOccName (getName tv))
      let tv' = mkTyVar nm (substTy sub (tyVarKind tv))
      pure (extendTvSubst sub tv (mkTyVarTy tv'), tv' : acc)

    alloc_out (sub, tys, extras) (orig_tv, in_tv)
      | orig_tv `elemVarSet` pinned_tvs =
          let ty = mkTyVarTy in_tv
          in pure (extendTvSubst sub orig_tv ty, ty : tys, extras)
      | otherwise = do
          nm <- newSysName (nameOccName (getName orig_tv))
          let out_tv = mkTyVar nm (substTy sub (tyVarKind orig_tv))
              ty = mkTyVarTy out_tv
          pure (extendTvSubst sub orig_tv ty, ty : tys, out_tv : extras)

-- | Check a written witness projection before reusing an omitted payload.
-- See Note [Replacing a retained record witness].
checkRetainedRecordWitness :: TcType -> FieldLabel -> LHsExpr GhcRn -> LHsExpr GhcRn
                           -> TcM (Maybe (LHsExpr GhcRn))
checkRetainedRecordWitness domain field record_expr written
  | HsVar{} <- unLoc (stripParensLHsExpr record_expr)
  , matches_field_projection (unLoc (stripParensLHsExpr written))
  = tryTcDiscardingErrs (pure Nothing) $ runMaybeT $ do
      let old = wrapGenSpan (genHsApps field_name [record_expr])
      (old_core, _, _) <- liftMaybeT (tcRetainedArg domain old)
      (new_core, _, _) <- liftMaybeT (tcRetainedArg domain written)
      old_index <- MaybeT (pure (Core.retainedArgIndex old_core))
      new_index <- MaybeT (pure (Core.retainedArgIndex new_core))
      givens <- liftMaybeT getNativeGivens
      let matches given
            | Just (Nominal, left, right) <- getEqPredTys_maybe (varType given)
            = (left `tcEqType` old_index && right `tcEqType` new_index) ||
              (right `tcEqType` old_index && left `tcEqType` new_index)
            | otherwise = False
      guard (old_index `tcEqType` new_index || any matches givens)
      pure written
  | otherwise = pure Nothing
  where
    field_name = flSelector field

    matches_field_projection (HsApp _ selector _)
      | Just occurrence <- rec_sel_head selector
      = unLoc (foLabel occurrence) == field_name
    matches_field_projection (XExpr (ExpandedThingRn (HSE (ExprCtxt (HsGetField _ _ (L _ dfo))) expanded)))
      = isStandardGetFieldExp expanded && unLoc (dfoLabel dfo) == flLabel field
    matches_field_projection _ = False

    rec_sel_head e = case unLoc (stripParensLHsExpr e) of
      XExpr (HsRecSelRn occ) -> Just occ
      HsAppType _ inner _    -> rec_sel_head inner
      _                      -> Nothing

-- | Apply a generated updater with its checked retained signature.
genRetainedRecordUpd :: TcType -> [([LPat GhcRn], HsExpr GhcRn)] -> [LHsExpr GhcRn]
                     -> TcM (HsExpr GhcRn)
genRetainedRecordUpd signature eqns args = do
    update <- newSysName (mkVarOcc "update_payload")
    let update_id = mkLocalId update ManyTy signature
        mk_eqn :: ([LPat GhcRn], HsExpr GhcRn) -> LMatch GhcRn (LHsExpr GhcRn)
        mk_eqn (pats, rhs) =
          mkMatch (mkPrefixFunRhs (noLocA update :: LocatedN Name) noAnn) (noLocA pats) (wrapGenSpan rhs)
                  (noLocA emptyLocalBinds)
        binding = noLocA (genFunBind (noLocA update) (map mk_eqn eqns))
        binds = HsValBinds noAnn $ XValBindsLR $
                  HsVBG [(NonRecursive, [binding])] [wrapGenSpan (XSig (IdSig update_id))]
    pure (genHsLet (wrapGenSpan binds) (wrapGenSpan (genHsApps update args)))

{- Note [Updating a retained record payload]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
'expandRetainedRecordUpdate' expands payload-only updates at the receiver's
stored witness via a local @foreach (r :: Rec) -> ...@ updater that keeps
untouched fields lazy. See Note [Replacing a retained record witness].

Note [Replacing a retained record witness]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
When a record update writes the witness field, 'expandRetainedRecordUpdate'
checks replacement payloads at @foreach (w :: W) -> ...@ in constructor field
order. Omitted payloads may be reused lazily via their old projections only
when 'checkRetainedRecordWitness' proves that the written witness equals the
receiver's witness projection (directly or under a lexical nominal Given).

Note [Parameterized retained record updates]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
'instantiateRetainedRecordUnivs' pins universal parameters mentioned in omitted
fields (closed over kind dependencies) to their input binders and allocates
fresh output binders for unpinned parameters so updates can change element
types across updated fields.
-}



{- *********************************************************************
*                                                                      *
                 Record bindings
*                                                                      *
**********************************************************************-}

-- | Disambiguate the fields in a record update.
--
-- Most of the disambiguation has been done by the renamer; this function
-- performs a final type-directed disambiguation pass, as explained in
-- Note [Type-directed record disambiguation].
disambiguateRecordBinds :: LHsExpr GhcRn -> TcRhoType
                        -> NE.NonEmpty (HsRecUpdParent GhcRn)
                        -> [LHsRecUpdField GhcRn GhcRn] -> ExpRhoType
                        -> TcM (UniqSet ConLike, [LHsRecUpdField GhcTc GhcRn])
disambiguateRecordBinds record_expr record_rho possible_parents rbnds res_ty
  = do { fam_inst_envs <- tcGetFamInstEnvs
         -- Identify a single parent, using type-directed disambiguation
         -- if necessary. (Note that type-directed disambiguation of
         -- record field updates is is scheduled for removal, as per
         -- Note [Type-directed record disambiguation].)
       ; TcRecUpdParent
           { tcRecUpdLabels = lbls
           , tcRecUpdCons   = cons }
             <- identifyParentLabels fam_inst_envs possible_parents
         -- Pick the right selector with that parent for each field
       ; rbnds' <- zipWithM lookupField (NE.toList lbls) rbnds
       ; return (cons, rbnds') }
  where

    -- Try to identify a single parent, using type-directed disambiguation.
    --
    -- Any non-type-directed disambiguation will have been done already.
    -- See GHC.Rename.Env.lookupRecUpdFields.
    identifyParentLabels :: FamInstEnvs
                         -> NE.NonEmpty (HsRecUpdParent GhcRn)
                         -> TcM (HsRecUpdParent GhcTc)
    identifyParentLabels fam_inst_envs possible_parents
      = case possible_parents of

        -- Exactly one possible parent for the record update!
        p NE.:| [] -> lookup_parent_flds p

        -- Multiple possible parents: try harder to disambiguate.
        -- Can we get a parent TyCon from the pushed-in type?
        --
        -- See (a) in Note [Type-directed record disambiguation] in GHC.Rename.Pat.
        _ NE.:| _ : _
          | Just tc <- tyConOfET fam_inst_envs res_ty
          -> do { reportAmbiguousUpdate possible_parents tc
                ; try_disambiguated_tycon tc possible_parents }

        -- Does the expression being updated have a type signature?
        -- If so, try to extract a parent TyCon from it.
        --
        -- See (b) inNote [Type-directed record disambiguation] in GHC.Rename.Pat.
          | Just {} <- obviousSig (unLoc record_expr)
          , Just tc <- tyConOf fam_inst_envs record_rho
          -> do { reportAmbiguousUpdate possible_parents tc
                ; try_disambiguated_tycon tc possible_parents }

        -- Nothing else we can try...
        p1 NE.:| p2 : ps
          -> do { p1 <- tcLookupRecSelParent p1
                ; p2 <- tcLookupRecSelParent p2
                ; ps <- mapM tcLookupRecSelParent ps
                ; failWithTc $ TcRnBadRecordUpdate (getUpdFieldLbls rbnds)
                             $ MultiplePossibleParents (p1, p2, ps) }

    -- Try to use the 'TyCon' we learned from type-directed disambiguation.
    -- This might not work, if it doesn't match up with any of the parents we had
    -- computed on the basis of the field labels.
    -- (See test cases overloadedrecfields01 and T21946.)
    try_disambiguated_tycon :: TyCon
                            -> NE.NonEmpty (HsRecUpdParent GhcRn)
                            -> TcM (HsRecUpdParent GhcTc)
    try_disambiguated_tycon tc pars
      = do { pars <- mapMaybeM (fmap (guard_parent tc) . lookup_parent_flds) (NE.toList pars)
           ; case pars of
               [par] -> return par
               []    -> do { pars <- mapM tcLookupRecSelParent possible_parents
                           ; failWithTc $ TcRnBadRecordUpdate (getUpdFieldLbls rbnds)
                                        $ InvalidTyConParent tc pars }
               _     -> pprPanic "try_disambiguated_tycon: more than 1 valid parent"
                          (ppr $ map tcRecUpdParent pars) }

    guard_parent :: TyCon -> HsRecUpdParent GhcTc -> Maybe (HsRecUpdParent GhcTc)
    guard_parent disamb_tc cand_parent@(TcRecUpdParent { tcRecUpdParent = cand_tc })
      = do { guard (RecSelData disamb_tc == cand_tc)
           ; return cand_parent }

    lookup_parent_flds :: HsRecUpdParent GhcRn
                       -> TcM (HsRecUpdParent GhcTc)
    lookup_parent_flds par@(RnRecUpdParent { rnRecUpdLabels = lbls, rnRecUpdCons = cons })
      = do { let cons' :: NonDetUniqFM ConLike ConLikeName
                 cons' = NonDetUniqFM $ unsafeCastUFMKey $ getUniqSet cons
                 lookup_one con = tcLookupConLike (noUserRdr $ getName con)
           ; cons <- traverse lookup_one cons'
           ; tc   <- tcLookupRecSelParent par
           ; return $
               TcRecUpdParent
                 { tcRecUpdParent = tc
                 , tcRecUpdLabels = lbls
                 , tcRecUpdCons   = unsafeUFMToUniqSet $ getNonDet cons } }

    lookupField :: FieldGlobalRdrElt
                -> LHsRecUpdField GhcRn GhcRn
                -> TcM (LHsRecUpdField GhcTc GhcRn)
    lookupField fld_gre (L l upd)
      = do { let L loc af = hfbLHS upd
                 lbl      = fieldOccRdrName af
                 mb_gre   = pickGREs lbl [fld_gre]
                      -- NB: this GRE can be 'Nothing' when in GHCi.
                      -- See test T10439.

             -- Mark the record fields as used, now that we have disambiguated.
             -- There is no risk of duplicate deprecation warnings, as we have
             -- not marked the GREs as used previously.
           ; setSrcSpanA loc $ mapM_ (addUsedGRE AllDeprecationWarnings) mb_gre
           ; sel <- tcLookupId (greName fld_gre)
           ; return $ L l HsFieldBind
               { hfbAnn = hfbAnn upd
               , hfbLHS = L (l2l loc) (FieldOcc lbl  (L (l2l loc) sel))
               , hfbRHS = hfbRHS upd
               , hfbPun = hfbPun upd
               } }

    -- The type-directed disambiguation mechanism is scheduled for removal,
    -- as per Note [Type-directed record disambiguation].
    -- So we emit a warning whenever the user relies on it.
    reportAmbiguousUpdate :: NE.NonEmpty (HsRecUpdParent GhcRn)
                          -> TyCon -> TcM ()
    reportAmbiguousUpdate parents parent_type =
        setSrcSpan loc $ addDiagnostic $ TcRnAmbiguousRecordUpdate rupd parent_type
      where
        rupd = RecordUpd { rupd_expr = record_expr
                         , rupd_flds =
                             RegularRecUpdFields
                              { xRecUpdFields = parents
                              , recUpdFields  = rbnds }
                         , rupd_ext = noExtField }
        loc  = getLocA (head rbnds)

{-
Game plan for record bindings
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
1. Find the TyCon for the bindings, from the first field label.

2. Instantiate its tyvars and unify (T a1 .. an) with expected_ty.

For each binding field = value

3. Instantiate the field type (from the field label) using the type
   envt from step 2.

4  Type check the value using tcCheckPolyExprNC (in tcRecordField),
   passing the field type as the expected argument type.

This extends OK when the field types are universally quantified.
-}

tcRecordBinds
        :: ConLike
        -> [Scaled TcType]     -- Expected type for each field
        -> HsRecordBinds GhcRn
        -> TcM (HsRecordBinds GhcTc)

tcRecordBinds con_like arg_tys (HsRecFields x rbinds dd)
  = do  { mb_binds <- mapM do_bind rbinds
        ; return (HsRecFields x (catMaybes mb_binds) dd) }
  where
    fields = map flSelector $ conLikeFieldLabels con_like
    flds_w_tys = zipEqual fields arg_tys

    do_bind :: LHsRecField GhcRn (LHsExpr GhcRn)
            -> TcM (Maybe (LHsRecField GhcTc (LHsExpr GhcTc)))
    do_bind (L l fld@(HsFieldBind { hfbLHS = f
                                 , hfbRHS = rhs }))

      = do { mb <- tcRecordField con_like flds_w_tys f rhs
           ; case mb of
               Nothing         -> return Nothing
               Just (f', rhs') -> return (Just (L l (HsFieldBind
                                                     { hfbAnn = hfbAnn fld
                                                     , hfbLHS = f'
                                                     , hfbRHS = rhs'
                                                     , hfbPun = hfbPun fld}))) }

tcRecordField :: ConLike -> Assoc Name (Scaled Type)
              -> LFieldOcc GhcRn -> LHsExpr GhcRn
              -> TcM (Maybe (LFieldOcc GhcTc, LHsExpr GhcTc))
tcRecordField con_like flds_w_tys (L loc (FieldOcc rdr (L l sel_name))) rhs
  | Just (Scaled field_mult field_ty) <- assocMaybe flds_w_tys sel_name
      = addErrCtxt (FieldCtxt field_lbl)$
        do { rhs' <- tcScalingUsage field_mult $ tcCheckPolyExprNC rhs field_ty
           ; hasFixedRuntimeRep_syntactic (FRRRecordCon rdr (unLoc rhs'))
                field_ty
           ; let field_id = mkUserLocal (nameOccName sel_name)
                                        (nameUnique sel_name)
                                        field_mult field_ty (locA loc)
                -- Yuk: the field_id has the *unique* of the selector Id
                --          (so we can find it easily)
                --      but is a LocalId with the appropriate type of the RHS
                --          (so the expansion knows the type of local binder to make)
           ; return (Just (L loc (FieldOcc rdr (L l field_id)), rhs')) }
      | otherwise
      = do { addErrTc (badFieldConErr (getName con_like) field_lbl)
           ; return Nothing }
  where
        field_lbl = FieldLabelString $ fastStringToShortText $ occNameFS $ rdrNameOcc rdr


checkMissingFields ::  ConLike -> HsRecordBinds GhcRn -> [Scaled TcType] -> TcM ()
checkMissingFields con_like rbinds arg_tys
  | null field_labels   -- Not declared as a record;
                        -- But C{} is still valid if no strict fields
  = if any isBanged field_strs then
        -- Illegal if any arg is strict
        addErrTc (TcRnMissingStrictFields con_like [])
    else do
        when (notNull field_strs && null field_labels) $ do
          let msg = TcRnMissingFields con_like []
          (diagnosticTc True msg)

  | otherwise = do              -- A record
    unless (null missing_s_fields) $ do
        fs <- liftZonkM $ zonk_fields missing_s_fields
        -- It is an error to omit a strict field, because
        -- we can't substitute it with (error "Missing field f")
        addErrTc (TcRnMissingStrictFields con_like fs)

    warn <- woptM Opt_WarnMissingFields
    when (warn && notNull missing_ns_fields) $ do
        fs <- liftZonkM $ zonk_fields missing_ns_fields
        -- It is not an error (though we may want) to omit a
        -- lazy field, because we can always use
        -- (error "Missing field f") instead.
        let msg = TcRnMissingFields con_like fs
        diagnosticTc True msg

  where
    -- we zonk the fields to get better types in error messages (#18869)
    zonk_fields fs = forM fs $ \(str,ty) -> do
        ty' <- zonkTcType ty
        return (str,ty')
    missing_s_fields
        = [ (flLabel fl, scaledThing ty) | (fl,str,ty) <- field_info,
                 isBanged str,
                 not (fl `elemField` field_names_used)
          ]
    missing_ns_fields
        = [ (flLabel fl, scaledThing ty) | (fl,str,ty) <- field_info,
                 not (isBanged str),
                 not (fl `elemField` field_names_used)
          ]

    field_names_used = hsRecFields rbinds
    field_labels     = conLikeFieldLabels con_like

    field_info = zip3 field_labels field_strs arg_tys

    field_strs = conLikeImplBangs con_like

    fl `elemField` flds = any (\ fl' -> flSelector fl == fl') flds

-- | Instantiate a reflected 'TypeRep' selector call, supplying 'Typeable'
-- evidence from any local @TypeRep@ witness variables referenced in @written@.
-- See Note [Reflecting a checked type operand].
instCallWithLocalTypeReps :: HsExpr GhcRn -> LHsWcType GhcRn -> TcType
                          -> [TcType] -> TcThetaType -> TcM HsWrapper
instCallWithLocalTypeReps expr written arg args theta = do
  reps <- collect_reps emptyUniqSet emptyUniqSet (collect_names (hswc_body written))
  if null reps
    then instCall (exprCtOrigin expr) args theta
    else do
      mapM_ (\(v_id, _, _) -> tcEmitBindingUsage (singleUsageUE v_id)) reps
      typeableClass <- tcLookupKnownKeyClass typeableClassKey
      let cls_tc = classTyCon typeableClass
          dc     = tyConSingleDataCon cls_tc
      givens <- newEvVars [ mkTyConApp cls_tc [v_kind, v_ty]
                          | (_, v_kind, v_ty) <- reps ]
      (ev_binds, wrap) <- checkConstraints (UnifyForAllSkol arg) [] givens $
                            instCall (exprCtOrigin expr) args theta
      let given_binds =
            [ mkGivenEvBind g
                (EvExpr (mkCoreConApps dc [Core.Type v_kind, Core.Type v_ty, Core.Var v_id]))
            | (g, (v_id, v_kind, v_ty)) <- zip givens reps ]
      ev_binds' <- case ev_binds of
        TcEvBinds binds -> do
          mapM_ (addTcEvBind binds) given_binds
          addNeededEvIds binds (mkVarSet givens)
          pure ev_binds
        EvBinds binds ->
          pure (EvBinds (listToBag given_binds `unionBags` binds))
      pure (mkWpLet ev_binds' <.> wrap)
  where
    collect_names :: Data a => a -> [Name]
    collect_names x
      | Just (w :: WithUserRdr Name) <- cast x = [unwrapUserRdr w]
      | Just (_ :: SrcSpanAnnA)      <- cast x = []
      | Just (_ :: SrcSpanAnnN)      <- cast x = []
      | Just (_ :: SrcSpan)          <- cast x = []
      | Just (_ :: Type)             <- cast x = []
      | Just (_ :: Name)             <- cast x = []
      | otherwise = concat (gmapQ collect_names x)

    collect_reps :: UniqSet Name -> UniqSet Id -> [Name] -> TcM [(Id, TcKind, TcType)]
    collect_reps _ _ [] = pure []
    collect_reps seen_nms seen_ids (nm : nms)
      | nm `elementOfUniqSet` seen_nms = collect_reps seen_nms seen_ids nms
      | otherwise = do
          let seen_nms' = addOneToUniqSet seen_nms nm
          mb_cand <- lookup_rep nm
          case mb_cand of
            Just (v_id, v_kind, v_ty)
              | not (v_id `elementOfUniqSet` seen_ids) -> do
                  rest <- collect_reps seen_nms' (addOneToUniqSet seen_ids v_id) nms
                  pure ((v_id, v_kind, v_ty) : rest)
            _ -> collect_reps seen_nms' seen_ids nms

    lookup_rep :: Name -> TcM (Maybe (Id, TcKind, TcType))
    lookup_rep nm = do
      mb_lcl <- tcLookupLcl_maybe nm
      case mb_lcl of
        Just (ATcId { tct_id = v_id }) -> do
          mb_rep <- tcTypeRepTarget_maybe (varType v_id)
          pure $ fmap (\(k, t) -> (v_id, k, t)) mb_rep
        Just (ATyVar _ tv) -> do
          lcl_rdr <- getLocalRdrEnv
          let term_rdr = mkRdrUnqual (setOccNameSpace varName (nameOccName nm))
          case lookupLocalRdrEnv lcl_rdr term_rdr of
            Just term_nm -> do
              mb_term <- tcLookupLcl_maybe term_nm
              case mb_term of
                Just (ATcId { tct_id = v_id }) -> do
                  mb_rep <- tcTypeRepTarget_maybe (varType v_id)
                  case mb_rep of
                    Just (k, t) -> do
                      tv_ty <- liftZonkM (zonkTcType (mkTyVarTy tv))
                      pure $ if tcEqType t tv_ty then Just (v_id, k, t) else Nothing
                    Nothing -> pure Nothing
                _ -> pure Nothing
            Nothing -> pure Nothing
        _ -> pure Nothing
