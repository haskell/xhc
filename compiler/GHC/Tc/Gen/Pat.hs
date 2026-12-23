{-# LANGUAGE TypeFamilies #-}

{-# OPTIONS_GHC -Wno-incomplete-uni-patterns #-}

{-
(c) The University of Glasgow 2006
(c) The GRASP/AQUA Project, Glasgow University, 1992-1998

-}

-- | Typechecking patterns
module GHC.Tc.Gen.Pat
   ( tcLetPat
   , newLetBndr
   , LetBndrSpec(..)
   , tcCheckPat, tcCheckPat_O, tcInferPat
   , tcMatchPats, tcMatchPatsWithColHook, tcMatchPatsWithColHookAndProofs
   , tcMatchPatsWithIndex
   , implicitPayloadType, matchesImplicitPayloadPat, matchImplicitPayloadPatM
   , bindRetainedConFields, bindRetainedConFieldsNested, isRetainedVarPat
   , RetainedPatMatch(..)
   , tcRetainedCon, tcRetainedConScaled, tcRetainedPat, tcRetainedPatScaled
   , tcRetainedNestedPatScaled
   , retainedPatIndex, retainedPatFields, retainedPatCon
   , retainedPatProofPred, retainedPatForwardCo
   , bindRetainedPatFields, bindRetainedPatFieldsNested, addRetainedPatProof
   , peelNewtypeLPat, isUnbangedNewtypePat, isUnbangedNestedNewtypePat
   , retainedConPat, expandRetainedPat
   , retainedConIndex, bindRetainedWildcard
   , tyPatToRetainedPat
   , plainTypePatBinder
   , pat_to_type_pat
   , addDataConStupidTheta
   , zipPatsBndrs, zipConPatsBndrs
   )
where

import GHC.Prelude

import {-# SOURCE #-}   GHC.Tc.Gen.Expr( tcSyntaxOp, tcSyntaxOpGen, tcInferExpr )

import GHC.Hs
import GHC.Hs.Syn.Type
import GHC.Rename.Utils
import GHC.Tc.Errors.Types
import GHC.Tc.Gen.Sig( TcPragEnv, lookupPragEnv, addInlinePrags )
import GHC.Tc.Solver.Monad (bumpReductionDepthTcM, matchFamTcM, runTcS, runTcSEqualities)
import GHC.Tc.Solver.Rewrite (rewriteFamilyAxioms, rewriteTyConAppArgsNom)
import GHC.Tc.Solver.Solve (solveSimpleGivens)
import GHC.Tc.Utils.Monad
import GHC.Tc.Utils.Instantiate
import GHC.Tc.Validity (checkConstrainedSignature)
import GHC.Types.Basic (TypeOrKind(TypeLevel))
import GHC.Types.FieldLabel
import GHC.Types.Id
import GHC.Types.Var
import GHC.Types.Name
import GHC.Types.Name.Env
import GHC.Types.Name.Reader
import GHC.Core.Multiplicity
import GHC.Core (Expr(Var), isDataFamInstCoercion, isNativeIndexedGadtCon,
                 isNativeIndexedGadtFieldDomain, nativeIndexedCon_maybe,
                 wrapPromotedNewtypes)
import qualified GHC.Core.Subst as CoreSubst
import GHC.Tc.Utils.Concrete ( hasFixedRuntimeRep_kind )
import GHC.Tc.Utils.Env
import GHC.Tc.Utils.TcMType
import GHC.Tc.Zonk.TcType (zonkTcType, zonkTcTypes)
import GHC.Core.TyCo.Ppr ( pprTyVars )
import GHC.Core.TyCo.Rep ( Type(ExistsTy, TermVarTy) )
import GHC.Tc.Utils.TcType
import GHC.Tc.Utils.Unify
import GHC.Tc.Gen.HsType
import GHC.Builtin.WiredIn.Types
import GHC.Tc.Types.Evidence
import GHC.Tc.Types.Constraint (mkGivens)
import GHC.Tc.Types.CtLoc (ctLocLevel, ctLocEnv, mkGivenLoc)
import GHC.Tc.Types.Origin
import GHC.Core.TyCon
import GHC.Core.Type
import GHC.Core.Coercion
import GHC.Core.Reduction (Reduction(..))
import GHC.Core.Predicate ( getClassPredTys_maybe, getEqPredTys_maybe, mkNomEqPred )
import GHC.Core.DataCon
import GHC.Core.PatSyn
import GHC.Core.ConLike
import GHC.Builtin.KnownKeys
import GHC.Driver.DynFlags
import GHC.Types.SrcLoc
import GHC.Types.Basic (ConSourceOrder(..), ConSourceGroup(..))
import GHC.Types.Var.Set
import GHC.Utils.Misc
import GHC.Utils.Outputable as Outputable
import GHC.Utils.Panic
import qualified GHC.LanguageExtensions as LangExt
import Control.Arrow  ( first, second )
import Control.Monad
import GHC.Data.Bag (Bag, emptyBag, unionBags)
import GHC.Data.FastString
import GHC.Data.Pair ( pSnd )
import qualified Data.List.NonEmpty as NE

import GHC.Data.List.SetOps ( getNth )

import Data.List( partition )
import Data.Maybe (fromMaybe, isJust, maybeToList)
import Control.Monad.Trans.Maybe (MaybeT(..))
import Control.Monad.Trans.Writer.CPS
import Control.Monad.Trans.Class

{-
************************************************************************
*                                                                      *
                External interface
*                                                                      *
************************************************************************
-}

tcLetPat :: (Name -> Maybe TcId)
         -> LetBndrSpec
         -> LPat GhcRn -> Scaled ExpSigmaTypeFRR
         -> TcM a
         -> TcM (LPat GhcTc, a)
tcLetPat sig_fn no_gen pat pat_ty thing_inside
  = do { bind_lvl <- getTcLevel
       ; dflags <- getDynFlags
       ; let ctxt = LetPat { pc_lvl    = bind_lvl
                           , pc_sig_fn = sig_fn
                           , pc_new    = no_gen }
             penv = PE { pe_lazy = is_lazy_let dflags pat
                       , pe_ctxt = ctxt
                       , pe_orig = PatOrigin
                       , pe_retained_proofs = Nothing }
       ; manyIfLazy dflags pat
       ; tc_lpat pat_ty penv pat thing_inside }
  where
    is_lazy_let dflags lpat
      | xopt LangExt.Strict dflags = is_lazy_strict lpat
      | otherwise                  = is_lazy_nonstrict lpat
      where
        is_lazy_strict (L _ (LazyPat _ _))  = True
        is_lazy_strict (L _ (ParPat _ p))   = is_lazy_strict p
        is_lazy_strict (L _ (AsPat _ _ p))  = is_lazy_strict p
        is_lazy_strict (L _ (SigPat _ p _)) = is_lazy_strict p
        is_lazy_strict _                    = False

        is_lazy_nonstrict (L _ (BangPat _ _))  = False
        is_lazy_nonstrict (L _ (ParPat _ p))   = is_lazy_nonstrict p
        is_lazy_nonstrict (L _ (AsPat _ _ p))  = is_lazy_nonstrict p
        is_lazy_nonstrict (L _ (SigPat _ p _)) = is_lazy_nonstrict p
        is_lazy_nonstrict _                    = True

    -- The logic is partly duplicated from decideBangHood in
    -- GHC.HsToCore.Utils. Ugh…
    manyIfLazy dflags lpat
      | xopt LangExt.Strict dflags = xstrict lpat
      | otherwise = not_xstrict lpat
      where
        xstrict p@(L _ (LazyPat _ _)) = checkManyPattern LazyPatternReason p pat_ty
        xstrict (L _ (ParPat _ p)) = xstrict p
        xstrict _ = return ()

        not_xstrict (L _ (BangPat _ _)) = return ()
        not_xstrict (L _ (VarPat _ _)) = return ()
        not_xstrict (L _ (ParPat _ p)) = not_xstrict p
        not_xstrict p = checkManyPattern LazyPatternReason p pat_ty

-----------------
tcMatchPats :: forall a.
               HsMatchContextRn
            -> [LPat GhcRn]          -- ^ patterns
            -> [ExpPatType]             -- ^ types of the patterns
            -> TcM a                    -- ^ checker for the body
            -> TcM ([LPat GhcTc], a)
-- See Note [tcMatchPats]
--
-- PRECONDITION:
--    number of visible pats::[LPat GhcRn]   (p is visible, @p is invisible)
--      ==
--    number of visible pat_tys::[ExpPatType]   (ExpFunPatTy is visible,
--                                               ExpForAllPatTy ma b is visible iff b is Required)
--
-- POSTCONDITION:
--   Returns only the /value/ patterns; see Note [tcMatchPats]

tcMatchPats match_ctxt = tcMatchPatsWithColHook match_ctxt (\_ act -> act)

-- | Like 'tcMatchPats', invoking a column hook around the continuation right
-- after checking each value pattern column. The column index counts visible
-- pattern types ('ExpFunPatTy' and required 'ExpForAllPatTy') starting from 0.
tcMatchPatsWithColHook
  :: forall a.
     HsMatchContextRn
  -> (Int -> TcM ([LPat GhcTc], a) -> TcM ([LPat GhcTc], a))
  -> [LPat GhcRn]
  -> [ExpPatType]
  -> TcM a
  -> TcM ([LPat GhcTc], a)
tcMatchPatsWithColHook match_ctxt col_hook =
  tcMatchPatsWithColHookAndProofs match_ctxt col_hook Nothing

-- | Like 'tcMatchPatsWithColHook', also sharing pre-allocated nominal proofs
-- for nested retained constructor fields.
-- See Note [Shared proofs for nested retained constructor fields] in
-- GHC.Tc.Gen.Match.
tcMatchPatsWithColHookAndProofs
  :: forall a.
     HsMatchContextRn
  -> (Int -> TcM ([LPat GhcTc], a) -> TcM ([LPat GhcTc], a))
  -> Maybe (NameEnv EvVar, TcRef [EvVar])
  -> [LPat GhcRn]
  -> [ExpPatType]
  -> TcM a
  -> TcM ([LPat GhcTc], a)
tcMatchPatsWithColHookAndProofs match_ctxt col_hook retained_proofs pats pat_tys thing_inside
  = assertPpr (count isVisibleExpPatType pat_tys == count isVisArgLPat pats)
              (ppr pats $$ ppr pat_tys) $
       -- Check PRECONDITION
       -- When we get @patterns the (length pats) will change
    do { err_ctxt <- getErrCtxt
       ; let loop :: Int -> [LPat GhcRn] -> [ExpPatType] -> TcM ([LPat GhcTc], a)

             -- No more patterns.  Discard excess pat_tys;
             -- they should all be invisible.  Example:
             --    f :: Int -> forall a b. blah
             --    f x @p = rhs
             -- We will call tcMatchPats with
             --   pats = [x, @p]
             --   pat_tys = [Int, @a, @b]
             loop _ [] pat_tys
               = assertPpr (not (any isVisibleExpPatType pat_tys)) (ppr pats $$ ppr pat_tys) $
                 do { res <- setErrCtxt err_ctxt thing_inside
                    ; return ([], res) }

             -- ExpForAllPat: expecting a type pattern
             loop col all_pats@(pat : pats) (ExpForAllPatTy _ma (Bndr tv vis) : pat_tys)
               | isVisibleForAllTyFlag vis
               = do { (_p, (ps, res)) <- tc_forall_lpat tv penv pat $
                                         loop (col + 1) pats pat_tys

                    ; return (ps, res) }
                    -- This VisPat is Erased.
                    -- See Note [Invisible binders in functions] in GHC.Hs.Pat

               -- Invisible (Specified) forall in type, and an @a type pattern
               -- E.g.    f :: forall a. Bool -> a -> blah
               --         f @b True  x = rhs1  -- b is bound to skolem a
               --         f @c False y = rhs2  -- c is bound to skolem a
               -- Also handles invisible (Inferred) case originating from type
               -- class deriving; see Note [Inferred invisible patterns]
               | L _ (InvisPat pat_spec tp) <- pat
               , Invisible spec <- vis
               , pat_spec == spec
               = do { (_p, (ps, res)) <- tc_ty_pat tp tv $
                                         loop col pats pat_tys
                    ; return (ps, res) }

               -- A written logical type abstraction names the existing
               -- skolem. The programmatic 'Invisible' pattern above does
               -- not match this binder.
               | L _ (InvisPat SpecifiedSpec tp) <- pat
               , InvisibleForAll LogicalMode SpecifiedSpec <- vis
               , LamAlt LamSingle <- match_ctxt
               , isTcTyVar tv, isSkolemTyVar tv
               , Just name <- plainTypePatBinder tp
               = do { enabled <- xoptM LangExt.LogicalTypes
                    ; if enabled
                      then tcExtendNameTyVarEnv [(name, tv)] (loop col pats pat_tys)
                      else loop col all_pats pat_tys }

               | otherwise  -- Discard invisible pat_ty
               = loop col all_pats pat_tys

             -- This case handles the user error when an InvisPat is used
             -- without a corresponding invisible (Specified) forall in the type
             -- E.g. 1.  f :: Int
             --          f @a = ...   -- loop (InvisPat{} : _) []
             --      2.  f :: Int -> Int
             --          f @a x = ... -- loop (InvisPat{} : _) (ExpFunPatTy{} : _)
             --      3.  f :: forall a -> Int
             --          f @a t = ... -- loop (InvisPat{} : _) (ExpForAllPatTy _ (Bndr _ Required) : _)
             --      4.  f :: forall {a}. Int
             --          f @a t = ... -- loop (InvisPat{} : _) (ExpForAllPatTy _ (Bndr _ Inferred) : _)
             loop _ (L loc (InvisPat _ tp) : _) _
              = setSrcSpanA loc $
                failWithTc (TcRnIllegalInvisibleTypePattern tp InvisPatNoForall)

             -- ExpFunPatTy: expecting a value pattern
             -- tc_lpat will error if it sees a @t type pattern
             loop col (pat : pats) (ExpFunPatTy mode pat_ty : pat_tys)
               = do { let check_pat = case mode of
                            ProgrammaticMode -> tc_lpat pat_ty penv
                            LogicalMode      -> tcLogicalPat pat_ty penv
                    ; (p, (ps, res)) <- check_pat pat $
                                        col_hook col (loop (col + 1) pats pat_tys)
                    ; return (p : ps, res) }
                    -- This VisPat is Retained.
                    -- See Note [Invisible binders in functions] in GHC.Hs.Pat

             loop _ pats@(_:_) [] = pprPanic "tcMatchPats" (ppr pats)
                    -- Failure of PRECONDITION

       ; loop 0 pats pat_tys }
  where
    penv = PE { pe_lazy = False, pe_ctxt = LamPat match_ctxt, pe_orig = PatOrigin
              , pe_retained_proofs = retained_proofs }


-- | A source logical lambda supplies one checked lexical value.
-- A variable pattern lets the desugarer reuse the marked Id as its binder.
-- An explicit or implicit bang preserves that Id and keeps its usual demand.
-- See Note [decideBangHood] in GHC.HsToCore.Utils.
tcLogicalPat :: Scaled ExpSigmaTypeFRR -> PatEnv -> LPat GhcRn
             -> TcM a -> TcM (LPat GhcTc, a)
tcLogicalPat pat_ty penv (L loc pat) inside = setSrcSpanA loc $ case pat of
  VarPat _ name -> do
    (pat', result) <- tcVarPat LogicalMode pat_ty penv name inside
    return (L loc pat', result)
  ParPat x inner -> do
    (inner', result) <- tcLogicalPat pat_ty penv inner inside
    return (L loc (ParPat x inner'), result)
  BangPat x inner -> do
    (inner', result) <- tcLogicalPat pat_ty penv inner inside
    return (L loc (BangPat x inner'), result)
  _ -> failWithTc (TcRnLogicalArrowRestriction LogicalArrowBinder)

-- | Check an indexed constructor row and pass its proof to the body checker.
tcMatchPatsWithIndex :: Id -> HsMatchContextRn -> [LPat GhcRn] -> [ExpPatType]
                     -> (Maybe EvVar -> TcM a) -> TcM ([LPat GhcTc], a)
tcMatchPatsWithIndex index ctxt [p0] [ExpFunPatTy ProgrammaticMode pat_ty] inside
  = go_pat p0 pat_ty
  where
    penv = PE { pe_lazy = False, pe_ctxt = LamPat ctxt, pe_orig = PatOrigin
              , pe_retained_proofs = Nothing }
    ordinary p ty = tcMatchPats ctxt [p] [ExpFunPatTy ProgrammaticMode ty] (inside Nothing)

    go_pat (L loc (ParPat x inner)) ty = do
      (ps, r) <- go_pat inner ty
      pure $ case ps of
        [p'] -> ([L loc (ParPat x p')], r)
        _    -> (ps, r)
    go_pat (L loc (BangPat x inner)) ty = do
      (ps, r) <- go_pat inner ty
      pure $ case ps of
        [p'] -> ([L loc (BangPat x p')], r)
        _    -> (ps, r)
    go_pat orig@(L loc (AsPat x (L nm_loc name) inner)) ty@(Scaled w_pat exp_pat_ty) =
      setSrcSpanA loc $ do
        checkManyPattern OtherPatternReason orig ty
        (wrap, bndr_id) <- setSrcSpanA nm_loc (tcPatBndr penv name ty)
        (ps, r) <- tcExtendIdEnv1 name bndr_id $
                     go_pat inner (Scaled w_pat (mkCheckExpType (idType bndr_id)))
        res_ty <- readExpType exp_pat_ty
        pure $ case ps of
          [p'] -> ([L loc (mkHsWrapPat wrap (AsPat x (L nm_loc bndr_id) p') res_ty)], r)
          _    -> (ps, r)
    go_pat orig@(L loc pat@(ConPat { pat_con = L con_loc con, pat_args = raw_args })) ty =
      setSrcSpanA loc $ do
        con_like <- tcLookupConLike con
        case con_like of
          RealDataCon dc
            | Just args <- to_prefix_con dc raw_args -> do
                err_ctxt <- getErrCtxt
                (checked, result) <- addErrCtxt (PatCtxt pat) $
                  tcDataConPatWithIndex (Just index) (L con_loc (getName con)) dc ty penv args
                    (setErrCtxt err_ctxt . inside)
                pure ([L loc checked], result)
          _ -> ordinary orig ty
    go_pat orig ty = ordinary orig ty

    to_prefix_con _ args@PrefixCon{} = Just args
    to_prefix_con _ (InfixCon _ l r) = Just (PrefixCon noExtField [l, r])
    to_prefix_con dc (RecCon _ rfields)
      | let names = map flSelector (dataConFieldLabels dc)
      , notNull names || (null (rec_flds rfields) && dataConSourceArity dc == 0) =
          let supplied = [(sel, hfbRHS fld)
                         | L _ fld <- rec_flds rfields
                         , FieldOcc { foLabel = L _ sel } <- [unLoc (hfbLHS fld)]]
              by_name  = mkNameEnv supplied
          in if length supplied == length (rec_flds rfields)
                && all ((`elem` names) . fst) supplied
             then Just (PrefixCon noExtField [fromMaybe genWildPat (lookupNameEnv by_name nm) | nm <- names])
             else Nothing
    to_prefix_con _ _ = Nothing
tcMatchPatsWithIndex _ ctxt pats pat_tys inside
  = tcMatchPats ctxt pats pat_tys (inside Nothing)

tcInferPat :: FixedRuntimeRepContext
           -> HsMatchContextRn
           -> LPat GhcRn
           -> TcM a
           -> TcM ((LPat GhcTc, a), TcSigmaTypeFRR)
tcInferPat frr_orig ctxt pat thing_inside
  = runInferSigmaFRR frr_orig $ \ exp_ty ->
    tc_lpat (unrestricted exp_ty) penv pat thing_inside
 where
    penv = PE { pe_lazy = False, pe_ctxt = LamPat ctxt, pe_orig = PatOrigin
              , pe_retained_proofs = Nothing }

tcCheckPat :: HsMatchContextRn
           -> LPat GhcRn -> Scaled TcSigmaTypeFRR
           -> TcM a                     -- Checker for body
           -> TcM (LPat GhcTc, a)
tcCheckPat ctxt = tcCheckPat_O ctxt PatOrigin

-- | A variant of 'tcPat' that takes a custom origin
tcCheckPat_O :: HsMatchContextRn
             -> CtOrigin              -- ^ origin to use if the type needs inst'ing
             -> LPat GhcRn -> Scaled TcSigmaTypeFRR
             -> TcM a                 -- Checker for body
             -> TcM (LPat GhcTc, a)
tcCheckPat_O ctxt orig pat (Scaled pat_mult pat_ty) thing_inside
  = tc_lpat (Scaled pat_mult (mkCheckExpType pat_ty)) penv pat thing_inside
  where
    penv = PE { pe_lazy = False, pe_ctxt = LamPat ctxt, pe_orig = orig
              , pe_retained_proofs = Nothing }


{- Note [tcMatchPats]
~~~~~~~~~~~~~~~~~~~~~
tcMatchPats is the externally-callable wrapper function for
  function definitions  f p1 .. pn = rhs
  lambdas               \p1 .. pn -> body
Typecheck the patterns, extend the environment to bind the variables, do the
thing inside, use any existentially-bound dictionaries to discharge parts of
the returning LIE, and deal with pattern type signatures

It takes the list of patterns writen by the user, but it returns only the
/value/ patterns.  For example:
     f :: forall a. forall b -> a -> Mabye b -> blah
     f @a w x (Just y) = ....
tcMatchPats returns only the /value/ patterns [x, Just y].  Why?  The
desugarer expects only value patterns.  (We could change that, but we would
have to do so carefullly.)  However, distinguishing value patterns from type
patterns is a bit tricky; e.g. the `w` in this example.  So it's very
convenient to filter them out right here.


************************************************************************
*                                                                      *
                PatEnv, PatCtxt, LetBndrSpec
*                                                                      *
************************************************************************
-}

data PatEnv
  = PE { pe_lazy :: Bool        -- True <=> lazy context, so no existentials allowed
       , pe_ctxt :: PatCtxt     -- Context in which the whole pattern appears
       , pe_orig :: CtOrigin    -- origin to use if the pat_ty needs inst'ing
       , pe_retained_proofs :: Maybe (NameEnv EvVar, TcRef [EvVar])
           -- ^ Optional map of pre-allocated nominal proofs for nested
           -- retained constructor fields, paired with a ref that records
           -- which proofs 'tc_rep_con_field' already bound.
           -- See Note [Shared proofs for nested retained constructor fields]
           -- in GHC.Tc.Gen.Match.
       }

data PatCtxt
  = LamPat   -- Used for lambdas, case etc
      HsMatchContextRn

  | LetPat   -- Used only for let(rec) pattern bindings
             -- See Note [Typing patterns in pattern bindings]
       { pc_lvl    :: TcLevel
                   -- Level of the binding group

       , pc_sig_fn :: Name -> Maybe TcId
                   -- Tells the expected type
                   -- for binders with a signature

       , pc_new :: LetBndrSpec
                -- How to make a new binder
       }        -- for binders without signatures

data LetBndrSpec
  = LetLclBndr            -- We are going to generalise, and wrap in an AbsBinds
                          -- so clone a fresh binder for the local monomorphic Id

  | LetGblBndr TcPragEnv  -- Generalisation plan is NoGen, so there isn't going
                          -- to be an AbsBinds; So we must bind the global version
                          -- of the binder right away.
                          -- And here is the inline-pragma information

instance Outputable LetBndrSpec where
  ppr LetLclBndr      = text "LetLclBndr"
  ppr (LetGblBndr {}) = text "LetGblBndr"

makeLazy :: PatEnv -> PatEnv
makeLazy penv = penv { pe_lazy = True }

inPatBind :: PatEnv -> Bool
inPatBind (PE { pe_ctxt = LetPat {} }) = True
inPatBind (PE { pe_ctxt = LamPat {} }) = False

{- *********************************************************************
*                                                                      *
                Binders
*                                                                      *
********************************************************************* -}

tcPatBndr :: PatEnv -> Name -> Scaled ExpSigmaTypeFRR -> TcM (HsWrapper, TcId)
-- (coi, xp) = tcPatBndr penv x pat_ty
-- Then coi : pat_ty ~ typeof(xp)
--
tcPatBndr penv@(PE { pe_ctxt = LetPat { pc_lvl    = bind_lvl
                                      , pc_sig_fn = sig_fn
                                      , pc_new    = no_gen } })
          bndr_name exp_pat_ty
  -- For the LetPat cases, see
  -- Note [Typechecking pattern bindings] in GHC.Tc.Gen.Bind

  | Just bndr_id <- sig_fn bndr_name   -- There is a signature
  = do { wrap <- tcSubTypePat_GenSigCtxt penv (scaledThing exp_pat_ty) (idType bndr_id)
           -- See Note [Subsumption check at pattern variables]
       ; traceTc "tcPatBndr(sig)" (ppr bndr_id $$ ppr (idType bndr_id) $$ ppr exp_pat_ty)
       ; return (wrap, bndr_id) }

  | otherwise                          -- No signature
  = do { (co, bndr_ty) <- case scaledThing exp_pat_ty of
             Check pat_ty    -> promoteTcType bind_lvl pat_ty
             Infer infer_res -> assert (bind_lvl `sameDepthAs` ir_lvl infer_res) $
                                -- If we were under a constructor that bumped the
                                -- level, we'd be in checking mode (see tcConArg)
                                -- hence this assertion
                                do { bndr_ty <- inferResultToType infer_res
                                   ; return (mkNomReflCo bndr_ty, bndr_ty) }
       ; let bndr_mult = scaledMult exp_pat_ty
       ; bndr_id <- newLetBndr no_gen bndr_name bndr_mult bndr_ty
       ; traceTc "tcPatBndr(nosig)" (vcat [ ppr bind_lvl
                                          , ppr exp_pat_ty, ppr bndr_ty, ppr co
                                          , ppr bndr_id ])
       ; return (mkWpCastN co, bndr_id) }

tcPatBndr _ bndr_name pat_ty
  = do { let pat_mult = scaledMult pat_ty
       ; pat_ty <- expTypeToType (scaledThing pat_ty)
       ; traceTc "tcPatBndr(not let)" (ppr bndr_name $$ ppr pat_ty)
       ; return (idHsWrapper, mkLocalIdOrCoVar bndr_name pat_mult pat_ty) }
               -- We should not have "OrCoVar" here, this is a bug (#17545)
               -- Whether or not there is a sig is irrelevant,
               -- as this is local

newLetBndr :: LetBndrSpec -> Name -> Mult -> TcType -> TcM TcId
-- Make up a suitable Id for the pattern-binder.
-- See Note [Typechecking pattern bindings], item (4) in GHC.Tc.Gen.Bind
--
-- In the polymorphic case when we are going to generalise
--    (plan InferGen, no_gen = LetLclBndr), generate a "monomorphic version"
--    of the Id; the original name will be bound to the polymorphic version
--    by the AbsBinds
-- In the monomorphic case when we are not going to generalise
--    (plan NoGen, no_gen = LetGblBndr) there is no AbsBinds,
--    and we use the original name directly
newLetBndr LetLclBndr name w ty
  = do { mono_name <- cloneLocalName name
       ; return (mkLocalId mono_name w ty) }
newLetBndr (LetGblBndr prags) name w ty
  = addInlinePrags (mkLocalId name w ty) (lookupPragEnv prags name)

-- | A version of 'tcSubTypePat' specialised to 'GenSigCtxt'.
--
-- Used during typechecking of patterns.
tcSubTypePat_GenSigCtxt :: PatEnv -> ExpSigmaType -> TcSigmaType -> TcM HsWrapper
tcSubTypePat_GenSigCtxt penv t1 t2 =
  tcSubTypePat (pe_orig penv) GenSigCtxt t1 t2

{- Note [Subsumption check at pattern variables]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
When we come across a variable with a type signature, we need to do a
subsumption, not equality, check against the context type.  e.g.

    data T = MkT (forall a. a->a)
      f :: forall b. [b]->[b]
      MkT f = blah

Since 'blah' returns a value of type T, its payload is a polymorphic
function of type (forall a. a->a).  And that's enough to bind the
less-polymorphic function 'f', but we need some impedance matching
to witness the instantiation.


************************************************************************
*                                                                      *
                The main worker functions
*                                                                      *
************************************************************************

Note [Nesting]
~~~~~~~~~~~~~~
tcPat takes a "thing inside" over which the pattern scopes.  This is partly
so that tcPat can extend the environment for the thing_inside, but also
so that constraints arising in the thing_inside can be discharged by the
pattern.

This does not work so well for the HsCtxt carried by the monad: we don't
want the error-context for the pattern to scope over the RHS.
Hence the getErrCtxt/setErrCtxt stuff in tcMultiple

Note [Patterns & FixedRuntimeRep]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
tcPat always checks a pattern against an expected (result) type which has a
syntactically fixed RuntimeRep (in the sense of Note [Fixed RuntimeRep] in GHC.Tc.Utils.Concrete).

This is because all patterns can be thought to be in argument position, in the
sense of Note [Representation polymorphism invariants] in GHC.Core.
Indeed, when desugaring:

  - ConPat turns into a case statement, whose scrutinee must be FRR,
  - Generally, any sub-pattern may become a match variable, also required to be FRR.

To achieve this, we may need to insert some representation-polymorphism casts,
like we do when typechecking function arguments (in 'matchExpectedFunTy').
For expressions, any non-FRR argument must be wrapped in a cast making it FRR.
For patterns (due to their contravariant nature), we instead require that any
non-FRR pattern must be a CoPat containing a cast that makes the inner pattern
FRR (see 'withFixedRuntimeRepPat'). The desugarer then accumulates these casts
into its MatchId type (see Note [Match Ids]), which ensures that every generated
match variable is FRR.
-}

--------------------

type Checker inp out =  forall r.
                          PatEnv
                       -> inp
                       -> TcM r      -- Thing inside
                       -> TcM ( out
                              , r    -- Result of thing inside
                              )

tcMultiple_ :: Checker inp () -> PatEnv -> [inp] -> TcM r -> TcM r
tcMultiple_ tc_pat penv args thing_inside
  = do { (_, res) <- tcMultiple tc_pat penv args thing_inside
       ; return res }

tcMultiple :: Checker inp out -> Checker [inp] [out]
tcMultiple tc_pat penv args thing_inside
  = do  { err_ctxt <- getErrCtxt
        ; let loop []
                = do { res <- thing_inside
                     ; return ([], res) }

              loop (arg:args)
                = do { (p', (ps', res))
                                <- tc_pat penv arg $
                                   setErrCtxt err_ctxt $
                                   loop args
                -- setErrCtxt: restore context before doing the next pattern
                -- See Note [Nesting] above

                     ; return (p':ps', res) }

        ; loop args }

--------------------
tc_lpat :: Scaled ExpSigmaTypeFRR -- ^ expected type (FRR because of Note [Patterns & FixedRuntimeRep])
        -> Checker (LPat GhcRn) (LPat GhcTc)
tc_lpat pat_ty@(Scaled mult expected) penv lpat@(L span pat) thing_inside
  = setSrcSpanA span $
    do { (pat', res) <- maybeWrapPatCtxt (locA span) pat check thing_inside
       ; return (L span pat', res) }
  where
    is_wrapper ParPat{}      = True
    is_wrapper BangPat{}     = True
    is_wrapper LazyPat{}     = True
    is_wrapper ModifiedPat{} = True
    is_wrapper _             = False

    check act
      | Check raw_ty <- expected
      , not (is_wrapper pat)
      = do { ty <- liftZonkM (zonkTcType raw_ty)
           ; mb_open_qual <- matchImplicitPayloadPatM ty lpat
           ; case mb_open_qual of
               Just open_qual -> tcImplicitPat open_qual penv lpat (Scaled mult ty) act
               Nothing        -> tc_pat pat_ty penv pat act }
      | otherwise
      = tc_pat pat_ty penv pat act

tc_lpats :: [Scaled ExpSigmaTypeFRR] -- ^ expected types (FRR because of Note [Patterns & FixedRuntimeRep])
         -> Checker [LPat GhcRn] [LPat GhcTc]
tc_lpats tys penv pats
  = assertPpr (equalLength pats tys) (ppr pats $$ ppr tys) $
    tcMultiple (\ penv' (p,t) -> tc_lpat t penv' p)
               penv
               (zipEqual pats tys)

--------------------
checkManyPattern :: NonLinearPatternReason -> LPat GhcRn -> Scaled a -> TcM ()
checkManyPattern reason pat pat_ty = tcSubMult (NonLinearPatternOrigin reason pat) ManyTy (scaledMult pat_ty)


tc_forall_lpat :: TcTyVar -> Checker (LPat GhcRn) (LPat GhcTc)
tc_forall_lpat tv penv (L span pat) thing_inside
  = setSrcSpanA span $
    do  { (pat', res) <- maybeWrapPatCtxt (locA span) pat (tc_forall_pat tv penv pat)
                                          thing_inside
        ; return (L span pat', res) }

tc_forall_pat :: TcTyVar -> Checker (Pat GhcRn) (Pat GhcTc)
tc_forall_pat tv penv (ParPat x lpat) thing_inside
  = do { (lpat', res) <- tc_forall_lpat tv penv lpat thing_inside
       ; return (ParPat x lpat', res) }

tc_forall_pat tv _ (EmbTyPat _ tp) thing_inside
  -- The entire type pattern is guarded with the `type` herald:
  --    f (type t) (x :: t) = ...
  -- This special case is not necessary for correctness but avoids
  -- a redundant `ExpansionPat` node.
  = do { (arg_ty, result) <- tc_ty_pat tp tv thing_inside
       ; return (EmbTyPat arg_ty tp, result) }

tc_forall_pat tv _ pat thing_inside
  -- The type pattern is not guarded with the `type` herald, or perhaps
  -- only parts of it are, e.g.
  --    f (t :: Type)        (x :: t) = ...    -- no `type` herald
  --    f ((type t) :: Type) (x :: t) = ...    -- nested `type` herald
  -- Apply a recursive T2T transformation.
  = do { tp <- pat_to_type_pat pat
       ; (arg_ty, result) <- tc_ty_pat tp tv thing_inside
       ; let pat' = XPat $ ExpansionPat pat (EmbTyPat arg_ty tp)
       ; return (pat', result) }


-- Convert a Pat into the equivalent HsTyPat.
-- See `expr_to_type` (GHC.Tc.Gen.App) for the HsExpr counterpart.
-- The `TcM` monad is only used to fail on ill-formed type patterns.
pat_to_type_pat :: Pat GhcRn -> TcM (HsTyPat GhcRn)
pat_to_type_pat pat = do
  (ty, x) <- runWriterT (pat_to_type pat)
  pure (HsTP (buildHsTyPatRn x) ty)

pat_to_type :: Pat GhcRn -> WriterT HsTyPatRnBuilder TcM (LHsType GhcRn)
pat_to_type (EmbTyPat _ (HsTP x t)) =
  do { tell (builderFromHsTyPatRn x)
     ; return t }
pat_to_type (VarPat _ lname)  =
  do { tell (tpBuilderExplicitTV (unLoc lname))
     ; return b }
  where b = noLocA (HsTyVar noAnn NotPromoted $ fmap noUserRdr lname)
pat_to_type (WildPat _) = return b
  where b = noLocA (HsWildCardTy (HoleVar (noLocA unnamedHoleRdrName)))
pat_to_type (SigPat _ pat sig_ty)
  = do { t <- pat_to_type (unLoc pat)
       ; let { !(HsPS x_hsps k) = sig_ty
             ; b = noLocA (HsKindSig noAnn t k) }
       ; tell (tpBuilderPatSig x_hsps)
       ; return b }
pat_to_type (ParPat _ pat)
  = do { t <- pat_to_type (unLoc pat)
       ; return (noLocA (HsParTy noAnn t)) }
pat_to_type (SplicePat (HsUntypedSpliceTop mod_finalizers pat) splice) = do
      { t <- pat_to_type pat
      ; return (noLocA (HsSpliceTy (HsUntypedSpliceTop mod_finalizers t) splice)) }

pat_to_type (TuplePat _ pats Boxed)
  = do { tys <- traverse (pat_to_type . unLoc) pats
       ; let t = noLocA (HsExplicitTupleTy noExtField NotPromoted tys)
       ; pure t }
pat_to_type (ListPat _ pats)
  = do { tys <- traverse (pat_to_type . unLoc) pats
       ; let t = noLocA (HsExplicitListTy NoExtField NotPromoted tys)
       ; pure t }

pat_to_type (LitPat _ lit)
  = do { let t = noLocA (HsTyLit noExtField lit)
       ; pure t }
pat_to_type (NPat _ (L _ ol) _ _)
  = do { let lit = tyLitFromOverloadedLit (ol_val ol)
       ; pure $ noLocA (HsTyLit noExtField lit) }

pat_to_type (ConPat _ lname (InfixCon _ left right))
  = do { lty <- pat_to_type (unLoc left)
       ; rty <- pat_to_type (unLoc right)
       ; let { t = noLocA (mkHsOpTy NotPromoted lty lname rty)}
       ; pure t }
pat_to_type (ConPat _ lname (PrefixCon _ args))
  = do { let { appHead = noLocA (HsTyVar noAnn NotPromoted lname) }
       ; foldM apply_arg appHead args }
      where
        apply_arg :: LHsType GhcRn -> LPat GhcRn -> WriterT HsTyPatRnBuilder TcM (LHsType GhcRn)
        apply_arg !t (L _ (InvisPat _ (HsTP argx arg)))
          = do { tell (builderFromHsTyPatRn argx)
               ; pure (mkHsAppKindTy noExtField t arg)}
        apply_arg !t (L _ p)
          = do { ty_p <- pat_to_type p
               ; pure (mkHsAppTy t ty_p)}

pat_to_type pat = lift $
  failWith $ TcRnIllformedTypePattern pat
  -- This failure is the only use of the TcM monad in `pat_to_type_pat`

{-
Note [Pattern to type (P2T) conversion]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Consider this:

  data T a b where
    MkT :: forall a. forall b -> a -> b -> T a b
    -- NB: `a` is invisible, but `b` is required

  f (MkT @[Int] (Maybe Bool) x y) = ...

The second type argument of `MkT` is Required, so we write it without
an `@` sign in the pattern match.  So the (Maybe Bool) will be
  * parsed and renamed as a term pattern
  * converted to a type when typechecking the pattern-match: the P2T conversion

This is the only place we have P2T. In type-lambdas, the "pattern" is always a
type variable:

   f :: forall a -> a -> blah
   f b (x::b) = ...

The `b` argument must be a simple variable; we can't pattern-match on types.

The function `pat_to_type` does the P2T conversion:
   pat_to_type :: Pat GhcRn -> WriterT HsTyPatRnBuilder TcM (LHsType GhcRn)

It is arranged as a writer monad, where the `HsTyPatRnBuilder` accumulates the
binders bound by the type.  (We could discover these binders by a subsequent
traversal, that would mean writing another traversal.)
-}

tc_ty_pat :: HsTyPat GhcRn -> TcTyVar -> TcM r -> TcM (TcType, r)
tc_ty_pat tp tv thing_inside
  = do { (sig_wcs, sig_ibs, arg_ty) <- tcHsTyPat tp (varType tv)
       ; _ <- unifyType Nothing arg_ty (mkTyVarTy tv)
       ; result <- tcExtendNameTyVarEnv sig_wcs $
                   tcExtendNameTyVarEnv sig_ibs $
                   thing_inside
       ; return (arg_ty, result) }

-- | Find the fresh name in an unannotated type-variable pattern.
plainTypePatBinder :: HsTyPat GhcRn -> Maybe Name
plainTypePatBinder (HsTP (HsTPRn [] [] [name]) (L _ (HsTyVar _ NotPromoted var)))
  | getName var == name = Just name
plainTypePatBinder _ = Nothing

-- | Check a variable pattern and preserve its mode in the lexical context.
tcVarPat :: TerminationMode -> Scaled ExpSigmaTypeFRR -> PatEnv
         -> LIdP GhcRn -> TcM a -> TcM (Pat GhcTc, a)
tcVarPat mode scaled_exp_pat_ty@(Scaled w_pat exp_pat_ty) penv (L l name) thing_inside =
  do
      { (wrap, ungraded_id) <- tcPatBndr penv name scaled_exp_pat_ty
      ; let id = case mode of
                   ProgrammaticMode -> ungraded_id
                   LogicalMode -> setVarTermMode LogicalMode ungraded_id
            name_span = nameSrcSpan name
            extend | isSystemName name, isUnderscore (nameOccName name)
                   = tcExtendIdEnv1 name id
                   | isGeneratedSrcSpan name_span ||
                     (isSystemName name && not (isGoodSrcSpan name_span))
                   , name == idName id = tcExtendGeneratedIdEnv id
                   | otherwise = tcExtendIdEnv1 name id
            -- Generated patterns have no source binder to report.
            -- See Note [Wildcard retained binders] in GHC.Tc.Gen.Match.
            -- A Template Haskell splice gives a NameU binder a System
            -- Name at the splice location. That binder is source code.
      ; res <- tcCheckUsage name w_pat (extend thing_inside)
      ; pat_ty <- readExpType exp_pat_ty
      ; return (mkHsWrapPat wrap (VarPat noExtField (L l id)) pat_ty, res) }

tc_pat  :: Scaled ExpSigmaTypeFRR
        -- ^ fully refined result type (FRR because of Note [Patterns & FixedRuntimeRep]))
        -> Checker (Pat GhcRn) (Pat GhcTc)
        -- ^ Translated pattern

tc_pat scaled_exp_pat_ty@(Scaled w_pat exp_pat_ty) penv ps_pat thing_inside =

  case ps_pat of

    VarPat _ name -> tcVarPat ProgrammaticMode scaled_exp_pat_ty penv name thing_inside

    ParPat x pat -> do
      { (pat', res) <- tc_lpat scaled_exp_pat_ty penv pat thing_inside
      ; return (ParPat x pat', res) }

    BangPat x pat -> do
      { (pat', res) <- tc_lpat scaled_exp_pat_ty penv pat thing_inside
      ; return (BangPat x pat', res) }

    OrPat _ pats -> do -- See Note [Implementation of OrPatterns], Typechecker (1)
      { let pats_list = NE.toList pats
      ; pats_list' <- forM pats_list $ \p ->
          fst <$> tc_lpat scaled_exp_pat_ty penv p (pure ())
      ; (res, pat_ct) <- captureConstraints thing_inside
      ; emitConstraints pat_ct
          -- captureConstraints/extendConstraints:
          --   like in Note [Hopping the LIE in lazy patterns]
      ; let pats' = NE.fromList pats_list'
      ; pat_ty <- expTypeToType exp_pat_ty
      ; return (OrPat pat_ty pats', res) }

    LazyPat x pat -> do
      { checkManyPattern LazyPatternReason (noLocA ps_pat) scaled_exp_pat_ty
      ; (pat', (res, pat_ct))
              <- tc_lpat scaled_exp_pat_ty (makeLazy penv) pat $
                 captureConstraints thing_inside
              -- Ignore refined penv', revert to penv

      ; emitConstraints pat_ct
      -- captureConstraints/extendConstraints:
      --   see Note [Hopping the LIE in lazy patterns]

      -- Check that the expected pattern type is itself lifted
      ; pat_ty <- readExpType exp_pat_ty
      ; _ <- unifyType Nothing (typeKind pat_ty) liftedTypeKind

      ; return ((LazyPat x pat'), res) }

    WildPat _ -> do
      { checkManyPattern OtherPatternReason (noLocA ps_pat) scaled_exp_pat_ty
      ; res <- thing_inside
      ; pat_ty <- expTypeToType exp_pat_ty
      ; return (WildPat pat_ty, res) }

    AsPat x (L nm_loc name) pat -> do
      { checkManyPattern OtherPatternReason (noLocA ps_pat) scaled_exp_pat_ty
      ; (wrap, bndr_id) <- setSrcSpanA nm_loc (tcPatBndr penv name scaled_exp_pat_ty)
      ; let extend | isGeneratedSrcSpan (locA nm_loc)
                   , (isSystemName name || isGeneratedSrcSpan (nameSrcSpan name))
                   , name == idName bndr_id = tcExtendGeneratedIdEnv bndr_id
                   | otherwise = tcExtendIdEnv1 name bndr_id
      ; (pat', res) <- extend $
                       tc_lpat (Scaled w_pat (mkCheckExpType $ idType bndr_id))
                               penv pat thing_inside
          -- NB: if we do inference on:
          --          \ (y@(x::forall a. a->a)) = e
          -- we'll fail.  The as-pattern infers a monotype for 'y', which then
          -- fails to unify with the polymorphic type for 'x'.  This could
          -- perhaps be fixed, but only with a bit more work.
          --
          -- If you fix it, don't forget the bindInstsOfPatIds!
      ; pat_ty <- readExpType exp_pat_ty
      ; return (mkHsWrapPat wrap (AsPat x (L nm_loc bndr_id) pat') pat_ty, res) }

    ViewPat _ view_expr inner_pat -> do

       -- The pattern is a view pattern, 'pat = (view_expr -> inner_pat)'.
       -- First infer the type of 'view_expr'; the overall type of the pattern
       -- is the argument type of 'view_expr', and the inner pattern type is
       -- checked against the result type of 'view_expr'.
      { checkManyPattern ViewPatternReason (noLocA ps_pat) scaled_exp_pat_ty
          -- It should be possible to have view patterns at linear (or otherwise
          -- non-Many) multiplicity. But it is not clear at the moment what
          -- restrictions need to be put in place, if any, for linear view
          -- patterns to desugar to type-correct Core.

         -- Infer the type of 'view_expr'.
      ; (view_expr', view_expr_rho)  <- tcInferExpr IIF_ShallowRho view_expr
             -- IIF_ShallowRho: do not perform deep instantiation, regardless of
             -- DeepSubsumption (Note [View patterns and polymorphism])
             -- But we must do top-instantiation to expose the arrow to matchActualFunTy

        -- 'view_expr' must be a function; expose its argument/result types
        -- using 'matchActualFunTy'.
      ; let herald = ExpectedFunTyViewPat $ unLoc view_expr
      ; (view_expr_co1, _ma, Scaled _mult view_arg_ty, view_res_ty)
          <- matchActualFunTy herald (Just . HsExprRnThing $ unLoc view_expr)
               (1, view_expr_rho) view_expr_rho
             -- See Note [View patterns and polymorphism]
             -- view_expr_co1 :: view_expr_rho ~~> (view_arg_ty -> view_res_ty)

       -- Check that the overall pattern's type is more polymorphic than
       -- the view function argument type.
      ; view_expr_wrap2 <- tcSubTypePat_GenSigCtxt penv exp_pat_ty view_arg_ty
          -- view_expr_wrap2 :: pat_ty ~~> view_arg_ty

        -- The inner pattern must have type 'view_res_ty'.
      ; (inner_pat', res) <- tc_lpat (Scaled w_pat (mkCheckExpType view_res_ty)) penv inner_pat thing_inside

      ; pat_ty <- readExpType exp_pat_ty
      ; let view_expr_wrap2' =
              mkWpFun view_expr_wrap2 idHsWrapper
                (EqMultCo $ mkNomReflCo w_pat, pat_ty) view_res_ty
            -- view_expr_wrap2' ::  (view_arg_ty -> view_res_ty)
            --                  ~~> (pat_ty -> view_res_ty)
            -- This satisfies WpFun-FRR-INVARIANT:
            --  'view_arg_ty' was returned by matchActualFunTy, hence FRR
            --  'pat_ty' was passed in and is an 'ExpSigmaTypeFRR'

            view_expr_wrap = view_expr_wrap2' <.> mkWpCastN view_expr_co1

      ; return $ (ViewPat pat_ty (mkLHsWrap view_expr_wrap view_expr') inner_pat', res) }

    ModifiedPat _ mods pat -> do
            -- We don't do anything with modifiers, but we do need to make sure
            -- they type check.
          { _ <- tcModifiersAndWarn mods
          ; (pat', res) <- tc_lpat scaled_exp_pat_ty penv pat thing_inside
          ; return (ModifiedPat noExtField [] pat', res)
          }

{- Note [View patterns and polymorphism]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Consider this exotic example (test T26331a):
   pair :: forall a. Bool -> a -> forall b. b -> (a,b)

   f :: Int -> blah
   f (pair True -> x) = ...here (x :: forall b. b -> (Int,b))

The expression (pair True) should have type
    pair True :: Int -> forall b. b -> (Int,b)
so that it is ready to consume the incoming Int. It should be an
arrow type (t1 -> t2); and we must not instantiate that `forall b`,
/even with DeepSubsumption/.  Hence using `IIF_ShallowRho`; this is the only
place where `IIF_ShallowRho` is used.

Then, when taking that arrow apart we want to get a *sigma* type
(forall b. b->(Int,b)), because that's what we want to bind 'x' to.
Fortunately that's what matchActualFunTy returns anyway.

Another example is #26331.
-}

-- Type signatures in patterns
-- See Note [Pattern coercions] below
    SigPat _ pat sig_ty -> do
      { (inner_ty, tv_binds, wcs, wrap) <-
          tcPatSig (inPatBind penv) sig_ty exp_pat_ty
              -- Using tcExtendNameTyVarEnv is appropriate here
              -- because we're not really bringing fresh tyvars into scope.
              -- We're *naming* existing tyvars. Note that it is OK for a tyvar
              -- from an outer scope to mention one of these tyvars in its kind.
      ; (pat', res) <- tcExtendNameTyVarEnv wcs      $
                       tcExtendNameTyVarEnv tv_binds $
                       tc_lpat (Scaled w_pat $ mkCheckExpType inner_ty) penv pat thing_inside
      ; pat_ty <- readExpType exp_pat_ty
      ; return (mkHsWrapPat wrap (SigPat inner_ty pat' sig_ty) pat_ty, res) }

------------------------
-- Lists, tuples, arrays

  -- Necessarily a built-in list pattern, not an overloaded list pattern.
  -- See Note [Desugaring overloaded list patterns].
    ListPat _ pats -> do
      { (coi, elt_ty) <- matchExpectedPatTy matchExpectedListTy penv exp_pat_ty
      ; (pats', res) <- tcMultiple (tc_lpat (Scaled w_pat $ mkCheckExpType elt_ty))
                                   penv pats thing_inside
      ; pat_ty <- readExpType exp_pat_ty
      ; return (mkHsWrapPat coi
                       (ListPat elt_ty pats') pat_ty, res) }

    TuplePat _ pats boxity -> do
      { let arity = length pats
            tc = tupleTyCon boxity arity
            -- NB: tupleTyCon does not flatten 1-tuples
            -- See Note [Don't flatten tuples from HsSyn] in GHC.Core.Make
      ; checkTupSize arity
      ; (coi, arg_tys) <- matchExpectedPatTy (matchExpectedTyConApp tc) penv exp_pat_ty
                   -- Unboxed tuples have RuntimeRep vars, which we discard:
                   -- See Note [Unboxed tuple RuntimeRep vars] in GHC.Core.TyCon
      ; let con_arg_tys = case boxity of Unboxed -> drop arity arg_tys
                                         Boxed   -> arg_tys
      ; (pats', res) <- tc_lpats (map (Scaled w_pat . mkCheckExpType) con_arg_tys)
                                 penv pats thing_inside

      ; dflags <- getDynFlags

      -- Under flag control turn a pattern (x,y,z) into ~(x,y,z)
      -- so that we can experiment with lazy tuple-matching.
      -- This is a pretty odd place to make the switch, but
      -- it was easy to do.
      ; let
            unmangled_result = TuplePat con_arg_tys pats' boxity
                               -- pat_ty /= pat_ty iff coi /= IdCo
            possibly_mangled_result
              | gopt Opt_IrrefutableTuples dflags &&
                isBoxed boxity   = LazyPat noExtField (noLocA unmangled_result)
              | otherwise        = unmangled_result

      ; pat_ty <- readExpType exp_pat_ty
      ; massert (con_arg_tys `equalLength` pats) -- Syntactically enforced
      ; return (mkHsWrapPat coi possibly_mangled_result pat_ty, res)
      }

    SumPat _ pat alt arity  -> do
      { let tc = sumTyCon arity
      ; (coi, arg_tys) <- matchExpectedPatTy (matchExpectedTyConApp tc) penv exp_pat_ty
      ; -- Drop levity vars, we don't care about them here
        let con_arg_tys = drop arity arg_tys
      ; (pat', res) <- tc_lpat (Scaled w_pat $ mkCheckExpType (con_arg_tys `getNth` (alt - 1)))
                               penv pat thing_inside
      ; pat_ty <- readExpType exp_pat_ty
      ; return (mkHsWrapPat coi (SumPat con_arg_tys pat' alt arity) pat_ty
               , res)
      }

------------------------
-- Data constructors
    ConPat _ con arg_pats ->
      tcConPat penv con scaled_exp_pat_ty arg_pats thing_inside

------------------------
-- Literal patterns
    LitPat x simple_lit -> do
      { let lit_ty = hsLitType simple_lit
      ; wrap   <- tcSubTypePat_GenSigCtxt penv exp_pat_ty lit_ty
      ; res    <- thing_inside
      ; pat_ty <- readExpType exp_pat_ty
      ; return ( mkHsWrapPat wrap (LitPat x (convertLit simple_lit)) pat_ty
               , res) }

    pat@QualLitPat{} -> pprPanic "tc_pat: QualLitPat" (ppr pat)

------------------------
-- Overloaded patterns: n, and n+k

-- In the case of a negative literal (the more complicated case),
-- we get
--
--   case v of (-5) -> blah
--
-- becoming
--
--   if v == (negate (fromInteger 5)) then blah else ...
--
-- There are two bits of rebindable syntax:
--   (==)   :: pat_ty -> neg_lit_ty -> Bool
--   negate :: lit_ty -> neg_lit_ty
-- where lit_ty is the type of the overloaded literal 5.
--
-- When there is no negation, neg_lit_ty and lit_ty are the same
    NPat _ (L l over_lit) mb_neg eq -> do
      { checkManyPattern OtherPatternReason (noLocA ps_pat) scaled_exp_pat_ty
        -- It may be possible to refine linear pattern so that they work in
        -- linear environments. But it is not clear how useful this is.
      ; let orig = LiteralOrigin over_lit
      ; ((lit', mb_neg'), eq')
          <- tcSyntaxOp orig eq [SynType exp_pat_ty, SynAny]
                        (mkCheckExpType boolTy) $
             \ [neg_lit_ty] _ ->
             let new_over_lit lit_ty = newOverloadedLit over_lit
                                         (mkCheckExpType lit_ty)
             in case mb_neg of
               Nothing  -> (, Nothing) <$> new_over_lit neg_lit_ty
               Just neg -> -- Negative literal
                           -- The 'negate' is re-mappable syntax
                 second Just <$>
                 (tcSyntaxOp orig neg [SynRho] (mkCheckExpType neg_lit_ty) $
                  \ [lit_ty] _ -> new_over_lit lit_ty)
                   -- applied to a closed literal: linearity doesn't matter as
                   -- literals are typed in an empty environment, hence have
                   -- all multiplicities.

      ; res <- thing_inside
      ; pat_ty <- readExpType exp_pat_ty
      ; return (NPat pat_ty (L l lit') mb_neg' eq', res) }

{-
Note [NPlusK patterns]
~~~~~~~~~~~~~~~~~~~~~~
From

  case v of x + 5 -> blah

we get

  if v >= 5 then (\x -> blah) (v - 5) else ...

There are two bits of rebindable syntax:
  (>=) :: pat_ty -> lit1_ty -> Bool
  (-)  :: pat_ty -> lit2_ty -> var_ty

lit1_ty and lit2_ty could conceivably be different.
var_ty is the type inferred for x, the variable in the pattern.

Note that we need to type-check the literal twice, because it is used
twice, and may be used at different types. The second HsOverLit stored in the
AST is used for the subtraction operation.
-}

-- See Note [NPlusK patterns]
    NPlusKPat _ (L nm_loc name)
             (L loc lit) _ ge minus -> do
      { checkManyPattern OtherPatternReason (noLocA ps_pat) scaled_exp_pat_ty
      ; let orig = LiteralOrigin lit
      ; (lit1', ge')
          <- tcSyntaxOp orig ge [SynType exp_pat_ty, SynRho]
                                (mkCheckExpType boolTy) $
             \ [lit1_ty] _ ->
             newOverloadedLit lit (mkCheckExpType lit1_ty)
      ; ((lit2', minus_wrap, bndr_id), minus')
          <- tcSyntaxOpGen orig minus [SynType exp_pat_ty, SynRho] SynAny $
             \ [lit2_ty, var_ty] _ ->
             do { lit2' <- newOverloadedLit lit (mkCheckExpType lit2_ty)
                ; (wrap, bndr_id) <- setSrcSpanA nm_loc $
                                   tcPatBndr penv name (unrestricted $ mkCheckExpType var_ty)
                         -- co :: var_ty ~ idType bndr_id

                         -- minus_wrap is applicable to minus'
                ; return (lit2', wrap, bndr_id) }

      ; pat_ty <- readExpType exp_pat_ty

      -- The Report says that n+k patterns must be in Integral
      -- but it's silly to insist on this in the RebindableSyntax case
      ; unlessM (xoptM LangExt.RebindableSyntax) $
        do { icls <- tcLookupKnownKeyClass integralClassKey
           ; instStupidTheta orig [mkClassPred icls [pat_ty]] }

      ; res <- tcExtendIdEnv1 name bndr_id thing_inside

      ; let minus'' = case minus' of
                        NoSyntaxExprTc -> pprPanic "tc_pat NoSyntaxExprTc" (ppr minus')
                                 -- this should be statically avoidable
                                 -- Case (3) from Note [NoSyntaxExpr] in "GHC.Hs.Expr"
                        SyntaxExprTc { syn_expr = minus'_expr
                                     , syn_arg_wraps = minus'_arg_wraps
                                     , syn_res_wrap = minus'_res_wrap }
                          -> SyntaxExprTc { syn_expr = minus'_expr
                                          , syn_arg_wraps = minus'_arg_wraps
                                          , syn_res_wrap = minus_wrap <.> minus'_res_wrap }
                           -- Oy. This should really be a record update, but
                           -- we get warnings if we try. #17783
            pat' = NPlusKPat pat_ty (L nm_loc bndr_id) (L loc lit1') lit2'
                             ge' minus''
      ; return (pat', res) }

-- Here we get rid of it and add the finalizers to the global environment.
-- See Note [Delaying modFinalizers in untyped splices] in GHC.Rename.Splice.
    SplicePat (HsUntypedSpliceTop mod_finalizers pat) _ -> do
      { addModFinalizersWithLclEnv mod_finalizers
      ; tc_pat scaled_exp_pat_ty penv pat thing_inside }

    SplicePat (HsUntypedSpliceNested _) _ -> panic "tc_pat: nested splice in splice pat"

    EmbTyPat _ _ -> failWith TcRnIllegalTypePattern

    InvisPat _ _ -> panic "tc_pat: invisible pattern appears recursively in the pattern"

    XPat (HsPatExpanded (VarPat _ (L _ tv_nm)) (VarPat x (L l var_nm)))
      | isTyVarName tv_nm -> do
      { (wrap, id) <- tcPatBndr penv var_nm scaled_exp_pat_ty
      ; res <- tcCheckUsage var_nm w_pat $
               tcExtendIdEnv1 var_nm id $
               tcExtendIdEnv1 tv_nm id $
               updLclCtxt (\c -> c { tcl_rdr = extendLocalRdrEnvWithAlias (tcl_rdr c) (nameOccName var_nm) tv_nm })
                 thing_inside
      ; pat_ty <- readExpType exp_pat_ty
      ; return (mkHsWrapPat wrap (VarPat x (L l id)) pat_ty, res) }

    XPat (HsPatExpanded lpat rpat) -> do
      { (rpat', res) <- tc_pat scaled_exp_pat_ty penv rpat thing_inside
      ; return (XPat $ ExpansionPat lpat rpat', res) }

{-
Note [Hopping the LIE in lazy patterns]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
In a lazy pattern, we must *not* discharge constraints from the RHS
from dictionaries bound in the pattern.  E.g.
        f ~(C x) = 3
We can't discharge the Num constraint from dictionaries bound by
the pattern C!

So we have to make the constraints from thing_inside "hop around"
the pattern.  Hence the captureConstraints and emitConstraints.

The same thing ensures that equality constraints in a lazy match
are not made available in the RHS of the match. For example
        data T a where { T1 :: Int -> T Int; ... }
        f :: T a -> Int -> a
        f ~(T1 i) y = y
It's obviously not sound to refine a to Int in the right
hand side, because the argument might not match T1 at all!

Finally, a lazy pattern should not bind any existential type variables
because they won't be in scope when we do the desugaring


************************************************************************
*                                                                      *
            Pattern signatures   (pat :: type)
*                                                                      *
************************************************************************
-}

tcPatSig :: Bool                    -- True <=> pattern binding
         -> HsPatSigType GhcRn
         -> ExpSigmaType
         -> TcM (TcType,            -- The type to use for "inside" the signature
                 [(Name,TcTyVar)],  -- The new bit of type environment, binding
                                    -- the scoped type variables
                 [(Name,TcTyVar)],  -- The wildcards
                 HsWrapper)         -- Coercion due to unification with actual ty
                                    -- Of shape:  res_ty ~ sig_ty
tcPatSig in_pat_bind sig res_ty
 = do  { (sig_wcs, sig_tvs, sig_ty) <- tcHsPatSigType PatSigCtxt HM_Sig sig OpenKind
        -- sig_tvs are the type variables free in 'sig',
        -- and not already in scope. These are the ones
        -- that should be brought into scope

        ; case NE.nonEmpty sig_tvs of
            Nothing -> do {
                -- Just do the subsumption check and return
                ; wrap <- addErrCtxt (PatSigErrCtxt sig_ty res_ty) $
                          tcSubTypePat PatSigOrigin PatSigCtxt res_ty sig_ty
                ; return (sig_ty, [], sig_wcs, wrap)
                }
            Just sig_tvs_ne -> do
                -- Type signature binds at least one scoped type variable

                -- A pattern binding cannot bind scoped type variables
                -- It is more convenient to make the test here
                -- than in the renamer
              when in_pat_bind
                (addErr (TcRnCannotBindScopedTyVarInPatSig sig_tvs_ne))

              pat_ty <- if in_pat_bind then return sig_ty else
                bindRetainedPatSigVars (mkVarSet (map snd sig_tvs)) sig_ty res_ty

              -- Now do a subsumption check of the pattern signature against res_ty
              wrap <- addErrCtxt (PatSigErrCtxt pat_ty res_ty) $
                      tcSubTypePat PatSigOrigin PatSigCtxt res_ty pat_ty

              -- Phew!
              return (pat_ty, sig_tvs, sig_wcs, wrap)
       }

-- | Name a retained index already present in a checked pattern type.
-- See Note [Retained indices in pattern signatures].
bindRetainedPatSigVars :: VarSet -> TcType -> ExpSigmaType -> TcM TcType
bindRetainedPatSigVars binders sig_ty (Check expected)
  | Just (tc, sig_args) <- tcSplitTyConApp_maybe sig_ty
  , Just (expected_tc, expected_args) <- tcSplitTyConApp_maybe expected
  , tc == expected_tc
  , isInjectiveTyCon tc Nominal
  , not (isTypeFamilyTyCon tc)
  , sig_args `equalLength` expected_args
  = do { changed <- foldM bind False (zip sig_args expected_args)
       ; if changed then liftZonkM (zonkTcType sig_ty) else return sig_ty }
  where
    bind changed (sig, TermVarTy index)
      | Just tv <- getTyVar_maybe sig
      , tv `elemVarSet` binders
      , isNativeIndexId index || isStrictRetainedRecordId index
        || isNativeNewtypeId index
      = do { active <- tcLookupLcl_maybe (idName index)
           ; case active of
               Just (ATcId { tct_id = actual }) | actual == index -> do
                 unfilled <- isUnfilledMetaTyVar tv
                 kind <- liftZonkM $ zonkTcType (tyVarKind tv)
                 if unfilled && kind `eqType` idType actual
                   then do { liftZonkM $ writeMetaTyVar tv (TermVarTy actual)
                           ; return True }
                   else return changed
               _ -> return changed }
    bind changed _ = return changed
bindRetainedPatSigVars _ sig_ty _ = return sig_ty

{- Note [Retained indices in pattern signatures]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
In a checked pattern such as

    Pair _ (right :: Vec a suffix)

the signature can name the runtime index of the vector. A fresh type
variable from this signature can alias an in-scope retained Id in a
corresponding argument of the same nominally injective type constructor.
Use the actual Id from the pattern environment. This neither introduces a
second witness nor adds an equality between distinct runtime values.

The alias only changes the signature's own fresh metavariable. Zonk the
signature after selecting an alias so the bound variable's declared type
exposes the runtime index to application checking. The normal subsumption
check still verifies the whole pattern signature, including any repeated
occurrences. Do not infer through a type family or write
inferred types that capture a retained Id outside its scope. In
particular, leave the ordinary solver's escape check in place.
-}

{- *********************************************************************
*                                                                      *
        Most of the work for constructors is here
        (the rest is in the ConPatIn case of tc_pat)
*                                                                      *
************************************************************************

[Pattern matching indexed data types]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Consider the following declarations:

  data family Map k :: * -> *
  data instance Map (a, b) v = MapPair (Map a (Pair b v))

and a case expression

  case x :: Map (Int, c) w of MapPair m -> ...

As explained by [Wrappers for data instance tycons] in GHC.Types.Id.Make, the
worker/wrapper types for MapPair are

  $WMapPair :: forall a b v. Map a (Map a b v) -> Map (a, b) v
  $wMapPair :: forall a b v. Map a (Map a b v) -> :R123Map a b v

So, the type of the scrutinee is Map (Int, c) w, but the tycon of MapPair is
:R123Map, which means the straight use of boxySplitTyConApp would give a type
error.  Hence, the smart wrapper function boxySplitTyConAppWithFamily calls
boxySplitTyConApp with the family tycon Map instead, which gives us the family
type list {(Int, c), w}.  To get the correct split for :R123Map, we need to
unify the family type list {(Int, c), w} with the instance types {(a, b), v}
(provided by tyConDataFamInst_maybe together with the family tycon).  This
unification yields the substitution [a -> Int, b -> c, v -> w], which gives us
the split arguments for the representation tycon :R123Map as {Int, c, w}

In other words, boxySplitTyConAppWithFamily implicitly takes the coercion

  Co123Map a b v :: {Map (a, b) v ~ :R123Map a b v}

moving between representation and family type into account.  To produce type
correct Core, this coercion needs to be used to case the type of the scrutinee
from the family to the representation type.  This is achieved by
unwrapFamInstScrutinee using a CoPat around the result pattern.

Now it might appear seem as if we could have used the previous GADT type
refinement infrastructure of refineAlt and friends instead of the explicit
unification and CoPat generation.  However, that would be wrong.  Why?  The
whole point of GADT refinement is that the refinement is local to the case
alternative.  In contrast, the substitution generated by the unification of
the family type list and instance types needs to be propagated to the outside.
Imagine that in the above example, the type of the scrutinee would have been
(Map x w), then we would have unified {x, w} with {(a, b), v}, yielding the
substitution [x -> (a, b), v -> w].  In contrast to GADT matching, the
instantiation of x with (a, b) must be global; ie, it must be valid in *all*
alternatives of the case expression, whereas in the GADT case it might vary
between alternatives.

RIP GADT refinement: refinements have been replaced by the use of explicit
equality constraints that are used in conjunction with implication constraints
to express the local scope of GADT refinements.

Note [Freshen existentials]
~~~~~~~~~~~~~~~~~~~~~~~~~~~
It is essential that these existentials are freshened.
Otherwise, if we have something like
  case (a :: Ex, b :: Ex) of (MkEx ..., MkEx ...) -> ...
we'll give both unpacked existential variables the
same name, leading to shadowing.

-}

--      Running example:
-- MkT :: forall a b c. (a~[b]) => b -> c -> T a
--       with scrutinee of type (T ty)

tcConPat :: PatEnv -> LocatedN (WithUserRdr Name)
         -> Scaled ExpSigmaTypeFRR    -- Type of the pattern
         -> HsConPatDetails GhcRn -> TcM a
         -> TcM (Pat GhcTc, a)
tcConPat penv (L loc qcon) pat_ty arg_pats thing_inside
  = do  { let con_lname = L loc (getName qcon)
        ; pack <- isExistsPackName (getName qcon)
        ; if pack
          then tcExistsPackPat penv loc pat_ty arg_pats thing_inside
          else do
            { con_like <- tcLookupConLike qcon
            ; case con_like of
                RealDataCon data_con -> tcDataConPat con_lname data_con pat_ty
                                                     penv arg_pats thing_inside
                PatSynCon pat_syn -> tcPatSynPat con_lname pat_syn pat_ty
                                                 penv arg_pats thing_inside }
        }

-- | Check an explicit existential @Pack@ pattern in any strict pattern position.
tcExistsPackPat :: PatEnv -> SrcSpanAnnN -> Scaled ExpSigmaTypeFRR
                -> HsConPatDetails GhcRn -> TcM a -> TcM (Pat GhcTc, a)
tcExistsPackPat penv con_loc (Scaled mult exp_pat_ty) arg_pats thing_inside
  = setSrcSpanA con_loc $
    do { enabled <- xoptM LangExt.DependentTypes
       ; unless enabled $ failWithTc (TcRnExistsPack ExistsPackExtension)
       ; when (pe_lazy penv) $ failWithTc TcRnLazyGADTPattern
       ; case pe_ctxt penv of
           LamPat ArrowMatchCtxt{} -> failWithTc TcRnArrowProcGADTPattern
           _ -> pure ()
       ; (is_at, mb_name, payload_pat) <- case arg_pats of
           PrefixCon _ [witness_pat, payload_pat] ->
             parse_witness witness_pat payload_pat
           _ -> failWithTc (TcRnExistsPack ExistsPackInvalidContext)
       ; raw_ty <- expTypeToType exp_pat_ty
       ; checkManyPattern OtherPatternReason payload_pat (Scaled mult raw_ty)
       ; schema0 <- liftZonkM (zonkTcType raw_ty)
       ; (fam_wrap, schema) <- reduce_exists_family schema0
       ; (pat', res) <- open_layers is_at mb_name payload_pat schema
       ; pure (mkHsWrapPat fam_wrap pat' raw_ty, res) }
  where
    strip_p (L _ (ParPat _ p)) = strip_p p
    strip_p (L _ p)            = p

    strip_t (L _ (HsParTy _ t)) = strip_t t
    strip_t (L _ t)             = t

    parse_witness witness_pat payload_pat = case strip_p witness_pat of
      EmbTyPat _ HsTP{ hstp_ext = HsTPRn [] [] [name], hstp_body = witness_ty }
        | HsTyVar{} <- strip_t witness_ty
        -> pure (False, Just name, payload_pat)
      InvisPat SpecifiedSpec HsTP{ hstp_ext = HsTPRn [] [] [name], hstp_body = witness_ty }
        | HsTyVar{} <- strip_t witness_ty
        -> pure (True, Just name, payload_pat)
      WildPat{} -> pure (False, Nothing, payload_pat)
      EmbTyPat _ HsTP{ hstp_body = ty }
        | HsWildCardTy (HoleVar (L _ hole)) <- strip_t ty
        , hole == unnamedHoleRdrName
        -> pure (False, Nothing, payload_pat)
      InvisPat SpecifiedSpec HsTP{ hstp_body = ty }
        | HsWildCardTy (HoleVar (L _ hole)) <- strip_t ty
        , hole == unnamedHoleRdrName
        -> pure (True, Nothing, payload_pat)
      _ -> setSrcSpanA (getLoc witness_pat) $
             failWithTc (TcRnExistsPack ExistsPackInvalidContext)

    reduce_exists_family ty
      | Just (tc, _) <- tcSplitTyConApp_maybe ty
      , isTypeFamilyTyCon tc
      = do { ct_loc <- getCtLocM (OccurrenceOf (tyConName tc)) (Just TypeLevel)
           ; Reduction co reduced <- runTcSEqualities (rewriteFamilyAxioms ct_loc ty)
           ; pure (mkWpCastN co, reduced) }
      | otherwise = pure (idHsWrapper, ty)

    fresh_witness_name binder = do
      u <- newUnique
      pure (mkSystemNameAt u (getOccName binder) (locA con_loc))

    open_layers is_at mb_name payload_pat cur_ty
      | not is_at
      , ExistsTy ImplicitExists binder inner <- coreFullView cur_ty
      , ExistsTy ExplicitExists _ _ <- implicitPayloadType inner
      = do { let origin = UnifyForAllSkol cur_ty
           ; skol <- setSrcSpanA con_loc $ mkSkolemInfo origin
           ; name <- fresh_witness_name binder
           ; witness <- pushTcLevelM_ $ newSkolemTyVar skol name (tyVarKind binder)
           ; let next_ty = substTyWith [binder] [mkTyVarTy witness] (expandTypeSynonyms inner)
           ; payload <- newSysLocalId (fsLit "unpacked") ManyTy next_ty
           ; (ev_binds, (inner_pat, res)) <- setSrcSpanA con_loc $
               checkConstraints origin [witness] [] $
                 open_layers is_at mb_name payload_pat next_ty
           ; pure (XPat (NativeExistsPat cur_ty witness payload ev_binds inner_pat), res) }
      | ExistsTy _ binder inner <- coreFullView cur_ty
      = do { let origin = UnifyForAllSkol cur_ty
           ; skol <- setSrcSpanA con_loc $ mkSkolemInfo origin
           ; name <- maybe (fresh_witness_name binder) pure mb_name
           ; witness <- pushTcLevelM_ $ newSkolemTyVar skol name (tyVarKind binder)
           ; let payload_ty = substTyWith [binder] [mkTyVarTy witness] (expandTypeSynonyms inner)
           ; payload <- newSysLocalId (fsLit "unpacked") ManyTy payload_ty
           ; (ev_binds, (L _ inner_pat, res)) <- setSrcSpanA con_loc $
               checkConstraints origin [witness] [] $
                 tcExtendNameTyVarEnv [(n, witness) | n <- maybeToList mb_name] $
                   tc_lpat (Scaled ManyTy (mkCheckExpType payload_ty)) penv payload_pat thing_inside
           ; pure (XPat (NativeExistsPat cur_ty witness payload ev_binds inner_pat), res) }
      | otherwise = failWithTc (TcRnExistsPack (ExistsPackInvalidSchema cur_ty))

-- Warn when pattern matching on a GADT or a pattern synonym
-- when MonoLocalBinds is off.
warnMonoLocalBinds :: TcM ()
warnMonoLocalBinds
  = do { mono_local_binds <- xoptM LangExt.MonoLocalBinds
       ; unless mono_local_binds $
           addDiagnostic TcRnGADTMonoLocalBinds
           -- We used to require the GADTs or TypeFamilies extension
           -- to pattern match on a GADT (#2905, #7156)
           --
           -- In #20485 this was made into a warning.
       }

tcDataConPat :: LocatedN Name -> DataCon
             -> Scaled ExpSigmaTypeFRR        -- Type of the pattern
             -> Checker (HsConPatDetails GhcRn) (Pat GhcTc)
tcDataConPat con_name data_con pat_ty_scaled penv arg_pats thing_inside =
  tcDataConPatWithIndex Nothing con_name data_con pat_ty_scaled penv arg_pats
    (const thing_inside)

-- | Check a data constructor pattern, handling ordinary constructors, GADTs,
-- indexed branch proofs, and dependent constructor field telescopes
-- ('dataConRepArgBinders').
-- See Note [Dependent constructor field telescopes].
tcDataConPatWithIndex :: Maybe Id -> LocatedN Name -> DataCon
                      -> Scaled ExpSigmaTypeFRR -> PatEnv -> HsConPatDetails GhcRn
                      -> (Maybe EvVar -> TcM a) -> TcM (Pat GhcTc, a)
tcDataConPatWithIndex index (L con_span con_name) data_con pat_ty_scaled
                      penv arg_pats thing_inside
  = do  { let tycon = dataConTyCon data_con
                   -- For data families this is the representation tycon
              (univ_tvs, ex_tvs, eq_spec, theta, arg_tys, _) = dataConFullSig data_con
              rep_binders = dataConRepArgBinders data_con
              has_rep_binders = not (null rep_binders)
              con_like = RealDataCon data_con
              header = L con_span con_like
              all_arg_tys = dataConEqSpecPreds data_con ++ theta ++ map scaledThing arg_tys
              mc = case pe_ctxt penv of
                     LamPat c  -> c
                     LetPat {} -> PatBindRhs

        ; (wrap, ctxt_res_tys, univ_ty_args, ex_ty_args, val_arg_pats, late_ty_args) <-
            if has_rep_binders
            then setSrcSpanA con_span $
              do { unless (all isTyVar ex_tvs
                           && rep_binders `equalLength` arg_tys
                           && not (pe_lazy penv) && not (inPatBind penv)) bad_pkg_pat
                 ; unless (null ex_tvs && null eq_spec && null theta
                           && null (dataConTeleBndrs data_con)) $
                     checkGADT con_like ex_tvs all_arg_tys penv
                 -- For a retained constructor, the type patterns of the telescope
                 -- type binders, keyed by the number of fields before them.
                 ; (u_args, e_args, v_pats, tele_ty_args) <- split_rep_args rep_binders arg_pats
                 ; expected <- readExpType_maybe (scaledThing pat_ty_scaled)
                 ; fam_res <- maybe (pure Nothing) (match_family_result tycon) expected
                 ; (w, res_tys) <- case fam_res of
                     Just (co, tys, binds) -> pure (mkWpLet (EvBinds binds) <.> mkWpCastN co, tys)
                     Nothing -> do { case expected >>= tcSplitTyConApp_maybe of
                                       Just (tc, _) | isTypeFamilyTyCon tc || isNewTyCon tc -> bad_pkg_pat
                                       _ -> matchExpectedConTy penv tycon pat_ty_scaled }
                 ; pure (w, res_tys, u_args, e_args, v_pats, tele_ty_args) }
            else
              do { (w, res_tys) <- matchExpectedConTy penv tycon pat_ty_scaled
                 ; setSrcSpanA con_span $ addDataConStupidTheta data_con res_tys
                 ; checkGADT con_like ex_tvs all_arg_tys penv
                 ; (u_args, e_args, v_pats, l_args) <- splitConTyArgs con_like arg_pats
                 ; pure (w, res_tys, u_args, e_args, v_pats, l_args) }

        ; pat_ty <- readExpType (scaledThing pat_ty_scaled)
        ; tenv1 <- instTyVarsWith PatOrigin univ_tvs ctxt_res_tys
                  -- NB: Do not use zipTvSubst!  See #14154
        ; skol_info <- mkSkolemInfo (PatSkol con_like mc)
        ; (tenv, ex_tvs') <- tcInstSuperSkolTyVarsX skol_info tenv1 ex_tvs
                     -- See Note [Freshen existentials]

        ; let pat_mult         = scaledMult pat_ty_scaled
              -- Do not flat-substitute retained constructor fields: later
              -- fields can mention an earlier retained binder whose type
              -- changes under tenv.
              -- See Note [Retained constructor field telescopes] in GHC.Core.DataCon.
              arg_tys_scaled
                | has_rep_binders = arg_tys
                | otherwise       = map (scaleScaled pat_mult) (substScaledTys tenv arg_tys)
              trailing_context = dataConHasTrailingContext data_con
              source_order     = dataConSourceOrder data_con
              skol             = getSkolemInfo skol_info

        ; traceTc "tcConPat" (vcat [ text "con_name:" <+> ppr con_name
                                   , text "univ_tvs:" <+> pprTyVars univ_tvs
                                   , text "ex_tvs:" <+> pprTyVars ex_tvs
                                   , text "eq_spec:" <+> ppr eq_spec
                                   , text "theta:" <+> ppr theta
                                   , text "ex_tvs':" <+> pprTyVars ex_tvs'
                                   , text "ctxt_res_tys:" <+> ppr ctxt_res_tys
                                   , text "pat_ty:" <+> ppr pat_ty
                                   , text "arg_tys:" <+> ppr arg_tys_scaled
                                   , text "arg_pats" <+> ppr arg_pats ])

        ; let check_fields :: HsConPatDetails GhcRn -> [Scaled TcSigmaType]
                           -> TcM r -> TcM (HsConPatDetails GhcTc, r)
              check_fields pats tys action
                | OrderedConArgs (_ : groups) <- source_order
                = do { (checked, _, result) <- tcOrderedConArgs con_like penv tenv
                         skol groups tys pats late_ty_args [] action
                     ; return (checked, result) }
                | otherwise
                = tcConValArgs con_like tys penv pats $
                    tcConTyArgs tenv penv (concatMap snd late_ty_args) action

              -- Check the branch under the proof scrut ~ K args fields, when
              -- the actual fields give a well-kinded promoted constructor.
              -- The binders before the fields come first.
              -- See Note [Native indexed branch evidence] in GHC.Core.
              indexed_body scrut prior names = do
                fields <- traverse tcLookupId names
                actual <- traverse zonk_field fields
                scrut_z <- zonk_field scrut
                rep_tys <- liftZonkM (zonkTcTypes ctxt_res_tys)
                let rep_domain = mkTyConApp tycon rep_tys
                case nativeIndexedCon_maybe rep_domain data_con (prior ++ actual) of
                  Just con
                    | typeKind con `eqType` varType scrut_z -> do
                        proof <- newEvVar (mkNomEqPred (TermVarTy scrut_z) con)
                        -- Scope proof_binds over the entire branch
                        -- (where bindings, guards, and RHSs) via cpt_ordered_binds.
                        (proof_binds, result) <- checkConstraints skol [] [proof] (thing_inside (Just proof))
                        return (Just (proof, proof_binds), result)
                  _ -> (Nothing,) <$> thing_inside Nothing

              -- Check a retained constructor branch under its proof, assembling
              -- worker-order binders (interleaved telescope CoVars and trailing
              -- EqSpec CoVars) before reconstructing the promoted constructor.
              -- See Note [Opaque evidence for retained constructors] in GHC.Core.DataCon.
              indexed_rep_body scrut names all_givens = do
                let tele = dataConTeleBndrs data_con
                    (tele_evs, eq_evs) = splitAt (count (not . isTyVar . ctb_var) tele) all_givens
                fields <- traverse tcLookupId names
                actual <- traverse zonk_field fields
                tele_zonked <- traverse zonk_field tele_evs
                eq_zonked   <- traverse zonk_field eq_evs
                let worker_binders
                      = ex_tvs'
                        ++ interleaveAt (zip (map ctb_after tele) tele_zonked) actual
                        ++ eq_zonked
                rep_tys <- liftZonkM (zonkTcTypes ctxt_res_tys)
                scrut_z <- zonk_field scrut
                let rep_domain = mkTyConApp tycon rep_tys
                case nativeIndexedCon_maybe rep_domain data_con worker_binders of
                  Just con
                    | typeKind con `eqType` varType scrut_z -> do
                        proof <- newEvVar (mkNomEqPred (TermVarTy scrut_z) con)
                        -- Scope proof_binds over the entire branch
                        -- (where bindings, guards, and RHSs) via cpt_ordered_binds.
                        (proof_binds, result) <- checkConstraints skol [] [proof] (thing_inside (Just proof))
                        return (Just (proof, proof_binds), result)
                  _ -> (Nothing,) <$> thing_inside Nothing

        ; (early_wrap, cpt_tvs', cpt_dicts', ev_binds, ordered_binds, arg_pats', res) <-
            tcConTyArgs tenv penv univ_ty_args $
            if has_rep_binders
            then setSrcSpanA con_span $
              do { let PrefixCon ann raw_pats = val_arg_pats
                 -- See Note [Opaque evidence for retained constructors] in GHC.Core.DataCon.
                 ; (pats, rep_end, has_indexed) <- case index of
                     Just scrut
                       | isIdHsWrapper wrap
                       , null ex_tvs && null theta
                       , isNativeIndexedGadtCon data_con
                       , Just prepare <- traverse indexed_field raw_pats
                       -> do { (names, named_pats) <- mapAndUnzipM id prepare
                             ; return (named_pats, indexed_rep_body scrut names, not (null names)) }
                     _ -> return (raw_pats, const ((Nothing,) <$> thing_inside Nothing), False)
                 ; when has_indexed $ tcSubMult (pe_orig penv) ManyTy pat_mult
                 ; let rep_mult  = if has_indexed then ManyTy else pat_mult
                       check_rep = tc_rep_fields rep_mult rep_end late_ty_args mc tenv [] 1
                                     (zipEqual rep_binders arg_tys) pats
                 ; if null ex_tvs' && null theta
                   then do { (pats', (givens, late_tvs, groups, binds, r)) <- check_rep
                           -- Telescope coercions between fields need ordered groups.
                           -- See Note [Constructor telescope after the fields] in GHC.Core.DataCon.
                           ; let (end_binds, ordered)
                                   | null groups = (binds, [])
                                   | EvBinds{} <- binds, isEmptyTcEvBinds binds = (emptyTcEvBinds, groups)
                                   | otherwise   = (emptyTcEvBinds, groups ++ [(length rep_binders, binds)])
                           ; pure (idHsWrapper, late_tvs, givens, end_binds, ordered, PrefixCon ann pats', r) }
                   else do { when (any isEqClassPred theta) warnMonoLocalBinds
                           ; given <- newEvVars (substTheta tenv theta)
                           ; (binds, (pats', (late_givens, late_tvs, groups, late_binds, r))) <-
                               checkConstraints skol ex_tvs' given $
                                 tcConTyArgs tenv penv ex_ty_args check_rep
                           ; let (end_binds, ordered)
                                   | dataConHasLateEvidence data_con
                                   = (binds, groups ++ [(length rep_binders, late_binds)])
                                   | otherwise
                                   = (binds, [])
                           ; pure (idHsWrapper, ex_tvs' ++ late_tvs, given ++ late_givens, end_binds, ordered, PrefixCon ann pats', r) } }
            else if null ex_tvs && null eq_spec && null theta
                    && not (isJust index && isNativeIndexedGadtCon data_con)
              -- See Note [Arrows and patterns] and Note [Native indexed branch evidence] in GHC.Core.
            then do { (val_arg_pats', r) <- check_fields val_arg_pats arg_tys_scaled (thing_inside Nothing)
                    ; pure (idHsWrapper, [], [], emptyTcEvBinds, [], val_arg_pats', r) }
            else do
              { let theta' = substTheta tenv (eqSpecPreds eq_spec ++ theta)
              ; when (not (null eq_spec) || any isEqClassPred theta) warnMonoLocalBinds
              ; given <- case dataConGadtProof_maybe data_con of
                  Nothing -> newEvVars theta'
                  Just (proof_bndrs, index_preds) -> do
                    { (proof_subst, kind_vars) <- freshenCoVarBndrsX tenv proof_bndrs
                    ; index_vars   <- newEvVars (substTheta proof_subst index_preds)
                    ; context_vars <- newEvVars (substTheta tenv theta)
                    ; return (kind_vars ++ index_vars ++ context_vars) }
              ; let as_prefix (PrefixCon ann fields) = Just (ann, fields)
                    as_prefix (InfixCon _ l r)       = Just (noExtField, [l, r])
                    as_prefix _                      = Nothing
                    is_plain_datafam_wrap w = case w of
                      WpCast co -> isDataFamInstCoercion tycon co
                      WpCompose (WpCast co) WpHole -> isDataFamInstCoercion tycon co
                      WpCompose WpHole (WpCast co) -> isDataFamInstCoercion tycon co
                      _ -> False
              ; (body_pats, indexed_fields) <- case (index, as_prefix val_arg_pats) of
                  (Just scrut, Just (ann, fields))
                    | not trailing_context, LegacyConOrder _ <- source_order
                    , isIdHsWrapper wrap || is_plain_datafam_wrap wrap
                    , isNativeIndexedGadtCon data_con
                    , given `equalLength` eq_spec
                    , Just prepare <- traverse indexed_field fields
                    -> do { (names, pats) <- mapAndUnzipM id prepare
                          ; return (PrefixCon ann pats, Just (scrut, names)) }
                  _ -> return (val_arg_pats, Nothing)
              ; field_tys <- case indexed_fields of
                  Just (_, _ : _) ->
                    traverse (\(Scaled _ ty) -> Scaled ManyTy <$> liftZonkM (zonkTcType ty))
                             (substScaledTys tenv arg_tys)
                  _ -> pure arg_tys_scaled
              ; when (case indexed_fields of Just (_, _ : _) -> True; _ -> False) $
                  tcSubMult (pe_orig penv) ManyTy pat_mult
              -- See Note [Native indexed branch evidence] in GHC.Core.
              ; let check_body = case indexed_fields of
                      Just (scrut, names) -> do
                        given_zonked <- traverse zonk_field given
                        indexed_body scrut (ex_tvs' ++ given_zonked) names
                      Nothing -> (Nothing,) <$> thing_inside Nothing
              ; (ew, eb, ob, ap', (extra_proof_info, r)) <- case source_order of
                  OrderedConArgs (_ : groups) -> do
                    { -- See Note [Result equalities of ordered constructors].
                      let (result_givens, context_givens) = splitAt (length eq_spec) given
                    ; (binds, (pats, scopes, result)) <-
                        checkConstraints skol ex_tvs' result_givens $
                        tcConTyArgs tenv penv ex_ty_args $
                        tcOrderedConArgs con_like penv tenv skol groups
                          field_tys val_arg_pats late_ty_args context_givens check_body
                    ; return (idHsWrapper, binds, scopes, pats, result) }
                  _ | trailing_context ->
                    do { (early_binds, (pats, (late_binds, result))) <-
                           checkConstraints skol ex_tvs' [] $
                           tcConTyArgs tenv penv ex_ty_args $
                           tcConValArgs con_like field_tys penv val_arg_pats $
                           tcConTyArgs tenv penv (concatMap snd late_ty_args) $
                           checkConstraints skol [] given check_body
                       ; return (mkWpLet early_binds, late_binds, [], pats, result) }
                  _ ->
                    do { (binds, (pats, result)) <-
                           checkConstraints skol ex_tvs' given $
                           tcConTyArgs tenv penv ex_ty_args $
                           check_fields body_pats field_tys check_body
                       ; return (idHsWrapper, binds, [], pats, result) }
              ; let (extra_proof, extra_ob) = case extra_proof_info of
                      Just (p, pb) -> ([p], [(dataConSourceArity data_con, pb)])
                      Nothing      -> ([], [])
              ; pure (ew, ex_tvs', given ++ extra_proof, eb, ob ++ extra_ob, ap', r) }

        ; let res_pat = ConPat
                { pat_con   = header
                , pat_args  = arg_pats'
                , pat_con_ext = ConPatTc
                  { cpt_tvs   = cpt_tvs'
                  , cpt_dicts = cpt_dicts'
                  , cpt_binds = ev_binds
                  , cpt_arg_tys = ctxt_res_tys
                  , cpt_wrap  = early_wrap
                  , cpt_ordered_binds = ordered_binds
                  }
                }
        ; return (mkHsWrapPat wrap res_pat pat_ty, res) }
  where
    bad_pkg_pat :: TcM b
    bad_pkg_pat = failWithTc (TcRnRetainedQuantificationError RetainedPackagePattern)

    -- See Note [Wildcards in indexed GADT cases].
    indexed_field :: LPat GhcRn -> Maybe (TcM (Name, LPat GhcRn))
    indexed_field pat@(L _ (VarPat _ (L _ name))) = Just (return (name, pat))
    indexed_field pat@(L _ (XPat (HsPatExpanded (VarPat _ (L _ tv_nm)) (VarPat _ (L _ name)))))
      | isTyVarName tv_nm = Just (return (name, pat))
    indexed_field pat@(L _ WildPat{}) = Just $
      do { name <- newSysName (mkVarOcc "_")
         ; return (name, bindRetainedWildcard name pat) }
    indexed_field (L loc (ParPat ann pat)) =
      fmap (second (L loc . ParPat ann)) <$> indexed_field pat
    indexed_field (L loc (BangPat ann pat)) =
      fmap (second (L loc . BangPat ann)) <$> indexed_field pat
    indexed_field pat@(L _ (AsPat _ (L l name) inner))
      | isGeneratedSrcSpan (locA l), L _ WildPat{} <- inner = Just (return (name, pat))
    indexed_field (L loc (SigPat ann pat sig)) =
      fmap (second (\p -> L loc (SigPat ann p sig))) <$> indexed_field pat
    indexed_field _ = Nothing

    zonk_field field = setIdType field <$> liftZonkM (zonkTcType (idType field))

    -- See Note [Retained constructor patterns are prefix].
    split_rep_args rep_binders (InfixCon _ left right) =
      split_rep_args rep_binders (PrefixCon noExtField [left, right])
    split_rep_args rep_binders (PrefixCon ann raw_pats) =
      do { let con_like = RealDataCon data_con
               ex_tvs = dataConExTyCoVars data_con
         ; check_con_pat_arity con_like (count isVisArgLPat raw_pats)
         ; (ty_prs, rem_pats) <- zipPatsBndrs raw_pats (dataConUserTyVarBinders data_con)
         ; let (ex_prs, univ_prs) = partition (\(_, tv) -> tv `elem` ex_tvs) ty_prs
         ; (aligned, tele_prs) <- align_rep_pats 0 rep_binders rem_pats
         ; pure (univ_prs, ex_prs, PrefixCon ann aligned, tele_prs) }
    split_rep_args _ (RecCon _ fields)
      | let names = map flSelector (dataConFieldLabels data_con)
      , notNull names =
          do { let supplied = [(unLoc (foLabel (unLoc (hfbLHS fld))), hfbRHS fld)
                              | L _ fld <- rec_flds fields]
                   by_name = mkNameEnv supplied
             ; strict_ext <- xoptM LangExt.Strict
             ; let in_order = map fst supplied == filter (`elemNameEnv` by_name) names
                   all_irref = not strict_ext && all (is_lazy_var_pat . snd) supplied
             ; unless (in_order || all_irref) $
                 failWithTc (TcRnRetainedQuantificationError RetainedRecordPatternOrder)
             ; let expanded = map (\nm -> fromMaybe genWildPat (lookupNameEnv by_name nm)) names
             ; check_con_pat_arity (RealDataCon data_con) (length expanded)
             ; pure ([], [], PrefixCon noExtField expanded, []) }
      where
        is_lazy_var_pat (L _ VarPat{})       = True
        is_lazy_var_pat (L _ WildPat{})      = True
        is_lazy_var_pat (L _ LazyPat{})      = True
        is_lazy_var_pat (L _ (ParPat _ p))   = is_lazy_var_pat p
        is_lazy_var_pat (L _ (AsPat _ _ p))  = is_lazy_var_pat p
        is_lazy_var_pat (L _ (SigPat _ p _)) = is_lazy_var_pat p
        is_lazy_var_pat _                    = False
    split_rep_args _ _ = bad_pkg_pat

    -- Line the patterns up with the fields. The type patterns of the
    -- telescope type binders after n fields come before field n + 1. Split
    -- them off and key them by n.
    -- See Note [Constructor telescope after the fields] in GHC.Core.DataCon.
    align_rep_pats :: Int -> [Maybe Id] -> [LPat GhcRn]
                   -> TcM ([LPat GhcRn], [(Int, [(HsTyPat GhcRn, TyVar)])])
    align_rep_pats n bs ps0
      = do { (prs, ps) <- zipPatsBndrs ps0 (tele_tvbs_at n)
           ; (aligned, groups) <- align_rep_field n bs ps
           ; pure (aligned, if null prs then groups else (n, prs) : groups) }

    tele_tvbs_at n = [Bndr v vis | ConTeleBndr p v vis <- dataConTeleBndrs data_con, p == n, isTyVar v]

    align_rep_field _ [] [] = pure ([], [])
    align_rep_field _ [] leftovers =
      do { forM_ [L loc tp | L loc (InvisPat _ tp) <- leftovers] $ \(L loc tp) ->
             setSrcSpanA loc $ addErrTc (TcRnIllegalInvisibleTypePattern tp InvisPatNoForall)
         ; failM }
    align_rep_field n (Just b : bs) ps
      | isInvisibleRetainedBinder b
      = if isInferredRetainedBinder b
        then first (genWildPat :) <$> align_rep_pats (n + 1) bs ps
        else case ps of
          L ploc (InvisPat SpecifiedSpec tp) : ps' -> do
            mb_pat <- tyPatToRetainedPat ploc tp
            case mb_pat of
              Just pat -> first (pat :) <$> align_rep_pats (n + 1) bs ps'
              Nothing  -> setSrcSpanA ploc bad_pkg_pat
          _ -> first (genWildPat :) <$> align_rep_pats (n + 1) bs ps
    align_rep_field n (_ : bs) (p : ps)
      | InvisPat _ tp <- unLoc p
      = do { setSrcSpanA (getLoc p) $ addErrTc (TcRnIllegalInvisibleTypePattern tp InvisPatNoForall)
           ; failM }
      | otherwise = first (p :) <$> align_rep_pats (n + 1) bs ps
    align_rep_field _ _ [] = bad_pkg_pat

    -- Reduce a leading type-family application to expose a retained constructor's parent TyCon.
    -- See Note [Dependent constructor field telescopes].
    match_family_result :: TyCon -> TcType -> TcM (Maybe (TcCoercionN, [TcType], Bag EvBind))
    match_family_result parent ty0
      = do { ty <- liftZonkM (zonkTcType ty0)
           ; case tcSplitTyConApp_maybe ty of
               Just (family, _) | isTypeFamilyTyCon family ->
                 do { loc <- getCtLocM (OccurrenceOf (tyConName family)) (Just TypeLevel)
                    ; go_fam loc True ty }
               _ -> pure Nothing }
      where
        go_fam loc retry ty = case tcSplitTyConApp_maybe ty of
          Just (tc, args)
            | tc == parent -> pure (Just (mkNomReflCo ty, args, emptyBag))
            | isTypeFamilyTyCon tc ->
                do { args' <- if isConstrainedFamilyTyCon tc && args `lengthAtLeast` tyConArity tc
                              then do { checkNoErrs $ checkConstrainedSignature TypeAppCtxt ty
                                      ; liftZonkM (zonkTcTypes args) }
                              else pure args
                   ; mb_red <- matchFamTcM tc args'
                   ; case mb_red of
                       Nothing
                         | retry, isFamFreeTy (tyConKind tc)
                         , all (\a -> isFamFreeTy a && isFamFreeTy (typeKind a)) args'
                         -> refine_fam_args loc ty tc args'
                         | otherwise -> pure Nothing
                       Just (Reduction co rhs) ->
                         do { loc' <- bumpReductionDepthTcM loc ty
                            ; fmap (prepend co emptyBag) <$> go_fam loc' True rhs } }
          _ -> pure Nothing

        refine_fam_args loc ty tc args = do
          givens <- filter (nominal_eq . varType) <$> getLexicalGivens
          if null givens then pure Nothing else do
            let given_loc = mkGivenLoc (ctLocLevel loc) (getSkolemInfo unkSkol) (ctLocEnv loc)
            (Reduction co ty', ev_binds) <- runTcS $ do
              solveSimpleGivens (mkGivens given_loc givens)
              rewriteTyConAppArgsNom loc tc args
            if ty `tcEqType` ty'
              then pure Nothing
              else fmap (prepend co (evBindMapBinds ev_binds)) <$> go_fam loc False ty'

        nominal_eq p
          | not (isFamFreeTy p) = False
          | Just (Nominal, _, _) <- getEqPredTys_maybe p = True
          | Just (cls, _) <- getClassPredTys_maybe p = cls == eqClass || cls == heqClass
          | otherwise = False

        prepend co b (rco, tys, rb) = (mkTransCo co rco, tys, b `unionBags` rb)

    -- The Givens after the fields: the telescope coercions, then the EqSpec.
    -- A named result proof can occur in the type of the next proof.
    -- A telescope coercion between fields scopes over the later fields. Its
    -- group records the number of fields before it.
    -- See Note [Constructor telescope after the fields] in GHC.Core.DataCon.
    tc_rep_fields _ end tps _ subst _ pos [] []
      | null end_tvs, null end_preds, null result_proofs
      = do { (proof, r) <- end []
           ; let (givens, groups) = case proof of
                   Just (p, pb) -> ([p], [(pos - 1, pb)])
                   Nothing      -> ([], [])
           ; pure ([], (givens, [], groups, emptyTcEvBinds, r)) }
      | otherwise
      = do { let mc = case pe_ctxt penv of { LamPat c -> c; LetPat {} -> PatBindRhs }
           ; skol <- mkSkolemInfo (PatSkol (RealDataCon data_con) mc)
           ; (subst', tvs) <- tcInstSuperSkolTyVarsX skol subst end_tvs
           ; tele_givens <- newEvVars (substTheta subst' end_preds)
           ; (_, proof_givens) <- freshenCoVarBndrsX subst' result_proofs
           ; let givens = tele_givens ++ proof_givens
           ; (binds, (proof, r)) <- checkConstraints (getSkolemInfo skol) tvs givens $
                                      tcConTyArgs subst' penv (tele_ty_pats tps (pos - 1)) $
                                        if null end_tvs && null result_proofs
                                          then end givens
                                          else (Nothing,) <$> thing_inside Nothing
           ; let (end_binds, extra_givens, extra_groups) = case proof of
                   Just (p, pb) -> (emptyTcEvBinds, [p], [(pos - 1, binds), (pos - 1, pb)])
                   Nothing      -> (binds, [], [])
           ; pure ([], (givens ++ extra_givens, tvs, extra_groups, end_binds, r)) }
      where
        (_, _, eq_spec, _, _, _) = dataConFullSig data_con
        (end_tvs, tele_end) = tele_at (pos - 1)
        result_proofs = dataConRetainedResultProofs data_con
        end_preds = tele_end ++ [ pred_ty | null result_proofs, pred_ty <- eqSpecPreds eq_spec ]
    tc_rep_fields rep_mult end tps mc subst refs pos args pats
      | not (null args)
      , (tvs0, preds) <- tele_at (pos - 1)
      , not (null tvs0 && null preds)
      = do { skol <- mkSkolemInfo (PatSkol (RealDataCon data_con) mc)
           ; (subst', tvs) <- tcInstSuperSkolTyVarsX skol subst tvs0
           ; givens <- newEvVars (substTheta subst' preds)
           ; (binds, (pats', (later, later_tvs, groups, end_binds, r))) <-
               checkConstraints (getSkolemInfo skol) tvs givens $
                 tcConTyArgs subst' penv (tele_ty_pats tps (pos - 1)) $
                 tc_rep_field rep_mult (\later_ev -> end (givens ++ later_ev)) tps mc subst' refs pos args pats
           ; pure (pats', (givens ++ later, tvs ++ later_tvs, (pos - 1, binds) : groups, end_binds, r)) }
      | otherwise = tc_rep_field rep_mult end tps mc subst refs pos args pats

    -- The type patterns of the telescope type binders after n fields.
    tele_ty_pats tps n = fromMaybe [] (lookup n tps)

    -- The telescope type binders and predicates after n fields.
    tele_at n = ( [v | ConTeleBndr p v _ <- dataConTeleBndrs data_con, p == n, isTyVar v]
                , [varType v | ConTeleBndr p v _ <- dataConTeleBndrs data_con, p == n, not (isTyVar v)] )

    tc_rep_field rep_mult end tps mc subst refs pos ((Nothing, arg_ty) : args) (pat : pats)
      = setSrcSpanA (getLoc pat) $
        do { let orig_ty = scaleScaled rep_mult (substScaledTy subst arg_ty)
           ; co <- refine_rep_type (isRetainedVarPat pat) refs (scaledThing orig_ty)
           ; let scaled_ty = Scaled (scaledMult orig_ty) (pSnd (coercionKind co))
                 wrap_pat (L loc checked) = L loc (mkHsWrapPat (mkWpCastN co) checked (scaledThing orig_ty))
           ; (pat', (pats', r)) <- tcConArg (RealDataCon data_con) penv (pos, pat, scaled_ty) $
                                     tc_rep_fields rep_mult end tps mc subst refs (pos + 1) args pats
           ; pure (wrap_pat pat' : pats', r) }
    tc_rep_field rep_mult end tps mc subst refs pos ((Just template, arg_ty) : args) (pat : pats)
      = setSrcSpanA (getLoc pat) $
        do { let orig_ty = scaleScaled rep_mult (substScaledTy subst arg_ty)
                 as_pat  = split_alias pat
           ; mb_field <- bind_rep_leaf id pat
           ; name <- case mb_field of
               Just (nm, _) -> pure nm
               Nothing | Just (L _ nm, _) <- as_pat -> pure nm
                       | otherwise -> newSysName (mkVarOcc "retained_field")
           ; let idx    = mkLocalId name ManyTy (scaledThing orig_ty)
                 subst' = CoreSubst.extendIdSubst (extendSubstInScope subst idx) template (Var idx)
                 check_ordinary field = do
                   (pat', (pats', r)) <- tcConArg (RealDataCon data_con) penv (pos, field, orig_ty) $
                                          tc_rep_fields rep_mult end tps mc subst' refs (pos + 1) args pats
                   pure (pat' : pats', r)
           ; unless (isManyTy (scaledMult orig_ty) && isNativeOpaqueValueId idx) bad_pkg_pat
           ; case mb_field of
               Just (_, field) -> check_ordinary field
               Nothing | not (isNativeIndexId idx) ->
                 do { mb_rpm <- if isNativeNewtypeId idx
                                then tcRetainedNestedPatScaled (Scaled ManyTy (varType idx)) (maybe pat snd as_pat)
                                else pure Nothing
                    ; case mb_rpm of
                        Just _ ->
                          do { (pat', (pats', r)) <-
                                 tc_rep_con_field mc (RealDataCon data_con) pos (fst <$> as_pat)
                                   idx (maybe pat snd as_pat) $ \new_refs ->
                                     tcExtendIdEnv [idx] $
                                     tc_rep_fields rep_mult end tps mc subst' (refs ++ new_refs) (pos + 1) args pats
                             ; pure (pat' : pats', r) }
                        Nothing ->
                          do { ordinary <- is_opaque_gadt_pat (varType idx) (maybe pat snd as_pat)
                             ; unless ordinary $
                                 failWithTc (TcRnRetainedQuantificationError RetainedVariablePattern)
                             ; let named_pat = case as_pat of
                                     Just (alias, inner) -> L (getLoc pat) (AsPat noExtField alias inner)
                                     Nothing -> L (getLoc pat) (AsPat noExtField
                                                  (L (noAnnSrcSpan generatedSrcSpan) name) pat)
                             ; check_ordinary named_pat } }
               Nothing ->
                 do { (pat', (pats', r)) <-
                        tc_rep_con_field mc (RealDataCon data_con) pos (fst <$> as_pat)
                          idx (maybe pat snd as_pat) $ \new_refs ->
                            -- The kind of a later telescope type binder can mention the
                            -- field, also when the pattern does not name it: MkIx Z @t q.
                            tcExtendIdEnv [idx] $
                            tc_rep_fields rep_mult end tps mc subst' (refs ++ new_refs) (pos + 1) args pats
                    ; pure (pat' : pats', r) } }
    tc_rep_field _ _ _ _ _ _ _ _ _ = bad_pkg_pat

    -- See Note [Ordinary patterns on opaque retained fields].
    is_opaque_gadt_pat ty pat
      | Just (tc, _) <- tcSplitTyConApp_maybe ty
      , ConPat { pat_con = L _ name, pat_args = PrefixCon _ fields }
          <- unLoc (strip_con_wrappers pat)
      , all isRetainedVarPat fields
      , isNativeIndexedGadtFieldDomain ty
      = do { con_like <- tcLookupConLike name
           ; return $ case con_like of
               RealDataCon con -> dataConTyCon con == tc && null (dataConExTyCoVars con)
               _ -> False }
      | isNativeNewtypeDomain ty
      , Just (tc, _) <- tcSplitTyConApp_maybe ty
      , ConPat { pat_con = L _ name }
          <- unLoc (strip_con_wrappers pat)
      = do { con_like <- tcLookupConLike name
           ; return $ case con_like of
               RealDataCon con -> dataConTyCon con == tc
               _ -> False }
      | otherwise = pure False

    tc_rep_con_field
      :: HsMatchContextRn -> ConLike -> Int -> Maybe (LocatedN Name) -> Id -> LPat GhcRn
      -> ([(Id, TcCoercionN, Bool)] -> TcM r) -> TcM (LPat GhcTc, r)
    tc_rep_con_field mc parent_con pos mb_alias idx inner_pat cont
      | isNativeNewtypeId idx
      = do { mb_rpm <- tcRetainedNestedPatScaled (Scaled ManyTy (varType idx)) inner_pat
           ; case mb_rpm of
               Just rpm@(RetainedNewtypeBangMatch _ _) ->
                 do { let src_pat = wrap_alias (bindRetainedPatFields rpm inner_pat)
                    ; cv <- new_or_shared_cv idx (retainedPatProofPred idx rpm)
                    ; (ev_binds, (L loc checked, r)) <-
                        checkConstraints (PatSkol (RealDataCon (retainedPatCon rpm)) mc) [] [cv] $
                          tcConArg parent_con penv (pos, src_pat, Scaled ManyTy (varType idx)) $
                            cont [(idx, retainedPatForwardCo rpm cv, isJust mb_alias)]
                    ; pure (finish_pat_proof rpm loc cv ev_binds checked, r) }
               Just rpm@(RetainedConMatch nts index_con _)
                 | Just peeled <- peelNewtypeLPat (length nts) inner_pat ->
                   if not (has_nested_subpats peeled)
                   then do { let src_pat = wrap_alias (bindRetainedPatFields rpm inner_pat)
                           ; cv <- new_or_shared_cv idx (retainedPatProofPred idx rpm)
                           ; (ev_binds, (L loc checked, r)) <-
                               checkConstraints (PatSkol (RealDataCon index_con) mc) [] [cv] $
                                 tcConArg parent_con penv (pos, src_pat, Scaled ManyTy (varType idx)) $
                                   cont [(idx, retainedPatForwardCo rpm cv, isJust mb_alias)]
                           ; pure (finish_pat_proof rpm loc cv ev_binds checked, r) }
                   else check_nested_under_newtypes nts index_con peeled
               _ -> do { ordinary <- is_opaque_gadt_pat (varType idx) inner_pat
                       ; unless ordinary bad_pkg_pat
                       ; let named_pat = case mb_alias of
                               Just alias -> L (getLoc inner_pat) (AsPat noExtField alias inner_pat)
                               Nothing    -> L (getLoc inner_pat) (AsPat noExtField
                                               (L (noAnnSrcSpan generatedSrcSpan) (idName idx)) inner_pat)
                       ; tcConArg parent_con penv (pos, named_pat, Scaled ManyTy (varType idx)) (cont []) } }
      | not (has_nested_subpats inner_pat)
      = do { (index_con, fields) <- maybe bad_pkg_pat pure =<< tcRetainedCon (varType idx) inner_pat
           ; let rpm     = RetainedConMatch [] index_con fields
                 src_pat = wrap_alias (bindRetainedPatFields rpm inner_pat)
           ; cv <- new_or_shared_cv idx (retainedPatProofPred idx rpm)
           ; (ev_binds, (L loc checked, r)) <-
               checkConstraints (PatSkol (RealDataCon index_con) mc) [] [cv] $
                 tcConArg parent_con penv (pos, src_pat, Scaled ManyTy (varType idx)) $
                   cont [(idx, mkCoVarCo cv, isJust mb_alias)]
           ; pure (finish_pat_proof rpm loc cv ev_binds checked, r) }
      | ConPat { pat_con = L _ cname, pat_args = PrefixCon x raw_subs }
          <- unLoc (retainedConPat (strip_con_wrappers inner_pat))
      = do { cl <- tcLookupConLike cname
           ; case cl of
               RealDataCon index_con
                 | null (dataConRepArgBinders index_con)
                 , Just ty_args <- nativeIndexDataConTyArgs (varType idx) index_con
                 , let sub_tys = dataConInstOrigArgTys index_con ty_args
                 , raw_subs `equalLength` sub_tys ->
                   do { prepped <- zipWithM prep_sub raw_subs sub_tys
                      ; let fields  = [fid | (fid, _, _) <- prepped]
                            shallow = [sp  | (_, sp, _)  <- prepped]
                            tasks   = [(i, sub_as, fid, sub_in)
                                      | (i, (fid, _, Just (sub_as, sub_in))) <- zip [0 :: Int ..] prepped]
                            src_pat = wrap_alias (rebuild_par_con inner_pat cname x shallow)
                            rpm     = RetainedConMatch [] index_con fields
                      ; cv <- new_or_shared_cv idx (retainedPatProofPred idx rpm)
                      ; let run_tasks [] acc = ([],) <$> cont acc
                            run_tasks ((slot, sub_as, fid, sub_in) : more) acc =
                              do { (sub_tc, (rest_tc, r)) <-
                                     tc_rep_con_field mc (RealDataCon index_con) (slot + 1)
                                       sub_as fid sub_in (\sr -> run_tasks more (acc ++ sr))
                                 ; pure ((slot, sub_tc) : rest_tc, r) }
                      ; (ev_binds, (L loc checked0, (nested_tc, r))) <-
                          checkConstraints (PatSkol (RealDataCon index_con) mc) [] [cv] $
                            tcConArg parent_con penv (pos, src_pat, Scaled ManyTy (varType idx)) $
                              run_tasks tasks [(idx, mkCoVarCo cv, isJust mb_alias)]
                      ; pure (finish_pat_proof rpm loc cv ev_binds (splice_nested 0 nested_tc checked0), r) }
               _ -> bad_pkg_pat }
      | otherwise = bad_pkg_pat
      where
        -- Reuse a pre-allocated nested proof when the enclosing retained
        -- matrix already allocated one for this field and constructor.
        -- See Note [Shared proofs for nested retained constructor fields]
        -- in GHC.Tc.Gen.Match.
        new_or_shared_cv field_id pred_ty =
          case pe_retained_proofs penv of
            Just (proof_env, bound_ref)
              | Just existing <- lookupNameEnv proof_env (idName field_id)
              , varType existing `eqType` pred_ty -> do
                  updTcRef bound_ref (existing :)
                  pure existing
            _ -> newEvVar pred_ty

        check_nested_under_newtypes nts index_con peeled
          | ConPat { pat_con = L _ cname, pat_args = PrefixCon x raw_subs }
              <- unLoc (retainedConPat (strip_con_wrappers peeled))
          , null (dataConRepArgBinders index_con)
          , Just inner_dom <- unwrapNativeNewtypeAcyclic_maybe (varType idx)
          , Just ty_args <- nativeIndexDataConTyArgs inner_dom index_con
          , let sub_tys = dataConInstOrigArgTys index_con ty_args
          , raw_subs `equalLength` sub_tys
          = do { prepped <- zipWithM prep_sub raw_subs sub_tys
               ; let fields  = [fid | (fid, _, _) <- prepped]
                     shallow = [sp  | (_, sp, _)  <- prepped]
                     tasks   = [(i, sub_as, fid, sub_in)
                               | (i, (fid, _, Just (sub_as, sub_in))) <- zip [0 :: Int ..] prepped]
                     rebuilt_inner = rebuild_par_con peeled cname x shallow
                     src_pat = wrap_alias (replace_under_newtypes (length nts) rebuilt_inner inner_pat)
                     rpm     = RetainedConMatch nts index_con fields
               ; cv <- new_or_shared_cv idx (retainedPatProofPred idx rpm)
               ; let run_tasks [] acc = ([],) <$> cont acc
                     run_tasks ((slot, sub_as, fid, sub_in) : more) acc =
                       do { (sub_tc, (rest_tc, r)) <-
                              tc_rep_con_field mc (RealDataCon index_con) (slot + 1)
                                sub_as fid sub_in (\sr -> run_tasks more (acc ++ sr))
                          ; pure ((slot, sub_tc) : rest_tc, r) }
               ; (ev_binds, (L loc checked0, (nested_tc, r))) <-
                   checkConstraints (PatSkol (RealDataCon index_con) mc) [] [cv] $
                     tcConArg parent_con penv (pos, src_pat, Scaled ManyTy (varType idx)) $
                       run_tasks tasks [(idx, mkCoVarCo cv, isJust mb_alias)]
               ; pure (finish_pat_proof rpm loc cv ev_binds (splice_nested (length nts) nested_tc checked0), r) }
          | otherwise = bad_pkg_pat

        replace_under_newtypes 0 replacement _ = replacement
        replace_under_newtypes n replacement (L l (ParPat px inp))   = L l (ParPat px (replace_under_newtypes n replacement inp))
        replace_under_newtypes n replacement (L l (BangPat bx inp))  = L l (BangPat bx (replace_under_newtypes n replacement inp))
        replace_under_newtypes n replacement (L l (AsPat ax av inp)) = L l (AsPat ax av (replace_under_newtypes n replacement inp))
        replace_under_newtypes n replacement (L l (SigPat sx inp s)) = L l (SigPat sx (replace_under_newtypes n replacement inp) s)
        replace_under_newtypes n replacement (L l p@(ConPat { pat_args = PrefixCon x [arg] }))
          = L l (p { pat_args = PrefixCon x [replace_under_newtypes (n - 1) replacement arg] })
        replace_under_newtypes n replacement (L l p@(ConPat { pat_args = RecCon x rf@(HsRecFields { rec_flds = [L lf fld] }) }))
          = L l (p { pat_args = RecCon x (rf { rec_flds = [L lf (fld { hfbRHS = replace_under_newtypes (n - 1) replacement (hfbRHS fld) })] }) })
        replace_under_newtypes _ replacement _ = replacement
        wrap_alias p = maybe p (\a -> L (getLoc inner_pat) (AsPat noExtField a p)) mb_alias
        finish_pat_proof rpm loc cv eb checked =
          let p = addRetainedPatProof False rpm [cv] eb checked
          in L loc $ maybe (AsPat noExtField (L (noAnnSrcSpan generatedSrcSpan) idx) (L loc p))
                           (const p) mb_alias
        has_nested_subpats p = case unLoc (retainedConPat (strip_con_wrappers p)) of
          ConPat { pat_args = PrefixCon _ subs } -> any (not . isRetainedVarPat) subs
          _ -> False
        prep_sub sub_p (Scaled _ sub_ty) =
          do { mb_leaf <- bind_rep_leaf id sub_p
             ; case mb_leaf of
                 Just (nm, bp) -> pure (mkLocalId nm ManyTy sub_ty, bp, Nothing)
                 Nothing ->
                   do { is_lazy_nt <- if isNativeNewtypeDomain sub_ty
                                      then isUnbangedNestedNewtypePat sub_ty sub_p
                                      else pure False
                      ; if is_lazy_nt
                          then do { let sub_as = split_alias sub_p
                                  ; nm <- maybe (newSysName (mkVarOcc "retained_sub")) (pure . unLoc . fst) sub_as
                                  ; let named = case sub_as of
                                          Just (al, inner) -> L (getLoc sub_p) (AsPat noExtField al inner)
                                          Nothing          -> bindRetainedWildcard nm sub_p
                                  ; pure (mkLocalId nm ManyTy sub_ty, named, Nothing) }
                          else do { unless (isNativeIndexType sub_ty || isNativeNewtypeDomain sub_ty) $
                                      setSrcSpanA (getLoc sub_p) $
                                        failWithTc (TcRnRetainedQuantificationError RetainedConstructorArguments)
                                  ; let sub_as = split_alias sub_p
                                  ; nm <- maybe (newSysName (mkVarOcc "retained_sub")) (pure . unLoc . fst) sub_as
                                  ; pure ( mkLocalId nm ManyTy sub_ty
                                         , L (getLoc sub_p) (VarPat noExtField (noLocA nm))
                                         , Just (fst <$> sub_as, maybe sub_p snd sub_as) ) } } }
        rebuild_par_con (L l (ParPat px inp)) cn x subs = L l (ParPat px (rebuild_par_con inp cn x subs))
        rebuild_par_con (L l (BangPat bx inp)) cn x subs = L l (BangPat bx (rebuild_par_con inp cn x subs))
        rebuild_par_con (L l (SigPat sx inp sig)) cn x subs = L l (SigPat sx (rebuild_par_con inp cn x subs) sig)
        rebuild_par_con (L l _) cn x subs = L l (ConPat noExtField (noLocA cn) (PrefixCon x subs))
        splice_nested skip prs = descend skip
          where
            descend !n (ParPat x (L l p))    = ParPat x (L l (descend n p))
            descend !n (BangPat x (L l p))   = BangPat x (L l (descend n p))
            descend !n (AsPat x a (L l p))   = AsPat x a (L l (descend n p))
            descend !n (SigPat x (L l p) s)  = SigPat x (L l (descend n p)) s
            descend !n (XPat (CoPat w p ty)) = XPat (CoPat w (descend n p) ty)
            descend !n p@(ConPat { pat_args = PrefixCon x [L l arg] })
              | n > 0 = p { pat_args = PrefixCon x [L l (descend (n - 1) arg)] }
            descend !n p@(ConPat { pat_args = RecCon x rf@(HsRecFields { rec_flds = [L lf fld] }) })
              | n > 0 = p { pat_args = RecCon x (rf { rec_flds = [L lf (fld { hfbRHS = fmap (descend (n - 1)) (hfbRHS fld) })] }) }
            descend 0 p@(ConPat { pat_args = PrefixCon x subs }) =
              p { pat_args = PrefixCon x [fromMaybe s (lookup i prs) | (i, s) <- zip [0 :: Int ..] subs] }
            descend _ p = p

    -- Look through the wrappers of a constructor pattern.
    -- See Note [Wrappers of retained constructor patterns].
    strip_con_wrappers (L _ (ParPat _ p))   = strip_con_wrappers p
    strip_con_wrappers (L _ (BangPat _ p))  = strip_con_wrappers p
    strip_con_wrappers (L _ (SigPat _ p _)) = strip_con_wrappers p
    strip_con_wrappers p                    = p

    -- Split an as-pattern below wrappers. Keep the wrappers on the inner pattern.
    -- See Note [Wrappers of retained constructor patterns].
    split_alias (L l (ParPat x p))   = fmap (L l . ParPat x) <$> split_alias p
    split_alias (L l (BangPat x p))  = fmap (L l . BangPat x) <$> split_alias p
    split_alias (L l (SigPat x p s)) = fmap (\q -> L l (SigPat x q s)) <$> split_alias p
    split_alias (L _ (AsPat _ a p))  = Just (a, p)
    split_alias _                    = Nothing

    bind_rep_leaf wrap (L l (ParPat x inp))  = bind_rep_leaf (wrap . L l . ParPat x) inp
    bind_rep_leaf wrap (L l (BangPat x inp)) = bind_rep_leaf (wrap . L l . BangPat x) inp
    bind_rep_leaf wrap (L l (SigPat x inp s)) = bind_rep_leaf (wrap . (\p -> L l (SigPat x p s))) inp
    bind_rep_leaf wrap p@(L _ (XPat (HsPatExpanded (VarPat _ (L _ tv_nm)) (VarPat _ (L _ nm)))))
      | isTyVarName tv_nm = pure (Just (nm, wrap p))
    bind_rep_leaf wrap p@(L _ (VarPat _ (L _ nm))) = pure (Just (nm, wrap p))
    bind_rep_leaf wrap p@(L _ WildPat{}) =
      do { nm <- newSysName (mkVarOcc "_")
         ; pure (Just (nm, wrap (bindRetainedWildcard nm p))) }
    bind_rep_leaf _ _ = pure Nothing

    refine_rep_type _ [] ty = pure (mkNomReflCo ty)
    refine_rep_type keep_idx ((idx, bco, has_alias) : rest) ty
      | keep_idx && has_alias = refine_rep_type keep_idx rest ty
      | otherwise = do { co <- tcRetainedCoercion idx bco ty
                       ; later <- refine_rep_type keep_idx rest (pSnd (coercionKind co))
                       ; pure (mkTransCo co later) }

{- Note [Wildcards in indexed GADT cases]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
In a dependent case, Lam _ can return a witness for the matched lambda.
Its index still mentions the body. Bind the wildcard to a fresh internal
Name so nativeIndexedCon_maybe can build the index from the actual field.
Use the same pattern and proof path as for Lam body. The variable pattern
does not force the field. The original match still supplies the error context.
-}

{- Note [Dependent constructor field telescopes]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A constructor whose 'dataConRepArgBinders' list is non-empty binds runtime Ids
that appear in later field types or in the constructor's 'EqSpec' (see Goguen,
McBride & McKinna 2006; Cockx, Devriese & Piessens, ICFP 2014; GHC Proposal
#378). 'tcDataConPatWithIndex' checks these fields left to right:

1. Variable or wildcard field: allocate a 'LocalId' at the source variable's
   'Name' (or a fresh '_' 'Name' for a wildcard) with multiplicity 'ManyTy',
   extend the 'CoreSubst' mapping the constructor's template 'Id' to 'Var idx',
   and check the pattern with 'tcConArg' (preserving outer 'BangPat' demand).
2. Index constructor field (including nested constructors): allocate a whole-field
   'Id' (reusing any outer 'AsPat' binder), check the constructor pattern under
   a nominal Given 'cv :: TermVarTy idx ~# K fields', attach 'cv' and its local
   'TcEvBinds' to the inner 'ConPatTc', and transport subsequent payload field
   types with 'tcRetainedCoercion' inside 'CoPat' wrappers. When a source
   'AsPat' names the whole field, variable-only payload fields keep the outer
   alias in their type while constructor-inspected payload fields receive the
   transported type.
3. Type-family scrutinee heads: 'match_family_result' reduces leading type
   families (checking constrained family domains and rewriting family-free
   arguments under lexical nominal Givens when stuck) so a closed or open type
   family returning a dependent package matches directly.
-}

{- Note [Ordinary patterns on opaque retained fields]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A Pair can store a witness at an indexed GADT type. Matching its witness
can introduce the GADT's ordinary type equalities without supporting
promotion of the whole witness. For example, in `Pair (LR w) Refl`, the
match on LR precedes the match on Refl.

Check a shallow real constructor pattern with tcConArg at the actual field
type. Use an as-pattern to keep the whole field's identity in the remaining
telescope. GHC.HsToCore.Match.Constructor selects this binder before matching
the subpatterns. The ordinary constructor check scopes its GADT givens over
the following fields and the RHS. It adds no equality for the witness value.
Keep the existing lifted indexed-field checks and require a constructor
without existential binders for this path.
-}

{- Note [Retained constructor patterns are prefix]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The typechecker gives each pattern of a retained constructor in prefix form,
with one pattern for each source field. A constructor is retained when its
'dataConRepArgBinders' list is not empty. 'tcDataConPatWithIndex' uses this
test, and the desugarer uses the same test.

'split_rep_args' changes an infix pattern to prefix form. It changes a record
pattern to prefix form, or reports RetainedRecordPatternOrder. It reports
RetainedPackagePattern for every other form. Both successful paths build
PrefixCon. 'check_con_pat_arity' makes sure that there is one pattern for
each source field.

The desugarer relies on this invariant. 'desugarConPatOut' in
GHC.HsToCore.Pmc.Desugar and 'matchOneConLike' in GHC.HsToCore.Match.Constructor
panic if a retained pattern is not in prefix form, or if its patterns do not
fit the field telescope.
-}

{- Note [Wrappers of retained constructor patterns]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A retained constructor field can wrap its constructor pattern in
parentheses, bangs, type signatures and as-patterns, in any order and at
any depth, as in MkD !(Succ _) _, MkD (m@(Succ _) :: Nat) _ or
MkD (Succ !(Succ _)) _. Treat all of them in one way:

* The source checks look through the wrappers: retainedConPat,
  tcRetainedCon, strip_con_wrappers and split_alias. An as-pattern below
  other wrappers becomes the outer alias, and the other wrappers stay on
  the inner pattern. So tcConArg still checks each type signature.
* tcConArg keeps the wrappers in the checked pattern. under_checked_wrappers
  finds the checked ConPat below ParPat, BangPat, AsPat, SigPat and CoPat.
  The index proof attaches to that ConPat.

A bang on a constructor pattern has no effect, because the constructor
match forces the field anyway. A bang on a variable field pattern keeps its
demand (see bind_rep_leaf).

A lazy pattern ~(Succ _) and a view pattern (f -> Succ _) are not
wrappers. A lazy match cannot supply the Given that the field is Succ,
because it does not force the field. GHC also rejects lazy GADT matches.
A view pattern matches the result of f, not the field. Both give the
existing GHC-83605 error.
-}

-- | Expose the ordinary constructor syntax of a selected retained pattern.
-- See Note [Parameterized retained constructor patterns].
retainedConPat :: LPat GhcRn -> LPat GhcRn
retainedConPat (L loc (ParPat x pat))
  = L loc (ParPat x (retainedConPat pat))
retainedConPat (L loc (BangPat x pat))
  = L loc (BangPat x (retainedConPat pat))
retainedConPat (L loc (AsPat x alias pat))
  = L loc (AsPat x alias (retainedConPat pat))
retainedConPat (L loc (SigPat x pat sig))
  = L loc (SigPat x (retainedConPat pat) sig)
retainedConPat (L loc (ListPat _ []))
  = L loc (unLoc (nlConPatName (dataConName nilDataCon) []))
retainedConPat (L loc (ListPat _ (p : ps)))
  = L loc (unLoc (nlConPatName (dataConName consDataCon)
      [retainedConPat p, retainedConPat (L loc (ListPat noExtField ps))]))
retainedConPat (L loc (TuplePat _ pats Boxed))
  | length pats /= 1
  = L loc (unLoc (nlConPatName (tupleDataConName Boxed (length pats)) (map retainedConPat pats)))
retainedConPat (L loc pat@(ConPat { pat_args = InfixCon _ left right }))
  = L loc (pat { pat_args = PrefixCon noExtField [retainedConPat left, retainedConPat right] })
retainedConPat (L loc pat@(ConPat { pat_args = PrefixCon x subs }))
  = L loc (pat { pat_args = PrefixCon x (map retainedConPat subs) })
retainedConPat pat = pat

-- | Like 'retainedConPat', also expanding positional record patterns via
-- 'dataConFieldLabels' and guarding boxed tuple patterns against
-- @-firrefutable-tuples@.
expandRetainedPat :: LPat GhcRn -> TcM (LPat GhcRn)
expandRetainedPat pat0 = do
  irref_tuples <- goptM Opt_IrrefutableTuples
  let go (L loc (ParPat x p))    = L loc . ParPat x <$> go p
      go (L loc (BangPat x p))   = L loc . BangPat x <$> go p
      go (L loc (AsPat x a p))   = L loc . AsPat x a <$> go p
      go (L loc (SigPat x p s))  = (\p' -> L loc (SigPat x p' s)) <$> go p
      go (L loc (ListPat _ []))  = pure (L loc (unLoc (nlConPatName (dataConName nilDataCon) [])))
      go (L loc (ListPat _ (p : ps))) = do
        p'  <- go p
        ps' <- go (L loc (ListPat noExtField ps))
        pure (L loc (unLoc (nlConPatName (dataConName consDataCon) [p', ps'])))
      go orig@(L loc (TuplePat _ pats Boxed))
        | not irref_tuples, length pats /= 1 = do
            pats' <- mapM go pats
            pure (L loc (unLoc (nlConPatName (tupleDataConName Boxed (length pats')) pats')))
        | otherwise = pure orig
      go (L loc pat@(ConPat { pat_args = InfixCon _ l r })) = do
        l' <- go l
        r' <- go r
        pure (L loc (pat { pat_args = PrefixCon noExtField [l', r'] }))
      go (L loc pat@(ConPat { pat_args = PrefixCon x subs })) = do
        subs' <- mapM go subs
        pure (L loc (pat { pat_args = PrefixCon x subs' }))
      go orig@(L loc pat@(ConPat { pat_con = L _ cname, pat_args = RecCon _ rfields })) = do
        cl <- tcLookupConLike cname
        case cl of
          RealDataCon dc
            | let names = map flSelector (dataConFieldLabels dc)
            , notNull names || (null (rec_flds rfields) && dataConSourceArity dc == 0) -> do
                let supplied = [(sel, hfbRHS fld)
                               | L _ fld <- rec_flds rfields
                               , FieldOcc { foLabel = L _ sel } <- [unLoc (hfbLHS fld)]]
                    by_name  = mkNameEnv supplied
                if length supplied == length (rec_flds rfields)
                   && all ((`elem` names) . fst) supplied
                  then do
                    let raw = [fromMaybe genWildPat (lookupNameEnv by_name nm) | nm <- names]
                    subs' <- mapM go raw
                    pure (L loc (pat { pat_args = PrefixCon noExtField subs' }))
                  else pure orig
          _ -> pure orig
      go orig = pure orig
  go pat0

-- | A bare retained binder can bind a source variable or a wildcard.
isRetainedVarPat :: LPat GhcRn -> Bool
isRetainedVarPat (L _ VarPat{}) = True
isRetainedVarPat (L _ WildPat{}) = True
isRetainedVarPat (L _ (ParPat _ p)) = isRetainedVarPat p
isRetainedVarPat (L _ (BangPat _ p)) = isRetainedVarPat p
isRetainedVarPat (L _ (SigPat _ p _)) = isRetainedVarPat p
isRetainedVarPat (L _ (AsPat _ _ p)) = isRetainedVarPat p
isRetainedVarPat (L _ (XPat (HsPatExpanded _ rpat))) = isRetainedVarPat (noLocA rpat)
isRetainedVarPat _ = False

-- | Bind an anonymous retained value at the identity used by its dependants.
-- See Note [Wildcard retained binders] in GHC.Tc.Gen.Match.
bindRetainedWildcard :: Name -> LPat GhcRn -> LPat GhcRn
bindRetainedWildcard name (L loc WildPat{})
  = L loc (VarPat noExtField (L (noAnnSrcSpan generatedSrcSpan) name))
bindRetainedWildcard name (L loc (ParPat x p))
  = L loc (ParPat x (bindRetainedWildcard name p))
bindRetainedWildcard name (L loc (BangPat x p))
  = L loc (BangPat x (bindRetainedWildcard name p))
bindRetainedWildcard name pat@(L loc (LazyPat x p))
  | is_con_leaf p = L loc (AsPat noExtField (L (noAnnSrcSpan generatedSrcSpan) name) pat)
  | otherwise     = L loc (LazyPat x (bindRetainedWildcard name p))
bindRetainedWildcard name pat@(L loc (SigPat x p s))
  | is_con_leaf p = L loc (AsPat noExtField (L (noAnnSrcSpan generatedSrcSpan) name) pat)
  | otherwise     = L loc (SigPat x (bindRetainedWildcard name p) s)
bindRetainedWildcard name pat@(L loc ConPat{})
  = L loc (AsPat noExtField (L (noAnnSrcSpan generatedSrcSpan) name) pat)
bindRetainedWildcard _ pat = pat

is_con_leaf :: LPat GhcRn -> Bool
is_con_leaf (L _ (ParPat _ q))   = is_con_leaf q
is_con_leaf (L _ (BangPat _ q))  = is_con_leaf q
is_con_leaf (L _ (LazyPat _ q))  = is_con_leaf q
is_con_leaf (L _ (AsPat _ _ q))  = is_con_leaf q
is_con_leaf (L _ (SigPat _ q _)) = is_con_leaf q
is_con_leaf (L _ ConPat{})       = True
is_con_leaf _                    = False

-- | Convert a renamed @\@pat@ ('HsTyPat') into the corresponding runtime pattern
-- for a 'SpecifiedSpec' invisible @foreach@ binder.
tyPatToRetainedPat :: SrcSpanAnnA -> HsTyPat GhcRn -> TcM (Maybe (LPat GhcRn))
tyPatToRetainedPat outer_loc (HsTP _ body) = runMaybeT (go_ty outer_loc body)
  where
    go_ty :: SrcSpanAnnA -> LHsType GhcRn -> MaybeT TcM (LPat GhcRn)
    go_ty ploc (L _ (HsParTy _ inner)) =
      L ploc . ParPat noExtField <$> go_ty (getLoc inner) inner
    go_ty ploc (L _ (HsKindSig _ inner _)) =
      go_ty ploc inner
    go_ty ploc (L _ (HsWildCardTy _)) =
      pure (L ploc (WildPat noExtField))
    go_ty _ (L l (HsTyVar _ _ (L lv (WithUserRdr rdr nm))))
      | isTyVarName nm = do
          uniq <- lift newUnique
          let var_nm = mkInternalName uniq
                         (setOccNameSpace GHC.Types.Name.varName (nameOccName nm))
                         (nameSrcSpan nm)
              orig_p = VarPat noExtField (L lv nm)
              var_p  = VarPat noExtField (L lv var_nm)
          pure (L l (XPat (HsPatExpanded orig_p var_p)))
      | isVarName nm =
          pure (L l (VarPat noExtField (L lv nm)))
      | isDataOcc (nameOccName nm) =
          pure (L l (ConPat noExtField (L lv (WithUserRdr rdr nm)) (PrefixCon noExtField [])))
      | otherwise = MaybeT (pure Nothing)
    go_ty _ (L l (HsOpTy _ lhs (L _ (HsTyVar _ _ (L lo (WithUserRdr rdr nm)))) rhs))
      | isDataOcc (nameOccName nm) = do
          lhs' <- go_ty (getLoc lhs) lhs
          rhs' <- go_ty (getLoc rhs) rhs
          pure (L l (ConPat noExtField (L lo (WithUserRdr rdr nm)) (PrefixCon noExtField [lhs', rhs'])))
    go_ty ploc ty
      | Just (L lc (WithUserRdr rdr nm), args) <- split_con_app ty []
      , isDataOcc (nameOccName nm) = do
          args' <- mapM (\a -> go_ty (getLoc a) a) args
          pure (L ploc (ConPat noExtField (L lc (WithUserRdr rdr nm)) (PrefixCon noExtField args')))
    go_ty _ (L l (HsExplicitListTy _ _ tys)) = do
      pats <- mapM (\a -> go_ty (getLoc a) a) tys
      let nil_p = L l (ConPat noExtField (noLocA (noUserRdr (dataConName nilDataCon))) (PrefixCon noExtField []))
          cons_p a acc = L l (ConPat noExtField (noLocA (noUserRdr (dataConName consDataCon))) (PrefixCon noExtField [a, acc]))
      pure (foldr cons_p nil_p pats)
    go_ty _ (L l (HsExplicitTupleTy _ _ tys)) = do
      pats <- mapM (\a -> go_ty (getLoc a) a) tys
      pure (L l (TuplePat noExtField pats Boxed))
    go_ty _ _ = MaybeT (pure Nothing)

    split_con_app (L _ (HsAppTy _ f a)) acc     = split_con_app f (a : acc)
    split_con_app (L _ (HsAppKindTy _ f _)) acc = split_con_app f acc
    split_con_app (L _ (HsParTy _ inner)) acc   = split_con_app inner acc
    split_con_app (L _ (HsTyVar _ _ lname)) acc
      | not (null acc) = Just (lname, acc)
    split_con_app _ _ = Nothing

-- | Bind anonymous fields to the Ids used in the promoted constructor index.
-- Outer user 'AsPat' wrappers on the constructor are stripped here because the
-- enclosing match binds the shared index 'Id' and aliases the 'AsPat' name.
-- See Note [Parameterized retained constructor patterns].
bindRetainedConFields :: [Id] -> LPat GhcRn -> LPat GhcRn
bindRetainedConFields = bindRetainedConFieldsNested (const Nothing)

-- | Like 'bindRetainedConFields', and also bind the fields of the nested
-- retained constructor patterns that the lookup knows.
-- See Note [Nested retained constructor patterns] in GHC.Tc.Gen.Match.
bindRetainedConFieldsNested :: (Id -> Maybe [Id]) -> [Id] -> LPat GhcRn -> LPat GhcRn
bindRetainedConFieldsNested nested fields = go . retainedConPat
  where
    go :: LPat GhcRn -> LPat GhcRn
    go (L loc (ParPat x inner))    = L loc (ParPat x (go inner))
    go (L loc (BangPat x inner))   = L loc (BangPat x (go inner))
    go (L _   (AsPat _ _ inner))   = go inner
    go (L loc (SigPat x inner s))  = L loc (SigPat x (go inner) s)
    go (L loc con@(ConPat { pat_args = PrefixCon x pats }))
      = L loc (con { pat_args = PrefixCon x
          (zipWithEqual bind_field fields pats) })
    go pat = pprPanic "bindRetainedConFields: not a checked constructor" (ppr pat)

    bind_field fid (L loc (AsPat x vl p))
      | isRetainedVarPat p
      = if is_wild_leaf p
          then bindRetainedWildcard (idName fid) p
          else L loc (AsPat x (L (getLoc vl) (idName fid)) p)
    bind_field fid p@(L loc _)
      | Just sub <- nested fid
      = L loc (AsPat noExtField (L (noAnnSrcSpan generatedSrcSpan) (idName fid))
                 (bindRetainedConFieldsNested nested sub p))
    bind_field fid (L loc (ParPat x p))   = L loc (ParPat x (bind_field fid p))
    bind_field fid (L loc (BangPat x p))  = L loc (BangPat x (bind_field fid p))
    bind_field fid (L loc (SigPat x p s)) = L loc (SigPat x (bind_field fid p) s)
    bind_field fid p = bindRetainedWildcard (idName fid) p

    is_wild_leaf (L _ (ParPat _ inner))   = is_wild_leaf inner
    is_wild_leaf (L _ (BangPat _ inner))  = is_wild_leaf inner
    is_wild_leaf (L _ (SigPat _ inner _)) = is_wild_leaf inner
    is_wild_leaf (L _ WildPat{})          = True
    is_wild_leaf _                        = False

-- | Form the complete promoted constructor index of checked runtime fields.
-- See Note [Parameterized retained constructor patterns].
retainedConIndex :: Type -> DataCon -> [Id] -> Type
retainedConIndex domain con fields
  = case nativeIndexDataConTyArgs domain con of
      Just args -> mkPromotedDataConApp con (args ++ map TermVarTy fields)
      Nothing -> pprPanic "retainedConIndex: unchecked domain" (ppr domain $$ ppr con)

-- | Resolve an index constructor and instantiate its bare runtime field types.
-- See Note [Parameterized retained constructor patterns].
tcRetainedCon :: Type -> LPat GhcRn -> TcM (Maybe (DataCon, [Id]))
tcRetainedCon domain = tcRetainedConScaled (Scaled ManyTy domain)

-- | Like 'tcRetainedCon', scaling field multiplicities by the scrutinee multiplicity.
tcRetainedConScaled :: Scaled Type -> LPat GhcRn -> TcM (Maybe (DataCon, [Id]))
tcRetainedConScaled (Scaled scrut_mult domain) source_pat = do
  lazy_tuple <- if is_non_unit_tuple source_pat then goptM Opt_IrrefutableTuples else pure False
  if lazy_tuple then pure Nothing else do
    expanded <- expandRetainedPat source_pat
    case unLoc (strip_wrappers expanded) of
      ConPat { pat_con = L _ name, pat_args = PrefixCon _ pats } -> do
        con_like <- tcLookupConLike name
        case con_like of
          RealDataCon con | Just args <- nativeIndexDataConTyArgs domain con
            -> check_fields con args pats
          RealDataCon con | Just args <- strictRetainedRecordDataConTyArgs domain con
            -> check_fields con args pats
          _ -> pure Nothing
      _ -> pure Nothing
  where
    is_non_unit_tuple (L _ (ParPat _ p))    = is_non_unit_tuple p
    is_non_unit_tuple (L _ (BangPat _ p))   = is_non_unit_tuple p
    is_non_unit_tuple (L _ (AsPat _ _ p))   = is_non_unit_tuple p
    is_non_unit_tuple (L _ (SigPat _ p _))  = is_non_unit_tuple p
    is_non_unit_tuple (L _ (TuplePat _ ps Boxed)) = not (null ps)
    is_non_unit_tuple _                     = False

    strip_wrappers (L _ (ParPat _ p))   = strip_wrappers p
    strip_wrappers (L _ (BangPat _ p))  = strip_wrappers p
    strip_wrappers (L _ (AsPat _ _ p))  = strip_wrappers p
    strip_wrappers (L _ (SigPat _ p _)) = strip_wrappers p
    strip_wrappers p                    = p

    is_con_pat p | ConPat{} <- unLoc (strip_wrappers p) = True
                 | otherwise                            = False

    check_fields con args pats
      | dataConHasPromotedRetained con || dataConInStrictRetainedRecord con
      , let binders = dataConRepArgBinders con
      , (univs, [], [], [], field_tys, _) <- dataConFullSig con
      , binders `equalLength` field_tys
      , pats `equalLength` field_tys
      = do { let init_subst = mkTvSubstPrs (zip univs args)
                 go _ [] = pure []
                 go subst ((mb_template, pat, orig_ty) : rest) = do
                   f_id <- field pat (mapScaledType (substTy subst) orig_ty)
                   let subst' = case mb_template of
                         Just template ->
                           CoreSubst.extendIdSubst (extendSubstInScope subst f_id) template (Var f_id)
                         Nothing -> subst
                   (f_id :) <$> go subst' rest
           ; fields <- go init_subst (zip3 binders pats field_tys)
           ; return (Just (con, fields)) }
      | null (dataConRepArgBinders con)
      , let field_tys = dataConInstOrigArgTys con args
      , pats `equalLength` field_tys
      = do { fields <- zipWithM field pats field_tys
           ; return (Just (con, fields)) }
      | otherwise = return Nothing

    field (L _ (ParPat _ p)) sty   = field p sty
    field (L _ (BangPat _ p)) sty  = field p sty
    field (L _ (SigPat _ p _)) sty = field p sty
    field (L loc (AsPat _ (L _ name) p)) (Scaled fmult ty)
      | isRetainedVarPat p || is_con_pat p
      = setSrcSpanA loc $ return (mkLocalId name (mkMultMul scrut_mult fmult) ty)
    field (L _ (XPat (HsPatExpanded _ rpat))) sty = field (noLocA rpat) sty
    field (L loc (VarPat _ (L _ name))) (Scaled fmult ty)
      = setSrcSpanA loc $ return (mkLocalId name (mkMultMul scrut_mult fmult) ty)
    field (L _ WildPat{}) (Scaled fmult ty)
      = newSysLocalId (fsLit "_") (mkMultMul scrut_mult fmult) ty
    -- A nested constructor pattern gets a fresh field.
    -- See Note [Nested retained constructor patterns] in GHC.Tc.Gen.Match.
    field (L _ ConPat{}) (Scaled fmult ty)
      = newSysLocalId (fsLit "field") (mkMultMul scrut_mult fmult) ty
    field (L loc _) _
      = setSrcSpanA loc $
        failWithTc (TcRnRetainedQuantificationError RetainedConstructorArguments)

-- | A resolved refining pattern on a retained index binder.
-- Either an inner algebraic or strict retained-record constructor (optionally
-- wrapped in one or more lifted newtype constructors), or a strictly banged
-- variable pattern wrapped in one or more lifted newtype constructors.
-- See Note [Newtype domains for retained binders] in GHC.Core.
data RetainedPatMatch
  = RetainedConMatch
      { rpm_newtypes :: ![(DataCon, [Type])]
      , rpm_con      :: !DataCon
      , rpm_fields   :: ![Id]
      }
  | RetainedNewtypeBangMatch
      { rpm_newtypes :: ![(DataCon, [Type])]
      , rpm_field    :: !Id
      }

-- | Return the runtime field 'Id's bound by a 'RetainedPatMatch'.
retainedPatFields :: RetainedPatMatch -> [Id]
retainedPatFields (RetainedConMatch _ _ fs)     = fs
retainedPatFields (RetainedNewtypeBangMatch _ f) = [f]

-- | Return the primary constructor associated with a 'RetainedPatMatch'
-- (for skolem info and coverage checks).
retainedPatCon :: RetainedPatMatch -> DataCon
retainedPatCon (RetainedConMatch _ dc _)      = dc
retainedPatCon (RetainedNewtypeBangMatch nts _) = fst (last nts)

-- | Form the promoted index type for a 'RetainedPatMatch'.
retainedPatIndex :: Type -> RetainedPatMatch -> Type
retainedPatIndex domain (RetainedConMatch nts dc fields)
  = wrapPromotedNewtypes nts (retainedConIndex inner_dom dc fields)
  where
    inner_dom = foldl' step domain nts
    step ty (con, tys)
      | [Scaled _ field_ty] <- dataConInstOrigArgTys con tys = field_ty
      | otherwise = ty
retainedPatIndex _ (RetainedNewtypeBangMatch nts field)
  = wrapPromotedNewtypes nts (TermVarTy field)

-- | Build the nominal equality predicate for the proof 'CoVar' of a
-- 'RetainedPatMatch'.
retainedPatProofPred :: Id -> RetainedPatMatch -> Type
retainedPatProofPred idx rpm@(RetainedConMatch _ _ _)
  = mkNomEqPred (TermVarTy idx) (retainedPatIndex (varType idx) rpm)
retainedPatProofPred idx rpm@(RetainedNewtypeBangMatch _ _)
  = mkNomEqPred (retainedPatIndex (varType idx) rpm) (TermVarTy idx)

-- | Obtain the forward coercion @TermVarTy idx ~# rhs@ from the branch proof.
retainedPatForwardCo :: RetainedPatMatch -> EvVar -> TcCoercionN
retainedPatForwardCo (RetainedConMatch _ _ _) cv       = mkCoVarCo cv
retainedPatForwardCo (RetainedNewtypeBangMatch _ _) cv = mkSymCo (mkCoVarCo cv)

-- | Peel @n@ outer newtype constructor layers from a renamed pattern.
peelNewtypeLPat :: Int -> LPat GhcRn -> Maybe (LPat GhcRn)
peelNewtypeLPat 0 p = Just p
peelNewtypeLPat n (L _ (ParPat _ p))   = peelNewtypeLPat n p
peelNewtypeLPat n (L _ (BangPat _ p))  = peelNewtypeLPat n p
peelNewtypeLPat n (L _ (AsPat _ _ p))  = peelNewtypeLPat n p
peelNewtypeLPat n (L _ (SigPat _ p _)) = peelNewtypeLPat n p
peelNewtypeLPat n (L _ (ConPat { pat_args = PrefixCon _ [arg] }))
  = peelNewtypeLPat (n - 1) arg
peelNewtypeLPat n (L _ (ConPat { pat_args = RecCon _ (HsRecFields { rec_flds = [L _ (HsFieldBind { hfbRHS = arg })] }) }))
  = peelNewtypeLPat (n - 1) arg
peelNewtypeLPat _ _ = Nothing

-- | Test whether a top-level pattern is a lazy (unbanged) newtype constructor
-- pattern on a lifted newtype domain.
isUnbangedNewtypePat :: Type -> LPat GhcRn -> TcM Bool
isUnbangedNewtypePat = isUnbangedNewtypePatWith True

-- | Test whether a nested sub-pattern inside a constructor is a lazy
-- (unbanged) newtype constructor pattern on a lifted newtype domain.
-- Unlike top-level patterns, @-XStrict@ does not add an implicit bang to
-- nested constructor fields.
isUnbangedNestedNewtypePat :: Type -> LPat GhcRn -> TcM Bool
isUnbangedNestedNewtypePat = isUnbangedNewtypePatWith False

isUnbangedNewtypePatWith :: Bool -> Type -> LPat GhcRn -> TcM Bool
isUnbangedNewtypePatWith allow_xstrict domain pat
  | isNativeNewtypeDomain domain
  = do { mb <- tryTcDiscardingErrs (pure Nothing)
                 (tcRetainedPatScaledWith allow_xstrict (Scaled ManyTy domain) pat)
       ; case mb of
           Just _  -> pure False
           Nothing -> check_con domain pat }
  | otherwise = pure False
  where
    check_con ty p
      | Just (tc, _) <- tcSplitTyConApp_maybe (coreFullView ty)
      , ConPat { pat_con = L _ name } <- unLoc (strip p)
      = do { cl <- tcLookupConLike name
           ; pure $ case cl of
               RealDataCon dc -> dataConTyCon dc == tc
               _ -> False }
      | otherwise = pure False
    strip (L _ (ParPat _ p))   = strip p
    strip (L _ (LazyPat _ p))  = strip p
    strip (L _ (AsPat _ _ p))  = strip p
    strip (L _ (SigPat _ p _)) = strip p
    strip p                    = p

-- | Resolve a refining constructor or banged newtype pattern at top level.
tcRetainedPat :: Type -> LPat GhcRn -> TcM (Maybe RetainedPatMatch)
tcRetainedPat domain = tcRetainedPatScaled (Scaled ManyTy domain)

-- | Like 'tcRetainedPat', scaling field multiplicities by the scrutinee
-- multiplicity.
-- See Note [Newtype domains for retained binders] in GHC.Core.
tcRetainedPatScaled :: Scaled Type -> LPat GhcRn -> TcM (Maybe RetainedPatMatch)
tcRetainedPatScaled = tcRetainedPatScaledWith True

-- | Like 'tcRetainedPatScaled', for a nested sub-pattern inside a constructor
-- where @-XStrict@ does not supply an implicit outer bang.
tcRetainedNestedPatScaled :: Scaled Type -> LPat GhcRn -> TcM (Maybe RetainedPatMatch)
tcRetainedNestedPatScaled = tcRetainedPatScaledWith False

tcRetainedPatScaledWith :: Bool -> Scaled Type -> LPat GhcRn -> TcM (Maybe RetainedPatMatch)
tcRetainedPatScaledWith allow_xstrict (Scaled scrut_mult domain) source_pat
  | isNativeNewtypeDomain domain
  = do { strict0 <- if allow_xstrict then xoptM LangExt.Strict else pure False
       ; expanded <- expandRetainedPat source_pat
       ; peel strict0 scrut_mult domain [] expanded }
  | otherwise
  = fmap (\(dc, fs) -> RetainedConMatch [] dc fs) <$>
      tcRetainedConScaled (Scaled scrut_mult domain) source_pat
  where
    peel !seen_bang cur_mult cur_dom acc_nts pat = case unLoc pat of
      ParPat _ p    -> peel seen_bang cur_mult cur_dom acc_nts p
      SigPat _ p _
        | null acc_nts || not (isRetainedVarPat p)
        -> peel seen_bang cur_mult cur_dom acc_nts p
        | otherwise -> pure Nothing
      AsPat _ _ p
        | null acc_nts || not (isRetainedVarPat pat)
        -> peel seen_bang cur_mult cur_dom acc_nts p
      BangPat _ p   -> peel True cur_mult cur_dom acc_nts p
      LazyPat _ _   -> pure Nothing
      ConPat { pat_con = L _ name, pat_args = con_args }
        | isNativeNewtypeDomain cur_dom
        , Just sub <- single_nt_arg con_args
        -> do { cl <- tcLookupConLike name
              ; case cl of
                  RealDataCon con
                    | Just tys <- nativeNewtypeConTyArgs cur_dom con
                    , length acc_nts < 16
                    , isJust (unwrapNativeNewtypeAcyclic_maybe cur_dom)
                    , [Scaled fmult field_ty] <- dataConInstOrigArgTys con tys
                    -> peel seen_bang (mkMultMul cur_mult fmult) field_ty
                            ((con, tys) : acc_nts) sub
                  _ -> pure Nothing }
        | not (null acc_nts)
        , isNativeIndexType cur_dom
        -> fmap (\(dc, fs) -> RetainedConMatch (reverse acc_nts) dc fs) <$>
             tcRetainedConScaled (Scaled cur_mult cur_dom) pat
      _ | not (null acc_nts)
        , seen_bang || has_leaf_bang pat
        , not (has_leaf_sig pat)
        , isManyTy scrut_mult
        , isManyTy cur_mult
        , isNativeOpaqueValueType cur_dom
        , isRetainedVarPat pat
        -> do { fid <- bind_leaf_id pat cur_dom
              ; pure (Just (RetainedNewtypeBangMatch (reverse acc_nts) fid)) }
        | otherwise -> pure Nothing

    has_leaf_bang (L _ (BangPat _ _)) = True
    has_leaf_bang (L _ (ParPat _ p))  = has_leaf_bang p
    has_leaf_bang (L _ (AsPat _ _ p)) = has_leaf_bang p
    has_leaf_bang _                   = False

    has_leaf_sig (L _ (SigPat _ _ _)) = True
    has_leaf_sig (L _ (ParPat _ p))   = has_leaf_sig p
    has_leaf_sig (L _ (BangPat _ p))  = has_leaf_sig p
    has_leaf_sig (L _ (AsPat _ _ p))  = has_leaf_sig p
    has_leaf_sig _                    = False

    single_nt_arg (PrefixCon _ [arg]) = Just arg
    single_nt_arg (RecCon _ (HsRecFields { rec_flds = [L _ (HsFieldBind { hfbRHS = arg })] }))
      = Just arg
    single_nt_arg _ = Nothing

    bind_leaf_id (L _ (ParPat _ p)) ty   = bind_leaf_id p ty
    bind_leaf_id (L _ (BangPat _ p)) ty  = bind_leaf_id p ty
    bind_leaf_id (L _ (SigPat _ p _)) ty = bind_leaf_id p ty
    bind_leaf_id (L loc (AsPat _ (L _ name) _)) ty
      = setSrcSpanA loc $ pure (mkLocalId name ManyTy ty)
    bind_leaf_id (L _ (XPat (HsPatExpanded _ rpat))) ty = bind_leaf_id (noLocA rpat) ty
    bind_leaf_id (L loc (VarPat _ (L _ name))) ty
      = setSrcSpanA loc $ pure (mkLocalId name ManyTy ty)
    bind_leaf_id (L _ WildPat{}) ty
      = newSysLocalId (fsLit "_") ManyTy ty
    bind_leaf_id pat _ = pprPanic "tcRetainedPatScaled: unexpected leaf" (ppr pat)

-- | Bind anonymous fields for a 'RetainedPatMatch'.
bindRetainedPatFields :: RetainedPatMatch -> LPat GhcRn -> LPat GhcRn
bindRetainedPatFields = bindRetainedPatFieldsNested (const Nothing)

-- | Like 'bindRetainedPatFields', also binding nested retained subpatterns.
bindRetainedPatFieldsNested :: (Id -> Maybe RetainedPatMatch) -> RetainedPatMatch
                            -> LPat GhcRn -> LPat GhcRn
bindRetainedPatFieldsNested nested rpm0 pat0 = go_outer rpm0 pat0
  where
    go_outer (RetainedConMatch [] _ fields) p
      = bind_con_fields True fields (retainedConPat p)
    go_outer rpm p
      = descend_nt True (length (rpm_newtypes rpm)) rpm (retainedConPat p)

    descend_nt :: Bool -> Int -> RetainedPatMatch -> LPat GhcRn -> LPat GhcRn
    descend_nt strip_outer 0 (RetainedConMatch _ _ fields) p
      = bind_con_fields strip_outer fields (retainedConPat p)
    descend_nt _ 0 (RetainedNewtypeBangMatch _ fid) p
      = bind_leaf fid p
    descend_nt strip_outer n rpm (L loc (ParPat x inner))
      = L loc (ParPat x (descend_nt strip_outer n rpm inner))
    descend_nt strip_outer n rpm (L loc (BangPat x inner))
      = L loc (BangPat x (descend_nt strip_outer n rpm inner))
    descend_nt strip_outer n rpm (L loc (AsPat x v inner))
      | strip_outer = descend_nt True n rpm inner
      | otherwise   = L loc (AsPat x v (descend_nt False n rpm inner))
    descend_nt strip_outer n rpm (L loc (SigPat x inner s))
      = L loc (SigPat x (descend_nt strip_outer n rpm inner) s)
    descend_nt _ n rpm (L loc con@(ConPat { pat_args = PrefixCon x [arg] }))
      = L loc (con { pat_args = PrefixCon x [descend_nt False (n - 1) rpm arg] })
    descend_nt _ n rpm (L loc con@(ConPat { pat_args = RecCon x rf@(HsRecFields { rec_flds = [L lf fld] }) }))
      = L loc (con { pat_args = RecCon x (rf { rec_flds = [L lf (fld { hfbRHS = descend_nt False (n - 1) rpm (hfbRHS fld) })] }) })
    descend_nt _ _ _ p = pprPanic "bindRetainedPatFields: not a checked newtype" (ppr p)

    bind_con_fields strip_outer fields = go
      where
        go (L loc (ParPat x inner))   = L loc (ParPat x (go inner))
        go (L loc (BangPat x inner))  = L loc (BangPat x (go inner))
        go (L loc (AsPat x v inner))
          | strip_outer = go inner
          | otherwise   = L loc (AsPat x v (go inner))
        go (L loc (SigPat x inner s)) = L loc (SigPat x (go inner) s)
        go (L loc con@(ConPat { pat_args = PrefixCon x pats }))
          = L loc (con { pat_args = PrefixCon x (zipWithEqual bind_field fields pats) })
        go p = pprPanic "bindRetainedPatFields: not a checked constructor" (ppr p)

    bind_field fid (L loc (AsPat x vl p))
      | isRetainedVarPat p
      = if is_wild_leaf p
          then bindRetainedWildcard (idName fid) p
          else L loc (AsPat x (L (getLoc vl) (idName fid)) p)
    bind_field fid p@(L loc _)
      | Just sub <- nested fid
      = L loc (AsPat noExtField (L (noAnnSrcSpan generatedSrcSpan) (idName fid))
                 (go_outer sub p))
    bind_field fid p = bind_leaf fid p

    bind_leaf fid (L loc (AsPat x vl p))
      | isRetainedVarPat p
      = if is_wild_leaf p
          then bindRetainedWildcard (idName fid) p
          else L loc (AsPat x (L (getLoc vl) (idName fid)) p)
    bind_leaf fid (L loc (ParPat x p))   = L loc (ParPat x (bind_leaf fid p))
    bind_leaf fid (L loc (BangPat x p))  = L loc (BangPat x (bind_leaf fid p))
    bind_leaf fid (L loc (SigPat x p s)) = L loc (SigPat x (bind_leaf fid p) s)
    bind_leaf fid p = bindRetainedWildcard (idName fid) p

    is_wild_leaf (L _ (ParPat _ inner))   = is_wild_leaf inner
    is_wild_leaf (L _ (BangPat _ inner))  = is_wild_leaf inner
    is_wild_leaf (L _ (SigPat _ inner _)) = is_wild_leaf inner
    is_wild_leaf (L _ WildPat{})          = True
    is_wild_leaf _                        = False

-- | Attach a nominal branch proof to the constructor pattern selected by a
-- 'RetainedPatMatch'. For an inner algebraic constructor under newtypes, walk
-- through the outer newtype 'ConPat' layers to the inner constructor; for a
-- banged newtype match, attach to the innermost newtype 'ConPat'.
-- When @defer@ is 'True', attach the solved bindings to 'cpt_ordered_binds'
-- after all fields of the constructor instead of 'cpt_binds'.
-- See Note [Shared proofs for nested retained constructor fields] in
-- GHC.Tc.Gen.Match.
addRetainedPatProof :: Bool -> RetainedPatMatch -> [EvVar] -> TcEvBinds -> Pat GhcTc -> Pat GhcTc
addRetainedPatProof defer rpm cvs binds = descend skip_count
  where
    skip_count = case rpm of
      RetainedConMatch nts _ _       -> length nts
      RetainedNewtypeBangMatch nts _ -> length nts - 1

    descend !n (ParPat x (L loc p))         = ParPat x (L loc (descend n p))
    descend !n (BangPat x (L loc p))        = BangPat x (L loc (descend n p))
    descend !n (AsPat x a (L loc p))        = AsPat x a (L loc (descend n p))
    descend !n (SigPat x (L loc p) s)       = SigPat x (L loc (descend n p)) s
    descend !n (XPat (CoPat w p ty))        = XPat (CoPat w (descend n p) ty)
    descend !n (XPat (ExpansionPat orig p)) = XPat (ExpansionPat orig (descend n p))
    descend !n p@(ConPat { pat_args = PrefixCon x [L loc arg] })
      | n > 0
      = p { pat_args = PrefixCon x [L loc (descend (n - 1) arg)] }
    descend !n p@(ConPat { pat_args = RecCon x rf@(HsRecFields { rec_flds = [L lf fld] }) })
      | n > 0
      = p { pat_args = RecCon x (rf { rec_flds = [L lf (fld { hfbRHS = fmap (descend (n - 1)) (hfbRHS fld) })] }) }
    descend 0 p@(ConPat { pat_con = L _ con_like, pat_con_ext = ext })
      = assertPpr (null (cpt_dicts ext) && null (cpt_tvs ext) && empty_binds (cpt_binds ext)) (ppr p) $
          if defer && not (empty_binds binds)
            then p { pat_con_ext = ext
                       { cpt_dicts = cvs
                       , cpt_ordered_binds = cpt_ordered_binds ext ++ [(conLikeArity con_like, binds)] } }
            else p { pat_con_ext = ext { cpt_dicts = cvs, cpt_binds = binds } }
      where
        empty_binds ev@EvBinds{} = isEmptyTcEvBinds ev
        empty_binds TcEvBinds{}  = False
    descend _ p = pprPanic "addRetainedPatProof: not a checked constructor" (ppr p)

{- Note [Parameterized retained constructor patterns]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Validate the structural index domain before instantiating a constructor's
universal type variables. Promoted constructor indices apply universal type
arguments before runtime 'TermVarTy' field arguments. Wildcard subfields
receive fresh 'Id's shared between the promoted constructor index and the
checked pattern. Built-in empty list patterns, infix constructors, and strict
boxed pairs normalize to prefix 'ConPat' syntax so 'ConPatTc' can attach the
nominal constructor proof (disabled for pairs under '-firrefutable-tuples').
See Cockx, Devriese & Piessens (ICFP 2014) and GHC Proposal #378.
-}

tcPatSynPat :: LocatedN Name -> PatSyn
            -> Scaled ExpSigmaType         -- ^ Type of the pattern
            -> Checker (HsConPatDetails GhcRn) (Pat GhcTc)
tcPatSynPat (L con_span con_name) pat_syn pat_ty penv arg_pats thing_inside
  = do  { let (univ_tvs, req_theta, ex_tvs, prov_theta, arg_tys, ty) = patSynSig pat_syn

        ; (subst, univ_tvs') <- newMetaTyVars univ_tvs

        -- Check that we aren't matching on a GADT-like pattern synonym
        -- in situations in which that isn't allowed.
        ; let all_arg_tys = ty : prov_theta ++ (map scaledThing arg_tys)
        ; checkGADT (PatSynCon pat_syn) ex_tvs all_arg_tys penv

        ; let match_ctxt = case pe_ctxt penv of
                            LamPat mc -> mc
                            LetPat {} -> PatBindRhs
        ; skol_info <- mkSkolemInfo (PatSkol (PatSynCon pat_syn) match_ctxt)

        ; (tenv, ex_tvs') <- tcInstSuperSkolTyVarsX skol_info subst ex_tvs
           -- This freshens: Note [Freshen existentials]

        ; let ty'         = substTy tenv ty
              arg_tys'    = substScaledTys tenv arg_tys
              pat_mult    = scaledMult pat_ty
              prov_theta' = substTheta tenv prov_theta
              req_theta'  = substTheta tenv req_theta
              con_like    = PatSynCon pat_syn

        ; when (any isEqClassPred prov_theta) warnMonoLocalBinds

        ; checkManyPattern PatternSynonymReason nlWildPatName pat_ty

        ; (univ_ty_args, ex_ty_args, val_arg_pats, late_ty_args) <- splitConTyArgs con_like arg_pats

        ; wrap <- tcSubTypePat_GenSigCtxt penv (scaledThing pat_ty) ty'

        ; traceTc "tcPatSynPat" $
          vcat [ text "Pat syn:" <+> ppr pat_syn
               , text "Expected type:" <+> ppr pat_ty
               , text "Pat res ty:" <+> ppr ty'
               , text "ex_tvs':" <+> pprTyVars ex_tvs'
               , text "prov_theta':" <+> ppr prov_theta'
               , text "req_theta':" <+> ppr req_theta'
               , text "arg_tys':" <+> ppr arg_tys'
               , text "univ_ty_args:" <+> ppr univ_ty_args
               , text "ex_ty_args:" <+> ppr ex_ty_args ]

        ; req_wrap <- instCall (OccurrenceOf con_name) (mkTyVarTys univ_tvs') req_theta'
                      -- Origin (OccurrenceOf con_name):
                      -- see Note [Call-stack tracing of pattern synonyms]
        ; traceTc "instCall" (ppr req_wrap)

          -- Pattern synonyms can never have representation-polymorphic argument types,
          -- as checked in 'GHC.Tc.Gen.Sig.tcPatSynSig' (see use of 'FixedRuntimeRepPatSynSigArg')
          -- and 'GHC.Tc.TyCl.PatSyn.tcInferPatSynDecl'.
        ; let
            bad_arg_tys :: [(Int, Scaled Type)]
            bad_arg_tys = filter (\ (_, Scaled _ arg_ty) -> not (typeHasFixedRuntimeRep arg_ty))
                        $ zip [0..] arg_tys'
        ; massertPpr (null bad_arg_tys) $
            vcat [ text "tcPatSynPat: pattern arguments do not have a fixed RuntimeRep"
                 , text "bad_arg_tys:" <+> ppr bad_arg_tys ]
        ; let arg_tys_scaled = map (scaleScaled pat_mult) arg_tys'

        ; traceTc "checkConstraints {" Outputable.empty
        ; prov_dicts' <- newEvVars prov_theta'
        ; let late_steps = psLateSteps pat_syn
              (early_prov_dicts', late_prov_dicts') = splitPatSynProvided late_steps prov_dicts'
        ; (ev_binds, (val_arg_pats', ordered_binds, res))
             <- -- See Note [Type applications in patterns] (W4)
                tcConTyArgs tenv penv univ_ty_args                                   $
                checkConstraints (getSkolemInfo skol_info) ex_tvs' early_prov_dicts' $
                tcConTyArgs tenv penv ex_ty_args                                     $
                case late_steps of
                  [] -> do
                    (pats, result) <- tcConValArgs con_like arg_tys_scaled penv val_arg_pats thing_inside
                    pure (pats, [], result)
                  steps -> do
                    let trailing_vals = length arg_tys_scaled - sum [n | PatSynLateVal n <- steps]
                        ordered = map step_to_group steps
                               ++ [ConValueArgs trailing_vals | trailing_vals > 0]
                        step_to_group (PatSynLateVal n)  = ConValueArgs n
                        step_to_group (PatSynLateUniv m) = ConTypeArgs m
                        step_to_group (PatSynLateEx m)   = ConTypeArgs m
                        step_to_group (PatSynLateProv k) = ConContextArgs k
                    tcOrderedConArgs con_like penv tenv
                      (getSkolemInfo skol_info) ordered arg_tys_scaled val_arg_pats
                      late_ty_args late_prov_dicts' thing_inside
        ; traceTc "checkConstraints }" (ppr ev_binds)

        ; let res_pat = ConPat { pat_con   = L con_span $ PatSynCon pat_syn
                               , pat_args  = val_arg_pats'
                               , pat_con_ext = ConPatTc
                                 { cpt_tvs   = ex_tvs'
                                 , cpt_dicts = prov_dicts'
                                 , cpt_binds = ev_binds
                                 , cpt_ordered_binds = ordered_binds
                                 , cpt_arg_tys = mkTyVarTys univ_tvs'
                                 , cpt_wrap  = req_wrap
                                 }
                               }
        ; pat_ty <- readExpType (scaledThing pat_ty)
        ; return (mkHsWrapPat wrap res_pat pat_ty, res) }

-- | The context to report to the user when one value argument of a constructor
-- pattern is found not to have a fixed 'RuntimeRep'.
conArgFRRContext :: ConLike
                 -> Int   -- ^ 1-indexed (value) argument position
                 -> FixedRuntimeRepContext
conArgFRRContext con_like arg_pos = case con_like of
  RealDataCon data_con -> FRRDataConPatArg data_con arg_pos
  PatSynCon   {}       -> FRRPatSynArg

{- Note [Typechecking newtype constructor patterns]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Unlike the fields of ordinary data constructors, the argument type of a
newtype constructor is not required to have a fixed RuntimeRep at the
declaration site. For example:

  {-# LANGUAGE UnliftedNewtypes #-}
  type RR :: Type -> RuntimeRep
  type family RR a where { RR Int = IntRep }
  type T :: forall a -> TYPE (RR a)
  type family T a where { T Int = Int# }
  type N :: forall a -> TYPE (RR a)
  newtype N a = MkN (T a)

However, we require that at **occurrences** of 'MkN' the field has a fixed
RuntimeRep, both in expressions and in patterns. For example, a pattern of type
'MkN @Int` has a field of type `T Int`, whose kind is `TYPE (RR Int)`. Since
`RR Int` = `IntRep`, we know the runtime-rep of the pattern. But a pattern of
type `MkN @Bool` has a field whose kind is `TYPE (RR Bool)` and there is no
type instance for `RR Bool`, so we don't know the runtime rep.

The mechanism to achieve this in expressions in described in
Note [Representation-polymorphism checks for unsaturated unlifted newtypes]
in GHC.Tc.Utils.Concrete.

For occurrences of newtype constructors in patterns, typechecking proceeds as
follows in 'tcConArg':

  (TcNewConPat1)
    Perform a representation-polymorphism check on the (instantiated) field
    type, obtaining a kind coercion

       arg_kco :: typeKind fld_ty ~# TYPE conc_rep

  (TcNewConPat2)
    Typecheck the argument pattern at the casted type (fld_ty |> arg_kco),
    which has a syntactically fixed RuntimeRep. Then wrap the result in a cast:

      arg_co :: fld_ty ~R# (fld_ty |> arg_kco)

The cast introduced in (TcNewConPat2) sits /inside/ the 'ConPat', between the
constructor and the field pattern. This is essential: the purpose of the cast
is to change the type at which the field pattern is typechecked. If we put the
cast around the whole 'ConPat', the newtype constructor field pattern would have
the non-concrete type 'fld_ty', which would lead to a non-FRR binder when
desugaring the pattern match -- exactly what we are trying to avoid.

The desugarer compiles the match without ever binding a variable at a non-FRR
type, by accumulating casts into the scrutinee, as per Note [Match Ids]
in GHC.HsToCore.Monad.
-}

{- Note [Call-stack tracing of pattern synonyms]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Consider
   f :: HasCallStack => blah

   pattern Annotated :: HasCallStack => (CallStack, a) -> a
   pattern Annotated x <- (f -> x)

When we pattern-match against `Annotated` we will call `f`, and must
pass a call-stack.  We may want `Annotated` itself to propagate the call
stack, so we give it a HasCallStack constraint too.  But then we expect
to see `Annotated` in the call stack.

This is achieve easily, but a bit trickily.  When we instantiate
Annotated's "required" constraints, in tcPatSynPat, give them a
CtOrigin of (OccurrenceOf "Annotated"). That way the special magic
in GHC.Tc.Solver.Dict.canDictCt which deals with CallStack
constraints will kick in: that logic only fires on constraints
whose Origin is (OccurrenceOf f).

See also Note [Overview of implicit CallStacks] in GHC.Tc.Types.Evidence
and Note [Solving CallStack constraints] in GHC.Tc.Solver.Dict
-}
----------------------------
-- | Convenient wrapper for calling a matchExpectedXXX function
matchExpectedPatTy :: (TcRhoType -> TcM (TcCoercionN, a))
                    -> PatEnv -> ExpSigmaTypeFRR -> TcM (HsWrapper, a)
-- See Note [Matching polytyped patterns]
-- Returns a wrapper : pat_ty ~R inner_ty
matchExpectedPatTy inner_match (PE { pe_orig = orig }) pat_ty
  = do { pat_ty <- expTypeToType pat_ty
       ; (wrap, pat_rho) <- topInstantiate orig pat_ty
       ; (co, res) <- inner_match pat_rho
       ; traceTc "matchExpectedPatTy" (ppr pat_ty $$ ppr wrap)
       ; return (mkWpCastN (mkSymCo co) <.> wrap, res) }

----------------------------
matchExpectedConTy :: PatEnv
                   -> TyCon
                       -- ^ The TyCon that this data constructor actually returns.
                       -- In the case of a data family, this is
                       -- the /representation/ TyCon.
                   -> Scaled ExpSigmaTypeFRR
                       -- ^ The type of the pattern.
                       -- In the case of a data family, this would
                       -- mention the /family/ TyCon
                   -> TcM (HsWrapper, [TcSigmaType])
-- ^ See Note [Matching constructor patterns]
--
-- Returns a wrapper : pat_ty ~~> T ty1 ... tyn
matchExpectedConTy (PE { pe_orig = orig }) data_tc exp_pat_ty
  | Just (fam_tc, fam_args, co_tc) <- tyConDataFamInstSig_maybe data_tc
         -- Comments refer to Note [Matching constructor patterns]
         -- co_tc :: forall a. T [a] ~ T7 a
  = do { pat_ty <- expTypeToType (scaledThing exp_pat_ty)
       ; (wrap, pat_rho) <- topInstantiate orig pat_ty

       ; (subst, tvs') <- newMetaTyVars (tyConTyVars data_tc)
             -- tys = [ty1,ty2]

       ; traceTc "matchExpectedConTy" (vcat [ppr data_tc,
                                             ppr (tyConTyVars data_tc),
                                             ppr fam_tc, ppr fam_args,
                                             ppr exp_pat_ty,
                                             ppr pat_ty,
                                             ppr pat_rho, ppr wrap])
       ; co1 <- unifyType Nothing (mkTyConApp fam_tc (substTys subst fam_args)) pat_rho
             -- co1 : T (ty1,ty2) ~N pat_rho
             -- could use tcSubType here... but it's the wrong way round
             -- for actual vs. expected in error messages.

       ; let tys' = mkTyVarTys tvs'
             co2 = mkUnbranchedAxInstCo Representational co_tc tys' []
             -- co2 : T (ty1,ty2) ~R T7 ty1 ty2

             full_co = mkSubCo (mkSymCo co1) `mkTransCo` co2
             -- full_co :: pat_rho ~R T7 ty1 ty2

       ; return ( mkWpCastR full_co <.> wrap, tys') }

  | otherwise
  = do { pat_ty <- expTypeToType (scaledThing exp_pat_ty)
       ; (wrap, pat_rho) <- topInstantiate orig pat_ty
       ; (coi, tys) <- matchExpectedTyConApp data_tc pat_rho
       ; return (mkWpCastN (mkSymCo coi) <.> wrap, tys) }

{-
Note [Matching constructor patterns]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Suppose (coi, tys) = matchExpectedConType data_tc pat_ty

 * In the simple case, pat_ty = tc tys

 * If pat_ty is a polytype, we want to instantiate it
   This is like part of a subsumption check.  Eg
      f :: (forall a. [a]) -> blah
      f [] = blah

 * In a type family case, suppose we have
          data family T a
          data instance T (p,q) = A p | B q
       Then we'll have internally generated
              data T7 p q = A p | B q
              axiom coT7 p q :: T (p,q) ~ T7 p q

       So if pat_ty = T (ty1,ty2), we return (coi, [ty1,ty2]) such that
           coi = coi2 . coi1 : T7 t ~ pat_ty
           coi1 : T (ty1,ty2) ~ pat_ty
           coi2 : T7 ty1 ty2 ~ T (ty1,ty2)

   For families we do all this matching here, not in the unifier,
   because we never want a whisper of the data_tycon to appear in
   error messages; it's a purely internal thing
-}

{- Note [Type applications in patterns]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Type applications in patterns are enabled by -XTypeAbstractions.
For example:
   f :: Either (Maybe a) [b] -> blah
   f (Left @x @[y] (v::Maybe x)) = blah

How should we typecheck them?  The basic plan is pretty simple, and is
all done in tcConTyArgs. For each type argument:

* Step 1:
    * bind the newly-in-scope type variables (here `x` or `y`) to
      unification variables, say `x0` or `y0`

    * typecheck the type argument, `@x` or `@[y]` to get the
      types `x0` or `[y0]`.

    This step is done by `tcHsPatSigType`, similar to the way we
    deal with pattern signatures.

* Step 2: Unify those types with the type arguments we expect from
  the context, in this case (Maybe a) and [b].  These unifications
  will (perhaps after the constraint solver has done its work)
  unify   x0 := Maybe a
          y0 := b
  Thus we learn that x stands for (Maybe a) and y for b.

* Step 3: Extend the lexical context to bind `x` to `x0` and
  `y` to `y0`, and typecheck the body of the pattern match.

However there are several quite tricky wrinkles.

(W1) Surprisingly, we can discard the coercions arising from
     these unifications.  The *only* thing the unification does is
     to side-effect those unification variables, so that we know
     what type x and y stand for; and cause an error if the equality
     is not soluble.  It's a bit like a constraint arising
     from a functional dependency, where we don't use the evidence.

(W2) Note that both here and in pattern signatures the unification may
     not even end up unifying the variable.  For example
       type S a b = a
       f :: Maybe a -> Bool
       f (Just @(S a b) x) = True :: b
     In Step 2 we will unify (S a0 b0 ~ a), which succeeds, but has no
     effect on the unification variable b0, to which 'b' is bound.
     Later, in the RHS, we find that b0 must be Bool, and unify it there.
     All is fine.

(W3) The order of the arguments to the /data constructor/ may differ from
     the order of the arguments to the /type constructor/. Example
         data T a b where { MkT :: forall c d. (c,d) -> T d c }
         f :: T Int Bool -> blah
         f (MkT @x @y p) = ...
     The /first/ type argument to `MkT`, namely `@x` corresponds to the
     /second/ argument to `T` in the type `T Int Bool`.  So `x` is bound
     to `Bool` -- not to `Int`!.  That is why splitConTyArgs uses
     conLikeUserTyVarBinders to match up with the user-supplied type arguments
     in the pattern, not dataConUnivTyVars/dataConExTyVars.

(W4) A similar story works for existentials, but it is subtly different
     (#19847).  Consider
         data T a where { MkT :: forall a b. a -> b -> T a }
         f :: T Int -> blah
         f (MkT @x @y v w) = blah
     Here we create a fresh unification variables x0,y0 for x,y and
     unify x0~Int, y0~b, where b is the fresh existential variable bound by
     the pattern. But
       * (x0~Int) must be /outside/ the implication constraint
       * (y0~b)   must be /inside/ it
     (and hence x0 and y0 themselves must have different levels).
     Thus:
         x0[1]~Int,  (forall[2] b. (y0[2]~b, ...constraints-from-blah...))

     We need (x0~Int) /outside/ so that it can influence the type of the
     pattern in an inferred setting, e.g.
         g :: T _ -> blah
         g (MkT @Int @y v w) = blah
     Here we want to infer `g` to have type `T Int -> blah`. If the
     (x0~Int) was inside the implication, and the the constructor bound
     equality constraints, `x0` would be untouchable. This was the root
     cause of #19847.

     We need (y0~b) to be /inside/ the implication, so that `b` is in
     scope.  In fact, we may actually /need/ equalities bound by the
     implication to prove the equality constraint we generate.
     Example   data T a where
                 MkT :: forall p q. T (p,q)
               f :: T (Int,Bool) -> blah
               f (MkT @Int @Bool) = ...
     We get the implication
        forall[2] p q. (p,q)~(Int,Bool) => (p ~ Int, q ~ Bool, ...)
     where the Given comes from the GADT match, while (p~Int, q~Bool)
     comes from matching the type arguments.

     Wow.  That's all quite subtle! See the long discussion on #19847.  We
     must treat universal and existential arguments separately, even though
     they are all mixed up (W3).  The function splitConTyArgs separates the
     universals from existentials; and we build the implication between
     typechecking the two sets:
           tcConTyArgs ... univ_ty_args    $
           checkConstraints ...            $
           tcConTyArgs ... ex_ty_args      $
           ..typecheck body..
     You can see this code shape in tcDataConPat and tcPatSynPat.

     Where pattern synonyms are involved, this two-level split may not be
     enough.  See #22328 for the story.
-}

{- Note [Omitted record fields and linearity]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Consider

  data T = MkT {a:A, b:B}
  f :: T -> A
  f (MkT{a=a}) = a

The pattern in f is equivalent to

  f (MkT a _) = a

Evidently, the b field isn't used linearly here, it must be typed as a wildcard
pattern. However, this is *the only check* for omitted record fields: if it
weren't for linearity checking, the type checker could ignore b altogether. So
we have a function check_omitted_fields_multiplicity, whose purpose is to do the
linearity checking on the omitted fields.
-}

tcConValArgs :: ConLike
             -> [Scaled TcSigmaType]
             -> Checker (HsConPatDetails GhcRn) (HsConPatDetails GhcTc)
tcConValArgs con_like arg_tys penv con_args thing_inside = case con_args of
  PrefixCon x arg_pats -> do
        -- NB: Type arguments already dealt with by splitConTyArgs, tcConTyArgs.
        -- See Note [Type applications in patterns]
        { (arg_pats', res) <- tcConPrefixArgs con_like penv 1 arg_tys arg_pats thing_inside

        -- Return only /value/ patterns, all /type/ patterns are discarded.
        -- This is also what tcMatchPats does, and Note [tcMatchPats] explains why.
        ; return (PrefixCon x arg_pats', res) }
  InfixCon x p1 p2 -> do
        { let [arg_ty1,arg_ty2] = arg_tys       -- This can't fail after splitConTyArgs
        ; ([p1',p2'], res) <- tcMultiple (tcConArg con_like) penv
                                                  [(1,p1,arg_ty1),(2,p2,arg_ty2)]
                                                  thing_inside
        ; return (InfixCon x p1' p2', res) }

  RecCon xx (HsRecFields x rpats dd) -> do
        { check_omitted_fields_multiplicity
        ; (rpats', res) <- tcMultiple tc_field penv rpats thing_inside
        ; return ((RecCon xx (HsRecFields x rpats' dd)), res) }
    where
      tc_field :: Checker (LHsRecField GhcRn (LPat GhcRn))
                          (LHsRecField GhcTc (LPat GhcTc))
      tc_field  penv
                (L l (HsFieldBind ann (L loc (FieldOcc rdr (L lr sel))) pat pun))
                thing_inside
        = do { sel'   <- tcLookupId sel
             ; (arg_pos, pat_ty) <- setSrcSpanA loc $ find_field_ty sel
                                            (occNameFS $ rdrNameOcc rdr)
             ; (pat', res) <- tcConArg con_like penv (arg_pos, pat, pat_ty) thing_inside
             ; return (L l (HsFieldBind ann (L loc (FieldOcc rdr (L lr sel'))) pat'
                                                                        pun), res) }
      -- See Note [Omitted record fields and linearity]
      check_omitted_fields_multiplicity :: TcM ()
      check_omitted_fields_multiplicity =
        forM_ omitted_field_tys $ \(fl, _, pat_ty) ->
          tcSubMult (OmittedFieldOrigin fl) ManyTy (scaledMult pat_ty)

      -- NB: omitted fields need no representation-polymorphism checks:
      --
      --  - non-newtype DataCon arguments always have a syntactically fixed
      --    RuntimeRep
      --  - newtype coercion axioms are homogeneous, so an omitted field has the
      --    same kind as the pattern itself and doesn't need its own check

      find_field_ty :: Name -> FastString -> TcM (Int, Scaled TcType)
      find_field_ty sel lbl
        = case [(i,ty) | (Just fl, i, ty) <- bound_field_tys, flSelector fl == sel ] of

                -- No matching field; chances are this field label comes from some
                -- other record type (or maybe none).  If this happens, just fail,
                -- otherwise we get crashes later (#8570), and similar:
                --      f (R { foo = (a,b) }) = a+b
                -- If foo isn't one of R's fields, we don't want to crash when
                -- typechecking the "a+b".
           [] -> failWith (badFieldConErr (getName con_like) (FieldLabelString (fastStringToShortText lbl)))

                -- The normal case, when the field comes from the right constructor
           (pat_ty : extras) -> do
                traceTc "find_field" (ppr pat_ty <+> ppr extras)
                assert (null extras) (return pat_ty)

      -- The 'Int' is the position of the field in the constructor, from 1.
      bound_field_tys, omitted_field_tys :: [(Maybe FieldLabel, Int, Scaled TcType)]
      (bound_field_tys, omitted_field_tys) = partition is_bound all_field_tys

      is_bound :: (Maybe FieldLabel, Int, Scaled TcType) -> Bool
      is_bound (Just fl, _, _) = elem (flSelector fl) (map (\(L _ (HsFieldBind _ (L _ (FieldOcc _ sel )) _ _)) -> unLoc sel) rpats)
      is_bound _ = False

      all_field_tys :: [(Maybe FieldLabel, Int, Scaled TcType)]
      all_field_tys = zip3 con_field_labels [1..] arg_tys
          -- If the constructor isn't really a record, then dataConFieldLabels
          -- will be empty (and each field in the pattern will generate an error
          -- below). We still need those unnamed fields for
          -- linearity-checking. Hence we zip the anonymous fields with Nothing.

      con_field_labels :: [Maybe FieldLabel]
      con_field_labels = (map Just (conLikeFieldLabels con_like)) ++ repeat Nothing

-- | Check consecutive value patterns at their original argument positions.
tcConPrefixArgs :: ConLike -> PatEnv -> Int -> [Scaled TcSigmaType] -> [LPat GhcRn]
                -> TcM a -> TcM ([LPat GhcTc], a)
tcConPrefixArgs con_like penv start tys pats thing_inside = do
  -- Valid type patterns were handled by tcConTyArgs.
  let bad_ps = [L loc tp | L loc (InvisPat _ tp) <- pats]
  forM_ bad_ps $ \(L loc tp) ->
    setSrcSpanA loc $
    addErrTc (TcRnIllegalInvisibleTypePattern tp InvisPatNoForall)
  unless (null bad_ps) failM
  assert (length pats == length tys) $
    tcMultiple (tcConArg con_like) penv (zip3 [start..] pats tys) thing_inside

{- Note [Result equalities of ordered constructors]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The constructor alternative binds its existential skolems and the
equalities from matching its result type. Those Givens are available
when checking its arguments, as in other GADT patterns.

The worker binds result equalities before the written contexts.
An ordered constructor records positions only for the written
contexts. Split off the result equalities before walking those
positions. A written context still enters scope after the preceding
fields and type patterns. The names introduced by a written type
pattern also retain their source scope.
-}

-- | Match fields and introduce each written context in source order.
tcOrderedConArgs :: ConLike -> PatEnv -> Subst -> SkolemInfoAnon
                 -> [ConSourceGroup] -> [Scaled TcSigmaType] -> HsConPatDetails GhcRn
                 -> [(Int, [(HsTyPat GhcRn, TyVar)])] -> [EvVar]
                 -> TcM a -> TcM (HsConPatDetails GhcTc, [(Int, TcEvBinds)], a)
tcOrderedConArgs con_like penv subst skol groups tys args ty_pats given thing_inside = do
  let pats = case args of
        PrefixCon _ ps -> ps
        InfixCon _ p q -> [p, q]
        _ -> panic "tcOrderedConArgs: record arguments"
  (checked, scopes, result) <- go 0 groups tys pats ty_pats given
  return (PrefixCon noExtField checked, scopes, result)
  where
    go entered [] [] ps [] [] = do
      -- Any remaining patterns are invalid invisible arguments.
      (checked, result) <- tcConPrefixArgs con_like penv (entered + 1) [] ps thing_inside
      return (checked, [], result)
    go entered (ConValueArgs n : gs) ts ps ts_pats es = do
      let (before_tys, after_tys) = splitAt n ts
          (before_pats, after_pats) = splitAt n ps
      (before, (after, scopes, result)) <-
        tcConPrefixArgs con_like penv (entered + 1) before_tys before_pats $
        go (entered + n) gs after_tys after_pats ts_pats es
      return (before ++ after, scopes, result)
    go entered (ConTypeArgs _ : gs) ts ps ((_, type_pats) : rest) es =
      tcConTyArgs subst penv type_pats $
      go entered gs ts ps rest es
    go entered (ConContextArgs n : gs) ts ps ts_pats es = do
      let (group, later) = splitAt n es
      (binds, (checked, scopes, result)) <- checkConstraints skol [] group $
        go entered gs ts ps ts_pats later
      return (checked, (entered, binds) : scopes, result)
    go _ _ _ _ _ _ = panic "tcOrderedConArgs: invalid argument groups"

check_con_pat_arity :: ConLike -> Int -> TcM ()
check_con_pat_arity con_like no_of_vis_args =
  checkTc (con_vis_arity == no_of_vis_args)
          (TcRnArityMismatch (AConLike con_like) con_vis_arity no_of_vis_args)
  where
    con_vis_arity = conLikeVisArity con_like

splitConTyArgs :: ConLike -> HsConPatDetails GhcRn
               -> TcM ( [(HsTyPat GhcRn, TyVar)]    -- Universals
                      , [(HsTyPat GhcRn, TyVar)]    -- Existentials
                      , HsConPatDetails GhcRn      -- Value arguments
                      , [(Int, [(HsTyPat GhcRn, TyVar)])] ) -- Later type groups
-- See Note [Type applications in patterns] (W4)
-- This function is monadic only to emit error messages
splitConTyArgs con_like (PrefixCon _ arg_pats) = do
  check_con_pat_arity con_like (count isVisArgLPat arg_pats)
  split_con_ty_args Prefix con_like arg_pats
splitConTyArgs con_like (InfixCon _ arg1 arg2) = do
  -- should not occur: (@a :+ b), (a :+ @b), or (@a :+ @b)
  massert (isVisArgLPat arg1 && isVisArgLPat arg2)
  check_con_pat_arity con_like 2
  split_con_ty_args Infix con_like [arg1, arg2]
splitConTyArgs _ p@(RecCon {}) = return ([], [], p, []) -- No type args in RecCon

split_con_ty_args :: LexicalFixity        -- How to wrap value arguments
                  -> ConLike              -- Data constructor or pattern synonym
                  -> [LPat GhcRn]         -- Argument patterns
                  -> TcM ( [(HsTyPat GhcRn, TyVar)]   -- Universals
                         , [(HsTyPat GhcRn, TyVar)]   -- Existentials
                         , HsConPatDetails GhcRn      -- Value arguments
                         , [(Int, [(HsTyPat GhcRn, TyVar)])] ) -- Later type groups
split_con_ty_args fixity con_like arg_pats = do
  (bndr_ty_arg_prs, value_args, late_ty_args) <- zipConPatsBndrs con_like arg_pats
  return $ if null ex_tvs  -- Short cut common case
           then (bndr_ty_arg_prs, [], mk_details fixity value_args, late_ty_args)
           else let (ex_prs, univ_prs) = partition is_existential bndr_ty_arg_prs
                in (univ_prs, ex_prs, mk_details fixity value_args, late_ty_args)
  where
    ex_tvs = conLikeExTyCoVars con_like
    is_existential (_, tv) = tv `elem` ex_tvs
          -- See Note [DataCon user type variable binders] in GHC.Core.DataCon
          -- especially INVARIANT(dataConTyVars).

    mk_details Infix [a,b] = InfixCon noExtField a b
    mk_details _     ps    = PrefixCon noExtField ps
      -- InfixCon becomes PrefixCon if there are fewer than 2 value arguments.
      -- Test case: T25127_infix

-- | Match source patterns in constructor argument order. Each later type
-- group follows its recorded number of fields since the preceding group.
-- See Note [Terminal constructor type arguments] in GHC.Core.DataCon.
zipConPatsBndrs :: ConLike -> [LPat GhcRn]
                -> TcM ([(HsTyPat GhcRn, TyVar)], [LPat GhcRn], [(Int, [(HsTyPat GhcRn, TyVar)])])
zipConPatsBndrs con_like pats
  | RealDataCon con <- con_like
  , (early, late@(_ : _)) <- dataConUserTyVarGroups con
  = do { (early_pairs, remaining) <- zipPatsBndrs pats early
       ; let groups = fromMaybe [(dataConSourceArity con, length late)] (dataConInteriorForAll con)
       ; (value_pats, later_pairs) <- zip_groups remaining late groups
       ; return (early_pairs, value_pats, later_pairs) }
  | PatSynCon ps <- con_like
  , steps@(_ : _) <- psLateSteps ps
  , let (early_univ, late_univ) = splitPatSynUniversals   steps (patSynUnivTyVarBinders ps)
        (early_ex,   late_ex)   = splitPatSynExistentials steps (patSynExTyVarBinders ps)
  = do { (early_pairs, remaining) <- zipPatsBndrs pats (early_univ ++ early_ex)
       ; (value_pats, later_pairs) <- zip_steps remaining late_univ late_ex steps
       ; return (early_pairs, value_pats, later_pairs) }
  | otherwise
  = do { (pairs, value_pats) <- zipPatsBndrs pats (conLikeUserTyVarBinders con_like)
       ; return (pairs, value_pats, []) }
  where
    zip_groups ps _ [] = return (ps, [])
    zip_groups ps bndrs ((n, m) : groups) = do
      let (value_pats, ty_pats) = span_value_pats n ps
          (this_group, other_binders) = splitAt m bndrs
      (pairs, remaining) <- zipPatsBndrs ty_pats this_group
      (values, later) <- zip_groups remaining other_binders groups
      return (value_pats ++ values, (n, pairs) : later)

    zip_steps ps [] [] [] = return (ps, [])
    zip_steps ps us es (PatSynLateVal n : rest) = do
      let (value_pats, after) = span_value_pats n ps
      (more_vals, later) <- zip_steps after us es rest
      return (value_pats ++ more_vals, later)
    zip_steps ps us es (PatSynLateUniv m : rest) = do
      let (this_group, us') = splitAt m us
      (pairs, after) <- zipPatsBndrs ps this_group
      (more_vals, later) <- zip_steps after us' es rest
      return (more_vals, (0, pairs) : later)
    zip_steps ps us es (PatSynLateEx m : rest) = do
      let (this_group, es') = splitAt m es
      (pairs, after) <- zipPatsBndrs ps this_group
      (more_vals, later) <- zip_steps after us es' rest
      return (more_vals, (0, pairs) : later)
    zip_steps ps us es (PatSynLateProv _ : rest) =
      zip_steps ps us es rest
    zip_steps _ _ _ [] = panic "zipConPatsBndrs: unplaced late binders"

    -- An invalid invisible pattern does not occupy a value field.
    span_value_pats 0 ps = ([], ps)
    span_value_pats n (p : ps) =
      let (args, rest) = span_value_pats (if isVisArgLPat p then n - 1 else n) ps
      in (p : args, rest)
    span_value_pats _ [] = ([], [])

-- | Line leading or terminal type patterns up against the 'TyVarBinder's of its
-- 'ConLike', returning the type arguments with the binders they instantiate,
-- and the remaining value arguments.
--
-- See Note [Zipping ConPat arguments with TyVarBinders]
--
-- Precondition: 'check_con_pat_arity' has passed for these arguments, so that
-- we never run out of patterns while a required binder remains.
zipPatsBndrs :: [LPat GhcRn] -> [TyVarBinder] -> TcM ([(HsTyPat GhcRn, TyVar)], [LPat GhcRn])
zipPatsBndrs (L loc pat : pats) (Bndr tv vis : tvbs)
  | isVisibleForAllTyFlag vis
  = do { tp <- setSrcSpanA loc $ pat_to_type_pat pat
       ; (prs, pats') <- zipPatsBndrs pats tvbs
       ; return ((tp, tv) : prs, pats') }
  | InvisPat pat_spec tp <- pat
  , Invisible spec <- vis
  , pat_spec == spec
  = do { (prs, pats') <- zipPatsBndrs pats tvbs
       ; return ((tp, tv):prs, pats') }
zipPatsBndrs pats (Bndr _ vis : tvbs)
  -- zipPatsBndrs [] (Bndr _ Required : tvbs)
  --   is ruled out by the arity check in splitConTyArgs,
  --   so we can assume (isInvisibleForAllTyFlag vis)
  = do { massert (isInvisibleForAllTyFlag vis)
       ; zipPatsBndrs pats tvbs }
zipPatsBndrs pats [] = return ([], pats)

{- Note [Zipping ConPat arguments with TyVarBinders]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The zipPatsBndrs function allows us to line up the arguments of a constructor
pattern `MkT p1 p2 ... pn` with the TyVarBinders of MkT's type. Consider

  MkT :: forall a b. forall c d -> a -> T a b c d

Then, in a pattern match `MkT @s (type t) p q`, we have the following
correspondence:

  * pattern `@s`     with the TyVarBinder `forall a.`
  * no pattern       with the TyVarBinder `forall b.`
  * pattern `type t` with the TyVarBinder `forall c ->`
  * pattern `p`      with the TyVarBinder `forall d ->`
  * pattern `q`      is the one remaining value argument

Note how `p` and `q` are exactly alike, and only the TyVarBinder can tell us
that `p` is a required type argument rather than a value argument.

So the call (zipPatsBndrs pats tvbs) with the inputs

  pats  =   [@s, type t, p, q]
  tvbs  =   [Bndr a Spec, Bndr b Spec, Bndr c Req, Bndr d Req]

produces the following (ty_pats, val_pats) outputs:

  ty_pats  = [(s, a), (t, c), (p, d)]
  val_pats = [q]   -- remaining value arguments

Note that the ty_pats components are stripped: the type patterns have lost the
`@` or the `type` herald, and the binders have been reduced to their TyVars.

This is currently used in two ways:

1. In tcDataConPat/tcPatSynPat (via splitConTyArgs) to pass the type arguments
   onto tcConTyArgs and the value arguments onto tcConValArgs.
   See Note [Type applications in patterns] for more details.

2. In tcPatToExpr, to discard the type arguments in the RHS of an implicitly
   bidirectional pattern synonym, keeping only the value arguments.
   See Note [Discarding types in the builder expression] in GHC.Tc.TyCl.PatSyn.
-}

tcConTyArgs :: Subst -> PatEnv -> [(HsTyPat GhcRn, TyVar)]
            -> TcM a -> TcM a
tcConTyArgs tenv penv prs thing_inside
  = tcMultiple_ (tcConTyArg tenv) penv prs thing_inside

tcConTyArg :: Subst -> Checker (HsTyPat GhcRn, TyVar) ()
tcConTyArg tenv penv (rn_ty, con_tv) thing_inside
  = do { (sig_wcs, sig_ibs, arg_ty) <- tcHsTyPat rn_ty (substTy tenv (varType con_tv))

       ; case NE.nonEmpty sig_ibs of
           Just sig_ibs_ne | inPatBind penv ->
             addErr (TcRnCannotBindTyVarsInPatBind sig_ibs_ne)
           _ -> pure ()

          -- This unification is straight from Figure 7 of
          -- "Type Variables in Patterns", Haskell'18
          -- OK to drop coercions here. These unifications are all about
          -- guiding inference based on a user-written type annotation
          -- See Note [Type applications in patterns] (W1)
       ; _ <- unifyType Nothing arg_ty (substTyVar tenv con_tv)

       ; result <- tcExtendNameTyVarEnv sig_wcs $
                   tcExtendNameTyVarEnv sig_ibs $
                   thing_inside
             -- NB: Because we call tConTyArgs twice, once for universals and
             --     once for existentials; so this brings things into scope
             --     "out of left-right order". But it doesn't matter; the renamer
             --     has dealt with all that.

       ; return ((), result) }

-- | Typecheck a constructor argument pattern against its expected type.
--
-- See Note [Patterns & FixedRuntimeRep] as well as
-- Note [Typechecking newtype constructor patterns].
tcConArg :: ConLike -> Checker (Int, LPat GhcRn, Scaled TcSigmaType) (LPat GhcTc)
tcConArg con_like penv (arg_pos, arg_pat, Scaled arg_mult arg_ty) thing_inside
  = withFixedRuntimeRepPat (conArgFRRContext con_like arg_pos) arg_ty $
    \ arg_ty_frr ->
      tc_lpat (Scaled arg_mult (mkCheckExpType arg_ty_frr)) penv arg_pat thing_inside

{- Note [Opening implicit packages in patterns]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A constructor pattern can request the payload of a known implicit package.
Check it at the declared payload type. A fresh skolem scopes over the later
patterns and right-hand side of that equation. Keep the expected result
outside this scope. A variable or wildcard can still match the package.

Use the located pattern checker for constructor fields and tuple components.
The lowered match opens the package at its original column. The inner
pattern controls demand. If the match fails, the next equation has its own
witness. See 'matchExists' in GHC.HsToCore.Match.
-}

-- | Check a selected pattern and its continuation under the package opening.
-- When @open_qual@ is True, also peel qualified pairs @C /\\ t@ via their
-- constructor pattern so the constraint dictionary enters scope as a Given.
tcImplicitPat :: Bool -> PatEnv -> LPat GhcRn -> Scaled TcTypeFRR
              -> TcM a -> TcM (Pat GhcTc, a)
tcImplicitPat open_qual penv arg_pat@(L _ pat) (Scaled mult schema) thing_inside
  = do { when (pe_lazy penv) $ failWithTc TcRnLazyGADTPattern
       ; case pe_ctxt penv of
           LamPat ArrowMatchCtxt{} -> failWithTc TcRnArrowProcGADTPattern
           _ -> return ()
       ; checkManyPattern OtherPatternReason arg_pat (Scaled mult schema)
       ; open schema }
  where
    open ty
      | ExistsTy ImplicitExists binder body <- coreFullView ty
      = do { let origin = UnifyForAllSkol ty
           ; skol <- mkSkolemInfo origin
           ; name <- newSysName (getOccName binder)
           ; witness <- pushTcLevelM_ $ newSkolemTyVar skol name (tyVarKind binder)
           ; let payload_ty = substTyWith [binder] [mkTyVarTy witness] body
           ; payload <- newSysLocalId (fsLit "unpacked") ManyTy payload_ty
           ; (ev_binds, (pat', res)) <- checkConstraints origin [witness] [] (open payload_ty)
           ; return (XPat (NativeExistsPat ty witness payload ev_binds pat'), res) }
      | open_qual
      = do { mb_pair <- matchQualifiedPair ty
           ; case mb_pair of
               Just (c, a)
                 | Just (tc, _) <- splitTyConApp_maybe ty
                 , Just dc <- tyConSingleDataCon_maybe tc
                 -> do { let origin = UnifyForAllSkol ty
                             payload_ty = expandTypeSynonyms a
                       ; ev_var <- newEvVar c
                       ; (ev_binds, (pat', res)) <-
                           checkConstraints origin [] [ev_var] (open payload_ty)
                       ; let con_pat = ConPat
                               { pat_con_ext = ConPatTc
                                   { cpt_tvs = []
                                   , cpt_dicts = [ev_var]
                                   , cpt_binds = ev_binds
                                   , cpt_ordered_binds = []
                                   , cpt_arg_tys = [c, a]
                                   , cpt_wrap = idHsWrapper
                                   }
                               , pat_con = noLocA (RealDataCon dc)
                               , pat_args = PrefixCon noExtField [noLocA pat']
                               }
                       ; return (con_pat, res) }
               _ -> tc_pat (Scaled mult (mkCheckExpType ty)) penv pat thing_inside }
      | otherwise = tc_pat (Scaled mult (mkCheckExpType ty)) penv pat thing_inside

-- | Find the shape below consecutive dot binders.
-- The result can mention those binders. Use it only to inspect its shape.
implicitPayloadType :: TcType -> TcType
implicitPayloadType ty = case coreFullView ty of
  ExistsTy ImplicitExists _ body -> implicitPayloadType body
  other -> other

-- | Does this source pattern select the payload of the given package?
-- Use data constructor identities. Other patterns alone keep their usual type.
matchesImplicitPayloadPat :: TcType -> LPat GhcRn -> Bool
matchesImplicitPayloadPat schema
  | ExistsTy ImplicitExists _ body <- coreFullView schema
  , Just (tc, _) <- tcSplitTyConApp_maybe (implicitPayloadType body)
  = patMatchesDataCons (map dataConName (tyConDataCons tc))
  | otherwise = const False

-- | Classify whether a source pattern selects the payload of an implicit
-- existential package or qualified pair @C /\\ t@.
-- Returns @Just False@ when peeling only @exists@ binders suffices (for
-- example an explicit @MkCPair@ pattern under @exists@), @Just True@ when
-- peeling at least one qualified pair @C /\\ t@ is required, and @Nothing@
-- when ordinary pattern checking applies.
matchImplicitPayloadPatM :: TcType -> LPat GhcRn -> TcM (Maybe Bool)
matchImplicitPayloadPatM schema lpat
  | matchesImplicitPayloadPat schema lpat = pure (Just False)
  | otherwise = do
      (payload, peeled_ex, peeled_qual) <- peel_qual False False schema
      if not (peeled_ex || peeled_qual)
        then pure Nothing
        else case tcSplitTyConApp_maybe payload of
               Just (tc, _)
                 | peeled_qual
                 , patMatchesDataCons (map dataConName (tyConDataCons tc)) lpat
                 -> pure (Just True)
               _ | patIsLiteralLike lpat
                 -> pure (Just peeled_qual)
                 | otherwise -> pure Nothing
  where
    peel_qual !peeled_e !peeled_q ty = case coreFullView ty of
      ExistsTy ImplicitExists _ body -> peel_qual True peeled_q body
      view -> do
        mb_pair <- matchQualifiedPair view
        case mb_pair of
          Just (_, a) -> peel_qual peeled_e True a
          Nothing     -> pure (view, peeled_e, peeled_q)

patIsLiteralLike :: LPat GhcRn -> Bool
patIsLiteralLike (L _ pat) = case pat of
  ParPat _ nested        -> patIsLiteralLike nested
  AsPat _ _ nested       -> patIsLiteralLike nested
  BangPat _ nested       -> patIsLiteralLike nested
  LazyPat _ nested       -> patIsLiteralLike nested
  SigPat _ nested _      -> patIsLiteralLike nested
  ModifiedPat _ _ nested -> patIsLiteralLike nested
  OrPat _ pats           -> any patIsLiteralLike pats
  LitPat {}              -> True
  NPat {}                -> True
  NPlusKPat {}           -> True
  _                      -> False

patMatchesDataCons :: [Name] -> LPat GhcRn -> Bool
patMatchesDataCons constructors (L _ pat) = case pat of
  ParPat _ nested -> patMatchesDataCons constructors nested
  AsPat _ _ nested -> patMatchesDataCons constructors nested
  BangPat _ nested -> patMatchesDataCons constructors nested
  LazyPat _ nested -> patMatchesDataCons constructors nested
  SigPat _ nested _ -> patMatchesDataCons constructors nested
  ModifiedPat _ _ nested -> patMatchesDataCons constructors nested
  OrPat _ pats -> any (patMatchesDataCons constructors) pats
  ListPat _ _ -> dataConName nilDataCon `elem` constructors
                 || dataConName consDataCon `elem` constructors
  ConPat { pat_con = L _ (WithUserRdr _ name) } -> name `elem` constructors
  TuplePat _ fields boxity -> tupleDataConName boxity (length fields) `elem` constructors
  _ -> False

-- | Perform a representation polymorphism check on the expected type of
-- a pattern:
--
--   - takes in @arg_ty@, the expected type of the pattern
--   - does a representation polymorphism check on @arg_ty@ to obtain @arg_ty_frr = arg_ty |> kco@,
--   - typechecks the pattern at type @arg_ty_frr@, returning @arg_pat'@,
--   - returns @CoPat (GRefl arg_ty kco) arg_pat'@, which has type @arg_ty@.
--
-- See Note [Patterns & FixedRuntimeRep].
withFixedRuntimeRepPat
  :: FixedRuntimeRepContext
  -> TcType
      -- ^ expected pattern type
  -> (TcTypeFRR -> TcM (LPat GhcTc, r))
      -- ^ typecheck the pattern against the FRR expected type @ty |> kco@
  -> TcM (LPat GhcTc, r)
withFixedRuntimeRepPat frr_ctxt ty thing_inside
  = do { kco <- hasFixedRuntimeRep_kind frr_ctxt ty
             -- kco :: typeKind ty ~# TYPE conc_rep
       ; (pat', res) <- thing_inside (ty `mkCastTyMCo` kco)
       ; let co = mkGReflRightMCo Representational ty kco
             -- co :: ty ~R# (ty |> kco)
       ; return (mkLHsWrapPat (mkWpCastR co) pat' ty, res) }

addDataConStupidTheta :: DataCon -> [TcType] -> TcM ()
-- Instantiate the "stupid theta" of the data con, and throw
-- the constraints into the constraint set.
-- See Note [The stupid context] in GHC.Core.DataCon.
addDataConStupidTheta data_con inst_tys
  | null stupid_theta = return ()
  | otherwise         = instStupidTheta origin inst_theta
  where
    origin = OccurrenceOf (dataConName data_con)
        -- The origin should always report "occurrence of C"
        -- even when C occurs in a pattern
    stupid_theta = dataConStupidTheta data_con
    univ_tvs     = dataConUnivTyVars data_con
    tenv = zipTvSubst univ_tvs (takeList univ_tvs inst_tys)
         -- NB: inst_tys can be longer than the univ tyvars
         --     because the constructor might have existentials
    inst_theta = substTheta tenv stupid_theta

{-
Note [Arrows and patterns]
~~~~~~~~~~~~~~~~~~~~~~~~~~
(Oct 07) Arrow notation has the odd property that it involves
"holes in the scope". For example:
  expr :: Arrow a => a () Int
  expr = proc (y,z) -> do
          x <- term -< y
          expr' -< x

Here the 'proc (y,z)' binding scopes over the arrow tails but not the
arrow body (e.g 'term').  As things stand (bogusly) all the
constraints from the proc body are gathered together, so constraints
from 'term' will be seen by the tcPat for (y,z).  But we must *not*
bind constraints from 'term' here, because the desugarer will not make
these bindings scope over 'term'.

The Right Thing is not to confuse these constraints together. But for
now the Easy Thing is to ensure that we do not have existential or
GADT constraints in a 'proc', which we do by disallowing any
non-vanilla pattern match (i.e. one that introduces existential
variables or provided constraints), in tcDataConPat and tcPatSynPat.

We also short-cut the constraint simplification for such vanilla patterns,
so that we bind no constraints. Hence the 'fast path' in tcDataConPat;
which applies more generally (not just within 'proc'), as it's a good
plan in general to bypass the constraint simplification step entirely
when it's not needed.

Note [Pattern coercions]
~~~~~~~~~~~~~~~~~~~~~~~~
In principle, these program would be reasonable:

        f :: (forall a. a->a) -> Int
        f (x :: Int->Int) = x 3

        g :: (forall a. [a]) -> Bool
        g [] = True

In both cases, the function type signature restricts what arguments can be passed
in a call (to polymorphic ones).  The pattern type signature then instantiates this
type.  For example, in the first case,  (forall a. a->a) <= Int -> Int, and we
generate the translated term
        f = \x' :: (forall a. a->a).  let x = x' Int in x 3

From a type-system point of view, this is perfectly fine, but it's *very* seldom useful.
And it requires a significant amount of code to implement, because we need to decorate
the translated pattern with coercion functions (generated from the subsumption check
by tcSub).

So for now I'm just insisting on type *equality* in patterns.  No subsumption.

Old notes about desugaring, at a time when pattern coercions were handled:

A SigPat is a type coercion and must be handled one at a time.  We can't
combine them unless the type of the pattern inside is identical, and we don't
bother to check for that.  For example:

        data T = T1 Int | T2 Bool
        f :: (forall a. a -> a) -> T -> t
        f (g::Int->Int)   (T1 i) = T1 (g i)
        f (g::Bool->Bool) (T2 b) = T2 (g b)

We desugar this as follows:

        f = \ g::(forall a. a->a) t::T ->
            let gi = g Int
            in case t of { T1 i -> T1 (gi i)
                           other ->
            let gb = g Bool
            in case t of { T2 b -> T2 (gb b)
                           other -> fail }}

Note that we do not treat the first column of patterns as a
column of variables, because the coerced variables (gi, gb)
would be of different types.  So we get rather grotty code.
But I don't think this is a common case, and if it was we could
doubtless improve it.

Meanwhile, the strategy is:
        * treat each SigPat coercion (always non-identity coercions)
                as a separate block
        * deal with the stuff inside, and then wrap a binding round
                the result to bind the new variable (gi, gb, etc)


************************************************************************
*                                                                      *
\subsection{Errors and contexts}
*                                                                      *
************************************************************************

Note [Existential check]
~~~~~~~~~~~~~~~~~~~~~~~~
Lazy patterns can't bind existentials.  They arise in two ways:
  * Let bindings      let { C a b = e } in b
  * Twiddle patterns  f ~(C a b) = e
The pe_lazy field of PatEnv says whether we are inside a lazy
pattern (perhaps deeply)

See also Note [Typechecking pattern bindings] in GHC.Tc.Gen.Bind
-}

maybeWrapPatCtxt :: SrcSpan -> Pat GhcRn -> (TcM a -> TcM b) -> TcM a -> TcM b
-- Not all patterns are worth pushing a context
maybeWrapPatCtxt span pat tcm thing_inside
  | not (worth_wrapping span pat) = tcm thing_inside
  | otherwise                = addErrCtxt (PatCtxt pat) $ tcm $ popErrCtxt thing_inside
                               -- Remember to pop before doing thing_inside
  where
   worth_wrapping _ (VarPat {}) = False
   worth_wrapping _ (ParPat {}) = False
   worth_wrapping _ (AsPat {})  = False
   worth_wrapping span _
      | isGeneratedSrcSpan span = False -- cf. T12957a
   worth_wrapping _  _          = True

-----------------------------------------------

-- | Check that a pattern isn't a GADT, or doesn't have existential variables,
-- in a situation in which that is not permitted (inside a lazy pattern, or
-- in arrow notation).
checkGADT :: ConLike
          -> [TyVar] -- ^ existentials
          -> [Type]  -- ^ argument types
          -> PatEnv
          -> TcM ()
checkGADT conlike ex_tvs arg_tys = \case
  PE { pe_ctxt = LetPat {} }
    -> return ()
  PE { pe_ctxt = LamPat (ArrowMatchCtxt {}) }
    | not $ isVanillaConLike conlike
    -- See Note [Arrows and patterns]
    -> failWithTc TcRnArrowProcGADTPattern
  PE { pe_lazy = True }
    | has_existentials
    -- See Note [Existential check]
    -> failWithTc TcRnLazyGADTPattern
  _ -> return ()
  where
    has_existentials :: Bool
    has_existentials = any (`elemVarSet` tyCoVarsOfTypes arg_tys) ex_tvs
