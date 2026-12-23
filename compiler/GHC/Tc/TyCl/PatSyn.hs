{-# LANGUAGE CPP #-}
{-# LANGUAGE TypeFamilies #-}

{-
(c) The University of Glasgow 2006
(c) The GRASP/AQUA Project, Glasgow University, 1992-1998

-}

-- | Typechecking pattern synonym declarations
module GHC.Tc.TyCl.PatSyn
   ( tcPatSynDecl
   , tcPatSynBuilderBind
   , patSynBuilderOcc
   )
where

import GHC.Prelude

import GHC.Hs

import GHC.Tc.Gen.Pat
import GHC.Core.DataCon (dataConUserTyVarGroups)
import GHC.Tc.Utils.Env
import GHC.Tc.Utils.TcMType
import GHC.Tc.Errors.Types
import GHC.Tc.Utils.Monad
import GHC.Tc.Zonk.TcType
import GHC.Tc.Gen.Sig ( TcPragEnv, emptyPragEnv, completeSigFromId, lookupPragEnv
                      , addInlinePrags, addInlinePragArity, splitPatSynLateItemsWith )
import GHC.Tc.Solver
import GHC.Tc.Utils.Unify
import GHC.Tc.Utils.TcType
import GHC.Tc.Types.Evidence
import GHC.Tc.Types.Origin
import GHC.Tc.Types.ErrCtxt( UserTypeCtxt(..) )
import GHC.Tc.Solver.Monad (runTcSEqualities)
import GHC.Tc.Solver.Rewrite (rewriteFamilyAxioms)
import GHC.Tc.TyCl.Build

import GHC.Core.Reduction (reductionReducedType)
import GHC.Core.Coercion ( Coercion, coercionType, mkCoVarCo )
import GHC.Core.DataCon ( DataCon, dataConGadtSourceCoercions_maybe )
import GHC.Core ( Expr(Coercion) )
import GHC.Core.Multiplicity
import GHC.Core.Type ( typeKind, isManyTy, mkTYPEapp, definitelyLiftedType )
import GHC.Core.TyCo.Subst( extendTvSubstWithClone )
import GHC.Core.Predicate
import GHC.Core.TyCo.Tidy

import GHC.Types.Name
import GHC.Types.Name.Reader
import GHC.Types.Name.Set
import GHC.Types.SrcLoc
import GHC.Core.PatSyn
import GHC.Core.TyCo.FVs (injectiveVarsOfType)
import GHC.Utils.Panic
import GHC.Utils.Outputable
import GHC.Data.FastString
import GHC.Types.Var
import GHC.Types.Var.Env( mkInScopeSetList, emptyTidyEnv )
import GHC.Types.Id
import GHC.Types.Id.Info( RecSelParent(..) )
import GHC.Tc.Gen.Bind
import GHC.Types.Basic
import GHC.Builtin.WiredIn.Types
import GHC.Types.Var.Set
import GHC.Tc.TyCl.Utils
import GHC.Core.ConLike
import GHC.Types.FieldLabel
import GHC.Rename.Env
import GHC.Rename.Utils (wrapGenSpan)
import GHC.Utils.Misc
import GHC.Driver.DynFlags ( getDynFlags, xopt_FieldSelectors )

import qualified GHC.LanguageExtensions as LangExt

import Data.Maybe( fromMaybe, isJust, mapMaybe )
import Control.Monad ( void, when, zipWithM, zipWithM_ )
import Data.List( partition, mapAccumL )
import Data.List.NonEmpty (NonEmpty, nonEmpty)

{-
************************************************************************
*                                                                      *
                    Type checking a pattern synonym
*                                                                      *
************************************************************************
-}

tcPatSynDecl :: LocatedA (PatSynBind GhcRn GhcRn)
             -> TcSigFun
             -> TcPragEnv -- See Note [Pragmas for pattern synonyms]
             -> TcM (LHsBinds GhcTc, TcGblEnv)
tcPatSynDecl (L loc psb@(PSB { psb_id = L _ name })) sig_fn prag_fn
  = setSrcSpanA loc $
    addErrCtxt (PatSynDeclCtxt name) $
    case sig_fn name of
      Nothing                   -> tcInferPatSynDecl psb prag_fn
      Just (TcPatSynSig patsig) -> tcCheckPatSynDecl psb patsig prag_fn
      _                         -> panic "tcPatSynDecl"

{- Note [Pattern synonym error recovery]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
If type inference for a pattern synonym fails, we can't continue with
the rest of tc_patsyn_finish, because we may get knock-on errors, or
even a crash.  E.g. from
   pattern What = True :: Maybe
we get a kind error; and we must stop right away (#15289).

We stop if there are /any/ unsolved constraints, not just insoluble
ones; because pattern synonyms are top-level things, we will never
solve them later if we can't solve them now.  And if we were to carry
on, tc_patsyn_finish does zonkTcTypeToType, which defaults any
unsolved unification variables to Any, which confuses the error
reporting no end (#15685).

So we use simplifyTop to completely solve the constraint, report
any errors, throw an exception.

Unlike for value bindings, we don't create a placeholder pattern
synonym binding in an attempt to recover from the error, as this placeholder
was occasionally the cause of strange follow-up errors to occur, as reported in #23467.
It seems rather difficult to come up with a satisfactory placeholder:

  - it would need to have the right number of arguments,
    with the appropriate field names (if any),
  - we could give each argument the type `forall a. a`; this would generally
    work OK in pattern occurrences of the PatSyn, but not so in expressions,
    e.g. "let x = Con y" would require (y :: forall a. a) which would cause
    confusing errors.

So, for now at least, we don't attempt to recover at all.
-}

tcInferPatSynDecl :: PatSynBind GhcRn GhcRn
                  -> TcPragEnv
                  -> TcM (LHsBinds GhcTc, TcGblEnv)
tcInferPatSynDecl (PSB { psb_ext = ext, psb_id = lname@(L _ name), psb_args = details
                       , psb_def = lpat, psb_dir = dir })
                  prag_fn
  = do { traceTc "tcInferPatSynDecl {" $ ppr name

       ; let (arg_names, is_infix) = collectPatSynArgInfo details
             invis_args = psb_invis_args ext
       ; case filter (`elemNameSet` invis_args) arg_names of
           (bad : _) -> setSrcSpan (nameSrcSpan bad) $
                        failWithTc (TcRnIllegalInvisibleTypePattern
                                      (mkInvisPatSynTyPat (noAnnSrcSpan (nameSrcSpan bad)) bad)
                                      InvisPatNoForall)
           []        -> return ()
       ; (tclvl, wanted, ((lpat', args), pat_ty))
            <- pushLevelAndCaptureConstraints      $
               tcInferPat FRRPatSynArg PatSynCtx lpat $
               mapM tcLookupPatSynArg arg_names

       ; let (ex_tvs, prov_groups) = tcCollectEx lpat'

             named_taus = (name, pat_ty) : map mk_named_tau args
             mk_named_tau arg
               = (getName arg, mkSpecForAllTys [(unmatchableDataConTy,tv) | tv <- ex_tvs] (varType arg))
               -- The mkSpecForAllTys is important (#14552), albeit
               -- slightly artificial (there is no variable with this funny type).
               -- We do not want to quantify over variable (alpha::k)
               -- that mention the existentially-bound type variables
               -- ex_tvs in its kind k.
               -- See Note [Type variables whose kind is captured]

       ; ((univ_tvs, req_dicts, ev_binds, _), residual)
               <- captureConstraints $
                  simplifyInfer TopLevel tclvl NoRestrictions [] named_taus wanted
       ; top_ev_binds <- checkNoErrs (simplifyTop residual)
       ; addTopEvBinds top_ev_binds $

    do { prov_dicts <- liftZonkM $ concat <$> traverse zonkPatSynEvidence prov_groups
       ; let filtered_prov_dicts = mkMinimalBySCs patSynEvidencePred prov_dicts
             -- Filtering: see Note [Remove redundant provided dicts]
             (prov_theta, prov_evs)
                 = unzip (mapMaybe mkProvEvidence filtered_prov_dicts)
             req_theta = map evVarPred req_dicts

       -- Report coercions that escape
       -- See Note [Coercions that escape]
       ; args <- liftZonkM $ mapM zonkId args
       ; let bad_arg (arg, ty) = fmap (\bad_cos -> (arg, bad_cos)) $
                                 nonEmpty $
                                 dVarSetElems $
                                 filterDVarSet isId (tyCoVarsOfTypeDSet ty)
             bad_args = mapMaybe bad_arg $
               [(arg, idType arg) | arg <- args] ++
               [(ev, patSynEvidencePred evidence) | evidence@(ev, _) <- prov_dicts]
       ; mapM_ dependentArgErr bad_args

       -- Report un-quantifiable type variables:
       -- see Note [Unquantified tyvars in a pattern synonym]
       ; dvs <- candidateQTyVarsOfTypes prov_theta
       ; let err_ctx tidy_env
               = do { (tidy_env2, theta) <- zonkTidyTcTypes tidy_env prov_theta
                    ; return ( tidy_env2, UninfTyCtx_ProvidedContext theta ) }
       ; doNotQuantifyTyVars dvs err_ctx

       ; traceTc "tcInferPatSynDecl }" $ (ppr name $$ ppr ex_tvs)
       ; rec_fields <- lookupConstructorFields $ noUserRdr name
       ; tc_patsyn_finish lname dir is_infix lpat' prag_fn
                          []
                          (mkTyVarBinders Inferred univ_tvs
                            , req_theta,  ev_binds, req_dicts)
                          (mkTyVarBinders Inferred ex_tvs
                            , mkTyVarTys ex_tvs, prov_theta, prov_evs)
                          (map nlHsVar args, map idType args)
                          pat_ty rec_fields } }

-- | Constructor evidence collected from a pattern before zonking.
data PatSynEvidenceGroup = PatSynEvidenceGroup (Maybe (DataCon, [Type])) [EvVar]

-- | A zonked Given and its source coercion, if the worker transported it.
type PatSynEvidence = (EvVar, Maybe Coercion)

zonkPatSynEvidence :: PatSynEvidenceGroup -> ZonkM [PatSynEvidence]
zonkPatSynEvidence (PatSynEvidenceGroup origin evs) = do
  evs' <- traverse zonkId evs
  case origin of
    Nothing -> return [(ev, Nothing) | ev <- evs']
    Just (con, source_tys) -> do
      tys' <- zonkTcTypes source_tys
      return $ case dataConGadtSourceCoercions_maybe con tys' evs' of
        Nothing -> [(ev, Nothing) | ev <- evs']
        Just cos -> zip evs' (map Just cos ++ repeat Nothing)

patSynEvidencePred :: PatSynEvidence -> PredType
patSynEvidencePred (ev, source_co) = maybe (evVarPred ev) coercionType source_co

mkProvEvidence :: PatSynEvidence -> Maybe (PredType, EvTerm)
-- See Note [Equality evidence in pattern synonyms]
mkProvEvidence evidence@(ev_id, source_co)
  | EqPred r ty1 ty2 <- classifyPredType pred
  , let k1 = typeKind ty1
        k2 = typeKind ty2
        is_homo = k1 `tcEqType` k2
        homo_tys   = [k1, ty1, ty2]
        hetero_tys = [k1, k2, ty1, ty2]
  = case r of
      ReprEq | is_homo
             -> Just ( mkClassPred coercibleClass homo_tys
                     , evDictApp   coercibleClass homo_tys eq_con_args )
             | otherwise -> Nothing
      NomEq  | is_homo
             -> Just ( mkClassPred eqClass homo_tys
                     , evDictApp   eqClass homo_tys eq_con_args )
             | otherwise
             -> Just ( mkClassPred heqClass hetero_tys
                     , evHEqDict hetero_tys (fromMaybe (mkCoVarCo ev_id) source_co) )

  | otherwise
  = Just (pred, EvExpr (evId ev_id))
  where
    pred = patSynEvidencePred evidence
    eq_con_args = [maybe (evId ev_id) Coercion source_co]

dependentArgErr :: (Id, NonEmpty CoVar) -> TcM ()
-- See Note [Coercions that escape]
dependentArgErr (arg, bad_cos)
  = failWithTc $  -- fail here: otherwise we get downstream errors
    TcRnPatSynEscapedCoercion arg bad_cos

{- Note [Type variables whose kind is captured]
~~-~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Consider
  data AST a = Sym [a]
  class Prj s where { prj :: [a] -> Maybe (s a) }
  pattern P x <= Sym (prj -> Just x)

Here we get a matcher with this type
  $mP :: forall s a. Prj s => AST a -> (s a -> r) -> r -> r

No problem.  But note that 's' is not fixed by the type of the
pattern (AST a), nor is it existentially bound.  It's really only
fixed by the type of the continuation.

#14552 showed that this can go wrong if the kind of 's' mentions
existentially bound variables.  We obviously can't make a type like
  $mP :: forall (s::k->*) a. Prj s => AST a -> (forall k. s a -> r)
                                   -> r -> r
But neither is 's' itself existentially bound, so the forall (s::k->*)
can't go in the inner forall either.  (What would the matcher apply
the continuation to?)

Solution: do not quantify over any unification variable whose kind
mentions the existentials.  We can conveniently do that by making the
"taus" passed to simplifyInfer look like
   forall ex_tvs. arg_ty

After that, Note [Naughty quantification candidates] in GHC.Tc.Utils.TcMType takes
over and errors.

Note [Remove redundant provided dicts]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Recall that
   HRefl :: forall k1 k2 (a1:k1) (a2:k2). (k1 ~ k2, a1 ~ a2)
                                       => a1 :~~: a2
(NB: technically the (k1~k2) existential dictionary is not necessary,
but it's there at the moment.)

Now consider (#14394):
   pattern Foo = HRefl
in a non-poly-kinded module.  We don't want to get
    pattern Foo :: () => (* ~ *, b ~ a) => a :~~: b
with that redundant (* ~ *).  We'd like to remove it; hence the call to
mkMinimalWithSCs.

Similarly consider
  data S a where { MkS :: Ord a => a -> S a }
  pattern Bam x y <- (MkS (x::a), MkS (y::a)))

The pattern (Bam x y) binds two (Ord a) dictionaries, but we only
need one.  Again mkMimimalWithSCs removes the redundant one.

Note [Equality evidence in pattern synonyms]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Consider
  data X a where
     MkX :: Eq a => [a] -> X (Maybe a)
  pattern P x = MkG x

Then there is a danger that GHC will infer
  P :: forall a.  () =>
       forall b. (a ~# Maybe b, Eq b) => [b] -> X a

The 'builder' for P, which is called in user-code, will then
have type
  $bP :: forall a b. (a ~# Maybe b, Eq b) => [b] -> X a

and that is bad because (a ~# Maybe b) is not a predicate type
(see Note [Types for coercions, predicates, and evidence] in GHC.Core.Predicate
and is not implicitly instantiated.

So in mkProvEvidence we lift (a ~# b) to (a ~ b).  Tiresome, and
marginally less efficient, if the builder/matcher are not inlined.

A GADT worker can bind a kind proof before a transported index proof.
Recover the source equality before checking the inferred signature for
escaping coercions. The boxed evidence still uses both local proofs.
See Note [Kind evidence in GADT workers] in GHC.Core.DataCon.

See also Note [Lift equality constraints when quantifying] in GHC.Tc.Solver

Note [Coercions that escape]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#14507 showed an example where the inferred type of the matcher
for the pattern synonym was something like
   $mSO :: forall (r :: TYPE rep) kk (a :: k).
           TypeRep k a
           -> ((Bool ~ k) => TypeRep Bool (a |> co_a2sv) -> r)
           -> (Void# -> r)
           -> r

What is that co_a2sv :: Bool ~# *??  It was bound (via a superclass
selection) by the pattern being matched; and indeed it is implicit in
the context (Bool ~ k).  You could imagine trying to extract it like
this:
   $mSO :: forall (r :: TYPE rep) kk (a :: k).
           TypeRep k a
           -> ( co :: ((Bool :: *) ~ (k :: *)) =>
                  let co_a2sv = sc_sel co
                  in TypeRep Bool (a |> co_a2sv) -> r)
           -> (Void# -> r)
           -> r

But we simply don't allow that in types.  Maybe one day but not now.

How to detect this situation?  We just look for free coercion variables
in the types of any of the arguments to the matcher.  The error message
is not very helpful, but at least we don't get a Lint error.

Note [Unquantified tyvars in a pattern synonym]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Consider (#21479)

   data T a where MkT :: Int -> T Char   -- A GADT
   foo :: forall b. Bool -> T b          -- Somewhat strange type

   pattern T1 <- (foo -> MkT)

In the view pattern, foo is instantiated, let's say b :-> b0
where b0 is a unification variable.  Then matching the GADT
MkT will add the "provided" constraint b0~Char, so we might infer
   pattern T1 :: () => (b0~Char) => Int -> Bool

Nothing constrains that `b0`. We don't want to quantify over it.
We don't want to to zonk to Any (we don't like Any showing up in
user-visible types).  So we want to error here. See
Note [Error on unconstrained meta-variables] in GHC.Tc.Utils.TcMType

Hence the call to doNotQuantifyTyVars here.
-}

tcCheckPatSynDecl :: PatSynBind GhcRn GhcRn
                  -> TcPatSynSig
                  -> TcPragEnv
                  -> TcM (LHsBinds GhcTc, TcGblEnv)
tcCheckPatSynDecl psb@PSB{ psb_ext = ext, psb_id = lname@(L _ name), psb_args = details
                         , psb_def = lpat, psb_dir = dir }
                  PatSig{ patsig_implicit_bndrs = implicit_bndrs
                        , patsig_univ_bndrs = explicit_univ_bndrs, patsig_req  = req_theta
                        , patsig_ex_bndrs   = explicit_ex_bndrs,   patsig_prov = early_prov_theta
                        , patsig_late_items = init_late_items
                        , patsig_hs_body_ty = hs_body_ty
                        , patsig_body_ty    = init_body_ty }
                  prag_fn
  = do { traceTc "tcCheckPatSynDecl" $
         vcat [ ppr implicit_bndrs, ppr explicit_univ_bndrs, ppr req_theta
              , ppr explicit_ex_bndrs, ppr early_prov_theta, ppr init_body_ty ]

       ; let (all_arg_names, is_infix) = collectPatSynArgInfo details
             invis_args = psb_invis_args ext
             is_invis_arg n = n `elemNameSet` invis_args
             vis_arg_names = filter (not . is_invis_arg) all_arg_names
             is_rec = case details of
                        RecCon {} -> True
                        _         -> False
             n_vis_univ = count isVisibleForAllTyBinder explicit_univ_bndrs
             n_vis_ex   = count isVisibleForAllTyBinder explicit_ex_bndrs
             init_late_tvs = concat [ tvs | TcPatSynLateForAll tvs <- init_late_items ]
             n_vis_ty   = n_vis_univ + n_vis_ex + count isVisibleForAllTyBinder init_late_tvs

       -- See Note [Visible forall in pattern synonyms]
       ; when (n_vis_ty > 0) $ do
           { checkTc (not is_infix && not is_rec) $
               TcRnPatSynVisForAllNonPrefix name is_rec
           ; checkTc (length vis_arg_names >= n_vis_ty) $
               TcRnPatSynMissingVisTyArg name n_vis_ty (length vis_arg_names) }

       ; let (early_univ_names, rest_names) = splitAt n_vis_univ vis_arg_names
             (early_ex_names,   tail_names) = splitAt n_vis_ex   rest_names
       ; (late_vis_pairs, arg_names) <- split_late_names init_late_items tail_names
       ; let decl_arity = length arg_names

       ; (late_items, sig_body_ty, mas, arg_tys, pat_ty) <-
           case tcSplitFunTysN decl_arity init_body_ty of
             Right (mas, arg_tys, pat_ty) ->
               return (init_late_items, init_body_ty, mas, arg_tys, pat_ty)
             Left missing
               | null init_late_items
               , let raw_late = takeWhile (\(pos, _) -> pos < decl_arity)
                                  (fst (patSynLateItemsUnconditional hs_body_ty))
               , not (null raw_late) -> do
                   (extra_items, body_ty') <- splitPatSynLateItemsWith name raw_late init_body_ty
                   case tcSplitFunTysN decl_arity body_ty' of
                     Right (mas, arg_tys, pat_ty) -> do
                       mapM_ (\(Scaled _ arg_ty) ->
                                checkTypeHasFixedRuntimeRep FixedRuntimeRepPatSynSigArg arg_ty)
                             arg_tys
                       checkTypeHasFixedRuntimeRep FixedRuntimeRepPatSynSigRes pat_ty
                       return (extra_items, body_ty', mas, arg_tys, pat_ty)
                     Left missing' -> wrongNumberOfParmsErr name (length vis_arg_names) missing'
             Left missing -> wrongNumberOfParmsErr name (length vis_arg_names) missing

       ; when (not (null late_items)) $
           checkTc (not is_rec) $
             TcRnPatSynVisForAllNonPrefix name True

       -- Check only declaration arrows. The scrutinee can itself be a function.
       -- Pattern-synonym workers use U. Do not default unknown metadata.
       -- Reduce family axioms with the solver reduction-depth limit.
       ; setSrcSpan (getLocA lname) $ mapM_
           (\ma -> do { loc <- getCtLocM PatCheckOrigin Nothing
                      ; redn <- runTcSEqualities (rewriteFamilyAxioms loc ma)
                      ; let normalized = reductionReducedType redn
                      ; checkTc (normalized `tcEqType` unmatchableDataConTy) $
                          TcRnPatSynUnsupportedMatchability name normalized })
           mas

       -- Complain about:  pattern P :: () => forall x. x -> P x
       -- The existential 'x' should not appear in the result type
       -- Can't check this until we know P's arity (decl_arity above)
       ; let bad_tvs = filter (`elemVarSet` tyCoVarsOfType pat_ty) $ binderVars explicit_ex_bndrs
       ; checkTc (null bad_tvs) $ TcRnPatSynExistentialInResult name pat_ty bad_tvs

       -- Partition late type binders into late universals (those occurring in
       -- the result or its kinds) and late existentials (those absent from the
       -- result). Late universals must be determined by the result without
       -- mentioning existential variables in their kinds.
       ; let late_all_tvs = concat [ tvs | TcPatSynLateForAll tvs <- late_items ]
             res_fvs      = closeOverKinds (tyCoVarsOfType pat_ty)
             determined   = injectiveVarsOfType False pat_ty
             is_late_univ bndr = binderVar bndr `elemVarSet` res_fvs
             (late_univ_bndrs, late_ex_bndrs) = partition is_late_univ late_all_tvs
             ex_set = mkVarSet (binderVars explicit_ex_bndrs ++ binderVars late_ex_bndrs)
             ambiguous = [ tv | bndr <- late_univ_bndrs
                              , let tv = binderVar bndr
                              , not (tv `elemVarSet` determined)
                                || not (isEmptyVarSet (tyCoVarsOfType (tyVarKind tv) `intersectVarSet` ex_set)) ]
       ; checkTc (null ambiguous) $ TcRnPatSynInterleavedVisForAll name sig_body_ty $
           text "The result must determine these late binders without existential variables:"
             <+> pprWithCommas ppr ambiguous

       ; let late_prov_theta = concat [ preds | TcPatSynLateContext preds <- late_items ]
             prov_theta      = early_prov_theta ++ late_prov_theta
             late_steps      = build_late_steps is_late_univ late_items
             late_univ_names = [ nm | (tv, nm) <- late_vis_pairs, tv `elemVarSet` res_fvs ]
             late_ex_names   = [ nm | (tv, nm) <- late_vis_pairs, not (tv `elemVarSet` res_fvs) ]
             vis_univ_names  = early_univ_names ++ late_univ_names
             vis_ex_names    = early_ex_names   ++ late_ex_names

         -- See Note [The pattern-synonym signature splitting rule] in GHC.Tc.Gen.Sig
       ; let univ_fvs = closeOverKinds $
                        (tyCoVarsOfTypes (pat_ty : req_theta)
                           `extendVarSetList` binderVars (explicit_univ_bndrs ++ late_univ_bndrs))
             (extra_univ, extra_ex) = partition ((`elemVarSet` univ_fvs) . binderVar) implicit_bndrs
             univ_bndrs = tyVarSpecToBinders extra_univ ++ explicit_univ_bndrs ++ late_univ_bndrs
             ex_bndrs   = tyVarSpecToBinders extra_ex   ++ explicit_ex_bndrs   ++ late_ex_bndrs
             univ_tvs   = binderVars univ_bndrs
             ex_tvs     = binderVars ex_bndrs

         -- Pattern synonyms currently cannot be linear (#18806)
       ; checkTc (all (isManyTy . scaledMult) arg_tys) $
           TcRnLinearPatSyn sig_body_ty

       ; skol_info <- mkSkolemInfo (SigSkol (PatSynCtxt name) pat_ty [])
                         -- The type here is a bit bogus, but we do not print
                         -- the type for PatSynCtxt, so it doesn't matter
                         -- See Note [Skolem info for pattern synonyms] in "GHC.Tc.Types.Origin"

         -- Skolemise the quantified type variables. This is necessary
         -- in order to check the actual pattern type against the
         -- expected type. Even though the tyvars in the type are
         -- already skolems, this step changes their TcLevels,
         -- avoiding level-check errors when unifying.
       ; (skol_subst0, skol_univ_bndrs) <- skolemiseTvBndrsX skol_info emptySubst univ_bndrs
       ; (skol_subst, skol_ex_bndrs)    <- skolemiseTvBndrsX skol_info skol_subst0   ex_bndrs
       ; let skol_univ_tvs           = binderVars skol_univ_bndrs
             skol_ex_tvs             = binderVars skol_ex_bndrs
             skol_explicit_univ_bndrs = take (length explicit_univ_bndrs) (drop (length extra_univ) skol_univ_bndrs)
             skol_vis_univ_tvs       = [tv | Bndr tv vis <- skol_univ_bndrs, isVisibleForAllTyFlag vis]
             skol_req_theta          = substTheta skol_subst0 req_theta
             skol_prov_theta         = substTheta skol_subst  prov_theta
             skol_arg_tys            = substTys   skol_subst  (map scaledThing arg_tys)
             skol_pat_ty             = substTy    skol_subst  pat_ty

       ; invis_univ_pairs <- match_univ_lhs is_invis_arg all_arg_names skol_explicit_univ_bndrs

       ; let univ_tv_prs     = [ (getName orig_univ_tv, skol_univ_tv)
                               | (orig_univ_tv, skol_univ_tv) <- univ_tvs `zip` skol_univ_tvs ]
                            ++ [ (lhs_name, skol_tv)
                               | (lhs_name, skol_tv) <- invis_univ_pairs ++ (vis_univ_names `zip` skol_vis_univ_tvs)
                               , not (isWildPatSynArgName lhs_name) ]

       -- Right!  Let's check the pattern against the signature
       -- See Note [Checking against a pattern signature]
       ; req_dicts <- newEvVars skol_req_theta
       ; (tclvl, wanted, (lpat', (ex_tvs', prov_dicts, args'))) <-
           assertPpr (equalLength arg_names arg_tys) (ppr name $$ ppr arg_names $$ ppr arg_tys) $
           pushLevelAndCaptureConstraints   $
           tcExtendLexicalGivens req_dicts   $
           tcExtendNameTyVarEnv univ_tv_prs $
           tcCheckPat PatSynCtx lpat (unrestricted skol_pat_ty)   $
           do { let in_scope    = mkInScopeSetList skol_univ_tvs
                    empty_subst = mkEmptySubst in_scope
              ; (inst_subst, ex_tvs') <- mapAccumLM newMetaTyVarX empty_subst skol_ex_tvs
                    -- newMetaTyVarX: see the "Existential type variables"
                    -- part of Note [Checking against a pattern signature]
              ; let vis_ex_tvs' = [ tv'
                                  | (Bndr _ vis, tv') <- zip skol_ex_bndrs ex_tvs'
                                  , isVisibleForAllTyFlag vis ]
              ; traceTc "tcpatsyn1" (vcat [ ppr v <+> dcolon <+> ppr (tyVarKind v) | v <- ex_tvs])
              ; traceTc "tcpatsyn2" (vcat [ ppr v <+> dcolon <+> ppr (tyVarKind v) | v <- ex_tvs'])
              ; mapM_ (\(lhs_name, skol_tv) -> tc_vis_ty_arg True lhs_name skol_tv) invis_univ_pairs
              ; zipWithM_ (tc_vis_ty_arg True)  vis_univ_names skol_vis_univ_tvs
              ; zipWithM_ (tc_vis_ty_arg False) vis_ex_names   vis_ex_tvs'
              ; let prov_theta' = substTheta inst_subst skol_prov_theta
                  -- Add univ_tvs to the in_scope set to
                  -- satisfy the substitution invariant. There's no need to
                  -- add 'ex_tvs' as they are already in the domain of the
                  -- substitution.
                  -- See also Note [The substitution invariant] in GHC.Core.TyCo.Subst.
              ; prov_dicts <- mapM (emitWanted (ProvCtxtOrigin psb)) prov_theta'
              ; args'      <- zipWithM (tc_arg inst_subst) arg_names
                                       skol_arg_tys
              ; return (ex_tvs', prov_dicts, args') }

       ; (implics, ev_binds) <- buildImplicationFor tclvl (getSkolemInfo skol_info) skol_univ_tvs
                                                    req_dicts wanted

       -- Solve the constraints now, because we are about to make a PatSyn,
       -- which should not contain unification variables and the like (#10997)
       ; simplifyTopImplic implics

       -- ToDo: in the bidirectional case, check that the ex_tvs' are all distinct
       -- Otherwise we may get a type error when typechecking the builder,
       -- when that should be impossible

       ; traceTc "tcCheckPatSynDecl }" $ ppr name

       ; rec_fields <- lookupConstructorFields $ noUserRdr name
       ; tc_patsyn_finish lname dir is_infix lpat' prag_fn
                          late_steps
                          (skol_univ_bndrs, skol_req_theta, ev_binds, req_dicts)
                          (skol_ex_bndrs, mkTyVarTys ex_tvs', skol_prov_theta, prov_dicts)
                          (args', skol_arg_tys)
                          skol_pat_ty rec_fields }
  where
    split_late_names :: [TcPatSynLateItem] -> [Name] -> TcM ([(TyVar, Name)], [Name])
    split_late_names [] ns = pure ([], ns)
    split_late_names (TcPatSynLateVal n : later) ns
      | (values, suffix) <- splitAt n ns
      , length values == n = do
          (type_pairs, value_names) <- split_late_names later suffix
          pure (type_pairs, values ++ value_names)
      | otherwise = failWithTc $ TcRnPatSynInterleavedVisForAll name init_body_ty $
          text "The left-hand side must include every argument before and at a late binder group."
    split_late_names (TcPatSynLateForAll group : later) ns
      | let vis_tvs = [ tv | Bndr tv vis <- group, isVisibleForAllTyFlag vis ]
      , (types, suffix) <- splitAt (length vis_tvs) ns
      , length types == length vis_tvs = do
          (type_pairs, value_names) <- split_late_names later suffix
          pure (zip vis_tvs types ++ type_pairs, value_names)
      | otherwise = failWithTc $ TcRnPatSynInterleavedVisForAll name init_body_ty $
          text "The left-hand side must include every argument before and at a late binder group."
    split_late_names (TcPatSynLateContext _ : later) ns = split_late_names later ns

    build_late_steps :: (TyVarBinder -> Bool) -> [TcPatSynLateItem] -> [PatSynLateStep]
    build_late_steps is_univ = concatMap step
      where
        step (TcPatSynLateVal n)        = [PatSynLateVal n | n > 0]
        step (TcPatSynLateContext ps)   = [PatSynLateProv (length ps) | not (null ps)]
        step (TcPatSynLateForAll bndrs) = group_runs bndrs

        group_runs [] = []
        group_runs (b : bs) =
          let u = is_univ b
              (same, rest) = span ((== u) . is_univ) bs
              k = 1 + length same
              here = if u then PatSynLateUniv k else PatSynLateEx k
          in here : group_runs rest

    -- Match invisible universal @a binders on the LHS against specified
    -- invisible universal binders in signature order.
    match_univ_lhs :: (Name -> Bool) -> [Name] -> [TcTyVarBinder] -> TcM [(Name, TcTyVar)]
    match_univ_lhs _ [] _ = return []
    match_univ_lhs is_invis (n : ns) bndrs
      | is_invis n
      = case dropWhile (\b -> not (isVisibleForAllTyBinder b)
                           && not (isSpecifiedForAllTyFlag (binderFlag b))) bndrs of
          (Bndr tv (Invisible SpecifiedSpec) : rest) ->
            ((n, tv) :) <$> match_univ_lhs is_invis ns rest
          _ -> setSrcSpan (nameSrcSpan n) $
               failWithTc (TcRnIllegalInvisibleTypePattern
                             (mkInvisPatSynTyPat (noAnnSrcSpan (nameSrcSpan n)) n)
                             InvisPatNoForall)
      | otherwise
      = case dropWhile (not . isVisibleForAllTyBinder) bndrs of
          (Bndr _ Required : rest) -> match_univ_lhs is_invis ns rest
          _ -> case filter is_invis ns of
                 (bad : _) -> setSrcSpan (nameSrcSpan bad) $
                              failWithTc (TcRnIllegalInvisibleTypePattern
                                            (mkInvisPatSynTyPat (noAnnSrcSpan (nameSrcSpan bad)) bad)
                                            InvisPatNoForall)
                 []        -> return []

    tc_vis_ty_arg :: Bool -> Name -> TcTyVar -> TcM ()
    tc_vis_ty_arg is_univ lhs_name expected_tv
      | isWildPatSynArgName lhs_name
      = return ()
      | otherwise
      = setSrcSpan (nameSrcSpan lhs_name) $
        do { mb_lcl <- tcLookupLcl_maybe lhs_name
           ; case mb_lcl of
               Just (ATyVar _ bound_tv) ->
                 void $ unifyType Nothing (mkTyVarTy bound_tv) (mkTyVarTy expected_tv)
               Just (ATcId {}) ->
                 failWithTc (TcRnPatSynVisTyArgBoundAsTerm name lhs_name)
               Just (AGlobal (AnId {})) ->
                 failWithTc (TcRnPatSynVisTyArgBoundAsTerm name lhs_name)
               Just _
                 | is_univ   -> return ()
                 | otherwise -> pprPanic "tc_vis_ty_arg" (ppr lhs_name)
               Nothing
                 | is_univ   -> return ()
                 | otherwise ->
                     failWithTc $ TcRnPatSynInterleavedVisForAll name init_body_ty $
                       text "Late existential type argument is not bound by the pattern:"
                         <+> quotes (ppr lhs_name) }

    tc_arg :: Subst -> Name -> Type -> TcM (LHsExpr GhcTc)
     -- Look up the variable actually bound by lpat
     -- and check that it has the expected type
    tc_arg subst arg_name arg_ty
      = setSrcSpan (nameSrcSpan arg_name) $
           -- Set the SrcSpan to be the binding site of the Id (#18856)
           -- e.g.  pattern P :: Int -> Maybe (Int,Bool)
           --       pattern P x = Just (x,True)
           -- Before unifying x's actual type with its expected type, in tc_arg, set
           -- location to x's binding site in lpat, namely the 'x' in Just (x,True).
           -- Else the error message location is wherever tcCheckPat finished,
           -- namely the right-hand corner of the pattern
        do { arg_id <- tcLookupPatSynArg arg_name
           ; wrap <- tcSubTypeSigma (OccurrenceOf (idName arg_id))
                                    GenSigCtxt
                                    (idType arg_id)
                                    (substTy subst arg_ty)
                -- Why do we need tcSubType here?
                -- See Note [Pattern synonyms and higher rank types]
           ; return (mkLHsWrap wrap $ nlHsVar arg_id) }

skolemiseTvBndrsX :: SkolemInfo -> Subst -> [VarBndr TyVar flag]
                  -> TcM (Subst, [VarBndr TcTyVar flag])
-- Make new TcTyVars, all skolems with levels, but do not clone
-- The level is one level deeper than the current level
-- See Note [Skolemising when checking a pattern synonym]
skolemiseTvBndrsX skol_info orig_subst tvs
  = do { tc_lvl <- getTcLevel
       ; let pushed_lvl = pushTcLevel tc_lvl
             details    = SkolemTv skol_info pushed_lvl False

             mk_skol_tv_x :: Subst -> VarBndr TyVar flag
                          -> (Subst, VarBndr TcTyVar flag)
             mk_skol_tv_x subst (Bndr tv flag)
               = (subst', Bndr new_tv flag)
               where
                 new_kind = substTyUnchecked subst (tyVarKind tv)
                 new_tv   = mkTcTyVar (tyVarName tv) new_kind details
                 subst'   = extendTvSubstWithClone subst tv new_tv

       ; return (mapAccumL mk_skol_tv_x orig_subst tvs) }

{- Note [Visible forall in pattern synonyms]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A pattern synonym signature can use visible `forall a ->` binders in both its
universal quantifier group and its existential quantifier group. Each group
can mix invisible binders (`forall a.`) and visible binders (`forall a ->`).
It can also place binders and provided contexts after value arguments. A late
binder that appears in the result type (or its kinds) is a late universal and
must be determined by the result without existential variables in its kind. A
late binder absent from the result is a late existential. A context after a
value arrow is a late provided context. GHC.Tc.Gen.Sig removes the late groups
and contexts from the value spine and records their source order. The two
leading contexts keep their existing interpretation.

The left-hand side of a pattern synonym with visible binders must use prefix
syntax and list the visible type and value parameters in signature order:

  pattern P :: forall a -> a -> T a
  pattern P a y = MkT a y

A visible type parameter on the left-hand side can be a variable `a`, an
explicit type binder `(type a)`, or a wildcard `_` (or `(type _)`). Invisible
universal binders `@a` (or `@_`) may also appear in signature order among the
universal binders (for example `pattern Q @a b p = MkU @a b p`). The renamer
records the invisible `@a` names in `psb_invis_args` so `tcCheckPatSynDecl`
and `tcPatSynBuilderBind` distinguish them from visible type parameters.

Visible universal parameters and invisible `@a` parameters do not need to
appear in the RHS pattern. The renamer pre-binds them in
`GHC.Rename.Bind.rnPatSynBind` so they stay in scope if the RHS pattern does
not re-bind them, and `tcCheckPatSynDecl` binds them to the universal skolems
before checking the RHS pattern. Visible existential parameters must be bound
by the RHS pattern (either as a term-namespace type pattern or via a pattern
signature / invisible type application) unless written as `_`, and
`tcCheckPatSynDecl` unifies them with the existential meta-variables.

In Core, the matcher keeps all binders invisible (`Specified`), because only
the type checker constructs matcher calls. The builder carries the user-visible
type with `Required` binders and is checked via `tcPolyCheck`, which inserts
the Core visibility casts automatically.
The matcher quantifies over the late universals with its other universals and
over the late existentials and late provided contexts in its continuation.
Each step in psLateSteps gives the source order of value arguments, late
universal binders, late existential binders, and late provided contexts. Match
patterns and introduce late provided constraints in the recorded order via
tcOrderedConArgs and cpt_ordered_binds. The builder, interface, Haddock, and
reified signature also use psLateSteps.

Note [Skolemising when checking a pattern synonym]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Consider
   pattern P1 :: forall a. a -> Maybe a
   pattern P1 x <- Just x where
      P1 x = Just (x :: a)

The scoped type variable 'a' scopes over the builder RHS, Just (x::a).
But the builder RHS is typechecked much later in tcPatSynBuilderBind,
and gets its scoped type variables from the type of the builder_id.
The easiest way to achieve this is not to clone when skolemising.

Hence a special-purpose skolemiseTvBndrX here, similar to
GHC.Tc.Utils.Instantiate.tcInstSkolTyVarsX except that the latter
does cloning.

Note [Pattern synonyms and higher rank types]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Consider
  data T = MkT (forall a. a->a)

  pattern P :: (Int -> Int) -> T
  pattern P x <- MkT x

This should work.  But in the matcher we must match against MkT, and then
instantiate its argument 'x', to get a function of type (Int -> Int).
Equality is not enough!  #13752 was an example.


Note [The pattern-synonym signature splitting rule]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Given a pattern signature, we must split
     the kind-generalised variables, and
     the implicitly-bound variables
into universal and existential.  The rule is this
(see discussion on #11224):

     The universal tyvars are the ones mentioned in
          - univ_tvs: the user-specified (forall'd) universals
          - req_theta
          - res_ty
     The existential tyvars are all the rest

For example

   pattern P :: () => b -> T a
   pattern P x = ...

Here 'a' is universal, and 'b' is existential.  But there is a wrinkle:
how do we split the arg_tys from req_ty?  Consider

   pattern Q :: () => b -> S c -> T a
   pattern Q x = ...

This is an odd example because Q has only one syntactic argument, and
so presumably is defined by a view pattern matching a function.  But
it can happen (#11977, #12108).

We don't know Q's arity from the pattern signature, so we have to wait
until we see the pattern declaration itself before deciding res_ty is,
and hence which variables are existential and which are universal.

And that in turn is why TcPatSynSig has a separate field,
patsig_implicit_bndrs, to capture the implicitly bound type variables,
because we don't yet know how to split them up.

It's a slight compromise, because it means we don't really know the
pattern synonym's real signature until we see its declaration.  So,
for example, in hs-boot file, we may need to think what to do...
(eg don't have any implicitly-bound variables).


Note [Checking against a pattern signature]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
When checking the actual supplied pattern against the pattern synonym
signature, we need to be quite careful.

----- Provided constraints
Example

    data T a where
      MkT :: Ord a => a -> T a

    pattern P :: () => Eq a => a -> [T a]
    pattern P x = [MkT x]

We must check that the (Eq a) that P claims to bind (and to
make available to matches against P), is derivable from the
actual pattern.  For example:
    f (P (x::a)) = ...here (Eq a) should be available...
And yes, (Eq a) is derivable from the (Ord a) bound by P's rhs.

----- Existential type variables
Unusually, we instantiate the existential tyvars of the pattern with
*meta* type variables.  For example

    data S where
      MkS :: Eq a => [a] -> S

    pattern P :: () => Eq x => x -> S
    pattern P x <- MkS x

The pattern synonym conceals from its client the fact that MkS has a
list inside it.  The client just thinks it's a type 'x'.  So we must
unify x := [a] during type checking, and then use the instantiating type
[a] (called ex_tys) when building the matcher.  In this case we'll get

   $mP :: S -> (forall x. Ex x => x -> r) -> r -> r
   $mP x k = case x of
               MkS a (d:Eq a) (ys:[a]) -> let dl :: Eq [a]
                                              dl = $dfunEqList d
                                          in k [a] dl ys

All this applies when type-checking the /matching/ side of
a pattern synonym.  What about the /building/ side?

* For Unidirectional, there is no builder

* For ExplicitBidirectional, the builder is completely separate
  code, typechecked in tcPatSynBuilderBind

* For ImplicitBidirectional, the builder is still typechecked in
  tcPatSynBuilderBind, by converting the pattern to an expression and
  typechecking it.

  At one point, for ImplicitBidirectional I used TyVarTvs (instead of
  TauTvs) in tcCheckPatSynDecl.  But (a) strengthening the check here
  is redundant since tcPatSynBuilderBind does the job, (b) it was
  still incomplete (TyVarTvs can unify with each other), and (c) it
  didn't even work (#13441 was accepted with
  ExplicitBidirectional, but rejected if expressed in
  ImplicitBidirectional form.  Conclusion: trying to be too clever is
  a bad idea.
-}

collectPatSynArgInfo :: HsPatSynDetails GhcRn
                     -> ([Name], Bool)
collectPatSynArgInfo details =
  case details of
    PrefixCon _ names      -> (map unLoc names, False)
    InfixCon _ name1 name2 -> (map unLoc [name1, name2], True)
    RecCon _ names         -> (map (unLoc . recordPatSynPatVar) names, False)

-- | Look up the 'Id' bound by the pattern for a declared argument of a pattern
-- synonym. With @RequiredTypeArguments@ the argument may turn out to be a type
-- variable, e.g. @pattern P x = MkT x@ where the argument of @MkT@ is a required
-- type argument; then we report an illegal term-level use of @x@ (#27586).
tcLookupPatSynArg :: Name -> TcM Id
tcLookupPatSynArg arg_name
  = do { thing <- tcLookup arg_name
       ; case thing of
           ATcId { tct_id = id } -> return id
           AGlobal (AnId id)     -> return id
           ATyVar {}             -> failIllegalTyVar (noUserRdr arg_name)
           _                     -> pprPanic "tcLookupPatSynArg" (ppr arg_name) }

wrongNumberOfParmsErr :: Name -> Arity -> Arity -> TcM a
wrongNumberOfParmsErr name decl_arity missing
  = failWithTc $ TcRnPatSynArityMismatch name decl_arity missing

-------------------------
-- Shared by both tcInferPatSyn and tcCheckPatSyn
tc_patsyn_finish :: LocatedN Name   -- ^ PatSyn Name
                 -> HsPatSynDir GhcRn -- ^ PatSyn type (Uni/Bidir/ExplicitBidir)
                 -> Bool              -- ^ Whether infix
                 -> LPat GhcTc        -- ^ Pattern of the PatSyn
                 -> TcPragEnv
                 -> [PatSynLateStep]  -- ^ Source-order steps for interleaved late groups
                 -> ([TcTyVarBinder], [PredType], TcEvBinds, [EvVar])
                 -> ([TcTyVarBinder], [TcType], [PredType], [EvTerm])
                 -> ([LHsExpr GhcTc], [TcTypeFRR])
                   -- ^ Pattern arguments and types.
                   -- These must have a syntactically fixed RuntimeRep as per
                   -- Note [Fixed RuntimeRep] in GHC.Tc.Utils.Concrete.
                 -> TcType            -- ^ Pattern type
                 -> [FieldLabel]      -- ^ Selector names
                 -- ^ Whether fields, empty if not record PatSyn
                 -> TcM (LHsBinds GhcTc, TcGblEnv)
tc_patsyn_finish lname dir is_infix lpat' prag_fn late_steps
                 (univ_tvs, req_theta, req_ev_binds, req_dicts)
                 (ex_tvs,   ex_tys,    prov_theta,   prov_dicts)
                 (args, arg_tys)
                 pat_ty field_labels
  = do { -- Don't do a final zonk-to-type yet, as the pattern synonym may still
         -- contain unfilled metavariables.
         -- See Note [Metavariables in pattern synonyms].

         -- We still need to zonk, however, in order for instantiation to work
         -- correctly. If we don't zonk, we are at risk of quantifying
         -- 'alpha -> beta' to 'forall a. a -> beta' even though 'beta := alpha'.
       ; (univ_tvs, req_theta, ex_tvs, prov_theta, arg_tys, pat_ty) <-
         liftZonkM $
         do { univ_tvs'   <- traverse zonkInvisTVBinder univ_tvs
            ; req_theta'  <- zonkTcTypes req_theta
            ; ex_tvs'     <- traverse zonkInvisTVBinder ex_tvs
            ; prov_theta' <- zonkTcTypes prov_theta
            ; pat_ty'     <- zonkTcType   pat_ty
            ; arg_tys'    <- zonkTcTypes arg_tys

            ; let (env1, univ_tvs) = tidyForAllTyBinders emptyTidyEnv univ_tvs'
                  req_theta  = tidyTypes env1 req_theta'
                  (env2, ex_tvs)   = tidyForAllTyBinders env1 ex_tvs'
                  prov_theta = tidyTypes env2 prov_theta'
                  arg_tys    = tidyTypes env2 arg_tys'
                  pat_ty     = tidyType  env2 pat_ty'

            ; return (univ_tvs, req_theta,
                       ex_tvs, prov_theta, arg_tys, pat_ty) }

       ; traceTc "tc_patsyn_finish {" $
           ppr (unLoc lname) $$ ppr (unLoc lpat') $$
           ppr (univ_tvs, req_theta, req_ev_binds, req_dicts) $$
           ppr (ex_tvs, prov_theta, prov_dicts) $$
           ppr args $$
           ppr arg_tys $$
           ppr pat_ty

       -- Make the 'matcher'
       ; (matcher, matcher_bind) <- tcPatSynMatcher lname lpat' prag_fn
                                         (binderVars univ_tvs, req_theta, req_ev_binds, req_dicts)
                                         (binderVars ex_tvs, ex_tys, prov_theta, prov_dicts)
                                         (args, arg_tys)
                                         pat_ty

       -- Make the 'builder'
       ; builder <- mkPatSynBuilder dir lname
                                    late_steps
                                    univ_tvs req_theta
                                    ex_tvs   prov_theta
                                    arg_tys pat_ty

       -- Make the PatSyn itself
       ; let patSyn = mkPatSyn (unLoc lname) is_infix late_steps
                        (univ_tvs, req_theta)
                        (ex_tvs, prov_theta)
                        arg_tys
                        pat_ty
                        matcher builder
                        field_labels

       -- Selectors
       ; has_sel <- xopt_FieldSelectors <$> getDynFlags
       ; let rn_rec_sel_binds = mkPatSynRecSelBinds patSyn (patSynFieldLabels patSyn) has_sel
             tything = AConLike (PatSynCon patSyn)
       ; tcg_env <- tcExtendGlobalEnv [tything] $
                    tcRecSelBinds rn_rec_sel_binds

       ; traceTc "tc_patsyn_finish }" empty
       ; return (matcher_bind, tcg_env) }

{- Note [Metavariables in pattern synonyms]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Unlike data constructors, the types of pattern synonyms are allowed to contain
metavariables, because of view patterns. Example (from ticket #26465):

  f :: Eq a => a -> Maybe a
  f = ...

  g = f
    -- Due to the monomorphism restriction, we infer
    -- g :: alpha -> Maybe alpha, with [W] Eq alpha

  pattern P x <- (g -> Just x)
    -- Infer: P :: alpha -> alpha

Note that:

  1. 'g' is a top-level function binding whose inferred type contains metavariables
     (due to type variable promotion, as described in Note [Deciding quantification] in GHC.Tc.Solver)
  2. 'P' is a pattern synonym without a type signature which uses 'g' in a view pattern.

In this way, promoted metavariables of top-level functions can sneak their way
into pattern synonym definitions.

To account for this fact, we do not attempt a final zonk-to-type in
'GHC.Tc.TyCl.PatSyn.tc_patsyn_finish'. Indeed, GHC may fill in the metavariables
when typechecking the rest of the module. Following on from the above example,
we might have a later binding:

  y = g 'c'
    -- fixes alpha := Char

or

  h (P b) = not b
    -- fixes alpha := Bool

We instead perform the final zonk-to-type at the very end, in the call
to 'GHC.Tc.Zonk.Type.zonkPatSyn' in 'GHC.Tc.Zonk.Type.zonkTopDecls'. In this way,
pattern synonyms are treated the same as top-level function bindings.
-}

{-
************************************************************************
*                                                                      *
         Constructing the "matcher" Id and its binding
*                                                                      *
************************************************************************
-}

tcPatSynMatcher :: LocatedN Name
                -> LPat GhcTc
                -> TcPragEnv
                -> ([TcTyVar], ThetaType, TcEvBinds, [EvVar])
                -> ([TcTyVar], [TcType], ThetaType, [EvTerm])
                -> ([LHsExpr GhcTc], [TcType])
                -> TcType
                -> TcM (PatSynMatcher, LHsBinds GhcTc)
-- See Note [Matchers and builders for pattern synonyms] in GHC.Core.PatSyn
tcPatSynMatcher (L loc ps_name) lpat prag_fn
                (univ_tvs, req_theta, req_ev_binds, req_dicts)
                (ex_tvs, ex_tys, prov_theta, prov_dicts)
                (args, arg_tys) pat_ty
  = do { let loc' = locA loc
       ; rr_name <- newNameAt (mkTyVarOccFS (fsLit "rep")) loc'
       ; tv_name <- newNameAt (mkTyVarOccFS (fsLit "r"))   loc'
       ; let rr_tv  = mkTyVar rr_name runtimeRepTy
             rr     = mkTyVarTy rr_tv
             res_tv = mkTyVar tv_name (mkTYPEapp rr)
             res_ty = mkTyVarTy res_tv
             is_unlifted = null args && null prov_dicts
             (cont_args, cont_arg_tys)
               | is_unlifted = ([nlHsDataCon unboxedUnitDataCon], [unboxedUnitTy])
               | otherwise   = (args,                             arg_tys)
             cont_ty = mkInfSigmaTy [(unmatchableDataConTy,tv) | tv <- ex_tvs] prov_theta $
                       mkVisFunTysManyU cont_arg_tys res_ty

             fail_ty  = mkVisFunTyManyU unboxedUnitTy res_ty

       ; matcher_name <- newImplicitBinder ps_name mkMatcherOcc
       ; scrutinee    <- newSysLocalId (fsLit "scrut") ManyTy pat_ty
       ; cont         <- newSysLocalId (fsLit "cont")  ManyTy cont_ty
       ; fail         <- newSysLocalId (fsLit "fail")  ManyTy fail_ty

       ; is_strict    <- xoptM LangExt.Strict
       ; comps        <- getCompleteMatchesTcM
       ; let matcher_tau   = mkVisFunTysManyU [pat_ty, cont_ty, fail_ty] res_ty
             matcher_sigma = mkInfSigmaTy [(unmatchableDataConTy,tv) | tv <- rr_tv:res_tv:univ_tvs] req_theta matcher_tau
             matcher_id    = mkExportedVanillaId matcher_name matcher_sigma
             patsyn_id     = mkExportedVanillaId ps_name matcher_sigma
                             -- See Note [Exported LocalIds] in GHC.Types.Id

             inst_wrap = mkWpEvApps prov_dicts <.> mkWpTyApps ex_tys
             cont' = foldl' nlHsApp (mkLHsWrap inst_wrap (nlHsVar cont)) cont_args

             fail' = nlHsApps fail [nlHsDataCon unboxedUnitDataCon]

             args = noLocA $ map nlVarPat [scrutinee, cont, fail]
             lwpat = noLocA $ WildPat pat_ty
             cases = if isIrrefutableHsPat is_strict (irrefutableConLikeTc comps) lpat
                     then [mkHsCaseAlt lpat  cont']
                     else [mkHsCaseAlt lpat  cont',
                           mkHsCaseAlt lwpat fail']
             gen = Generated OtherExpansion SkipPmc
             body = mkLHsWrap (mkWpLet req_ev_binds) $
                    L (getLoc lpat) $
                    HsCase PatSynCtx (nlHsVar scrutinee) $
                    MG{ mg_alts = L (l2l $ getLoc lpat) cases
                      , mg_ext = MatchGroupTc [unrestricted pat_ty] res_ty gen
                      }
             body' = noLocA $
                     HsLam noAnn LamSingle $
                     MG{ mg_alts = noLocA [mkSimpleMatch (LamAlt LamSingle)
                                                         args
                                                         body]
                       , mg_ext = MatchGroupTc (map unrestricted [pat_ty, cont_ty, fail_ty]) res_ty gen
                       }
             match = mkMatch (mkPrefixFunRhs (L loc (idName patsyn_id)) noAnn) (noLocA [])
                             (mkHsLams (rr_tv:res_tv:univ_tvs)
                                       req_dicts body')
                             (noLocA $ EmptyLocalBinds noExtField)
             mg :: MatchGroup GhcTc (LHsExpr GhcTc)
             mg = MG{ mg_alts = L (l2l $ getLoc match) [match]
                    , mg_ext = MatchGroupTc [] res_ty gen
                    }

             matcher_arity :: VisArity -- VisArity excludes dictionary arguments!
             matcher_arity = 3         -- See Note [Pragmas for pattern synonyms]

       -- Add INLINE pragmas; see Note [Pragmas for pattern synonyms]
       -- NB: prag_fn is keyed by the PatSyn Name, not the (internal) matcher name
       ; matcher_prag_id <- addInlinePrags matcher_id              $
                            map (addInlinePragArity matcher_arity) $
                            lookupPragEnv prag_fn ps_name

       ; let bind = FunBind{ fun_id = L loc matcher_prag_id
                           , fun_matches = mg
                           , fun_ext = (idHsWrapper, [])
                           }
             matcher_bind = [noLocA bind]
       ; traceTc "tcPatSynMatcher" (ppr ps_name $$ ppr (idType matcher_id))
       ; traceTc "tcPatSynMatcher" (ppr matcher_bind)

       ; return ((matcher_name, matcher_sigma, is_unlifted), matcher_bind) }

mkPatSynRecSelBinds :: PatSyn
                    -> [FieldLabel]  -- ^ Visible field labels
                    -> FieldSelectors
                    -> [(Id, LHsBind GhcRn)]
mkPatSynRecSelBinds ps fields has_sel
  = [ mkOneRecordSelector [PatSynCon ps] (RecSelPatSyn ps) fld_lbl has_sel
    | fld_lbl <- fields ]

isUnidirectional :: HsPatSynDir a -> Bool
isUnidirectional Unidirectional          = True
isUnidirectional ImplicitBidirectional   = False
isUnidirectional ExplicitBidirectional{} = False

{-
************************************************************************
*                                                                      *
         Constructing the "builder" Id
*                                                                      *
************************************************************************
-}

mkPatSynBuilder :: HsPatSynDir a -> LocatedN Name
                -> [PatSynLateStep]
                -> [TyVarBinder] -> ThetaType
                -> [TyVarBinder] -> ThetaType
                -> [Type] -> Type
                -> TcM PatSynBuilder
mkPatSynBuilder dir (L _ name) late_steps
                  univ_bndrs req_theta ex_bndrs prov_theta
                  arg_tys pat_ty
  | isUnidirectional dir
  = return Nothing
  | otherwise
  = do { builder_name <- newImplicitBinder name mkBuilderOcc
       ; let (early_univs, late_univs) = splitPatSynUniversals   late_steps univ_bndrs
             (early_ex,    late_ex)    = splitPatSynExistentials late_steps ex_bndrs
             (early_prov,  late_prov)  = splitPatSynProvided     late_steps prov_theta
             early_theta    = req_theta ++ early_prov
             need_dummy_arg = null arg_tys && null early_theta && null late_prov
                              && not (definitelyLiftedType pat_ty)
               -- At this point, the representation of 'pat_ty' might still be unknown (see T26465c),
               -- so use a conservative test that handles an unknown representation.
               -- Ideally, we'd defer making the builder until the representation is settled,
               -- but that would be a lot more work.
             builder_sigma  = add_void need_dummy_arg $
                              mkForAllTys [(unmatchableDataConTy, b) | b <- early_univs] $
                              mkForAllTys [(unmatchableDataConTy, b) | b <- early_ex] $
                              mkPhiTy early_theta $
                              mkPatSynArgType late_steps arg_tys late_univs late_ex late_prov pat_ty

       ; return (Just (builder_name, builder_sigma, need_dummy_arg)) }

tcPatSynBuilderBind :: TcPragEnv
                    -> PatSynBind GhcRn GhcRn
                    -> TcM (LHsBinds GhcTc)
-- See Note [Matchers and builders for pattern synonyms] in GHC.Core.PatSyn
tcPatSynBuilderBind prag_fn (PSB { psb_ext = ext
                                 , psb_id = ps_lname@(L loc ps_name)
                                 , psb_def = lpat
                                 , psb_dir = dir
                                 , psb_args = details })
  | isUnidirectional dir
  = return []

  | otherwise                        -- Bidirectional
  = do { match_group <- get_match_group
       ; patsyn <- tcLookupPatSyn ps_name
       ; case patSynBuilder patsyn of {
           Nothing -> return [] ;
             -- This case happens if we found a type error in the
             -- pattern synonym, recovered, and put a placeholder
             -- with patSynBuilder=Nothing in the environment

           Just (builder_name, builder_ty, need_dummy_arg) ->  -- Normal case
    do { -- Bidirectional, so patSynBuilder returns Just
         let builder_id = mkExportedVanillaId builder_name builder_ty
                         -- See Note [Exported LocalIds] in GHC.Types.Id

             builder_arity :: VisArity   -- VisArity excludes dictionary arguments!
             builder_arity = length (patSynArgs patsyn)
                             + (if need_dummy_arg then 1 else 0)

       -- Add INLINE pragmas; see Note [Pragmas for pattern synonyms]
       -- NB: prag_fn is keyed by the PatSyn Name, not the (internal) builder name
       ; builder_id <- addInlinePrags builder_id              $
                       map (addInlinePragArity builder_arity) $
                       lookupPragEnv prag_fn ps_name

       ; let match_group' | need_dummy_arg = add_dummy_arg match_group
                          | otherwise      = match_group

             bind = FunBind { fun_id      = L loc (idName builder_id)
                            , fun_matches = match_group'
                            , fun_ext     = emptyNameSet
                            }

             sig = completeSigFromId (PatSynCtxt ps_name) builder_id

       ; traceTc "tcPatSynBuilderBind {" $
         vcat [ ppr patsyn
              , ppr builder_id <+> dcolon <+> ppr (idType builder_id) ]
       ; (builder_binds, _) <- tcPolyCheck emptyPragEnv sig (noLocA bind)
       ; traceTc "tcPatSynBuilderBind }" $ ppr builder_binds
       ; return builder_binds } } }

  where
    get_match_group
       = case dir of
           ExplicitBidirectional explicit_mg -> return explicit_mg
           ImplicitBidirectional -> mk_mg <$> tcPatToExpr ps_name args lpat
           Unidirectional -> panic "tcPatSynBuilderBind"

    invis_args = psb_invis_args ext

    mk_mg :: LHsExpr GhcRn -> MatchGroup GhcRn (LHsExpr GhcRn)
    mk_mg body = mkMatchGroup (Generated OtherExpansion SkipPmc) noAnn (noLocA [builder_match])
          where
            mk_builder_pat (L arg_loc n)
              | n `elemNameSet` invis_args
              = L (l2l arg_loc) (InvisPat SpecifiedSpec (mkInvisPatSynTyPat arg_loc n))
              | isWildPatSynArgName n
              = L (l2l arg_loc) (WildPat noExtField)
              | otherwise
              = L (l2l arg_loc) (VarPat noExtField (L arg_loc n))
            builder_args  = noLocA (map mk_builder_pat args)
            builder_match = mkMatch (mkPrefixFunRhs ps_lname noAnn)
                                    builder_args body
                                    (noLocA $ EmptyLocalBinds noExtField)

    args = case details of
              PrefixCon _ args     -> args
              InfixCon _ arg1 arg2 -> [arg1, arg2]
              RecCon _ args        -> map recordPatSynPatVar args

    add_dummy_arg :: MatchGroup GhcRn (LHsExpr GhcRn)
                  -> MatchGroup GhcRn (LHsExpr GhcRn)
    add_dummy_arg mg@(MG { mg_alts =
                           (L l [L loc match@(Match { m_pats = L lp pats })]) })
      = mg { mg_alts = L l [L loc (match { m_pats = L lp $ nlWildPatName : pats })] }
    add_dummy_arg other_mg = pprPanic "add_dummy_arg" $
                             pprMatches other_mg

patSynBuilderOcc :: PatSyn -> Maybe (HsExpr GhcTc, TcSigmaType)
patSynBuilderOcc ps
  | Just (_, builder_ty, add_void_arg) <- patSynBuilder ps
  , let builder_expr = mkConLikeTc (PatSynCon ps)
  = Just $
    if add_void_arg
    then ( builder_expr   -- still just return builder_expr; the void# arg
                          -- is added by dsConLike in the desugarer
         , tcFunResultTy builder_ty )
    else (builder_expr, builder_ty)

  | otherwise  -- Unidirectional
  = Nothing

add_void :: Bool -> Type -> Type
add_void need_dummy_arg ty
  | need_dummy_arg = mkVisFunTyManyU unboxedUnitTy ty
  | otherwise      = ty

tcPatToExpr :: Name -> [LocatedN Name] -> LPat GhcRn -> TcM (LHsExpr GhcRn)
-- Given a /pattern/, return an /expression/ that builds a value
-- that matches the pattern.  E.g. if the pattern is (Just [x]),
-- the expression is (Just [x]).  They look the same, but the
-- input uses constructors from HsPat and the output uses constructors
-- from HsExpr.
--
-- Fails with TcRnPatSynInvalidRhs if the pattern is not invertible.
-- See Note [Builder for a bidirectional pattern synonym]
tcPatToExpr ps_name args pat = go pat
  where
    lhsVars = mkNameSet (map unLoc args)

    invalidRhs :: PatSynInvalidRhsReason -> TcM a
    invalidRhs why = setSrcSpan (getLocA pat) $
                     failWithTc $ TcRnPatSynInvalidRhs ps_name pat args why

    -- Make a prefix con for prefix and infix patterns for simplicity
    mkPrefixConExpr :: LocatedN (WithUserRdr Name)
                    -> [LPat GhcRn]
                    -> TcM (HsExpr GhcRn)
    mkPrefixConExpr lcon@(L loc con_name) pats
      = do { is_pack <- isExistsPackName (getName con_name)
           ; if is_pack
             then mkExistsPackExpr lcon pats
             else mkNormalPrefixConExpr lcon pats }

    -- Invert `Pack @w p` or `Pack (type w) p` for an implicitly bidirectional
    -- explicit existential pattern synonym.
    -- See Note [Existential types in pattern synonym types] in GHC.Tc.Gen.Sig.
    mkExistsPackExpr :: LocatedN (WithUserRdr Name)
                     -> [LPat GhcRn]
                     -> TcM (HsExpr GhcRn)
    mkExistsPackExpr lcon@(L loc _) [witness_pat, payload_pat]
      = case strip_par witness_pat of
          L wloc (InvisPat SpecifiedSpec (HsTP _ wty))
            | not (is_wild_ty wty) -> do
                payload_expr <- go payload_pat
                let con = L (l2l loc) (HsVar noExtField lcon)
                    app_ty = L (l2l wloc) (HsAppType Nothing con (HsWC [] wty))
                return (HsApp noExtField app_ty payload_expr)
          L wloc (EmbTyPat _ (HsTP _ wty))
            | not (is_wild_ty wty) -> do
                payload_expr <- go payload_pat
                let con = L (l2l loc) (HsVar noExtField lcon)
                    emb = L (l2l wloc) (HsEmbTy noExtField (HsWC [] wty))
                return (HsApp noExtField (nlHsApp con emb) payload_expr)
          _ -> notInvertible (ConPat noExtField lcon (PrefixCon noExtField [witness_pat, payload_pat]))
      where
        strip_par (L _ (ParPat _ p)) = strip_par p
        strip_par p                  = p

        is_wild_ty (L _ (HsParTy _ t))  = is_wild_ty t
        is_wild_ty (L _ HsWildCardTy{}) = True
        is_wild_ty _                    = False
    mkExistsPackExpr lcon pats
      = notInvertible (ConPat noExtField lcon (PrefixCon noExtField pats))

    mkNormalPrefixConExpr :: LocatedN (WithUserRdr Name)
                          -> [LPat GhcRn]
                          -> TcM (HsExpr GhcRn)
    mkNormalPrefixConExpr lcon@(L loc con_name) pats
      = do { con_like <- tcLookupConLike con_name
           ; let (early, late) = case con_like of
                   RealDataCon dc -> dataConUserTyVarGroups dc
                   _ -> (conLikeUserTyVarBinders con_like, [])
           ; (early_ty_pats, val_pats, late_ty_pats) <- zipConPatsBndrs con_like pats
                -- See Note [Discarding types in the builder expression]
           ; let apply_ty_args :: LHsExpr GhcRn -> [TyVarBinder] -> [(HsTyPat GhcRn, TyVar)] -> LHsExpr GhcRn
                 apply_ty_args fun tvbs ty_pats = go_ty fun (zip tvbs (map lookup_tp tvbs))
                   where
                     tp_env = [(tv, tp) | (tp, tv) <- ty_pats]
                     lookup_tp tvb = case lookup (binderVar tvb) tp_env of
                       Just (HsTP _ ty) | Just lnm <- lhs_ty_var ty -> Just lnm
                       _ -> Nothing

                     go_ty acc [] = acc
                     go_ty acc ((tvb, mb_lnm) : rest)
                       | isVisibleForAllTyBinder tvb
                       = let arg = case mb_lnm of
                                     Just (L l n) -> L (l2l l) (mkHsVar (L l n))
                                     Nothing      -> wildCardTyArg
                         in go_ty (nlHsApp acc arg) rest
                       | isSpecifiedForAllTyFlag (binderFlag tvb)
                       , any (\(b, m) -> isSpecifiedForAllTyFlag (binderFlag b) && isJust m)
                             (takeWhile (not . isVisibleForAllTyBinder . fst) ((tvb, mb_lnm) : rest))
                       = let ty = case mb_lnm of
                                    Just (L l n) -> L (l2l l) (HsTyVar noAnn NotPromoted (L l (noUserRdr n)))
                                    Nothing      -> noLocA (HsWildCardTy (HoleVar (noLocA unnamedHoleRdrName)))
                         in go_ty (noLocA (HsAppType Nothing acc (HsWC [] ty))) rest
                       | otherwise
                       = go_ty acc rest
                 lhs_ty_var (L _ (HsParTy _ inner)) = lhs_ty_var inner
                 lhs_ty_var (L _ (HsTyVar _ NotPromoted (L l (WithUserRdr _ n))))
                   | n `elemNameSet` lhsVars = Just (L l n)
                 lhs_ty_var _ = Nothing
           ; val_exprs <- mapM go val_pats
           ; let con         = L (l2l loc) (HsVar noExtField lcon)
                 apply_all = case con_like of
                   PatSynCon ps
                     | steps@(_ : _) <- psLateSteps ps ->
                         let (early_u, late_u) = splitPatSynUniversals   steps (patSynUnivTyVarBinders ps)
                             (early_e, late_e) = splitPatSynExistentials steps (patSynExTyVarBinders ps)
                             acc0 = apply_ty_args con (early_u ++ early_e) early_ty_pats
                             apply_steps acc [] vs _ _ _ = mkHsApps acc vs
                             apply_steps acc (PatSynLateVal n : ss) vs us es tps =
                               let (before, after) = splitAt n vs
                               in apply_steps (mkHsApps acc before) ss after us es tps
                             apply_steps acc (PatSynLateUniv m : ss) vs us es ((_, tp_grp) : tps) =
                               let (grp, us') = splitAt m us
                               in apply_steps (apply_ty_args acc grp tp_grp) ss vs us' es tps
                             apply_steps acc (PatSynLateEx m : ss) vs us es ((_, tp_grp) : tps) =
                               let (grp, es') = splitAt m es
                               in apply_steps (apply_ty_args acc grp tp_grp) ss vs us es' tps
                             apply_steps acc (PatSynLateProv _ : ss) vs us es tps =
                               apply_steps acc ss vs us es tps
                             apply_steps acc _ vs _ _ _ = mkHsApps acc vs
                         in apply_steps acc0 steps val_exprs late_u late_e late_ty_pats
                   _ ->
                     let apply_early = apply_ty_args con early early_ty_pats
                         apply_vals  = mkHsApps apply_early val_exprs
                     in apply_ty_args apply_vals late (concatMap snd late_ty_pats)
           ; return (unLoc apply_all) }

    mkRecordConExpr :: LocatedN (WithUserRdr Name)
                    -> HsRecFields GhcRn (LPat GhcRn)
                    -> TcM (HsExpr GhcRn)
    mkRecordConExpr con (HsRecFields x fields dd)
      = do { exprFields <- mapM go' fields
           ; return (RecordCon noExtField con (HsRecFields x exprFields dd)) }

    go' :: LHsRecField GhcRn (LPat GhcRn) -> TcM (LHsRecField GhcRn (LHsExpr GhcRn))
    go' (L l rf) = L l <$> traverse go rf

    go :: LPat GhcRn -> TcM (LHsExpr GhcRn)
    go (L loc p) = L loc <$> go1 p

    go1 :: Pat GhcRn -> TcM (HsExpr GhcRn)
    go1 (ConPat NoExtField con info)
      = case info of
          PrefixCon _ ps   -> mkPrefixConExpr con ps
          InfixCon _ l r   -> mkPrefixConExpr con [l,r]
          RecCon _ fields  -> mkRecordConExpr con fields

    go1 (SigPat _ pat _) = go1 (unLoc pat)
        -- See Note [Discarding types in the builder expression]

    go1 (VarPat _ (L l var))
        | var `elemNameSet` lhsVars
        = return $ mkHsVar (L l var)
        | otherwise
        = invalidRhs (PatSynUnboundVar var)
    go1 (ParPat _ pat) = fmap (HsPar noExtField) (go pat)
    go1 (ListPat _ pats)
      = do { exprs <- mapM go pats
           ; return $ ExplicitList noExtField exprs }
    go1 (TuplePat _ pats box)       = do { exprs <- mapM go pats
                                         ; return $ ExplicitTuple noExtField
                                           (map (Present noExtField) exprs) box }
    go1 (SumPat _ pat alt arity)    = do { expr <- go1 (unLoc pat)
                                         ; return $ ExplicitSum noExtField alt arity
                                                                   (noLocA expr)
                                         }
    go1 (LitPat _ lit)              = return $ HsLit noExtField lit
    go1 pat@QualLitPat{}            = pprPanic "tcPatToExpr: QualLitPat" (ppr pat)
    go1 (NPat _ (L _ n) mb_neg _)
        | Just (SyntaxExprRn neg) <- mb_neg
                                    = return $ unLoc $ foldl' nlHsApp (noLocA neg)
                                                       [noLocA (HsOverLit noExtField n)]
        | otherwise                 = return $ HsOverLit noExtField n
    go1 (SplicePat (HsUntypedSpliceTop _ pat) _) = go1 pat
    go1 (SplicePat (HsUntypedSpliceNested _) _)  = panic "tcPatToExpr: invalid nested splice"
    go1 (EmbTyPat _ _tp) = panic "tcPatToExpr: invalid type pattern"
    go1 (InvisPat _ _tp) = panic "tcPatToExpr: invalid invisible pattern"
    go1 (XPat (HsPatExpanded _ pat))= go1 pat

    -- Modifiers attached to a pattern may be meaningless when attached to an
    -- expression, so just drop them.
    go1 (ModifiedPat _ _ pat) = go1 (unLoc pat)

    -- See Note [Invertible view patterns]
    go1 p@(ViewPat mbInverse _ pat) = case mbInverse of
      Nothing      -> notInvertible p
      Just inverse ->
        fmap
          (\ expr -> HsApp noExtField (wrapGenSpan inverse) (wrapGenSpan expr))
          (go1 (unLoc pat))

    -- The following patterns are not invertible.
    go1 p@(BangPat {})                       = notInvertible p -- #14112
    go1 p@(LazyPat {})                       = notInvertible p
    go1 p@(WildPat {})                       = notInvertible p
    go1 p@(AsPat {})                         = notInvertible p
    go1 p@(NPlusKPat {})                     = notInvertible p
    go1 p@(OrPat {})                         = notInvertible p

    notInvertible p = invalidRhs (PatSynNotInvertible p)

-- See Note [Discarding types in the builder expression]
wildCardTyArg :: LHsExpr GhcRn
wildCardTyArg = wrapGenSpan (HsHole (HoleVar (wrapGenSpan unnamedHoleRdrName)))

isWildPatSynArgName :: Name -> Bool
isWildPatSynArgName n = occNameFS (nameOccName n) == fsLit "_"

mkInvisPatSynTyPat :: SrcSpanAnnN -> Name -> HsTyPat GhcRn
mkInvisPatSynTyPat loc n
  | isWildPatSynArgName n
  = HsTP (HsTPRn [] [] [])
         (L (l2l loc) (HsWildCardTy (HoleVar (noLocA unnamedHoleRdrName))))
  | otherwise
  = HsTP (HsTPRn [] [] [n])
         (L (l2l loc) (HsTyVar noAnn NotPromoted (L loc (noUserRdr n))))

{- Note [Builder for a bidirectional pattern synonym]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
For a bidirectional pattern synonym, the function 'tcPatToExpr'
needs to produce an /expression/ that matches the supplied /pattern/,
given values for the arguments of the pattern synonym. For example:
  pattern F x y = (Just x, [y])
The 'builder' for F looks like
  $builderF x y = (Just x, [y])

We can't always do this:
 * Some patterns aren't invertible; e.g. general view patterns
      pattern F x = (f -> x)
   as we don't have the ability to write down an expression that matches
   the view pattern specified by an arbitrary view function `f`.
   It is however sometimes possible to write down an inverse;
     see Note [Invertible view patterns].

 * The RHS pattern might bind more variables than the pattern
   synonym, so again we can't invert it
      pattern F x = (x,y)

 * Ditto wildcards
      pattern F x = (x,_)

Note [Invertible view patterns]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
For some view patterns, such as those that arise from expansion of overloaded
patterns (as detailed in Note [Handling overloaded and rebindable patterns]),
we are able to explicitly write out an inverse (in the sense of the previous
Note [Builder for a bidirectional pattern synonym]).
For instance, the inverse to the pattern

  (toList -> [True, False])

is the expression

  (fromListN 2 [True,False])

Keeping track of the inverse for such view patterns fixed #14380.

Note [Redundant constraints for builder]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The builder can have redundant constraints, which are awkward to eliminate.
Consider
   pattern P = Just 34
To match against this pattern we need (Eq a, Num a).  But to build
(Just 34) we need only (Num a).  Fortunately instTcSigFromId sets
sig_warn_redundant to False.

************************************************************************
*                                                                      *
         Helper functions
*                                                                      *
************************************************************************

Note [As-patterns in pattern synonym definitions]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The rationale for rejecting as-patterns in pattern synonym definitions
is that an as-pattern would introduce nonindependent pattern synonym
arguments, e.g. given a pattern synonym like:

        pattern K x y = x@(Just y)

one could write a nonsensical function like

        f (K Nothing x) = ...

or
        g (K (Just True) False) = ...

Note [Discarding types in the builder expression]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The RHS of an implicitly bidirectional pattern synonym may mention types in
three ways: a pattern signature (p :: ty), an invisible type argument (@ty),
and a required type argument (type ty).  Required type arguments may be obscured
by the omission of the `type` keyword.

A type may /bind/ variables when it occurs in a pattern, and those binders have
no counterpart in the builder's scope, so tcPatToExpr must not carry them over.
Consider

   pattern L x = Left x :: Either [a] [b]

In tc{Infer/Check}PatSynDecl we will check that the pattern has the
specified type.  We check the pattern *as a pattern*, so the type
signature is a pattern signature, and so brings 'a' and 'b' into
scope.  But we don't have a way to bind 'a, b' in the LHS, as we do
'x', say.  Nevertheless, the signature may be useful to constrain
the type.

When making the binding for the *builder*, though, we don't want
  $buildL x = Left x :: Either [a] [b]
because that wil either mean (forall a b. Either [a] [b]), or we'll
get a complaint that 'a' and 'b' are out of scope. (Actually the
latter; #9867.)  No, the job of the signature is done, so when
converting the pattern to an expression (for the builder RHS) we
simply discard the signature.

The same reasoning applies to the other two forms, but the way we discard
them differs.  Which form an argument takes is not apparent from the pattern
alone: in

     pattern P x = MkT a x

'a' looks like an ordinary variable pattern, and only the TyVarBinders in
MkT's type say that it stands in a required type argument position.  We get
those binders from the typechecked ConLike, via conLikeUserTyVarBinders, so
mkPrefixConExpr must look the constructor up before it can walk the arguments.
It then lines them up against the binders with zipPatsBndrs, as described
in Note [Zipping ConPat arguments with TyVarBinders] in GHC.Tc.Gen.Pat.

Each argument is then treated accordingly:

* Invisible type arguments (@ty) are dropped from the argument list
  altogether.  Given

     pattern Q x = MkT @a x

  the builder is $bQ x = MkT x.  Dropping is safe because the argument
  instantiates either a universal, which the expected type of the builder
  already pins down, or an existential, which cannot take a concrete type
  in a pattern anyway. Improper handling of type arguments led to #27440.

* Required type arguments cannot be dropped, as that would change the syntactic
  arity of the application. Instead, we replace them with wildcards `_`, the
  equivalent of @_ for invisible type arguments.  Given

     pattern R x = MkT (type a) x
     pattern P x = MkT a x

  the builders are $bR x = MkT _ x and $bP x = MkT _ x, and the wildcard is
  solved from the expected type.  Retaining the type would mention a binder that
  is not in scope in the builder (#27583).

This reasoning holds when the RHS is a data constructor.  Two caveats:

* With a helper pattern synonym we can construct an example where discarding
  the type argument rejects an otherwise valid program:

      pattern Q :: forall a. Show a => Int -> S   -- 'a' is ambiguous
      pattern P n = Q @Bool n     -- rejected: $bP n = Q n, ambiguous 'a'

  The example introduces an ambiguous type variable occurring in a class
  constraint.  Such a variable serves no purpose, so we do not expect to
  encounter this problem in practice.  The workaround is to declare P
  explicitly bidirectional and write the builder by hand.

* A required type argument that binds a variable yields a suboptimal error
  message: we fail to solve the wildcard, where we would rather report that 'a'
  is not bound on the LHS.

      data S where MkS :: forall a -> Show a => Int -> S
      pattern P n = MkS a n       -- $bP n = MkS _ n, ambiguous wildcard

  Mind you, the program is rejected either way: it is not possible to bind 'a' on
  the LHS until pattern synonyms support RequiredTypeArguments (#23704) or
  TypeAbstractions (#27642).

We will have to revisit this design once we do add support for those extensions
in pattern synonym declarations (#23704, #27642).  When type variables can be
bound on the LHS, the builder has a scope for them, and discarding every type in
the RHS is no longer the obvious thing to do.

Note [Record PatSyn Desugaring]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
It is important that prov_theta comes before req_theta as this ordering is used
when desugaring record pattern synonym updates.

Any change to this ordering should make sure to change GHC.HsToCore.Expr if you
want to avoid difficult to decipher core lint errors!

Note [Pragmas for pattern synonyms]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
INLINE and NOINLINE pragmas are supported for pattern synonyms.
They affect both the matcher and the builder.
(See Note [Matchers and builders for pattern synonyms] in PatSyn)

For example:
    pattern InlinedPattern x = [x]
    {-# INLINE InlinedPattern #-}

    pattern NonInlinedPattern x = [x]
    {-# NOINLINE NonInlinedPattern #-}

For pattern synonyms with explicit builders, only a pragma for the
entire pattern synonym is supported. For example:
    pattern HeadC x <- x:xs where
      HeadC x = [x]
      -- This wouldn't compile: {-# INLINE HeadC #-}
    {-# INLINE HeadC #-} -- But this works

When no pragma is provided for a pattern, the inlining decision might change
between different versions of GHC.

Implementation notes.

* The prag_fn passed in to tcPatSynDecl will have a binding
  for the /pattern synonym/ Name, thus
        InlinedPattern :-> INLINE
  From this we cook up an INLINE pragma for the matcher (in tcPatSynMatcher)
  and builder (in tcPatSynBuilderBind), by looking up the /pattern synonym/
  Name in the prag_fn, and then using `addInlinePragArity` to add the right
  inl_sat field to that INLINE pragma for the matcher or builder respectively.

* Note that the arity passed to `addInlinePragArity` is the `VisArity`, the /visible/
  arity.  That specifically /excludes/ dictionary arguments, which are dealt with
  later by `GHC.HsToCore.Binds.makeCorePair`. The builder and matcher have no Required
  type args, so we don't need to worry about them in the `VisArity`.
 -}


-- Walk the whole pattern and for all ConPatOuts, collect the
-- existentially-bound type variables and evidence binding variables.
--
-- These are used in computing the type of a pattern synonym and also
-- in generating matcher functions, since success continuations need
-- to be passed these pattern-bound evidences.
tcCollectEx
  :: LPat GhcTc
  -> ( [TyVar]        -- Existentially-bound type variables
                      -- in correctly-scoped order; e.g. [ k:*, x:k ]
     , [PatSynEvidenceGroup] )  -- and evidence variables

tcCollectEx pat = go pat
  where
    go :: LPat GhcTc -> ([TyVar], [PatSynEvidenceGroup])
    go = go1 . unLoc

    go1 :: Pat GhcTc -> ([TyVar], [PatSynEvidenceGroup])
    -- A lazy pattern provides no evidence to the continuation.
    -- See Note [Hopping the LIE in lazy patterns] in GHC.Tc.Gen.Pat.
    go1 (LazyPat _ _)      = empty
    go1 (AsPat _ _ p)      = go p
    go1 (ParPat _ p)       = go p
    go1 (BangPat _ p)      = go p
    go1 (ListPat _ ps)     = mergeMany . map go $ ps
    go1 (TuplePat _ ps _)  = mergeMany . map go $ ps
    go1 (SumPat _ p _ _)   = go p
    go1 (ViewPat _ _ p)    = go p
    go1 ConPat{ pat_con = L _ con, pat_con_ext = con', pat_args = args }
      = let origin = case con of
              RealDataCon dc -> Just (dc, cpt_arg_tys con' ++ mkTyVarTys (cpt_tvs con'))
              PatSynCon _ -> Nothing
        in merge (cpt_tvs con', [PatSynEvidenceGroup origin evs | not (null evs)])
                 (goConDetails args)
      where
        evs = cpt_dicts con'
    go1 (SigPat _ p _)     = go p
    go1 (XPat ext) = case ext of
      CoPat _ p _      -> go1 p
      ExpansionPat _ p -> go1 p
      NativeExistsPat _ witness _ _ p -> merge ([witness], []) (go1 p)
    go1 (NPlusKPat _ n k _ geq subtract)
      = pprPanic "TODO: NPlusKPat" $ ppr n $$ ppr k $$ ppr geq $$ ppr subtract
    go1 _                   = empty

    goConDetails :: HsConPatDetails GhcTc -> ([TyVar], [PatSynEvidenceGroup])
    goConDetails (PrefixCon _ ps)   = mergeMany . map go $ ps
    goConDetails (InfixCon _ p1 p2) = go p1 `merge` go p2
    goConDetails (RecCon _ HsRecFields{ rec_flds = flds })
      = mergeMany . map goRecFd $ flds

    goRecFd :: LHsRecField GhcTc (LPat GhcTc) -> ([TyVar], [PatSynEvidenceGroup])
    goRecFd (L _ HsFieldBind{ hfbRHS = p }) = go p

    merge (vs1, evs1) (vs2, evs2) = (vs1 ++ vs2, evs1 ++ evs2)
    mergeMany = foldr merge empty
    empty     = ([], [])
