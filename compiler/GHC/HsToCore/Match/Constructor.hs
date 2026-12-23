
{-# LANGUAGE TypeFamilies #-}

{-# OPTIONS_GHC -Wno-incomplete-uni-patterns #-}
{-# OPTIONS_GHC -Wno-unrecognised-warning-flags -Wno-x-data-list-nonempty-unzip #-}

{-
(c) The University of Glasgow 2006
(c) The GRASP/AQUA Project, Glasgow University, 1992-1998


Pattern-matching constructors
-}

module GHC.HsToCore.Match.Constructor ( matchConFamily, matchPatSyn ) where

import GHC.Prelude

import {-# SOURCE #-} GHC.HsToCore.Match ( match )

import GHC.Hs
import GHC.HsToCore.Binds
import GHC.Core.ConLike
import GHC.Core.Coercion ( MCoercion(..), coercionLKind, mkCoVarCo, mkUnbranchedAxInstCo )
import GHC.Core.DataCon ( DataCon, dataConTyCon, dataConTag
                       , dataConRepArgBinders, dataConRepArity, dataConContextFieldCount
                       , dataConHasLateEvidence, dataConSourceArity
                       , dataConSourceFieldTelescope
                       , dataConTeleBndrs, ConTeleBndr(..), interleaveAt
                       , dataConExTyCoVars, dataConOtherTheta, dataConTheta
                       , dataConUnivTyVars )
import GHC.Core.Type ( coreFullView, isManyTy, isNativeIndexType
                     , isStrictRetainedRecordType, piResultTy, mkTyVarTy )
import GHC.Core.TyCon ( isNewTyCon, newTyConCo, tyConDataCons )
import GHC.Core.FVs ( exprFreeVars )
import qualified GHC.Core.Subst as Subst
import GHC.Core.TyCo.Subst ( deepSubstCo, deepSubstTy )
import GHC.Tc.Types.Evidence ( EvBind(..), TcEvBinds(EvBinds), isIdHsWrapper )
import GHC.Tc.Utils.TcType
import GHC.Core.Multiplicity
import GHC.HsToCore.Monad
import GHC.HsToCore.Errors.Types (DsMessage(DsLinearRetainedPackageRows))
import GHC.HsToCore.Utils
import GHC.Core ( Alt(..), AltCon(..), Bind(..), CoreBind, CoreExpr
                , Expr(Case, Var), splitNativeIndexedPatternEvidence )
import GHC.Core.TyCo.Rep ( Type(DepFunTy, ForAllTy, FunTy, ft_mult, ft_af, ft_res) )
import GHC.Core.Utils ( applyTypeToArgs )
import GHC.Core.Make ( mkCoreLets )
import GHC.Utils.Misc
import GHC.Types.Id
import GHC.Types.Id.Info ( hasRulesOrInline )
import GHC.Types.Var ( isCoVar, isTyVar, updateVarType, varType, isInvisibleFunArg )
import GHC.Types.Var.Env ( mkInScopeSetList )
import GHC.Types.Var.Set ( mapVarSet, nonDetStrictFoldVarSet )
import GHC.Types.Name.Env
import GHC.Types.FieldLabel ( flSelector )
import GHC.Types.SrcLoc
import GHC.Utils.Outputable
import GHC.Utils.Panic
import Control.Monad(liftM, join)
import Data.Data ( Data, cast, gmapT )
import Data.Foldable ( find )
import Data.List ( nub, sort )
import Data.Maybe ( fromMaybe, isJust, isNothing )
import Data.Typeable ( Typeable )
import Data.List.NonEmpty (NonEmpty(..))
import qualified Data.List.NonEmpty as NE

{-
We are confronted with the first column of patterns in a set of
equations, all beginning with constructors from one ``family'' (e.g.,
@[]@ and @:@ make up the @List@ ``family'').  We want to generate the
alternatives for a @Case@ expression.  There are several choices:
\begin{enumerate}
\item
Generate an alternative for every constructor in the family, whether
they are used in this set of equations or not; this is what the Wadler
chapter does.
\begin{description}
\item[Advantages:]
(a)~Simple.  (b)~It may also be that large sparsely-used constructor
families are mainly handled by the code for literals.
\item[Disadvantages:]
(a)~Not practical for large sparsely-used constructor families, e.g.,
the ASCII character set.  (b)~Have to look up a list of what
constructors make up the whole family.
\end{description}

\item
Generate an alternative for each constructor used, then add a default
alternative in case some constructors in the family weren't used.
\begin{description}
\item[Advantages:]
(a)~Alternatives aren't generated for unused constructors.  (b)~The
STG is quite happy with defaults.  (c)~No lookup in an environment needed.
\item[Disadvantages:]
(a)~A spurious default alternative may be generated.
\end{description}

\item
``Do it right:'' generate an alternative for each constructor used,
and add a default alternative if all constructors in the family
weren't used.
\begin{description}
\item[Advantages:]
(a)~You will get cases with only one alternative (and no default),
which should be amenable to optimisation.  Tuples are a common example.
\item[Disadvantages:]
(b)~Have to look up constructor families in TDE (as above).
\end{description}
\end{enumerate}

We are implementing the ``do-it-right'' option for now.  The arguments
to @matchConFamily@ are the same as to @match@; the extra @Int@
returned is the number of constructors in the family.

The function @matchConFamily@ is concerned with this
have-we-used-all-the-constructors? question; the local function
@match_cons_used@ does all the real work.
-}

matchConFamily :: Bool -> NonEmpty MatchId
               -> Type
               -> NonEmpty (NonEmpty EquationInfoNE)
               -> DsM (MatchResult CoreExpr)
-- Each group of eqns is for a single constructor
matchConFamily check_apartness (var :| vars) ty groups@(group1 :| other_groups)

  -- Desugar a newtype constructor match using a cast.
  | RealDataCon dc <- con1
  , isNewTyCon (dataConTyCon dc)
  = assertPpr (null other_groups) (ppr con1) $
    matchNewtypeCon var vars ty group1

  -- See Note [Retained package equation scope].
  -- See Note [Retained constructor equation scope].
  | Just rows <- find needs_separate_rows groups
  = if isManyTy (matchIdMult var) && not (matchInLinearPackage var)
    then do { results <- mapM match_retained_row (join groups)
            ; return (foldr1 combineMatchResults results) }
    else putSrcSpanDsA (eqnPatLoc (NE.head rows)) $
           failWithDs DsLinearRetainedPackageRows

  | otherwise
  = do alts <- mapM (fmap toRealAlt . matchOneConLike var vars ty . share_native_rows) groups
       return (mkDataConCase check_apartness var ty alts)
  where
    ConPat { pat_con = L _ con1 } = firstPat (NE.head group1)

    needs_separate_rows group@(first :| rest)
      | null rest = False
      | any has_native_proof group = isNothing (native_row_substs group)
      | otherwise = has_retained_fields first
                    && not (linear_retained_group group)
                    && not (unrestricted_retained_group group)

    -- Unrestricted retained-field prefix constructors with no existentials,
    -- dictionaries, wrappers, or late evidence can share their outer case
    -- fields through 'shareRowFields'.
    unrestricted_retained_group rows
      | isManyTy (matchIdMult var)
      , not (matchInLinearPackage var)
      = all row_ok rows
      | otherwise = False
      where
        row_ok row
          | ConPat { pat_con = L _ (RealDataCon con)
                   , pat_args = PrefixCon _ pats
                   , pat_con_ext = ConPatTc { cpt_tvs = []
                                            , cpt_dicts = []
                                            , cpt_wrap = wrap } } <- firstPat row
          , isIdHsWrapper wrap
          , null (dataConExTyCoVars con)
          , null (dataConTheta con)
          , not (dataConHasLateEvidence con)
          , isNothing (dataConContextFieldCount con)
          , let rep_bndrs = dataConRepArgBinders con
          , rep_bndrs `equalLength` pats
          = all retained_pat_ok (zip rep_bndrs pats)
          | otherwise = False

        retained_pat_ok (Just _, pat)  = isJust (retainedFieldBinder pat)
        retained_pat_ok (Nothing, _)   = True

    -- See Note [Sharing linear package fields].
    linear_retained_group rows
      | not (isManyTy (matchIdMult var))
      , Just cons@(dc :| _) <- traverse first_index_constructor rows
      = let family = dataConTyCon dc
            tags = sort . map dataConTag
        in all ((== family) . dataConTyCon) cons
             && tags (nub (NE.toList cons)) == tags (tyConDataCons family)
      | otherwise = False

    first_index_constructor row
      | ConPat {pat_con = L _ (RealDataCon con), pat_args = PrefixCon _ (L _ pat : _)} <- firstPat row
      , Just _ : _ <- dataConRepArgBinders con
      , AsPat _ _ inner <- pat
      , ConPat{pat_con = L _ (RealDataCon index_con)} <- strip_index_parens (unLoc inner)
      = Just index_con
      | otherwise = Nothing

    strip_index_parens (ParPat _ pat) = strip_index_parens (unLoc pat)
    strip_index_parens pat = pat

    share_native_rows rows@(first :| rest)
      | not (null rest), Just substs <- native_row_substs rows
      = first :| zipWithEqual rename_if_needed substs rest
      | otherwise = rows

    rename_if_needed subst row
      | Subst.isEmptySubst subst = row
      | otherwise = renameEquation subst row

    native_row_substs rows@(first :| _)
      | has_retained_fields first, not (matchInLinearPackage var) = Nothing
      | otherwise = indexPatternSubsts (fmap firstPat rows)

    -- Compile one equation with its own runtime index binders.
    match_retained_row :: EquationInfoNE -> DsM (MatchResult CoreExpr)
    match_retained_row eqn
      = do { alt <- matchOneConLike var vars ty (eqn :| [])
           ; return (mkDataConCase False var ty (toRealAlt alt :| [])) }

    -- | Detect a retained telescope in any constructor group.
    has_retained_fields :: EquationInfoNE -> Bool
    has_retained_fields eqn
      | ConPat { pat_con = L _ (RealDataCon con) } <- firstPat eqn
      = not (null (dataConRepArgBinders con))
      | otherwise = False

    -- Identify a checked native constructor pattern with its virtual proof.
    has_native_proof :: EquationInfoNE -> Bool
    has_native_proof eqn
      | ConPat { pat_con = L _ (RealDataCon con)
               , pat_con_ext = ConPatTc { cpt_tvs = tvs, cpt_dicts = dicts
                                       , cpt_arg_tys = tys } }
          <- firstPat eqn
      , not (null dicts)
      = isJust (splitNativeIndexedPatternEvidence con dicts)
        || (null tvs && not (null dicts) && all isCoVar dicts
            && let dom = mkTyConApp (dataConTyCon con) tys
               in (length dicts == 1 && isNativeIndexType dom)
                  || (isStrictRetainedRecordType dom
                      && length dicts == count isJust (dataConRepArgBinders con)))
      | otherwise = False

    toRealAlt alt = case alt_pat alt of
        RealDataCon dcon -> alt{ alt_pat = dcon }
        _ -> panic "matchConFamily: not RealDataCon"

matchNewtypeCon
  :: HasDebugCallStack
  => MatchId -> [MatchId] -> Type
  -> NonEmpty EquationInfoNE
  -> DsM (MatchResult CoreExpr)
matchNewtypeCon var vars ty eqns
  = assertPpr (matchIdType var `eqType` coercionLKind nt_co)
              (ppr var $$ ppr nt_co) $
    do { results <- traverse match_run runs
       ; return (foldr1 combineMatchResults results) }
  where
    ConPat { pat_con = L _ con1
           , pat_con_ext = ConPatTc { cpt_arg_tys = arg_tys } }
      = firstPat (NE.head eqns)
    dc = case con1 of
      RealDataCon dc' -> dc'
      PatSynCon {}    -> pprPanic "matchNewtypeCon" (ppr con1)

    fld_tys = conLikeInstOrigArgTys con1 arg_tys -- Newtypes have no existentials

    nt_co = mkUnbranchedAxInstCo Representational
              (newTyConCo (dataConTyCon dc)) arg_tys []
      -- nt_co :: N arg_tys ~R# fld_ty

    cast_var = var `castMatchId` MCo nt_co

    has_nt_proof (EqnMatch { eqn_pat = L _ ConPat { pat_con_ext = ConPatTc { cpt_dicts = dicts } } })
      = not (null dicts)
    has_nt_proof _ = False

    runs :: NonEmpty (NonEmpty EquationInfoNE)
    runs = case NE.groupBy (\a b -> has_nt_proof a == has_nt_proof b) (NE.toList eqns) of
      r : rs -> r :| rs
      []     -> pprPanic "matchNewtypeCon: empty runs" (ppr eqns)

    match_run :: NonEmpty EquationInfoNE -> DsM (MatchResult CoreExpr)
    match_run run@(first_eqn :| _)
      | has_nt_proof first_eqn = match_banged_proof_run run
      | otherwise = do
          eqns' <- traverse field_pat run
          match (cast_var : vars) ty (NE.toList eqns')

    -- Emit a strict DEFAULT-with-proof case for a banged newtype pattern run.
    -- See Note [Newtype domains for retained binders] in GHC.Core.
    match_banged_proof_run :: NonEmpty EquationInfoNE -> DsM (MatchResult CoreExpr)
    match_banged_proof_run (eqn1 :| later) = do
      (field1, cv1, rest1) <- unpack_proof_eqn Nothing eqn1
      later_rests <- mapM (fmap (\(_, _, r) -> r) . unpack_proof_eqn (Just (field1, cv1))) later
      body_mr <- match vars ty (rest1 : later_rests)
      let case_bndr = mkCaseBndrFromLetBndr field1
      return (fmap (\body -> Case (matchIdExpr cast_var) case_bndr ty [Alt DEFAULT [cv1] body]) body_mr)

    unpack_proof_eqn :: Maybe (Id, Id) -> EquationInfoNE -> DsM (Id, Id, EquationInfo)
    unpack_proof_eqn mb_shared (EqnMatch { eqn_pat = L _ p, eqn_rest = rest })
      | ConPat
        { pat_con_ext = ConPatTc _arg_tys tvs [cv] binds wrap ordered_binds
        , pat_args    = args
        } <- p
      , [arg_pat] <- conArgPats fld_tys args
      , Just (field_id, extra_bs) <- extract_bang_var arg_pat
      = assertPpr (null tvs && isIdHsWrapper wrap && null ordered_binds && isCoVar cv)
                  (ppr con1 $$ ppr cv) $
        dsTcEvBinds binds $ \ds_binds -> do
          let all_bs = extra_bs ++ ds_binds
              scoped | null all_bs = rest
                     | otherwise   = EqnScope all_bs rest
          case mb_shared of
            Nothing -> return (field_id, cv, scoped)
            Just (shared_field, shared_cv) ->
              let subst0 = Subst.mkEmptySubst (mkInScopeSetList [shared_field, shared_cv])
                  subst1 | field_id == shared_field = subst0
                         | otherwise = Subst.extendIdSubst subst0 field_id (Var shared_field)
                  subst2 | cv == shared_cv = subst1
                         | otherwise = Subst.extendCvSubst subst1 cv (mkCoVarCo shared_cv)
              in return (shared_field, shared_cv, renameEquation subst2 scoped)
    unpack_proof_eqn _ eqn = pprPanic "matchNewtypeCon: malformed banged newtype proof" (ppr eqn)

    extract_bang_var :: LPat GhcTc -> Maybe (Id, [CoreBind])
    extract_bang_var (L _ (ParPat _ p))    = extract_bang_var p
    extract_bang_var (L _ (BangPat _ p))   = extract_bang_var p
    extract_bang_var (L _ (SigPat _ p _))  = extract_bang_var p
    extract_bang_var (L _ (XPat (ExpansionPat _ p))) = extract_bang_var (noLocA p)
    extract_bang_var (L _ (XPat (CoPat wrap p _)))
      | isIdHsWrapper wrap = extract_bang_var (noLocA p)
    extract_bang_var (L _ (VarPat _ (L _ v))) = Just (v, [])
    extract_bang_var (L _ (AsPat _ (L _ v) p)) = case extract_bang_var p of
      Just (v', bs)
        | v' == v   -> Just (v, bs)
        | otherwise -> Just (v, NonRec v' (Var v) : bs)
      Nothing | is_wild_bang p -> Just (v, [])
              | otherwise      -> Nothing
    extract_bang_var _ = Nothing

    is_wild_bang :: LPat GhcTc -> Bool
    is_wild_bang (L _ (ParPat _ p))  = is_wild_bang p
    is_wild_bang (L _ (BangPat _ p)) = is_wild_bang p
    is_wild_bang (L _ (XPat (ExpansionPat _ p))) = is_wild_bang (noLocA p)
    is_wild_bang (L _ (XPat (CoPat wrap p _)))
      | isIdHsWrapper wrap = is_wild_bang (noLocA p)
    is_wild_bang (L _ WildPat{}) = True
    is_wild_bang _               = False

    -- Replace the constructor pattern with its inner field pattern.
    -- An unbanged newtype pattern does not introduce a retained constructor
    -- proof. See Note [Newtype domains for retained binders] in GHC.Core.
    field_pat :: EquationInfoNE -> DsM EquationInfoNE
    field_pat ( EqnMatch { eqn_pat = L _ p, eqn_rest = rest })
      | ConPat
        { pat_con_ext = ConPatTc _arg_tys tvs dicts binds wrap ordered_binds
        , pat_args    = args
        } <- p
      = assertPpr (null tvs && isIdHsWrapper wrap && null ordered_binds && null dicts)
                  (ppr con1 $$ ppr dicts) $
        dsTcEvBinds binds $ \ds_binds -> do
          let scoped_rest
                | null ds_binds = rest
                | otherwise     = EqnScope ds_binds rest
          return (prependPats (conArgPats fld_tys args) scoped_rest)
    field_pat eqn = pprPanic "matchNewtypeCon" (ppr eqn)

matchPatSyn :: NonEmpty MatchId
            -> Type
            -> NonEmpty EquationInfoNE
            -> DsM (MatchResult CoreExpr)
matchPatSyn (var :| vars) ty eqns
  = do alt <- fmap toSynAlt $ matchOneConLike var vars ty eqns
       return (mkCoSynCaseMatchResult var ty alt)
  where
    toSynAlt alt = case alt_pat alt of
        PatSynCon psyn -> alt{ alt_pat = psyn }
        _ -> panic "matchPatSyn: not PatSynCon"

type ConArgPats = HsConPatDetails GhcTc


{- Note [Retained constructor field scope]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A native index constructor has no existential variables or ordinary evidence.
Its ConPatTc can carry one virtual branch proof in cpt_dicts. That proof can
mention the actual runtime fields, as in n ~# 'S k. Put the fields before this
proof in the Core alternative. Core Lint checks the field identities and the
exact proof type. CoreToStg erases only the trailing virtual proof.

Bare field patterns retain their renamed Unique values through tcPatBndr and
selectConMatchVars. The proof therefore names the actual alternative fields.
For an indexed GADT proof, keep the ordinary existentials and equalities first.
Select the exact named fields, including a variable named by a signature pattern.
Append the virtual proof after those fields.
See Note [Retained constructor matches] in GHC.Tc.Gen.Match and Cockx and Abel
(ICFP 2018).
-}

{- Note [Retained package equation scope]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Each package equation binds its own runtime index Id. Later field types and
the typed RHS refer to that Id. Sharing the first equation's fields with a
later equation through ordinary let aliases does not substitute those types.

A singleton group keeps all its original fields and evidence. Use one outer
case when each retained constructor has a singleton group. This also works
when the constructor family contains ordinary constructors.

With several rows, a linear package can share its fields in the case described
in Note [Sharing linear package fields]. Otherwise compile each equation with
its own constructor case on the original shared scrutinee. Keep the group order
and the source order within each group. Different constructors do not overlap.
A singleton case in a multi-constructor family keeps its DEFAULT failure
continuation. A failed field pattern or guard then tries the next row outside
the current row's field scope. An earlier infallible match discards later rows.
Each case keeps its actual retained source field Ids. selectMatchVar chooses
ordinary fields from their checked outer pattern types. Their nested patterns
use the usual match compiler.

Re-casing the shared scrutinee does not repeat its evaluation. The fields stay
lazy until their patterns or RHS demand them. This can generate more cases
than field sharing. Ordinary constructor families retain their current path.
Instantiate the constructor telescope with each selected pattern Id before
selecting the next field. This preserves dependencies on the actual Ids.
For a linear case, multiply each ordinary field's declared multiplicity by
the case multiplicity. The retained index field stays unrestricted.
Separate cases preserve Haskell's field demand and source clause order; see
GHC Proposal #378 (§4.5 and §4.9), GHC Proposal #473, and Cockx and Abel (ICFP 2018).
-}

{- Note [Retained constructor equation scope]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Several rows can match the same native index constructor. Each row's virtual
proof names that row's actual fields. For example, two S patterns bind distinct
fields k1 and k2 and proofs n ~# 'S k1 and n ~# 'S k2. Ordinary constructor
grouping shares the first row's fields and introduces evidence aliases. Those
aliases do not substitute the runtime Ids in later proof types or RHS types.

Rows can use the usual evidence aliases when their field and proof types
agree after substitution. See Note [Sharing retained index constructor fields].
Otherwise use the separate-row strategy from Note [Retained package equation scope].
Compile each row with its own fields and proof. Keep source order within each
constructor group.
Different constructors do not overlap. Each case uses the existing DEFAULT
failure path for other constructors. A failed later column or guard tries the
next row. An infallible row discards later rows for the same constructor.

All cases inspect the same shared scrutinee. Re-casing does not evaluate its
fields. Later pattern columns keep their ordinary demand and failure order.
Ordinary GADT constructors keep the existing shared-field path: the native
index-domain predicate excludes their existentials and equality constraints.
-}

-- | Extract the source location of the leading pattern in an 'EquationInfoNE'.
eqnPatLoc :: EquationInfoNE -> SrcSpanAnnA
eqnPatLoc (EqnMatch { eqn_pat = p }) = getLoc p
eqnPatLoc _                          = noAnn

matchOneConLike :: MatchId
                -> [MatchId]
                -> Type
                -> NonEmpty EquationInfoNE
                -> DsM (CaseAlt ConLike)
matchOneConLike scrut vars ty (eqn1 :| eqns)   -- All eqns for a single constructor
  = do  { retained_vars <- case con1 of
            RealDataCon con | not (null (dataConRepArgBinders con)) ->
              putSrcSpanDsA (eqnPatLoc eqn1) $
                  case args1 of
                    PrefixCon _ pats ->
                      let (ex_tvs_pat, late_tvs_pat)
                            | dataConHasLateEvidence con = splitAtList (dataConExTyCoVars con) tvs1
                            | otherwise                  = (tvs1, [])
                          subst
                            | dataConHasLateEvidence con =
                                zipTvSubst (dataConUnivTyVars con ++ dataConExTyCoVars con)
                                           (arg_tys ++ mkTyVarTys ex_tvs_pat)
                            | otherwise =
                                zipTvSubst (dataConUnivTyVars con ++ ex_tvs)
                                           (arg_tys ++ mkTyVarTys tvs1)
                          fields = substTy subst (dataConSourceFieldTelescope con)
                      in Just <$> retained_fields late_tvs_pat fields pats
                    _ -> package_error
            _ -> return Nothing
        ; let inst_tys = assert (all tcIsTcTyVar ex_tvs) $
                           -- ex_tvs can only be tyvars as data types in source
                           -- Haskell cannot mention covar yet (Aug 2018).
                         assert (tvs1 `equalLength` ex_tvs) $
                         arg_tys ++ mkTyVarTys tvs1

              val_arg_tys = case retained_vars of
                Just fields -> map (\v -> Scaled (idMult v) (idType v)) fields
                Nothing -> conLikeInstOrigArgTys con1 inst_tys
        -- dataConInstOrigArgTys takes the univ and existential tyvars
        -- and returns the types of the *value* args, which is what we want

              match_group :: [Id]
                          -> NonEmpty (ConArgPats, EquationInfoNE)
                          -> DsM (MatchResult CoreExpr)
              -- All members of the group have compatible ConArgPats
              match_group arg_vars arg_eqn_prs
                = do { (wraps, eqns') <- liftM NE.unzip (mapM shift arg_eqn_prs)
                     ; let group_arg_vars = select_arg_vars arg_vars arg_eqn_prs
                     ; let field v = (mkMatchId v) { matchInLinearPackage = linear_package }
                           linear_package = matchInLinearPackage scrut
                                         || (isJust retained_vars && not (isManyTy mult))
                           match_fields = match (map field group_arg_vars ++ vars) ty (NE.toList eqns')
                     ; match_result <- case retained_vars of
                         Just fields -> withRuntimeIndexTypes (map idType (fields ++ dicts1)) match_fields
                         Nothing -> match_fields
                     ; return $ foldr1 (.) wraps <$> match_result
                     }

              shift (_, EqnMatch {
                      eqn_pat = L _ (ConPat
                                    { pat_args = args
                                    , pat_con_ext = ConPatTc
                                      { cpt_tvs = tvs
                                      , cpt_dicts = ds
                                      , cpt_binds = bind
                                      , cpt_wrap = pat_wrap
                                      , cpt_ordered_binds = ordered_binds }})
                    , eqn_rest = rest })
                | not (null ordered_binds)
                = dsTcEvBinds bind $ \early -> do
                    row <- scope_contexts 0 fields ordered_binds
                    case con1 of
                      -- For PatSynCon, pat_wrap instantiates the matcher via
                      -- alt_wrapper; only RealDataCon wraps the match body.
                      RealDataCon _ ->
                        dsHsWrapper pat_wrap $ \early_wrap ->
                          return (wrap . early_wrap . mkCoreLets early, row)
                      PatSynCon _ ->
                        return (wrap . mkCoreLets early, row)
                | RealDataCon con <- con1
                , Just n <- if dataConHasLateEvidence con
                            then Just (dataConSourceArity con)
                            else dataConContextFieldCount con
                , (before, after) <- splitAt n fields
                = dsHsWrapper pat_wrap $ \early_wrap ->
                  dsTcEvBinds bind $ \ds_bind ->
                    let remaining = prependPats after rest
                        scoped
                          | null ds_bind = remaining
                          | otherwise = EqnScope ds_bind remaining
                    in return (wrap . early_wrap, prependPats before scoped)
                | otherwise
                = dsTcEvBinds bind $ \ds_bind ->
                    return (wrap . mkCoreLets ds_bind, prependPats fields rest)
                where
                  wrap = wrapBinds (tvs `zip` tvs1) . wrapBinds (ds `zip` dicts1)
                  fields = conArgPats val_arg_tys args
                  scope_contexts _ fields [] = return (prependPats fields rest)
                  scope_contexts entered fields ((n, binds) : groups) =
                    dsTcEvBinds binds $ \dbinds -> do
                      let (before, after) = splitAt (n - entered) fields
                      following <- scope_contexts n after groups
                      let scoped = if null dbinds then following else EqnScope dbinds following
                      return (prependPats before scoped)
              shift (_, eqn) = pprPanic "matchOneCon/shift" (ppr eqn)
        ; let scaled_arg_tys = map (scaleScaled mult) val_arg_tys
            -- The 'val_arg_tys' are taken from the data type definition, they
            -- do not take into account the context multiplicity, therefore we
            -- need to scale them back to get the correct context multiplicity
            -- to desugar the sub-pattern in each field. We need to know these
            -- multiplicity because of the invariant that, in Core, binders in a
            -- constructor pattern must be scaled by the multiplicity of the
            -- case. See Note [Case expression invariants].
        ; arg_vars <- case retained_vars of
            Just fields -> return fields
            Nothing | Just _ <- indexed_proof
                    , PrefixCon _ fields <- args1 ->
                mapM select_indexed_field fields
            Nothing -> selectConMatchVars scaled_arg_tys args1
                -- Use the first equation as a source of
                -- suggestions for the new variables

        ; shared_eqns <- case (con1, retained_vars) of
            (RealDataCon con, Just fields) -> mapM (shareRowFields con fields) eqns
            _ -> return eqns

        -- Divide into sub-groups; see Note [Record patterns]
        ; let groups :: NonEmpty (NonEmpty (ConArgPats, EquationInfoNE))
              groups = NE.groupBy1 compatible_pats
                     $ fmap (\eqn -> (con_pat_args (firstPat eqn), eqn)) (eqn1 :| shared_eqns)

        ; match_results <- mapM (match_group arg_vars) groups

        ; return $ MkCaseAlt{ alt_pat = con1,
                              alt_bndrs = case con1 of
                                RealDataCon con
                                  | dataConHasLateEvidence con
                                  , let tele = dataConTeleBndrs con
                                        (ex_tvs_pat, late_tvs_pat)
                                          = splitAtList (dataConExTyCoVars con) tvs1
                                        (prefix_dicts, rest_dicts)
                                          = splitAtList (dataConOtherTheta con) dicts1
                                        (tele_dicts, eq_dicts)
                                          = splitAt (count (not . isTyVar . ctb_var) tele) rest_dicts
                                  -> ex_tvs_pat ++ prefix_dicts
                                     ++ interleaveAt (zip (map ctb_after tele)
                                                          (tele_binders tele late_tvs_pat tele_dicts))
                                                     arg_vars
                                     ++ eq_dicts
                                  | null tvs1, not (null dicts1), all isCoVar dicts1
                                  , let dom = mkTyConApp (dataConTyCon con) arg_tys
                                  , (length dicts1 == 1 && isNativeIndexType dom)
                                    || (isStrictRetainedRecordType dom
                                        && length dicts1 == count isJust (dataConRepArgBinders con))
                                  -- See Note [Retained constructor field scope].
                                  -> arg_vars ++ dicts1
                                _ | Just (eqs, proof) <- indexed_proof
                                  -> tvs1 ++ eqs ++ arg_vars ++ [proof]
                                _ -> tvs1 ++ dicts1 ++ arg_vars,
                              alt_wrapper = wrapper1,
                              alt_result = foldr1 combineMatchResults match_results } }
  where
    mult = matchIdMult scrut

    -- The case binders of the telescope, in order.
    -- See Note [Constructor telescope after the fields] in GHC.Core.DataCon.
    tele_binders (b : bs) tvs ds
      | isTyVar (ctb_var b), tv : tvs' <- tvs = tv : tele_binders bs tvs' ds
      | d : ds' <- ds = d : tele_binders bs tvs ds'
    tele_binders _ _ _ = []

    indexed_proof
      | RealDataCon con <- con1
      , not (null dicts1) = splitNativeIndexedPatternEvidence con dicts1
      | otherwise = Nothing

    -- See Note [Retained package equation scope].
    retained_fields _ _ [] = return []
    retained_fields late ty pats@(L _ pat : rest)
      = case coreFullView ty of
          DepFunTy _ b _ -> select (mkMultMul mult (idMult b))
          -- Skip a telescope coercion between fields, and instantiate a
          -- telescope type binder with the type variable of the pattern.
          -- See Note [Constructor telescope after the fields] in GHC.Core.DataCon.
          FunTy { ft_af = af, ft_res = res } | isInvisibleFunArg af -> retained_fields late res pats
          ForAllTy {} | tv : late' <- late -> retained_fields late' (piResultTy ty (mkTyVarTy tv)) pats
          FunTy { ft_mult = w } -> select (mkMultMul mult w)
          _ -> package_error
      where
        select w = do { field <- select_pat w pat
                      ; fields <- retained_fields late (applyTypeToArgs ty [Var field]) rest
                      ; return (field : fields) }
        select_pat w (ParPat _ (L _ p))   = select_pat w p
        select_pat w (BangPat _ (L _ p))  = select_pat w p
        select_pat w (LazyPat _ (L _ p))  = select_pat w p
        select_pat w (SigPat _ (L _ p) _) = select_pat w p
        select_pat w p                    = selectMatchVar w p

    select_indexed_field (L _ (ParPat _ pat))   = select_indexed_field pat
    select_indexed_field (L _ (BangPat _ pat))  = select_indexed_field pat
    select_indexed_field (L _ (LazyPat _ pat))  = select_indexed_field pat
    select_indexed_field (L _ (SigPat _ pat _)) = select_indexed_field pat
    select_indexed_field (L _ pat)              = selectMatchVar ManyTy pat

    -- See Note [Retained constructor patterns are prefix] in GHC.Tc.Gen.Pat.
    package_error :: DsM a
    package_error = pprPanic "matchOneConLike: retained pattern does not fit the fields"
                             (ppr con1)

    con_pat_args :: Pat GhcTc -> HsConPatDetails GhcTc
    con_pat_args (ConPat { pat_args = args }) = args
    con_pat_args p = pprPanic "matchOneConLike" (ppr p)  -- All patterns are ConPats

    ConPat { pat_con = L _ con1
           , pat_args = args1
           , pat_con_ext = ConPatTc
             { cpt_arg_tys = arg_tys
             , cpt_wrap = wrapper1
             , cpt_tvs = tvs1
             , cpt_dicts = dicts1
             }
           } = firstPat eqn1
    fields1 = map flSelector (conLikeFieldLabels con1)

    ex_tvs = conLikeExTyCoVars con1

    -- Choose the right arg_vars in the right order for this group
    -- Note [Record patterns]
    select_arg_vars :: [Id] -> NonEmpty (ConArgPats, EquationInfo) -> [Id]
    select_arg_vars arg_vars ((arg_pats, _) :| _)
      | RecCon _ flds <- arg_pats
      , let rpats = rec_flds flds
      , not (null rpats)     -- Treated specially; cf conArgPats
      = assertPpr (fields1 `equalLength` arg_vars)
                  (ppr con1 $$ ppr fields1 $$ ppr arg_vars) $
        map lookup_fld rpats
      | otherwise
      = arg_vars
      where
        fld_var_env = mkNameEnv $ zipEqual fields1 arg_vars
        lookup_fld (L _ rpat) = lookupNameEnv_NF fld_var_env
                                            (idName (hsRecFieldId rpat))

{- Note [Sharing linear package fields]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Testing the same linear package in separate cases can use its scrutinee twice
or capture a linear field in a failure continuation. Use one outer case if
the first retained field covers all constructors in its family. The ordinary
matcher processes the remaining columns in order. Mark the match variables
for the fields of a linear retained package. Keep this mark when the matcher
introduces new columns. Report a source error if a marked column would
need separate cases to keep its proofs in scope.

Use the first row's runtime field Ids in the outer case. Replace the retained
field Ids of each later row before matching the inner columns. The substitution
also updates the field types, the virtual proofs and the desugared RHS. Keep the
proof binders in their inner constructor patterns. The matcher still selects
ordinary field aliases and scales their multiplicities in the usual way.
-}

{- Note [Trailing constructor evidence]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The fields can supply dictionaries to the solver before the constructor's
trailing context enters scope. A solved binding from that context can refer
to a field dictionary. For example:

  Combined :: Evidence a -> forall b. Eq b => Combined a b
  compareFields (Combined Evidence) x y = compare x y

The outer constructor case binds the stored Eq dictionary. The Evidence case
binds Ord. Bind the solved evidence after all field patterns, before any
following argument patterns or guards. EqnScope records this point in the
row. Its bindings are available only after the preceding patterns match.

For an ordered telescope, store one boundary and solved binding group per
context. For example, an equality after one field can transport that
field's dictionary. Later fields may introduce more Givens before a second
context. Keep each group's bindings at its own boundary during zonking and
desugaring. The Core alternative can bind all the stored dictionaries
before the value fields.

For a context after fields without a late forall, early existential binders
are in scope during field checking. Check the fields under those skolems
and bring in the trailing Givens in a separate implication. The pattern
wrapper binds evidence from field checking before matching the fields.

A retained result binds its nominal equality after the fields. It relates
the public index to the retained field Id. A pattern on that field can
supply a second equality, for example when it matches Z. Evidence that
combines the two equalities can only enter scope after the field patterns.
Use the same trailing scope for this evidence.
-}

-- | Rename a later row's retained fields to the fields bound by the shared case.
shareRowFields :: DataCon -> [Id] -> EquationInfoNE -> DsM EquationInfoNE
shareRowFields con shared row
  | ConPat{pat_args = PrefixCon _ pats} <- firstPat row
  = do { let columns = [(new, pat) | (Just _, new, L _ pat) <-
                          zip3 (dataConRepArgBinders con) shared pats]
       ; pairs <- mapM (\(new, pat) -> (, Var new) <$> selectMatchVar ManyTy pat) columns
       ; let subst = Subst.mkOpenSubst (mkInScopeSetList shared) pairs
       ; return (renameEquation subst row) }
  | otherwise = pprPanic "shareRowFields: expected a prefix constructor" (ppr row)

{- Note [Sharing retained index constructor fields]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
For example, two S rows have proofs n ~# 'S k1 and n ~# 'S k2. The case binds
one runtime predecessor. Check that replacing k2 with k1 makes the checked
field and proof types agree. Substitute in the typed row with the same map.
The usual evidence aliases can then use the first proof for both rows. Keep
both rows' evidence bindings in the constructor alternative. The outer case
binds the shared fields lazily, and the inner match compiler compiles any
nested field patterns (for example, AsPat or BangPat) in source order.

Check this condition when the ordinary matcher reaches the index column. The
whole-index Id has already been shared by the outer package case. Earlier
constructor alternatives have also shared their fields and scoped their proofs.
Only admit a prefix or infix constructor with one virtual proof and no
existentials or result wrapper. In a linear package, the checked index
constructor may have its own retained witness. Include that witness and its
dependent payload in the same field substitution. Check both field types before
sharing the proof. The index schema check admits only the supported promoted
telescope.
-}

-- | Match the exact variable that 'selectMatchVar' selects for a field.
retainedFieldBinder :: LPat GhcTc -> Maybe Id
retainedFieldBinder (L _ (ParPat _ pat))  = retainedFieldBinder pat
retainedFieldBinder (L _ (BangPat _ pat)) = retainedFieldBinder pat
retainedFieldBinder (L _ (LazyPat _ pat)) = retainedFieldBinder pat
retainedFieldBinder (L _ (VarPat _ (L _ v)))
  | not (hasRulesOrInline (idInfo v)) = Just v
retainedFieldBinder (L _ (AsPat _ (L _ v) _))
  | not (hasRulesOrInline (idInfo v)) = Just v
retainedFieldBinder _ = Nothing

-- | Check the predicate and field types after renaming each later row's fields.
indexPatternSubsts :: NonEmpty (Pat GhcTc) -> Maybe [Subst.Subst]
indexPatternSubsts patterns = do
  first :| later <- traverse fields_and_proof patterns
  traverse (align first) later
  where
    fields_and_proof ConPat
        { pat_con = L _ (RealDataCon con), pat_args = args
        , pat_con_ext = ConPatTc { cpt_tvs = [], cpt_dicts = cvs
                                , cpt_arg_tys = tys, cpt_wrap = wrapper } }
      | Just pats <- con_arg_pats args
      , not (null cvs), all isCoVar cvs, isIdHsWrapper wrapper
      , let dom = mkTyConApp (dataConTyCon con) tys
      , (length cvs == 1 && length pats == dataConRepArity con && isNativeIndexType dom)
        || (length cvs == count isJust (dataConRepArgBinders con)
            && length pats == dataConSourceArity con && isStrictRetainedRecordType dom)
      = do fields <- traverse retainedFieldBinder pats
           return (con, fields, map varType cvs)
    fields_and_proof _ = Nothing

    con_arg_pats (PrefixCon _ pats)   = Just pats
    con_arg_pats (InfixCon _ p1 p2)   = Just [p1, p2]
    con_arg_pats (RecCon {})          = Nothing

    align (first_con, fields, proofs) (row_con, row_fields, row_proofs)
      | first_con == row_con, fields `equalLength` row_fields
      , proofs `equalLength` row_proofs
      , let pairs = zip row_fields fields
            subst = Subst.mkOpenSubst (mkInScopeSetList fields)
                       [(old, Var new) | (old, new) <- pairs, old /= new]
      , all (same_field subst) pairs
      , and (zipWith (\rp p -> eqType (deepSubstTy subst rp) p) row_proofs proofs)
      = Just subst
      | otherwise = Nothing

    same_field subst (old, new) =
      eqType (deepSubstTy subst (idType old)) (idType new)
      && eqType (deepSubstTy subst (idMult old)) (idMult new)

-- | Substitute types and evidence before compiling later pattern columns.
renameEquation :: Subst.Subst -> EquationInfo -> EquationInfo
renameEquation subst (EqnMatch pat rest) = EqnMatch (renamePattern subst pat) (renameEquation subst rest)
renameEquation subst (EqnScope binds rest)
  = EqnScope (renamePattern subst binds) (renameEquation subst rest)
renameEquation subst (EqnDone result) = EqnDone (renameCore subst <$> result)

-- | Substitute in typed pattern annotations, including evidence wrappers.
renamePattern :: forall a. Data a => Subst.Subst -> a -> a
renamePattern subst thing
  | Just v <- cast thing = put (renameRowVar subst v)
  | Just ty <- cast thing = put (deepSubstTy subst ty)
  | Just co <- cast thing = put (deepSubstCo subst co)
  | Just e <- cast thing = put (renameCore subst e)
  -- The Data instances for TcEvBinds and EvBind are opaque. In a zonked
  -- pattern, the evidence binder's type can name an earlier runtime field.
  | Just (EvBinds binds) <- cast thing = put (EvBinds (fmap rename_bind binds))
  | otherwise = gmapT (renamePattern subst) thing
  where
    put :: Typeable b => b -> a
    put updated = fromMaybe thing (cast updated)

    rename_bind bind = bind { eb_lhs = renameRowVar subst (eb_lhs bind)
                            , eb_rhs = renamePattern subst (eb_rhs bind) }

-- | Keep each variable's identity, except for a retained field being shared.
renameRowVar :: Subst.Subst -> Var -> Var
renameRowVar subst v
  | isTyVar v || isCoVar v = updateVarType (deepSubstTy subst) v
  | Just (Var new) <- Subst.lookupIdSubst_maybe subst v = new
  | otherwise = updateIdTypeAndMult (deepSubstTy subst) v

-- | Use the renamed free variables when substituting in a row's Core.
renameCore :: Subst.Subst -> CoreExpr -> CoreExpr
renameCore subst expr = Subst.substExpr combined expr
  where
    free = exprFreeVars expr
    scope = mapVarSet (renameRowVar subst) free
    combined = nonDetStrictFoldVarSet refresh (Subst.extendSubstInScopeSet subst scope) free
    refresh v env
      | isCoVar v = Subst.extendSubstWithVar env v (renameRowVar subst v)
      | otherwise = env

-----------------
compatible_pats :: (ConArgPats,a) -> (ConArgPats,a) -> Bool
-- Two constructors have compatible argument patterns if the number
-- and order of sub-matches is the same in both cases
compatible_pats (RecCon _ flds1, _) (RecCon _ flds2, _) = same_fields flds1 flds2
compatible_pats (RecCon _ flds1, _) _                   = null (rec_flds flds1)
compatible_pats _                   (RecCon _ flds2, _) = null (rec_flds flds2)
compatible_pats _                   _                   = True -- Prefix or infix con

same_fields :: HsRecFields GhcTc (LPat GhcTc) -> HsRecFields GhcTc (LPat GhcTc)
            -> Bool
same_fields flds1 flds2
  = all2 (\(L _ f1) (L _ f2)
                          -> hsRecFieldId f1 == hsRecFieldId f2)
         (rec_flds flds1) (rec_flds flds2)


-----------------
selectConMatchVars :: [Scaled Type] -> ConArgPats -> DsM [Id]
selectConMatchVars arg_tys con
  = case con of
      RecCon {}        -> newSysLocalsDs arg_tys
      PrefixCon _ ps   -> selectMatchVars (zipMults arg_tys ps)
      InfixCon _ p1 p2 -> selectMatchVars (zipMults arg_tys [p1, p2])
  where
    zipMults = zipWithEqual (\a b -> (scaledMult a, unLoc b))

conArgPats :: [Scaled Type]-- Instantiated argument types
                          -- Used only to fill in the types of WildPats, which
                          -- are probably never looked at anyway
           -> ConArgPats
           -> [LPat GhcTc]
conArgPats _arg_tys (PrefixCon _ ps) = ps
conArgPats _arg_tys (InfixCon _ p1 p2) = [p1, p2]
conArgPats  arg_tys (RecCon _ (HsRecFields { rec_flds = rpats }))
  | null rpats = map (noLocA . WildPat . scaledThing) arg_tys
        -- Important special case for C {}, which can be used for a
        -- datacon that isn't declared to have fields at all
  | otherwise  = map (hfbRHS . unLoc) rpats

{-
Note [Record patterns]
~~~~~~~~~~~~~~~~~~~~~~
Consider
         data T = T { x,y,z :: Bool }

         f (T { y=True, x=False }) = ...

We must match the patterns IN THE ORDER GIVEN, thus for the first
one we match y=True before x=False.  See #246; or imagine
matching against (T { y=False, x=undefined }): should fail without
touching the undefined.

Now consider:

         f (T { y=True, x=False }) = ...
         f (T { x=True, y= False}) = ...

In the first we must test y first; in the second we must test x
first.  So we must divide even the equations for a single constructor
T into sub-groups, based on whether they match the same field in the
same order.  That's what the (groupBy compatible_pats) grouping.

All non-record patterns are "compatible" in this sense, because the
positional patterns (T a b) and (a `T` b) all match the arguments
in order.  Also T {} is special because it's equivalent to (T _ _).
Hence the (null rpats) checks here and there.

-}
