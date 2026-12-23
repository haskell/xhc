{-# LANGUAGE MonadComprehensions #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE ViewPatterns #-}

{-# OPTIONS_GHC -Wno-incomplete-uni-patterns   #-}

{-
(c) The University of Glasgow 2006
(c) The GRASP/AQUA Project, Glasgow University, 1992-1998


The @match@ function
-}

module GHC.HsToCore.Match
   ( match, matchEquations, matchWrapper, matchSimply
   , matchSinglePat, matchSinglePatVar
   )
where

import GHC.Prelude
import GHC.Platform

import {-#SOURCE#-} GHC.HsToCore.Expr (dsLExpr)

import GHC.Types.Basic

import GHC.Driver.DynFlags
import qualified GHC.LanguageExtensions as LangExt
import GHC.Hs
import GHC.Hs.Syn.Type
import GHC.Tc.Types.Evidence
import GHC.Tc.Utils.Monad

import GHC.Rename.Utils (wrapGenSpan)

import GHC.HsToCore.Pmc
import GHC.HsToCore.Pmc.Utils
import GHC.HsToCore.Types ( LdiNablas )
import GHC.HsToCore.Monad
import GHC.HsToCore.Binds
import GHC.HsToCore.GuardedRHSs
import GHC.HsToCore.Utils
import GHC.HsToCore.Errors.Types
import GHC.HsToCore.Match.Constructor
import GHC.HsToCore.Match.Literal

import GHC.Core
import GHC.Core.Utils
import GHC.Core.FVs (exprFreeVars)
import qualified GHC.Core.Subst as Subst
import GHC.Core.Make
import GHC.Core.ConLike
import GHC.Core.DataCon
import GHC.Core.PatSyn
import GHC.Core.Type
import GHC.Core.TyCo.Compare( eqType, eqTypes )
import GHC.Core.Coercion ( eqCoercion )
import GHC.Core.TyCon
  ( isAbstractTyCon, isAlgTyCon, isFamilyTyCon, isNewTyCon
  , tyConDataCons, tyConDataCons_maybe, tyConSingleDataCon_maybe )
import GHC.Core.Multiplicity
import GHC.Builtin.WiredIn.Types

import GHC.Types.Id
import GHC.Types.Literal
import GHC.Types.SrcLoc
import GHC.Types.Var.Env (mkInScopeSet, extendInScopeSetList)
import GHC.Types.Var.Set (elemVarSet)

import GHC.Data.Maybe
import GHC.Utils.Misc
import GHC.Types.Name
import GHC.Utils.Outputable
import GHC.Utils.Panic
import GHC.Data.FastString
import GHC.Data.Bag ( listToBag )
import GHC.Core.Predicate ( isPredTy )
import GHC.Types.Unique
import GHC.Types.Unique.DFM
import GHC.Types.Unique.Set ( mkUniqSet, elementOfUniqSet )

import Control.Monad ( zipWithM, unless, when )
import Data.Foldable ( find )
import Data.List.NonEmpty (NonEmpty(..), nonEmpty)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map as Map

{-
************************************************************************
*                                                                      *
                The main matching function
*                                                                      *
************************************************************************

The function @match@ is basically the same as in the Wadler chapter
from "The Implementation of Functional Programming Languages",
except it is monadised, to carry around the name supply, info about
annotations, etc.

Notes on @match@'s arguments, assuming $m$ equations and $n$ patterns:
\begin{enumerate}
\item
A list of $n$ variable names, those variables presumably bound to the
$n$ expressions being matched against the $n$ patterns.  Using the
list of $n$ expressions as the first argument showed no benefit and
some inelegance.

\item
The second argument, a list giving the ``equation info'' for each of
the $m$ equations:
\begin{itemize}
\item
the $n$ patterns for that equation, and
\item
a list of Core bindings [@(Id, CoreExpr)@ pairs] to be ``stuck on
the front'' of the matching code, as in:
\begin{verbatim}
let <binds>
in  <matching-code>
\end{verbatim}
\item
and finally: (ToDo: fill in)

The right way to think about the ``after-match function'' is that it
is an embryonic @CoreExpr@ with a ``hole'' at the end for the
final ``else expression''.
\end{itemize}

There is a data type, @EquationInfo@, defined in module @GHC.HsToCore.Monad@.

An experiment with re-ordering this information about equations (in
particular, having the patterns available in column-major order)
showed no benefit.

\item
A default expression---what to evaluate if the overall pattern-match
fails.  This expression will (almost?) always be
a measly expression @Var@, unless we know it will only be used once
(as we do in @glue_success_exprs@).

Leaving out this third argument to @match@ (and slamming in lots of
@Var "fail"@s) is a positively {\em bad} idea, because it makes it
impossible to share the default expressions.  (Also, it stands no
chance of working in our post-upheaval world of @Locals@.)
\end{enumerate}

Note: @match@ is often called via @matchWrapper@ (end of this module),
a function that does much of the house-keeping that goes with a call
to @match@.

It is also worth mentioning the {\em typical} way a block of equations
is desugared with @match@.  At each stage, it is the first column of
patterns that is examined.  The steps carried out are roughly:
\begin{enumerate}
\item
Tidy the patterns in column~1 with @tidyEqnInfo@ (this may add
bindings to the second component of the equation-info):
\item
Now {\em unmix} the equations into {\em blocks} [w\/ local function
@match_groups@], in which the equations in a block all have the same
 match group.
(see ``the mixture rule'' in SLPJ).
\item
Call the right match variant on each block of equations; it will do the
appropriate thing for each kind of column-1 pattern.
\end{enumerate}

We are a little more paranoid about the ``empty rule'' (SLPJ, p.~87)
than the Wadler-chapter code for @match@ (p.~93, first @match@ clause).
And gluing the ``success expressions'' together isn't quite so pretty.

This  @match@ uses @tidyEqnInfo@
to get `as'- and `twiddle'-patterns out of the way (tidying), before
applying ``the mixture rule'' (SLPJ, p.~88) [which really {\em
un}mixes the equations], producing a list of equation-info
blocks, each block having as its first column patterns compatible with each other.


Note [Grouping equations]
~~~~~~~~~~~~~~~~~~~~~~~~~
Given a bunch of equations, `groupEquations` makes groups of consecutive equations,
in which the first patern of each member of a group shares the same `PatGroup`
category.
   groupEquations :: [EquationInfoNE] -> [NonEmpty (PatGroup, EquationInfoNE)]
Generally, in each NonEmpty (PatGroup, EquationInfoNE) element of the result list,
all the PatGroup's will be the same (e.g. all PgCon or all PgAny). But see (GE1)
for an exception.

We will match each group in turn, with failure falling through into the
next group.  For example
   f x           0 = ...  -- (E1)
   f !y          1 = ...  -- (E2)
   f y           2 = ...  -- (E3)
   f (Just True) _ = ...  -- (E4)
   f Nothing     _ = ...  -- (E5)
   f x           4 = ...  -- (E6)
   f _           5 = ...  -- (E7)

The initial groups are
   [E1]
   [E2,E3, .. E7]
because the bang dominates all the the equations that follow; see (GE1) below.   Once we
get inside the bang we'll again do a `groupEquations` and get groups
   [E2,E3]   -- PgAny
   [E4,E5]   -- PgCon
   [E6,E7]   -- PgAny

Wrinkles

(GE1) A bang pattern captures all the equations that follow.  For example, given
    g !x   (p,True)  = ...(E1)...
    g x    (p,False) = ...(E2)...
    g True v         = ...(E3)...
  we want to get the (p,True) and (p,False) patterns in a single group so we can share
  the matching on the pair, and we can't do that if we put (E1) and (E2) in different
  groups. See #27862.  So we build a single group /from the bang-pattern downwards/:

       Group 1:   !x   (p,True)  -> ..E1..
                  x    (p,False) -> ..E2..
                  True v         -> ..E3..

  A consequence is that in a group with a `PgBang` category, such as Group 1 above,
  the second and subsequent equations may not be headed with a bang-pattern; indeed
  their PatGroup classifiers may differ from each other.  Hence in `matchBangs`, the
  function `getBangPat` is not surprised to see a non-bang pattern.  When we do
  `getBangPat` on each equation and divide into groups again we get

       Group 1:   x   (p,True)  -> ..E1..
                  x   (p,False) -> ..E2..

       Group 2:   True v        -> ..E3..

   Now things proceeds as if there had been no bang.

(GE2) Overloaded literals: see Note [Grouping overloaded literal patterns]
-}

match :: [MatchId]        -- ^ Variables rep\'ing the exprs we\'re matching with
      -> Type             -- ^ Type of the case expression
      -> [EquationInfo]   -- ^ Info about patterns, etc
      -> DsM (MatchResult CoreExpr) -- ^ Desugared result!

match [] ty eqns = maybe (assertPprPanic (ppr ty)) combineEqnRhss $ nonEmpty eqns

match (v:vs) ty eqns    -- Eqns can be empty, but each equation is nonempty
  = assertPpr (all (isInternalName . idName . matchId) vars) (ppr vars) $
    do  { dflags <- getDynFlags

        -- Tidy the first pattern, to remove unnecessary diversity,
        -- generating auxiliary bindings if necessary
        -- See Note [Tidying patterns]
        ; let platform = targetPlatform dflags
        ; (aux_binds, tidy_eqns) <- mapAndUnzipM (tidyEqnInfo v) eqns

        -- Group the equations and match each group in turn
        -- See Note [Grouping equations]
        ; let grouped ::  [NonEmpty (PatGroup, EquationInfoNE)]
              grouped = groupEquations platform tidy_eqns

         -- Print the view patterns that are commoned up to help debug
        ; whenDOptM Opt_D_dump_view_pattern_commoning (debugViewPats grouped)

        -- Match each group separately
        ; match_results <- match_groups (xopt LangExt.LogicalTypes dflags && null vs) grouped
        ; unless (isManyTy (matchIdMult v)) $
            check_linear_fallthrough (zip grouped (NE.toList match_results))
        ; return $ foldr (.) id aux_binds <$>
            foldr1 combineMatchResults match_results
        }
  where
    vars = v :| vs

    -- A later group would match the original package after this group
    -- consumed it. Fallthrough within the package's field matrix is safe.
    check_linear_fallthrough ((group, result) : later@(_ : _))
      | not (matchCanFail result) = return ()
      | Just (_, row) <- find is_retained_package group
      = putSrcSpanDsA (getLoc (eqn_pat row)) $ failWithDs DsLinearRetainedPackageRows
      | otherwise = check_linear_fallthrough later
    check_linear_fallthrough _ = return ()

    is_retained_package (PgCon con, _) = not (null (dataConRepArgBinders con))
    is_retained_package _ = False

    dropGroup :: Functor f => f (PatGroup,EquationInfo) -> f EquationInfo
    dropGroup = fmap snd

    match_groups :: Bool -> [NonEmpty (PatGroup,EquationInfoNE)]
                 -> DsM (NonEmpty (MatchResult CoreExpr))
    match_groups _ [] = matchEmpty v ty
    -- See Note [Nominal coverage for logical cases] in GHC.HsToCore.Utils.
    match_groups check_apartness [g] = (:| []) <$> match_group check_apartness g
    match_groups _ (g:gs) = mapM (match_group False) (g :| gs)

    match_group :: Bool -> NonEmpty (PatGroup,EquationInfoNE) -> DsM (MatchResult CoreExpr)
    -- See Note [Grouping equations]
    match_group check_apartness eqns@((group,_) :| _)
        = case group of
            PgCon {}  -> matchConFamily check_apartness vars ty
                           (ne $ subGroupUniq [(c,e) | (PgCon c, e) <- eqns'])
            PgSyn {}  -> matchPatSyn     vars ty (dropGroup eqns)
            PgLit {}  -> matchLiterals   vars ty (ne $ subGroupOrd [(l,e) | (PgLit l, e) <- eqns'])
            PgAny     -> matchVariables  vars ty (dropGroup eqns)
            PgN {}    -> matchNPats      vars ty (dropGroup eqns)
            PgOverS {}-> matchNPats      vars ty (dropGroup eqns)
            PgNpK {}  -> matchNPlusKPats vars ty (dropGroup eqns)
            PgBang    -> matchBangs      vars ty (dropGroup eqns)
            PgCo {}   -> matchCoercion   vars ty (dropGroup eqns)
            PgView {} -> matchView       vars ty (dropGroup eqns)
            PgExists {} -> matchExists     vars ty (dropGroup eqns)
      where eqns' = NE.toList eqns
            ne l = case NE.nonEmpty l of
              Just nel -> nel
              Nothing -> pprPanic "match match_group" $ text "Empty result should be impossible since input was non-empty"


debugViewPats :: [NonEmpty (PatGroup, EquationInfoNE)] -> DsM ()
-- print some stuff to see what's getting grouped
-- use -dppr-debug to see the resolution of overloaded literals
--
-- FIXME: we should also warn about view patterns that should be
-- commoned up but are not
debugViewPats eqns
  | null gs   = return ()
  | otherwise = diagnosticDs (DsAggregatedViewExpressions gs)
  where
    gs :: [[LHsExpr GhcTc]]
    gs = mapMaybe gather_views eqns

    gather_views :: NonEmpty (PatGroup, EquationInfoNE) -> Maybe [LHsExpr GhcTc]
    gather_views ((PgView e _, _) :| vs) = Just (e : [ e' | (PgView e' _, _) <- vs ])
    gather_views _                       = Nothing

matchEmpty :: MatchId -> Type -> DsM (NonEmpty (MatchResult CoreExpr))
-- See Note [Empty case alternatives]
matchEmpty var res_ty = do
  dflags <- getDynFlags
  let scrut_ty = scaledThing (matchIdScaledType var)
      mk_seq = mkWildCase (matchIdExpr var) (matchIdScaledType var) res_ty
  if xopt LangExt.LogicalTypes dflags && isEmptyTy scrut_ty
    then pure [cantFailMatchResult (mk_seq [])]
    else pure [MR_Fallible (\fail -> pure (mk_seq [Alt DEFAULT [] fail]))]

matchVariables :: NonEmpty MatchId -> Type -> NonEmpty EquationInfoNE -> DsM (MatchResult CoreExpr)
-- Real true variables, just like in matchVar, SLPJ p 94
-- No binding to do: they'll all be wildcards by now (done in tidy)
matchVariables (_ :| vars) ty eqns = match vars ty $ NE.toList $ shiftEqns eqns

matchBangs :: NonEmpty MatchId -> Type -> NonEmpty EquationInfoNE -> DsM (MatchResult CoreExpr)
-- See (GE1) in Note [Grouping equations]
matchBangs (var :| vars) ty eqns@(first :| _)
  = do  { indices <- getRuntimeIndices
        -- See Note [Forcing a linear runtime index] in GHC.HsToCore.Utils.
        ; when (isOneTy (matchIdMult var) && matchId var `elemVarSet` indices) $
            let report = failWithDs DsLinearRetainedIndexBang
            in case first of
                 EqnMatch { eqn_pat = pat } ->
                   putSrcSpanDsA (getLoc (getBangPat pat)) report
                 _ -> report
        ; match_result <- match (var:vars) ty $ NE.toList $
            decomposeFirstPat getBangPat <$> eqns
        ; return (mkEvalMatchResult indices (matchId var) match_result) }

matchCoercion :: NonEmpty MatchId -> Type -> NonEmpty EquationInfoNE -> DsM (MatchResult CoreExpr)
-- Match against a coercion pattern (CoPat)
matchCoercion (var :| vars) ty eqns@(eqn1 :| _)
  = do  { let XPat (CoPat wrap pat _) = firstPat eqn1
              inner_eqns = NE.toList $ decomposeFirstPat getCoPat <$> eqns
        ; case hsWrapperCast_maybe wrap of
            -- The wrapper is a cast: push it into the scrutinee.
            Just mco -> match (var `castMatchId` mco : vars) ty inner_eqns
            Nothing ->
              do { let pat_ty' = hsPatType pat
                 ; var' <- newUniqueId (matchId var) (matchIdMult var) pat_ty'
                 ; match_result <- match (cloneMatchId var var' : vars) ty inner_eqns
                 ; dsHsWrapper wrap $ \core_wrap -> do
                 { let bind = NonRec var' (core_wrap (matchIdExpr var))
                 ; return (mkCoLetMatchResult bind match_result) } } }

-- | Open the package once for this group at the selected match column.
matchExists :: NonEmpty MatchId -> Type -> NonEmpty EquationInfoNE
            -> DsM (MatchResult CoreExpr)
matchExists (var :| vars) ty eqns@(first :| _)
  | XPat (NativeExistsPat _ witness payload _ _) <- firstPat first
  = do { results <- traverse (match_row witness payload) eqns
       ; return (fmap (Unpack witness payload (matchIdExpr var))
                     (foldr1 combineMatchResults results)) }
  where
    match_row witness payload eqn
      | XPat (NativeExistsPat _ row_witness row_payload ev_binds pat) <- firstPat eqn
      = dsTcEvBinds ev_binds $ \binds ->
        do { result <- match (cloneMatchId var row_payload : vars) ty
                              [decomposeFirstPat (fmap (const pat)) eqn]
           ; let share body
                   | row_witness == witness = body
                   | otherwise =
                       let scope = mkInScopeSet (exprFreeVars body)
                                     `extendInScopeSetList` [witness, payload]
                           subst = Subst.mkOpenSubst scope
                                     [(row_witness, Type (mkTyVarTy witness)),
                                      (row_payload, Var payload)]
                       in Subst.substExpr subst body
           ; return (fmap (share . mkCoreLets binds) result) }
      | otherwise = panic "matchExists: incompatible row"
matchExists _ _ _ = panic "matchExists"

matchView :: NonEmpty MatchId -> Type -> NonEmpty EquationInfoNE -> DsM (MatchResult CoreExpr)
-- Apply the view function to the scrutinee and then match that
matchView (var :| vars) ty eqns@(eqn1 :| _)
  = do  { -- we could pass in the expr from the PgView,
         -- but this needs to extract the pat anyway
         -- to figure out the type of the fresh variable
         let TcViewPat viewExpr pat = firstPat eqn1
         -- do the rest of the compilation
        ; let pat_ty' = hsLPatType pat
        ; var' <- newUniqueId (matchId var) (matchIdMult var) pat_ty'
        ; match_result <- match (cloneMatchId var var' : vars) ty $ NE.toList $
            decomposeFirstPat getViewPat <$> eqns
         -- compile the view expressions
        ; viewExpr' <- dsLExpr viewExpr
        ; return (mkViewMatchResult var'
                    (mkCoreApp viewExpr' (matchIdExpr var))
                    match_result) }

-- decompose the first pattern and leave the rest alone
decomposeFirstPat :: (LPat GhcTc -> LPat GhcTc) -> EquationInfoNE -> EquationInfoNE
decomposeFirstPat extract eqn@(EqnMatch { eqn_pat = pat }) = eqn { eqn_pat = extract pat }
decomposeFirstPat _ _ = panic "decomposeFirstPat"

getCoPat :: LPat GhcTc -> LPat GhcTc
getCoPat (L loc (XPat (CoPat _ pat _))) = L loc pat
getCoPat _ = panic "getCoPat"

getViewPat :: LPat GhcTc -> LPat GhcTc
getViewPat (L _ (TcViewPat _ pat)) = pat
getViewPat _                       = panic "getViewPat"

getBangPat :: LPat GhcTc -> LPat GhcTc
-- See (GE1) in Note [Grouping equations] for why it's expected
-- that `getBangPat` may be passed a non-bang pattern.
getBangPat (L _ (BangPat _ pat)) = pat
getBangPat pat                   = pat


-- | Use this pattern synonym to match on a 'ViewPat'.
--
-- N.B.: View patterns can occur inside HsExpansions.
pattern TcViewPat :: LHsExpr GhcTc -> LPat GhcTc -> Pat GhcTc
pattern TcViewPat viewExpr pat <- (getTcViewPat -> (viewExpr, pat))

getTcViewPat :: Pat GhcTc -> (LHsExpr GhcTc, LPat GhcTc)
getTcViewPat (ViewPat _ viewLExpr pat)  = (viewLExpr, pat)
getTcViewPat (XPat (ExpansionPat  _ p)) = getTcViewPat p
getTcViewPat p = pprPanic "getTcViewPat" (ppr p)

{-
Note [Empty case alternatives]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The list of EquationInfo can be empty, arising from
    case x of {}   or    \case {}
In that situation we desugar to
    case x of { _ -> error "pattern match failure" }
The *desugarer* isn't certain whether there really should be no
alternatives, so it adds a default case, as it always does.  A later
pass may remove it if it's inaccessible.  (See also Note [Empty case
alternatives] in GHC.Core.) With LogicalTypes, the desugarer uses an
empty alternative list when 'isEmptyTy' proves that no constructor can
match. The original Core checker can then see the proof of emptiness.
The case still evaluates the scrutinee, including when it is bottom.
See Note [Checked indexed decisions] in GHC.Core.Termination.

We do *not* desugar simply to
   error "empty case"
or some such, because 'x' might be bound to (error "hello"), in which
case we want to see that "hello" exception, not (error "empty case").
See also the "lifted case" discussion in Note [Case elimination] in GHC.Core.Opt.Simplify.


************************************************************************
*                                                                      *
                Tidying patterns
*                                                                      *
************************************************************************

Note [Tidying patterns]
~~~~~~~~~~~~~~~~~~~~~~~
`tidyEqninfo` tidies up the leftmost pattern in an `EquationInfo`, given the
variable `v` which will be scrutinised. This makes desugaring the pattern match
simpler by transforming some of the patterns to simpler forms. (Tuples to
Constructor Patterns)

Among other things in the resulting Pattern:
* Variables and irrefutable(lazy) patterns are replaced by Wildcards
* As patterns are replaced by the patterns they wrap.

The bindings created by the above patterns are put into the returned wrapper
instead.  This means a definition of the form:
  f x = rhs
when called with v get's desugared to the equivalent of:
  let x = v
  in
  f _ = rhs

The same principle holds for as patterns (@) and irrefutable/lazy patterns (~).  In
the case of irrefutable patterns the irrefutable pattern is pushed into the binding.

Pattern Constructors which only represent syntactic sugar are converted into their
desugared representation.  This usually means converting them to Constructor
patterns but for some depends on enabled extensions. (Eg OverloadedLists)

GHC also tries to convert overloaded Literals into regular ones.

The result of this tidying is that the column of patterns will include
only these which can be assigned a PatternGroup (see patGroup).

(TP1) We may call `tidyPat` on the same pattern more than once, principally because
   of the treatment of bang-patterns; see (GE1) in Note [Grouping equations].
   So (slightly hackily) we wrap tidied patterns in GeneratedSrcSpan to signal this.
   See `wrapGenSpan` calls in `tidyLPat`.

(TP2) Tidying is a convenient place to warn about overflowed literal values. We
  can't do it in the typechecker because the types are not settled.  See the
  `tidyPat1` equations for `LitPat`, `NPat`, `NPlusKPat`.  But we only want to
  want /once/; hence, for these cases:
    (a) the `unlessInGenCode` check, in turn relying on (TP1).
    (b) wrap the result with `wrapGenSpan`
-}

tidyEqnInfo :: MatchId -> EquationInfo
            -> DsM (DsWrapper, EquationInfo)
        -- DsM'd because of internal call to dsLHsBinds
        --      and mkSelectorBinds.
        -- "tidy1" does the interesting stuff, looking at
        -- one pattern and fiddling the list of bindings.
        --
        -- POST CONDITION: head pattern in the EqnInfo is
        --      one of these for which patGroup is defined.

tidyEqnInfo _ eqn@(EqnDone {}) = return (idDsWrapper, eqn)
tidyEqnInfo v (EqnScope binds rest) = do
  (wrap, eqn) <- tidyEqnInfo v rest
  return (mkCoreLets binds . wrap, eqn)

tidyEqnInfo v eqn@(EqnMatch { eqn_pat = pat })
  = do { (wrap, pat') <- tidyLPat v pat
       ; return (wrap, eqn{ eqn_pat = pat' }) }

tidyLPat :: MatchId     -- The scrutinee
         -> LPat GhcTc  -- The pattern against which it is to be matched
         -> DsM (DsWrapper,     -- Extra bindings to do before the match
                 LPat GhcTc)    -- Equivalent pattern

-------------------------------------------------------
--      (pat', mr') = tidyLPat v pat mr
-- tidies the *outer level only* of pat, giving pat'
-- It eliminates many pattern forms (as-patterns, variable patterns,
-- list patterns, etc) and returns any created bindings in the wrapper.

tidyLPat v (L _ (ParPat _ pat))        = tidyLPat v pat  -- Drop parens
tidyLPat v (L _ (SigPat _ pat _))      = tidyLPat v pat  -- Drop signatures
tidyLPat v (L _ (ModifiedPat _ _ pat)) = tidyLPat v pat  -- Drop modifiers

tidyLPat v (L _ (BangPat _ p))         = tidy_bang_pat v p

        -- case v of { x -> mr[] }
        -- = case v of { _ -> let x=v in mr[] }
tidyLPat v (L loc (VarPat _ (L _ var)))
  = return (bindMatchId var v, L loc (WildPat (idType var)))

        -- case v of { x@p -> mr[] }
        -- = case v of { p -> let x=v in mr[] }
tidyLPat v (L _ (AsPat _ (L _ var) pat))
  = do  { (wrap, pat') <- tidyLPat v pat
        ; return (bindMatchId var v . wrap, pat') }

{- now, here we handle lazy patterns:
    tidyLPat v ~p bs = (v, v1 = case v of p -> v1 :
                        v2 = case v of p -> v2 : ... : bs )

    where the v_i's are the binders in the pattern.

    ToDo: in "v_i = ... -> v_i", are the v_i's really the same thing?

    The case expr for v_i is just: match [v] [(p, [], \ x -> Var v_i)] any_expr
-}

tidyLPat v (L loc (LazyPat _ lpat))
    -- This is a convenient place to check for unlifted types under a lazy pattern.
    -- Doing this check during type-checking is unsatisfactory because we may
    -- not fully know the zonked types yet. We sure do here.
  = putSrcSpanDsA loc $
        -- This putSrcSpan sets the location for
        -- (a) the `DsLazyPatCantBindVarsOfUnliftedType` warning
        -- (b) pattern-match overlap warnings inside `mkSelectorBinds`
        --     (which ultimately calls `pmcPatBind`)
    do  { let unlifted_bndrs = filter (isUnliftedType . idType) $
                               collectPatBinders CollNoDictBinders lpat
            -- NB: the binders can't be representation-polymorphic,
            --     so we're OK to call isUnliftedType
        ; unless (null unlifted_bndrs) $
          diagnosticDs (DsLazyPatCantBindVarsOfUnliftedType unlifted_bndrs)

        ; (_,sel_prs) <- mkSelectorBinds [] lpat LazyPatCtx (matchIdExpr v)
        ; let sel_binds = [NonRec b rhs | (b, rhs) <- sel_prs, not (same_match_var b rhs)]
        ; return (mkCoreLets sel_binds, L loc (WildPat (matchIdType v))) }
  where
    -- A lazy variable selector can already be the match binder. A second
    -- binding of that Id would shadow the runtime index in dependent types.
    same_match_var b (Var scrut) = b == scrut && scrut == matchId v
    same_match_var _ _ = False

tidyLPat _ (L _ (ListPat ty pats))
  = return (idDsWrapper, list_ConPat)
  where
    list_ConPat = foldr (\ x y -> mkPrefixConPat consDataCon [x, y] [ty])
                        (mkNilPat ty)
                        pats

tidyLPat _ (L _ (TuplePat tys pats boxity))
  = return (idDsWrapper, tuple_ConPat)
  where
    arity = length pats
    tuple_ConPat = mkPrefixConPat (tupleDataCon boxity arity) pats tys'
    tys' = case boxity of
             Unboxed -> map getRuntimeRep tys ++ tys
             Boxed   -> tys
           -- See Note [Unboxed tuple RuntimeRep vars] in TyCon

tidyLPat _ (L _ (SumPat tys pat alt arity))
  = return (idDsWrapper, sum_ConPat)
  where
    sum_ConPat = mkPrefixConPat (sumDataCon alt arity) [pat] (map getRuntimeRep tys ++ tys)
                 -- See Note [Unboxed tuple RuntimeRep vars] in TyCon

-- LitPats: we *might* be able to replace these w/ a simpler form
tidyLPat _ (L loc (LitPat _ lit))
  = do { unlessInGenCode loc $ warnAboutOverflowedLit lit
            -- Overflow warnings: see (TP2) in Note [Tidying patterns]
       ; return (idDsWrapper, wrapGenSpan $ tidyLitPat lit) }

-- NPats: we *might* be able to replace these w/ a simpler form
tidyLPat _ (L loc (NPat ty (L _ lit@OverLit { ol_val = v }) mb_neg eq))
  = do { unlessInGenCode loc $ warnAboutOverflowedOverLit lit'
            -- Overflow warnings: see (TP2) in Note [Tidying patterns]
       ; return (idDsWrapper, wrapGenSpan $ tidyNPat lit mb_neg eq ty) }
  where
    lit' | Just _ <- mb_neg = lit{ ol_val = negateOverLitVal v }
         | otherwise        = lit

-- NPlusKPat: we may want to warn about the literals
tidyLPat _ (L loc n@(NPlusKPat _ _ (L _ lit1) lit2 _ _))
  = do { unlessInGenCode loc $
         do { warnAboutOverflowedOverLit lit1
            ; warnAboutOverflowedOverLit lit2 }
            -- Overflow warnings: see (TP2) in Note [Tidying patterns]
       ; return (idDsWrapper, wrapGenSpan n) }

tidyLPat _ (L loc (OrPat ty lpats))
  -- See Note [Implementation of OrPatterns]. We desugar
  --   (1; 2; 3)
  -- to
  --   ((\case 1 -> True; 2 -> True; 3 -> True; _ -> False) -> True)
  = return ( idDsWrapper
           , L loc $ ViewPat ty (noLocA (HsLam noAnn LamCase mg))
                                (mkPrefixConPat trueDataCon [] []) )
  where
    mg :: MatchGroup GhcTc (LHsExpr GhcTc)
    mg = MG mgtc (noLocA (map match_true (NE.toList lpats)
                          ++ [match_false (noLocA $ WildPat ty)]))
    mgtc = MatchGroupTc
       { mg_arg_tys = [tymult ty]
       , mg_res_ty = boolTy
       , mg_origin = Generated OtherExpansion SkipPmc
           -- The or-pattern has already been PM-checked;
           -- checking the desugaring only leads to confusing warnings
       }
    match_true :: LPat GhcTc -> LMatch GhcTc (LHsExpr GhcTc)
    match_true lpat = mk_match lpat (hs_var trueDataConId)
    match_false :: LPat GhcTc -> LMatch GhcTc (LHsExpr GhcTc)
    match_false lpat = mk_match lpat (hs_var falseDataConId)
    mk_match :: LPat GhcTc -> LHsExpr GhcTc -> LMatch GhcTc (LHsExpr GhcTc)
    mk_match lpat body = noLocA $ Match noExtField CaseAlt (noLocA [lpat]) (single_grhs body)

    hs_var :: Var -> LHsExpr GhcTc
    hs_var v = noLocA $ mkHsVar (noLocA v)

    single_grhs :: LHsExpr GhcTc -> GRHSs GhcTc (LHsExpr GhcTc)
    single_grhs e = GRHSs emptyComments [noLocA $ GRHS noAnn [] e]
                          (noLocA $ EmptyLocalBinds noExtField)

-- Unwrap reflexive CoPats before pattern classification.
-- See Note [Eliminating reflexive CoPats].
tidyLPat v (L loc (XPat (CoPat wrap pat _)))
  | isReflHsWrapper wrap
  = tidyLPat v (L loc pat)

-- Everything else goes through unchanged...
tidyLPat _ non_interesting_pat
  = return (idDsWrapper, non_interesting_pat)

{- Note [Eliminating reflexive CoPats]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
During pattern typechecking, `matchExpectedConTy` can defer an equality on an
unfilled type metavariable (such as `(:+:) f1 g1 a ~# h0 a`) into a coercion
hole and wrap the constructor pattern in `CoPat (WpCast (SubCo hole))`. If a
later branch unifies `h0` directly, `matchExpectedConTy` sees the resolved
`TyConApp` and emits a bare `ConPat` with no `CoPat`.

After constraint solving and zonking fill `hole` with `Refl`, keeping the
no-op `CoPat` around the earlier constructor pattern classifies that branch as
`PgCo` while the later branch is `PgCon`. `groupEquations` then splits an
exhaustive constructor match across two separate `case` expressions. Under
`-XLinearTypes`, the first `case` acquires an unreachable `__DEFAULT` branch
that does not consume its multiplicity-polymorphic scrutinee, which fails Core
Lint's linearity check.

Both `zonk_pat` and `tidyLPat` strip `CoPat` wrappers whose zonked `HsWrapper`
is reflexive (`isReflCo`, where the left and right types are identical) so that
all constructor branches stay in the same `PgCon` group.
-}

--------------------
tidy_bang_pat :: MatchId -> LPat GhcTc
              -> DsM (DsWrapper, LPat GhcTc)

-- Push the bang-pattern inwards, in the hope that it may disappear next time
--   AsPat  !(x@p)     -->  x@(!p)
--   CoPat  !(p |> co) -->  (!p) |> co
--   OrPat  !(p || q)  -->  (!p || !q)
tidy_bang_pat v (L l (AsPat x v' p))
  = tidyLPat v (L l (AsPat x v' (L l (BangPat noExtField p))))
tidy_bang_pat v (L l (XPat (CoPat w p t)))
  = tidyLPat v (L l (XPat $ CoPat w (BangPat noExtField (L l p)) t))
tidy_bang_pat v (L l (OrPat x (p:|ps))) -- push bang into first pat alt
  = tidyLPat v (L l (OrPat x (L l (BangPat noExtField p) :| ps)))

-- Discard par/sig/bang under a bang
--    !(p)      -->   !p
--    !(p::ty)  -->   !p
--    !(!p)     -->   !p
tidy_bang_pat v (L _ (ParPat _ lp))   = tidy_bang_pat v lp
tidy_bang_pat v (L _ (SigPat _ lp _)) = tidy_bang_pat v lp
tidy_bang_pat v (L _ (BangPat _ lp))  = tidy_bang_pat v lp

-- Discard bang around strict pattern
--    e.g.  !(Just p)  -->  Just p
tidy_bang_pat v lp@(L _ (LitPat {}))   = tidyLPat v lp
tidy_bang_pat v lp@(L _ (ListPat {}))  = tidyLPat v lp
tidy_bang_pat v lp@(L _ (TuplePat {})) = tidyLPat v lp
tidy_bang_pat v lp@(L _ (SumPat {}))   = tidyLPat v lp

-- Data/newtype constructors
tidy_bang_pat v lp@(L l p@(ConPat { pat_con = L _ (RealDataCon dc)
                                  , pat_args = args
                                  , pat_con_ext = ConPatTc
                                      { cpt_arg_tys = arg_tys
                                  } }))
  -- Newtypes: push bang inwards (#9844)
  | isNewTyCon (dataConTyCon dc)
  , (ty:_) <- dataConInstArgTys dc arg_tys
  = tidyLPat v (L l (p { pat_args = push_bang_into_newtype_arg l (scaledThing ty) args }))

  -- Discard bang around non-newtype data constructors
  | otherwise
  = tidyLPat v lp

-------------------
-- Default case, leave the bang there:
--    VarPat,
--    LazyPat,
--    WildPat,
--    ViewPat,
--    pattern synonyms (ConPatOut with PatSynCon)
--    NPat,
--    NPlusKPat
--
-- For LazyPat, remember that it's semantically like a VarPat
--  i.e.  !(~p) is not like ~p, or p!  (#8952)
--
-- NB: SigPatIn, ConPatIn should not happen

tidy_bang_pat _ lp = return (idDsWrapper, wrapGenSpan $ BangPat noExtField lp)

-------------------
push_bang_into_newtype_arg :: SrcSpanAnnA
                           -> Type -- The type of the argument we are pushing
                                   -- onto
                           -> HsConPatDetails GhcTc -> HsConPatDetails GhcTc
-- See Note [Bang patterns and newtypes]
-- We are transforming   !(N p)   into   (N !p)
push_bang_into_newtype_arg l _ty (PrefixCon x (arg:args))
  = assert (null args) $
    PrefixCon x [L l (BangPat noExtField arg)]
push_bang_into_newtype_arg l _ty (RecCon x rf)
  | HsRecFields { rec_flds = L lf fld : flds } <- rf
  , HsFieldBind { hfbRHS = arg } <- fld
  = assert (null flds) $
    RecCon x (rf { rec_flds = [L lf (fld { hfbRHS
                                           = L l (BangPat noExtField arg) })] })
push_bang_into_newtype_arg l ty (RecCon _ rf) -- If a user writes !(T {})
  | HsRecFields { rec_flds = [] } <- rf
  = PrefixCon noExtField [L l (BangPat noExtField (noLocA (WildPat ty)))]
push_bang_into_newtype_arg _ _ cd
  = pprPanic "push_bang_into_newtype_arg" (pprConArgs cd)

{-
Note [Bang patterns and newtypes]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
For the pattern  !(Just pat)  we can discard the bang, because
the pattern is strict anyway. But for !(N pat), where
  newtype NT = N Int
we definitely can't discard the bang.  #9844.

So what we do is to push the bang inwards, in the hope that it will
get discarded there.  So we transform
   !(N pat)   into    (N !pat)

But what if there is nothing to push the bang onto? In at least one instance
a user has written !(N {}) which we translate into (N !_). See #13215


\noindent
{\bf Previous @matchTwiddled@ stuff:}

Now we get to the only interesting part; note: there are choices for
translation [from Simon's notes]; translation~1:
\begin{verbatim}
deTwiddle [s,t] e
\end{verbatim}
returns
\begin{verbatim}
[ w = e,
  s = case w of [s,t] -> s
  t = case w of [s,t] -> t
]
\end{verbatim}

Here \tr{w} is a fresh variable, and the \tr{w}-binding prevents multiple
evaluation of \tr{e}.  An alternative translation (No.~2):
\begin{verbatim}
[ w = case e of [s,t] -> (s,t)
  s = case w of (s,t) -> s
  t = case w of (s,t) -> t
]
\end{verbatim}

************************************************************************
*                                                                      *
\subsubsection[improved-unmixing]{UNIMPLEMENTED idea for improved unmixing}
*                                                                      *
************************************************************************

We might be able to optimise unmixing when confronted by
only-one-constructor-possible, of which tuples are the most notable
examples.  Consider:
\begin{verbatim}
f (a,b,c) ... = ...
f d ... (e:f) = ...
f (g,h,i) ... = ...
f j ...       = ...
\end{verbatim}
This definition would normally be unmixed into four equation blocks,
one per equation.  But it could be unmixed into just one equation
block, because if the one equation matches (on the first column),
the others certainly will.

You have to be careful, though; the example
\begin{verbatim}
f j ...       = ...
-------------------
f (a,b,c) ... = ...
f d ... (e:f) = ...
f (g,h,i) ... = ...
\end{verbatim}
{\em must} be broken into two blocks at the line shown; otherwise, you
are forcing unnecessary evaluation.  In any case, the top-left pattern
always gives the cue.  You could then unmix blocks into groups of...
\begin{description}
\item[all variables:]
As it is now.
\item[constructors or variables (mixed):]
Need to make sure the right names get bound for the variable patterns.
\item[literals or variables (mixed):]
Presumably just a variant on the constructor case (as it is now).
\end{description}

************************************************************************
*                                                                      *
*  matchWrapper: a convenient way to call @match@                      *
*                                                                      *
************************************************************************
\subsection[matchWrapper]{@matchWrapper@: a convenient interface to @match@}

Calls to @match@ often involve similar (non-trivial) work; that work
is collected here, in @matchWrapper@.  This function takes as
arguments:
\begin{itemize}
\item
Typechecked @Matches@ (of a function definition, or a case or lambda
expression)---the main input;
\item
An error message to be inserted into any (runtime) pattern-matching
failure messages.
\end{itemize}

As results, @matchWrapper@ produces:
\begin{itemize}
\item
A list of variables (@Locals@) that the caller must ``promise'' to
bind to appropriate values; and
\item
a @CoreExpr@, the desugared output (main result).
\end{itemize}

The main actions of @matchWrapper@ include:
\begin{enumerate}
\item
Flatten the @[TypecheckedMatch]@ into a suitable list of
@EquationInfo@s.
\item
Create as many new variables as there are patterns in a pattern-list
(in any one of the @EquationInfo@s).
\item
Create a suitable ``if it fails'' expression---a call to @error@ using
the error-string input; the {\em type} of this fail value can be found
by examining one of the RHS expressions in one of the @EquationInfo@s.
\item
Call @match@ with all of this information!
\end{enumerate}
-}

-- Note [matchWrapper scrutinees]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- There are three possible cases for matchWrapper's scrutinees argument:
--
-- 1. Nothing   Used for FunBind, HsLam, HsLamcase, where there is no explicit scrutinee
--              The MatchGroup may have matchGroupVisArity of 0 or more. Examples:
--                  f p1 q1 = ... -- matchGroupVisArity 2
--                  f p2 q2 = ...
--
--                  \cases | g1 -> ... -- matchGroupArity 0
--                         | g2 -> ...
--
-- 2. Just [e]  Used for HsCase, RecordUpd; exactly one scrutinee
--              The MatchGroup has matchGroupVisArity of exactly 1. Example:
--                  case e of p1 -> e1 -- matchGroupVisArity 1
--                            p2 -> e2
--
-- 3. Just es   Used for HsCmdLamCase; zero or more scrutinees
--              The MatchGroup has matchGroupArity of (length es). Example:
--                  \cases p1 q1 -> returnA -< ... -- matchGroupVisArity 2
--                         p2 q2 -> ...

matchWrapper
  :: HsMatchContextRn                  -- ^ For shadowing warning messages
  -> Maybe [CoreExpr]                  -- ^ Already-desugared scrutinee(s)
                                       -- see Note [matchWrapper scrutinees]
  -> MatchGroup GhcTc (LHsExpr GhcTc)  -- ^ Matches being desugared
  -> DsM ([Id], CoreExpr)              -- ^ Results (usually passed to 'match')

{-
 There is one small problem with the Lambda Patterns, when somebody
 writes something similar to:
\begin{verbatim}
    (\ (x:xs) -> ...)
\end{verbatim}
 he/she don't want a warning about incomplete patterns, that is done with
 the flag @opt_WarnSimplePatterns@.
 This problem also appears in the:
\begin{itemize}
\item @do@ patterns, but if the @do@ can fail
      it creates another equation if the match can fail
      (see @GHC.HsToCore.Expr.doDo@ function)
\item @let@ patterns, are treated by @matchSimply@
   List Comprehension Patterns, are treated by @matchSimply@ also
\end{itemize}

We can't call @matchSimply@ with Lambda patterns,
due to the fact that lambda patterns can have more than
one pattern, and match simply only accepts one pattern.

JJQC 30-Nov-1997
-}

matchWrapper source_ctxt scrs (MG { mg_alts = L _ matches
                           , mg_ext = MatchGroupTc arg_tys rhs_ty origin
                           })
  = withRuntimeIndexTypes (rhs_ty : map scaledThing arg_tys ++ map idType pattern_binders) $
    do  { dflags <- getDynFlags
        ; locn   <- getSrcSpanDs
        ; new_vars    <- case matches of
                           []    -> newSysLocalsDs arg_tys
                           (m:_) ->
                            selectMatchVars (zipWithEqual
                                              (\a b -> (scaledMult a, unLoc b))
                                                arg_tys
                                                (fst (evaluated_alias dflags (hsLMatchPats m))))

        -- Pattern match check warnings for /this match-group/.
        -- @rhss_nablas@ is a flat list of covered Nablas for each RHS.
        -- Each Match will split off one Nablas for its RHSs from this.
        ; let pm_checked
                | clause_coverage = exhaustive dflags source_ctxt && not (isSyntacticallyExhaustiveMatches matches)
                | otherwise       = isMatchContextPmChecked dflags origin ctxt
        ; tracePm "matchWrapper"
          (vcat [ ppr ctxt
                , text "scrs" <+> ppr scrs
                , text "matches group" <+> ppr matches
                , text "new_vars" <+> ppr new_vars
                , text "matchPmChecked" <+> ppr pm_checked])
        ; case (clause_outer_constructors, new_vars, scrs) of
            (Just cons, [var], Just [scrut]) ->
              addCoreScrutTmCs [scrut] [var] $
                pmcClauseConstructors (DsMatchContext source_ctxt locn) var cons
            _ -> return ()
        ; matches_nablas <-
            if pm_checked
               -- See Note [Expanding HsDo with XXExprGhcRn] Part 1. Wrinkle 1 for
               -- pmc for pattern synonyms

            -- See Note [Long-distance information] in GHC.HsToCore.Pmc
            then addCoreScrutTmCs (concat scrs) new_vars $
                 -- An evidence argument of a retained match group holds in
                 -- every row. See Note [Implicit absurd clauses of retained
                 -- matches] in GHC.HsToCore.Pmc.Utils.
                 addTyCs origin (listToBag (filter (isPredTy . idType) new_vars)) $
                 (if clause_coverage then pmcMatchesExhaustive else pmcMatches)
                   origin (DsMatchContext source_ctxt locn) (map scaledThing arg_tys) new_vars matches

            -- When we're not doing PM checks on the match group,
            -- we still need to propagate long-distance information
            -- (including GADT pattern evidence from skipped dependent dispatches).
            -- When the shared totality pass is active, also verify
            -- exhaustiveness of non-trivially-exhaustive SkipPmc match groups
            -- without emitting user diagnostics.
            -- See Note [Long-distance information in matchWrapper],
            -- Note [Pattern evidence in skipped match groups] in GHC.HsToCore.Pmc,
            -- and Note [Sharing desugaring with totality checking] in GHC.Tc.Gen.Totality.
            else do { mb_tot_ref <- dsTotalityIncompleteRef
                    ; case (mb_tot_ref, origin) of
                        (Just tot_ref, Generated reason SkipPmc)
                          | exhaustive dflags ctxt
                          , not (isSyntacticallyExhaustiveMatches matches)
                          -> let checked_origin = Generated reason DoPmc
                             in addCoreScrutTmCs (concat scrs) new_vars $
                                addTyCs checked_origin (listToBag (filter (isPredTy . idType) new_vars)) $
                                pmcMatchesTotalityOnly tot_ref checked_origin (DsMatchContext ctxt locn) new_vars matches
                        _ | needToRunPmCheck dflags FromSource
                          -> addTyCs FromSource (listToBag (filter (isPredTy . idType) new_vars)) $ do
                               ldi_nablas <- getLdiNablas
                               initNablasMatchesWithPatEvs ldi_nablas matches
                          | otherwise
                          -> do { ldi_nablas <- getLdiNablas
                                ; pure (initNablasMatches ldi_nablas matches) } }

        -- See Note [Coverage checking under total arguments] in GHC.HsToCore.Pmc.
        ; assume_total <- dsAssumeTotalArgs
        ; let total_arg_vars
                | assume_total, isTotalArgMatchCtxt ctxt = new_vars
                | otherwise                              = []
        ; eqns_info   <- addDsTotalVars total_arg_vars $
                         zipWithM mk_eqn_info matches matches_nablas

        -- See Note [Implicit absurd clauses of retained matches] in
        -- GHC.HsToCore.Pmc.Utils.
        ; let forced = retainedAbsurdForcedVars new_vars matches
        ; result_expr <- discard_warnings_if_skip_pmc origin $
                         matchEquationsForcing forced ctxt new_vars eqns_info rhs_ty

        ; return (new_vars, result_expr) }
  where
    -- See Note [Coverage of lowered foreach equations] in GHC.Tc.Gen.Match.
    clause_coverage = case (origin, source_ctxt, scrs) of
      (Generated OtherExpansion DoPmc, FunRhs{}, Just [_]) -> True
      _ -> False
    clause_outer_constructors = case (origin, source_ctxt, scrs) of
      (Generated (DepClauseCoverage keys) SkipPmc, FunRhs{}, Just [_])
        | dc : _ <- [dc | m <- matches, [L _ pat] <- [hsLMatchPats m]
                        , Just dc <- [matchDataConPat (const True) pat]]
        -> let source_cons = mkUniqSet keys
           in Just [con | con <- tyConDataCons (dataConTyCon dc)
                        , getUnique con `elementOfUniqSet` source_cons]
      _ -> Nothing
    ctxt | clause_coverage || isJust clause_outer_constructors = CaseAlt
         | otherwise                                          = source_ctxt

    pattern_binders = concatMap (collectPatsBinders CollWithDictBinders . hsLMatchPats) matches

    -- See Note [Desugaring evaluated constructor aliases].
    evaluated_alias dflags pats
      | CaseAlt <- ctxt
      , xopt LangExt.LogicalTypes dflags
      , [pat] <- pats
      , L _ (AsPat _ (L _ alias) inner) <- strip_parens pat
      , isNativeClosedIndexType (idType alias)
      , Just value <- evaluated_pattern inner
      , exprType value `eqType` idType alias
      = ([inner], Just (NonRec alias value))
      | otherwise = (pats, Nothing)

    evaluated_pattern pat
      | L _ ConPat { pat_con = L _ (RealDataCon con)
                   , pat_con_ext = ConPatTc { cpt_arg_tys = tys, cpt_tvs = []
                                            , cpt_dicts = [] }
                   , pat_args = PrefixCon _ fields } <- strip_parens pat
      , isVanillaDataCon con
      , Nothing <- dataConWrapId_maybe con
      , equalLength fields (dataConRepArgTys con)
      , Just args <- traverse evaluated_pattern fields
      = Just (mkCoreConApps con (map Type tys ++ args))
      | otherwise = Nothing

    strip_parens (L _ (ParPat _ inner)) = strip_parens inner
    strip_parens pat = pat

    -- Called once per equation in the match, or alternative in the case
    mk_eqn_info :: LMatch GhcTc (LHsExpr GhcTc)
                -> (LdiNablas, NonEmpty LdiNablas)
                -> DsM EquationInfo
    mk_eqn_info (L _ (Match { m_pats = L _ pats, m_grhss = grhss })) (pat_nablas, rhss_nablas)
      = do { dflags <- getDynFlags
           ; let (pats', alias_bind) = evaluated_alias dflags pats
                 upats = map (decideMatchBangHood origin dflags) pats'
           -- pat_nablas is the covered set *after* matching the pattern, but
           -- before any of the GRHSs. We extend the environment with pat_nablas
           -- (via updPmNablas) so that the where-clause of 'grhss' can profit
           -- from that knowledge (#18533)
           ; match_result <- updPmNablas pat_nablas $
                             dsGRHSs ctxt grhss rhs_ty rhss_nablas
           ; let rhs = maybe match_result (\bind -> Let bind <$> match_result) alias_bind
           ; return $ mkEqnInfo upats rhs }

    discard_warnings_if_skip_pmc orig =
      if requiresPMC orig
      then id
      else discardWarningsDs

    isTotalArgMatchCtxt FunRhs{} = True
    isTotalArgMatchCtxt LamAlt{} = True
    isTotalArgMatchCtxt _        = False

{- Note [Desugaring evaluated constructor aliases]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A successful match on a closed constructor tree fixes the value of an
outer as-pattern alias. Keep the match on the original scrutinee. Bind the
alias to the constructor tree in the successful branch. This gives Core
Lint a finite value and keeps the source Id in term and type uses. For
example, in

  case p of x@(Just True) -> continue @x (erased @x)

both occurrences of x refer to the branch binding. Float-out can move uses
of that binding. The case still forces the original scrutinee and the
nested field, even when the branch uses x only as an erased index.
See Note [Evaluated constructor aliases] in GHC.Tc.Gen.Match.
-}

-- | True if a pattern covers every WHNF value of its type without refuting
-- any constructor, literal, or view pattern.
isSyntacticallyIrrefutablePat :: Pat GhcTc -> Bool
isSyntacticallyIrrefutablePat pat = case pat of
  WildPat {}                       -> True
  VarPat {}                        -> True
  LazyPat {}                       -> True
  ParPat _ p                       -> isSyntacticallyIrrefutablePat (unLoc p)
  BangPat _ p                      -> isSyntacticallyIrrefutablePat (unLoc p)
  AsPat _ _ p                      -> isSyntacticallyIrrefutablePat (unLoc p)
  SigPat _ p _                     -> isSyntacticallyIrrefutablePat (unLoc p)
  ModifiedPat _ _ p                -> isSyntacticallyIrrefutablePat (unLoc p)
  TuplePat _ ps _                  -> all (isSyntacticallyIrrefutablePat . unLoc) ps
  ConPat { pat_con = L _ (RealDataCon dc), pat_args = details }
    | let tc = dataConTyCon dc
    , isAlgTyCon tc
    , not (isFamilyTyCon tc)
    , not (isAbstractTyCon tc)
    , Just dc' <- tyConSingleDataCon_maybe tc
    , dc' == dc
    -> all (isSyntacticallyIrrefutablePat . unLoc) (hsConPatArgs details)
  XPat (CoPat _ p _)               -> isSyntacticallyIrrefutablePat p
  XPat (ExpansionPat _ p)          -> isSyntacticallyIrrefutablePat p
  XPat (NativeExistsPat _ _ _ _ p) -> isSyntacticallyIrrefutablePat p
  _                                -> False

-- | Fast syntactic check that a generated @SkipPmc@ match group covers all
-- constructors of its scrutinized type with unguarded right-hand sides.
-- See Note [Sharing desugaring with totality checking] in GHC.Tc.Gen.Totality.
isSyntacticallyExhaustiveMatches :: [LMatch GhcTc (LHsExpr GhcTc)] -> Bool
isSyntacticallyExhaustiveMatches matches
  = any is_irref_match matches || covers_all_cons matches
  where
    has_unguarded_grhs (GRHSs _ grhss _) =
      any (\(L _ (GRHS _ guards _)) -> null guards) grhss

    is_irref_match (L _ (Match { m_pats = L _ pats, m_grhss = grhss })) =
      has_unguarded_grhs grhss && all (isSyntacticallyIrrefutablePat . unLoc) pats

    covers_all_cons ms =
      case [ dc
           | L _ (Match { m_pats = L _ [L _ pat], m_grhss = grhss }) <- ms
           , has_unguarded_grhs grhss
           , Just dc <- [flat_con_pat pat] ] of
        [] -> False
        dcs@(dc0 : _) ->
          let tc = dataConTyCon dc0
          in isAlgTyCon tc
             && not (isFamilyTyCon tc)
             && not (isAbstractTyCon tc)
             && case tyConDataCons_maybe tc of
                  Just all_dcs@(_ : _) ->
                    let covered = mkUniqSet dcs
                    in all (`elementOfUniqSet` covered) all_dcs
                  _ -> False

    flat_con_pat = matchDataConPat (all (isSyntacticallyIrrefutablePat . unLoc) . hsConPatArgs)

-- | Return the outer data constructor of a pattern, subject to a check on
-- its subpatterns.
matchDataConPat :: (HsConPatDetails GhcTc -> Bool) -> Pat GhcTc -> Maybe DataCon
matchDataConPat accepts pat = case pat of
  ParPat _ p              -> go (unLoc p)
  BangPat _ p             -> go (unLoc p)
  AsPat _ _ p             -> go (unLoc p)
  SigPat _ p _            -> go (unLoc p)
  ModifiedPat _ _ p       -> go (unLoc p)
  XPat (CoPat _ p _)      -> go p
  XPat (ExpansionPat _ p) -> go p
  ConPat { pat_con = L _ (RealDataCon dc), pat_args = details }
    | accepts details   -> Just dc
  _                     -> Nothing
  where
    go = matchDataConPat accepts

{- Note [Long-distance information in matchWrapper]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The pattern match checking in matchWrapper is done conditionally, depending
on isMatchContextPmChecked. This means that we don't perform pattern match
checking on e.g. generated pattern matches.

However, when we skip pattern match checking, we still need to keep track
of long-distance information in case we need it in a nested context.

This came up in #23445. For example:

  data GADT a where
    IsUnit :: GADT ()

  data Foo b where
    FooUnit :: Foo ()
    FooInt  :: Foo Int

  data SomeRec = SomeRec { fld :: () }

  bug :: GADT a -> Foo a -> SomeRec -> SomeRec
  bug IsUnit foo r =
    let gen_fld :: ()
        gen_fld = case foo of { FooUnit -> () }
    in case r of { SomeRec _ -> SomeRec gen_fld }

Here the body of 'bug' was generated by 'desugarRecordUpd' from the user-written
record update

  cd { fld = case foo of { FooUnit -> () } }

As a result, we have a generated FunBind gen_fld whose RHS

  case foo of { FooUnit -> () }

is user-written. This all happens after the GADT pattern match on IsUnit,
which brings into scope the Given equality [G] a ~ (). We need to make sure
that this long distance information is visible when pattern match checking the
user-written case statement.

To propagate this long-distance information in 'matchWrapper', when we skip
pattern match checks, we make sure to manually pass the long-distance
information to 'mk_eqn_info', which is responsible for recurring further into
the expression (in this case, it will end up recursively calling 'matchWrapper'
on the user-written case statement).
-}

matchEquations  :: HsMatchContextRn
                -> [Id] -> [EquationInfo] -> Type
                -> DsM CoreExpr
matchEquations = matchEquationsForcing []

-- | Like 'matchEquations', but force the given variables, from left to
-- right, before the pattern-match failure. Do not force a variable again
-- along a failure path inside a 'Case' that already scrutinized it, because
-- a forced variable can be linear.
-- See Note [Implicit absurd clauses of retained matches] in GHC.HsToCore.Pmc.Utils.
matchEquationsForcing :: [Id] -> HsMatchContextRn
                      -> [Id] -> [EquationInfo] -> Type
                      -> DsM CoreExpr
matchEquationsForcing forced ctxt vars eqns_info rhs_ty
  = do  { match_result <- match (map mkMatchId vars) rhs_ty eqns_info

        ; fail_expr <- mkFailExpr ctxt rhs_ty

        ; let force v body = mkDefaultCase (Var v) (mkWildValBinder (idMult v) (idType v)) body
        ; case forced of
            [] -> extractMatchResult match_result fail_expr
            -- Do not share the failure in a let: a forced variable can be
            -- linear, and each failure point must force only variables not
            -- already scrutinized along the enclosing case path.
            _  -> do { fail_marker <- newSysLocalMDs rhs_ty
                     ; expr <- runMatchResult (Var fail_marker) match_result
                     ; return (placeForcedFailure fail_marker force fail_expr forced expr) } }

-- | Replace the failure marker with @fail_expr@, forcing only those variables
-- from @forced@ that have not already been scrutinized by an enclosing 'Case'.
placeForcedFailure :: Id -> (Id -> CoreExpr -> CoreExpr) -> CoreExpr
                   -> [Id] -> CoreExpr -> CoreExpr
placeForcedFailure fail_marker force fail_expr = go
  where
    scrut_var (Var v)    = Just v
    scrut_var (Cast e _) = scrut_var e
    scrut_var (Tick _ e) = scrut_var e
    scrut_var _          = Nothing

    go rem_vars (Var v)
      | v == fail_marker = foldr force fail_expr rem_vars
      | otherwise        = Var v
    go _        e@(Lit _)      = e
    go _        e@(Type _)     = e
    go _        e@(Coercion _) = e
    go rem_vars (App f a)      = App (go rem_vars f) (go rem_vars a)
    go rem_vars (Lam b e)      = Lam b (go rem_vars e)
    go rem_vars (Cast e co)    = Cast (go rem_vars e) co
    go rem_vars (Tick t e)     = Tick t (go rem_vars e)
    go rem_vars (Pack s w e)   = Pack s w (go rem_vars e)
    go rem_vars (Unpack w p pkg body)
      = Unpack w p (go rem_vars pkg) (go rem_vars body)
    go rem_vars (Let (NonRec b r) body)
      = Let (NonRec b (go rem_vars r)) (go rem_vars body)
    go rem_vars (Let (Rec prs) body)
      = Let (Rec [(b, go rem_vars r) | (b, r) <- prs]) (go rem_vars body)
    go rem_vars (Case scrut b ty alts)
      = Case (go rem_vars scrut) b ty
             [Alt con bs (go rem_alts rhs) | Alt con bs rhs <- alts]
      where
        rem_alts = case scrut_var scrut of
          Just v  -> filter (/= v) rem_vars
          Nothing -> rem_vars

-- | @matchSimply@ is a wrapper for 'match' which deals with the
-- situation where we want to match a single expression against a single
-- pattern. It returns an expression.
matchSimply :: CoreExpr                 -- ^ Scrutinee
            -> HsMatchContextRn         -- ^ Match kind
            -> Mult                     -- ^ Scaling factor of the case expression
            -> LPat GhcTc               -- ^ Pattern it should match
            -> CoreExpr                 -- ^ Return this if it matches
            -> CoreExpr                 -- ^ Return this if it doesn't
            -> DsM CoreExpr
-- Some reasons 'matchSimply' is not defined using 'matchWrapper' (#18572):
--   * Some call sites like in 'deBindComp' specify a @fail_expr@ that isn't a
--     straight @patError@
--   * It receives an already desugared 'CoreExpr' for the scrutinee, not an
--     'HsExpr' like 'matchWrapper' expects
--   * Filling in all the phony fields for the 'MatchGroup' for a single pattern
--     match is awkward
--   * And we still export 'matchSinglePatVar', so not much is gained if we
--     don't also implement it in terms of 'matchWrapper'
matchSimply scrut hs_ctx mult pat result_expr fail_expr = do
    let
      match_result = cantFailMatchResult result_expr
      rhs_ty       = exprType fail_expr
        -- Use exprType of fail_expr, because won't refine in the case of failure!
    match_result' <- matchSinglePat scrut hs_ctx pat mult rhs_ty match_result
    extractMatchResult match_result' fail_expr

matchSinglePat :: CoreExpr -> HsMatchContextRn -> LPat GhcTc -> Mult
               -> Type -> MatchResult CoreExpr -> DsM (MatchResult CoreExpr)
-- matchSinglePat ensures that the scrutinee is a variable
-- and then calls matchSinglePatVar
--
-- matchSinglePat does not warn about incomplete patterns
-- Used for things like [ e | pat <- stuff ], where
-- incomplete patterns are just fine

matchSinglePat (Var var) ctx pat _ ty match_result
  | not (isExternalName (idName var))
  = matchSinglePatVar var Nothing ctx pat ty match_result

matchSinglePat scrut hs_ctx pat mult ty match_result
  = do { var           <- selectSimpleMatchVarL mult pat
       ; match_result' <- matchSinglePatVar var (Just scrut) hs_ctx pat ty match_result
       ; return $ bindNonRec var scrut <$> match_result'
       }

matchSinglePatVar :: Id   -- See Note [Match Ids] in GHC.HsToCore.Monad
                  -> Maybe CoreExpr -- ^ The scrutinee the match id is bound to
                  -> HsMatchContextRn -> LPat GhcTc
                  -> Type -> MatchResult CoreExpr -> DsM (MatchResult CoreExpr)
matchSinglePatVar var mb_scrut ctx pat ty match_result
  = assertPpr (isInternalName (idName var)) (ppr var) $
    withRuntimeIndexTypes (ty : map idType (collectPatBinders CollWithDictBinders pat)) $
    do { dflags <- getDynFlags
       ; locn   <- getSrcSpanDs
       -- Pattern match check warnings.
       -- See Note [Long-distance information in matchWrapper] and
       -- Note [Long-distance information in do notation] in GHC.HsToCore.Expr.
       ; ldi_nablas <-
         if  isMatchContextPmChecked_SinglePat dflags FromSource ctx pat
         then addCoreScrutTmCs (maybeToList mb_scrut) [var] $
              pmcPatBind (DsMatchContext ctx locn) var pat
         else getLdiNablas

       ; let eqn_info = EqnMatch { eqn_pat = decideBangHood dflags pat
                                 , eqn_rest =
          EqnDone $ updPmNablasMatchResult ldi_nablas match_result }
               -- See Note [Long-distance information in do notation]
               -- in GHC.HsToCore.Expr.

       ; match [mkMatchId var] ty [eqn_info] }

updPmNablasMatchResult :: LdiNablas -> MatchResult r -> MatchResult r
updPmNablasMatchResult nablas = \case
  MR_Infallible body_fn -> MR_Infallible $
    updPmNablas nablas body_fn
  MR_Fallible body_fn -> MR_Fallible $ \fail ->
    updPmNablas nablas $ body_fn fail

{-
************************************************************************
*                                                                      *
                Pattern classification
*                                                                      *
************************************************************************
-}

data PatGroup
  = PgAny               -- Immediate match: variables, wildcards,
                        --                  lazy patterns
  | PgCon DataCon       -- Constructor patterns (incl list, tuple)
  | PgSyn PatSyn [Type] -- See Note [Pattern synonym groups]
  | PgLit Literal       -- Literal patterns
  | PgN   (FractionalLit GhcTc) -- Overloaded numeric literals;
                        -- see Note [Don't use Literal for PgN]
  | PgOverS FastString  -- Overloaded string literals
  | PgNpK Integer       -- n+k patterns
  | PgBang              -- Bang patterns
  | PgCo Type           -- Coercion patterns; the type is the type
                        --      of the pattern *inside*
  | PgView (LHsExpr GhcTc) -- view pattern (e -> p):
                        -- the LHsExpr is the expression e
           Type         -- the Type is the type of p (equivalently, the result type of e)
  | PgExists Type       -- Checked package type

instance Show PatGroup where
  show PgAny = "PgAny"
  show (PgCon _) = "PgCon"
  show (PgLit _) = "PgLit"
  show (PgView _ _) = "PgView"
  show _ = "PgOther"

{- Note [Don't use Literal for PgN]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Previously we had, as PatGroup constructors

  | ...
  | PgN   Literal       -- Overloaded literals
  | PgNpK Literal       -- n+k patterns
  | ...

But Literal is really supposed to represent an *unboxed* literal, like Int#.
We were sticking the literal from, say, an overloaded numeric literal pattern
into a LitInt constructor. This didn't really make sense; and we now have
the invariant that value in a LitInt must be in the range of the target
machine's Int# type, and an overloaded literal could meaningfully be larger.

Solution: For pattern grouping purposes, just store the literal directly in
the PgN constructor as a FractionalLit if numeric, and add a PgOverStr constructor
for overloaded strings.
-}

groupEquations :: Platform -> [EquationInfoNE] -> [NonEmpty (PatGroup, EquationInfoNE)]
-- If the result is of form [g1, g2, g3],
-- (a) all the (pg,eq) pairs in g1 have the same pg
--     with the exception documented in (GE1) of Note [Grouping equations]
-- (b) none of the gi are empty
-- The ordering of equations is unchanged
groupEquations platform eqns
  = group_eqns $ map add_gp eqns
  where
    add_gp :: EquationInfoNE -> (PatGroup, EquationInfoNE)
    add_gp eqn = (patGroup platform (firstPat eqn), eqn)

    group_eqns :: [(PatGroup,EquationInfoNE)] -> [NonEmpty (PatGroup, EquationInfoNE)]
    -- See Note [Grouping equations]
    group_eqns [] = []
    group_eqns ((PgBang,e) : pges) = [ (PgBang,e) :| pges ]  -- See (GE1)
    group_eqns ((pg1,e)    : pges) = ((pg1,e) :| pges1) : group_eqns pges2
      where
        (pges1, pges2) = span same_gp pges

        same_gp :: (PatGroup,EquationInfo) -> Bool
        same_gp (pg2,_) = pg1 `sameGroup` pg2

-- TODO Make subGroup1 using a NonEmptyMap
subGroup :: (m -> [NonEmpty EquationInfo]) -- Map.elems
         -> m -- Map.empty
         -> (a -> m -> Maybe (NonEmpty EquationInfo)) -- Map.lookup
         -> (a -> NonEmpty EquationInfo -> m -> m) -- Map.insert
         -> [(a, EquationInfo)] -> [NonEmpty EquationInfo]
-- Input is a particular group.  The result sub-groups the
-- equations by with particular constructor, literal etc they match.
-- Each sub-list in the result has the same PatGroup
-- See Note [Take care with pattern order]
-- Parameterized by map operations to allow different implementations
-- and constraints, eg. types without Ord instance.
subGroup elems empty lookup insert group
    = fmap NE.reverse $ elems $ foldl' accumulate empty group
  where
    accumulate pg_map (pg, eqn)
      = case lookup pg pg_map of
          Just eqns -> insert pg (NE.cons eqn eqns) pg_map
          Nothing   -> insert pg [eqn] pg_map
    -- pg_map :: Map a [EquationInfo]
    -- Equations seen so far in reverse order of appearance

subGroupOrd :: Ord a => [(a, EquationInfo)] -> [NonEmpty EquationInfo]
subGroupOrd = subGroup Map.elems Map.empty Map.lookup Map.insert

subGroupUniq :: Uniquable a => [(a, EquationInfo)] -> [NonEmpty EquationInfo]
subGroupUniq =
  subGroup eltsUDFM emptyUDFM (flip lookupUDFM) (\k v m -> addToUDFM m k v)

{- Note [Pattern synonym groups]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
If we see
  f (P a) = e1
  f (P b) = e2
    ...
where P is a pattern synonym, can we put (P a -> e1) and (P b -> e2) in the
same group?  We can if P is a constructor, but /not/ if P is a pattern synonym.
Consider (#11224)
   -- readMaybe :: Read a => String -> Maybe a
   pattern PRead :: Read a => () => a -> String
   pattern PRead a <- (readMaybe -> Just a)

   f (PRead (x::Int))  = e1
   f (PRead (y::Bool)) = e2
This is all fine: we match the string by trying to read an Int; if that
fails we try to read a Bool. But clearly we can't combine the two into a single
match.

Conclusion: we can combine when we invoke PRead /at the same type/.  Hence
in PgSyn we record the instantiating types, and use them in sameGroup.

Note [Take care with pattern order]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
In the subGroup function we must be very careful about pattern re-ordering,
Consider the patterns [ (True, Nothing), (False, x), (True, y) ]
Then in bringing together the patterns for True, we must not
swap the Nothing and y!
-}

sameGroup :: PatGroup -> PatGroup -> Bool
-- Same group means that a single case expression
-- or test will suffice to match both, *and* the order
-- of testing within the group is insignificant.
sameGroup PgAny         PgAny         = True
sameGroup PgBang        PgBang        = True
sameGroup (PgCon _)     (PgCon _)     = True    -- One case expression
sameGroup (PgSyn p1 t1) (PgSyn p2 t2) = p1==p2 && eqTypes t1 t2
                                                -- eqTypes: See Note [Pattern synonym groups]
sameGroup (PgLit _)     (PgLit _)     = True    -- One case expression
sameGroup (PgN l1)      (PgN l2)      = l1==l2  -- Order is significant
        -- Order is significant, match PgN after PgLit
        -- If the exponents are small check for value equality rather than syntactic equality
        -- This is implemented in the Eq instance for FractionalLit, we do this to avoid
        -- computing the value of excessively large rationals.
sameGroup (PgOverS s1)  (PgOverS s2)  = s1==s2
sameGroup (PgNpK l1)    (PgNpK l2)    = l1==l2  -- See Note [Grouping overloaded literal patterns]
sameGroup (PgCo t1)     (PgCo t2)     = t1 `eqType` t2
        -- CoPats are in the same group only if the type of the
        -- enclosed pattern is the same. The patterns outside the CoPat
        -- always have the same type, so this boils down to saying that
        -- the two coercions are identical.
sameGroup (PgExists t1) (PgExists t2) = t1 `eqType` t2
sameGroup (PgView e1 t1) (PgView e2 t2) = viewLExprEq (e1,t1) (e2,t2)
       -- ViewPats are in the same group iff the expressions
       -- are "equal"---conservatively, we use syntactic equality
sameGroup _          _          = False

-- An approximation of syntactic equality used for determining when view
-- exprs are in the same group.
-- This function can always safely return false;
-- but doing so will result in the application of the view function being repeated.
--
-- Currently: compare applications of literals and variables
--            and anything else that we can do without involving other
--            HsSyn types in the recursion
--
-- NB we can't assume that the two view expressions have the same type.  Consider
--   f (e1 -> True) = ...
--   f (e2 -> "hi") = ...
viewLExprEq :: (LHsExpr GhcTc,Type) -> (LHsExpr GhcTc,Type) -> Bool
viewLExprEq (e1,_) (e2,_) = lexp e1 e2
  where
    lexp :: LHsExpr GhcTc -> LHsExpr GhcTc -> Bool
    lexp e e' = exp (unLoc e) (unLoc e')

    ---------
    exp :: HsExpr GhcTc -> HsExpr GhcTc -> Bool
    -- real comparison is on HsExpr's
    -- strip parens
    exp (HsPar _ (L _ e)) e' = exp e e'
    exp e (HsPar _ (L _ e')) = exp e e'
    -- because the expressions do not necessarily have the same type,
    -- we have to compare the wrappers
    exp (XExpr (WrapExpr h e)) (XExpr (WrapExpr h' e')) =
      wrap h h' && exp e e'
    exp (XExpr (ExpandedThingTc (HSE _ x))) (XExpr (ExpandedThingTc (HSE _ x')))
      = lexp x x'
    exp (HsVar _ i) (HsVar _ i') = i == i'
    exp (HsIPVar _ i) (HsIPVar _ i') =
      -- the instance for IPName derives using the id, so follow the HsVar case
      i == i'
    exp (XExpr (ConLikeTc c)) (XExpr (ConLikeTc c')) = c == c'
    exp (HsOverLit _ l) (HsOverLit _ l') =
        -- Overloaded lits are equal if they have the same type
        -- and the data is the same.
        -- this is coarser than comparing the SyntaxExpr's in l and l',
        -- which resolve the overloading (e.g., fromInteger 1),
        -- because these expressions get written as a bunch of different variables
        -- (presumably to improve sharing)
        eqType (overLitType l) (overLitType l') && l == l'
    exp (HsApp _ e1 e2) (HsApp _ e1' e2') = lexp e1 e1' && lexp e2 e2'
    -- the fixities have been straightened out by now, so it's safe
    -- to ignore them?
    exp (OpApp _ l g ri) (OpApp _ l' o' ri') =
        lexp l l' && lexp g o' && lexp ri ri'
    exp (NegApp _ e n) (NegApp _ e' n') = lexp e e' && syn_exp n n'
    exp (SectionL _ e1 e2) (SectionL _ e1' e2') =
        lexp e1 e1' && lexp e2 e2'
    exp (SectionR _ e1 e2) (SectionR _ e1' e2') =
        lexp e1 e1' && lexp e2 e2'
    exp (ExplicitTuple _ es1 _) (ExplicitTuple _ es2 _) =
        eq_list tup_arg es1 es2
    exp (ExplicitSum _ _ _ e) (ExplicitSum _ _ _ e') = lexp e e'
    exp (HsIf _ e e1 e2) (HsIf _ e' e1' e2') =
        lexp e e' && lexp e1 e1' && lexp e2 e2'

    -- Enhancement: could implement equality for more expressions
    --   if it seems useful
    -- But no need for HsLit, ExplicitList, ExplicitTuple,
    -- because they cannot be functions
    exp _ _  = False

    ---------
    syn_exp :: SyntaxExpr GhcTc -> SyntaxExpr GhcTc -> Bool
    syn_exp (SyntaxExprTc { syn_expr      = expr1
                          , syn_arg_wraps = arg_wraps1
                          , syn_res_wrap  = res_wrap1 })
            (SyntaxExprTc { syn_expr      = expr2
                          , syn_arg_wraps = arg_wraps2
                          , syn_res_wrap  = res_wrap2 })
      = exp expr1 expr2 &&
        and (zipWithEqual wrap arg_wraps1 arg_wraps2) &&
        wrap res_wrap1 res_wrap2
    syn_exp NoSyntaxExprTc NoSyntaxExprTc = True
    syn_exp _              _              = False

    ---------
    tup_arg (Present _ e1)           (Present _ e2)         = lexp e1 e2
    tup_arg (Missing (Scaled _ t1)) (Missing (Scaled _ t2)) = eqType t1 t2
    tup_arg _ _ = False

    ---------
    wrap :: HsWrapper -> HsWrapper -> Bool
    -- Conservative, in that it demands that wrappers be
    -- syntactically identical and doesn't look under binders
    --
    -- Coarser notions of equality are possible
    -- (e.g., reassociating compositions,
    --        equating different ways of writing a coercion)
    wrap WpHole WpHole = True
    wrap (WpCompose w1 w2) (WpCompose w1' w2') = wrap w1 w1' && wrap w2 w2'
    wrap (WpFun m1 w1 w2 _ _) (WpFun m2 w1' w2' _ _) = sub_mult m1 m2 && wrap w1 w1' && wrap w2 w2'
    wrap (WpCast co)       (WpCast co')        = co `eqCoercion` co'
    wrap (WpEvApp et1)     (WpEvApp et2)       = et1 `ev_term` et2
    wrap (WpTyApp t)       (WpTyApp t')        = eqType t t'
    -- Enhancement: could implement equality for more wrappers
    --   if it seems useful (lams and lets)
    wrap _ _ = False

    sub_mult :: SubMultCo -> SubMultCo -> Bool
    sub_mult (EqMultCo co1) (EqMultCo co2) = co1 `eqCoercion` co2
    sub_mult (OneSubMult m1) (OneSubMult m2) = eqType m1 m2
    sub_mult _ _ = False

    ---------
    ev_term :: EvTerm -> EvTerm -> Bool
    ev_term (EvExpr (Var a)) (EvExpr  (Var b))
      = idType a `eqType` idType b
        -- The /type/ of the evidence matters, not its precise proof term.
        -- Caveat: conceivably a sufficiently exotic use of incoherent instances
        -- could make a difference, but remember this is only used within the
        -- pattern matches for a single function, so it's hard to see how that
        -- could really happen.  And we don't want accidentally different proofs
        -- to prevent spotting equalities, and hence degrade pattern-match
        -- overlap checking.
    ev_term (EvExpr (Coercion a)) (EvExpr (Coercion b))
      = a `eqCoercion` b
    ev_term _ _ = False

    ---------
    eq_list :: (a->a->Bool) -> [a] -> [a] -> Bool
    eq_list _  []     []     = True
    eq_list _  []     (_:_)  = False
    eq_list _  (_:_)  []     = False
    eq_list eq (x:xs) (y:ys) = eq x y && eq_list eq xs ys

patGroup :: Platform -> Pat GhcTc -> PatGroup
patGroup _ (ConPat { pat_con = L _ con
                   , pat_con_ext = ConPatTc { cpt_arg_tys = tys }
                   })
 | RealDataCon dcon <- con              = PgCon dcon
 | PatSynCon psyn <- con                = PgSyn psyn tys
patGroup _ (WildPat {})                 = PgAny
patGroup _ (BangPat {})                 = PgBang
patGroup _ (NPat _ (L _ (OverLit {ol_val=oval})) mb_neg _) =
  case (oval, isJust mb_neg) of
    (HsIntegral   i, is_neg) -> PgN (mkFractionalLitFromInteger is_neg
                                  (if is_neg
                                   then negate (il_value i)
                                   else il_value i))
    (HsFractional f, is_neg)
      | is_neg    -> PgN $! negateFractionalLit f
      | otherwise -> PgN f
    (HsIsString s, _) -> assert (isNothing mb_neg) $
                            PgOverS (mkFastStringShortText (sl_fs s))
patGroup _ (NPlusKPat _ _ (L _ (OverLit {ol_val=oval})) _ _ _) =
  case oval of
   HsIntegral i -> PgNpK (il_value i)
   _ -> pprPanic "patGroup NPlusKPat" (ppr oval)
patGroup _ (ViewPat _ expr p)           = PgView expr (hsPatType (unLoc p))
patGroup platform (LitPat _ lit)        = PgLit (hsLitKey platform lit)
patGroup _ EmbTyPat{} = PgAny
patGroup platform (XPat ext) = case ext of
  CoPat _ p _      -> PgCo (hsPatType p) -- Type of inner pattern
  ExpansionPat _ p -> patGroup platform p
  NativeExistsPat ty _ _ _ _ -> PgExists ty
patGroup _ pat                          = pprPanic "patGroup" (ppr pat)

{-
Note [Grouping overloaded literal patterns]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
WATCH OUT!  Consider

        f (n+1) = ...
        f (n+2) = ...
        f (n+1) = ...

We can't group the first and third together, because the second may match
the same thing as the first.  Same goes for *overloaded* literal patterns
        f 1 True = ...
        f 2 False = ...
        f 1 False = ...
If the first arg matches '1' but the second does not match 'True', we
cannot jump to the third equation!  Because the same argument might
match '2'!
Hence we don't regard 1 and 2, or (n+1) and (n+2), as part of the same group.
-}
