{-# OPTIONS_GHC -fspec-constr-threshold=1200 #-}
  -- This threshold (smaller than the default 2000) avoids SpecConstr from firing
  -- on the inner loop of GHC.Core.Reduction.simplifyArgsWorker (inlined into
  -- this module) based on a 'LiftingContext' argument, as this causes
  -- significant reboxing (regressing compile-time allocations in T9872d by ~4%),
  -- as per #27628.
  --
  -- The 1200 threshold was chosen to avoid this issue while still allowing
  -- beneficial SpecConstr to fire in the rest of the module.

module GHC.Tc.Solver.Rewrite(
   rewrite, rewriteForErrors, rewriteArgsNom, rewriteWithSourceProofs,
   rewriteType, rewriteFamilyAxioms, rewriteNominalGivens,
   rewriteFamilyAxiomsWithSourceProofs,
   rewriteTyConAppArgsNom, expandedProofSynonyms, isReducedProofSynonym
 ) where

import GHC.Prelude

import GHC.Core.TyCo.Ppr ( pprTyVar )
import GHC.Builtin.CoercionRules
  ( proveClassAppMethod, proveClassAppSuper, proveScopedLambdaClosure )
import qualified GHC.Core as Core
import GHC.Tc.Types
import GHC.Tc.Types.Constraint
import GHC.Tc.Types.CtLoc( CtLoc, ctLocDepth, resetCtLocDepth, subGoalDepthRemaining )
import GHC.Tc.Types.Origin ( CtOrigin(GivenOrigin) )
import GHC.Core.Predicate
import GHC.Tc.Utils.TcType
import GHC.Core.Type
import GHC.Core.DataCon (promoteDataCon)
import GHC.Tc.Types.Evidence
import GHC.Tc.Errors.Types
import GHC.Core.TyCon
import GHC.Core.TyCo.Rep   -- performs delicate algorithm on types
import GHC.Core.TyCo.Subst ( mkIdSubst )
import GHC.Core.TyCo.FVs( univCoDepsDeepCoVars, univCoDepsDeepHoles, univCoDepsHasHoles
                        , coHolesOfCo, coHolesOfTypes
                        , emptyUnivCoDeps, isEmptyUnivCoDeps
                        , addUnivCoDep, addUnivCoDepCoVar, addUnivCoDepHole
                        , unionUnivCoDeps, noFreeVarsOfTypes
                        )
import GHC.Core.Coercion
import GHC.Core.Coercion.Axiom ( ClosedTyFam(CTF), CoAxiomRule(BranchedAxiom)
                               , coAxiomName, coAxiomTyCon
                               , co_ax_source_proof_rules, sourceProofAxiomRules )
import GHC.Core.FamInstEnv ( reduceTyFamApp_maybe )
import GHC.Core.Lint( lintTcCoercion )
import GHC.Core.Reduction
import qualified GHC.LanguageExtensions as LangExt
import GHC.Settings.Constants (mAX_REDUCTION_DEPTH)
import GHC.Types.Basic (infinity, intGtLimit, mkIntWithInf)
import {-# SOURCE #-} GHC.Tc.Gen.ClosedEval
  ( tcDecodeClosedCallOperand, tcHasClosedCallExecutable, tcHasClosedValueShape
  , tcPrepareClosedApplication, tcPrepareClosedResult )
import GHC.Core.Utils ( exprType )
import GHC.Iface.Env ( lookupOrig )
import GHC.Tc.Utils.Env ( TyThing(AnId), tcLookupGlobal )
import GHC.Unit.Module ( isInteractiveModule )
import GHC.Types.Name ( Name, SourceProofRule, nameModule_maybe, nameOccName
                      , sourceTableTermOcc, uninterpretedTermOcc )
import GHC.Types.Id ( idName, idType, isClassOpId_maybe, isWithheldBodyId
                    , sourceTableId_maybe )
import GHC.Types.Unique.FM
import GHC.Types.Unique.Set ( nonDetEltsUniqSet )
import GHC.Types.Var
import GHC.Types.Var.Set
import GHC.Types.Var.Env
import GHC.Driver.Config.Core.Lint( initLintConfig )
import GHC.Driver.DynFlags
import GHC.Tc.Utils.Monad (rewriterTcMPlugins)
import qualified GHC.Tc.Utils.Monad as TcM
import GHC.Tc.Zonk.TcType (zonkId)
import GHC.Tc.Gen.OpenTypeEval (tryTypeEvalPlugin)
import GHC.Tc.Gen.SourceTable
  ( SourceMethodPlan(..), isSourceFilterGuard, lookupSourceSubDFunTreeForSuper
  , recordSourceDFunUses, recordSourceMethodPlan, sourceTableFamilyAppUse )
import GHC.Utils.Outputable
import GHC.Utils.Panic
import GHC.Tc.Solver.Monad as TcS
import GHC.Tc.Solver.InertSet (inert_funeqs, inert_irreds, findIndexGiven)
import GHC.Tc.Solver.Types (findFunEqsByTyCon)

import GHC.Utils.Misc
import GHC.Data.Maybe
import GHC.Exts (oneShot)
import Control.Monad
import Control.Applicative (liftA3)
import GHC.Builtin.WiredIn.Types
  ( tYPETyCon, falseDataCon, trueDataCon
  , unmatchableDataConTyCon, matchableDataConTyCon, matchableDataConTy
  , manyDataConTyCon, oneDataConTyCon
  , boxedRepDataConTyCon, liftedDataConTyCon, unliftedDataConTyCon )
import Data.List ( find )
import GHC.Data.List.Infinite (Infinite)
import GHC.Data.Bag( listToBag, bagToList, isEmptyBag )
import GHC.Data.Pair (Pair(..))
import qualified GHC.Data.List.Infinite as Inf

{-
************************************************************************
*                                                                      *
*                RewriteEnv & RewriteM
*             The rewriting environment & monad
*                                                                      *
************************************************************************
-}

-- | The family evidence on the current path.
-- See Note [Mixed-flavour family rewrite cycles].
type FamilyEvidencePath = [(EqRel, TcType)]

-- | The 'RewriteM' monad is a wrapper around 'TcS' with a 'RewriteEnv'.
newtype RewriteM a
  = RewriteM { runRewriteM :: RewriteEnv -> TcS a }

-- | Smart constructor for 'RewriteM', as describe in Note [The one-shot state
-- monad trick] in "GHC.Utils.Monad".
mkRewriteM :: (RewriteEnv -> TcS a) -> RewriteM a
mkRewriteM f = RewriteM (oneShot f)
{-# INLINE mkRewriteM #-}

instance Monad RewriteM where
  m >>= k  = mkRewriteM $ \env ->
             do { a  <- runRewriteM m env
                ; runRewriteM (k a) env }

instance Applicative RewriteM where
  pure x = mkRewriteM $ \_ -> pure x
  (<*>) = ap

instance Functor RewriteM where
  fmap f (RewriteM x) = mkRewriteM $ \env -> fmap f (x env)

instance HasDynFlags RewriteM where
  getDynFlags = liftTcS getDynFlags

liftTcS :: TcS a -> RewriteM a
liftTcS thing_inside
  = mkRewriteM $ \_ -> thing_inside

-- convenient wrapper when you have a CtEvidence describing
-- the rewriting operation
runRewriteCtEv :: CtEvidence -> RewriteM a -> TcS (a, CoHoleSet)
runRewriteCtEv ev
  = runRewrite (isWanted ev && eq_rel == NomEq) (ctEvLoc ev) (ctEvFlavour ev) eq_rel
  where eq_rel = ctEvRewriteEqRel ev

-- Run thing_inside (which does the rewriting)
-- Also returns the set of Wanteds which rewrote a Wanted;
-- See Note [Wanteds rewrite Wanteds: rewriter-sets] in GHC.Tc.Types.Constraint
runRewrite :: Bool -> CtLoc -> CtFlavour -> EqRel -> RewriteM a -> TcS (a, CoHoleSet)
runRewrite allow_type_eval loc flav eq_rel thing_inside
  = do { dflags <- getDynFlags
       ; let !dep_enabled = xopt LangExt.DependentTypes dflags
       ; !installed_plugins <- if dep_enabled
                               then do { -- Inspect the list here to avoid a projection thunk.
                                         !plugins <- wrapTcS TcM.getTypeEvalPlugins
                                       ; pure plugins }
                               else pure []
       ; coercion_policy <- case installed_plugins of
           [] | dep_enabled -> do
                { ev_ref <- newTcRef noTypeEvalEvents
                ; pure $! TrackDependentRewrite (gopt Opt_ZapCoercions dflags) ev_ref }
              | gopt Opt_ZapCoercions dflags -> pure ZapRewriteCoercions
              | otherwise                    -> pure KeepRewriteCoercions
           plugins -> do
             { ev_ref <- newTcRef noTypeEvalEvents
             ; let !active = if allow_type_eval then plugins else []
             ; pure $! TrackTypeEvalEvidence (gopt Opt_ZapCoercions dflags) active ev_ref }
       -- See Note [Family steps in logical evidence].
       ; keep_evidence <- if xopt LangExt.LogicalTypes dflags
                          then pure True else wrapTcS TcM.tcHasLogicalImports
       ; native_binders <- getNativeBinderScope
       ; source_lets <- getSourceLetScope
       ; used_cos_ref  <- newTcRef emptyUnivCoDeps
       ; rewriters_ref <- newTcRef emptyCoHoleSet
       ; class_givens_ref <- newTcRef Nothing
       ; let fmode = RE { re_loc       = resetCtLocDepth loc
                            -- Start reducing from zero
                        , re_flavour   = flav
                        , re_eq_rel    = eq_rel
                        , re_rewriters = rewriters_ref
                        , re_used_cos  = used_cos_ref
                        , re_source_proof = Nothing
                        , re_evidence_path = []
                        , re_native_lifting = emptyLiftingContext emptyInScopeSet
                        , re_source_lets = source_lets
                        , re_index_expanding = emptyVarSet
                        , re_native_binders = native_binders
                        , re_fam_axioms_only = False
                        , re_coercion_policy = coercion_policy
                        , re_keep_evidence = keep_evidence
                        , re_class_givens = class_givens_ref }
       ; res <- runRewriteM thing_inside fmode
       ; rewriters <- readTcRef rewriters_ref
       ; return (res, rewriters) }

traceRewriteM :: String -> SDoc -> RewriteM ()
traceRewriteM herald doc = liftTcS $ traceTcS herald doc
{-# INLINE traceRewriteM #-}  -- see Note [INLINE conditional tracing utilities]

getRewriteEnv :: RewriteM RewriteEnv
getRewriteEnv = getRewriteEnvField id

getRewriteEnvField :: (RewriteEnv -> a) -> RewriteM a
getRewriteEnvField accessor
  = mkRewriteM $ \env -> return (accessor env)

-- | Update the rewriting environment in a nested scope.
withRewriteEnv :: (RewriteEnv -> RewriteEnv) -> RewriteM a -> RewriteM a
withRewriteEnv f action = mkRewriteM $ \env ->
  runRewriteM action (f env)
{-# INLINE withRewriteEnv #-}

getEqRel :: RewriteM EqRel
getEqRel = getRewriteEnvField re_eq_rel

getRole :: RewriteM Role
getRole = eqRelRole <$> getEqRel

getFlavour :: RewriteM CtFlavour
getFlavour = getRewriteEnvField re_flavour

getFlavourRole :: RewriteM CtFlavourRole
getFlavourRole
  = do { flavour <- getFlavour
       ; eq_rel <- getEqRel
       ; return (flavour, eq_rel) }

-- | Change the 'EqRel' in a 'RewriteM'.
setEqRel :: EqRel -> RewriteM a -> RewriteM a
setEqRel new_eq_rel thing_inside
  = mkRewriteM $ \env ->
    if new_eq_rel == re_eq_rel env
    then runRewriteM thing_inside env
    else runRewriteM thing_inside (env { re_eq_rel = new_eq_rel })
{-# INLINE setEqRel #-}

-- | Normalize a retained body with its runtime binder in scope.
-- See Note [Rewriting retained dependent functions].
withNativeBinder :: Id -> RewriteM a -> RewriteM a
withNativeBinder b thing_inside
  = withRewriteEnv (\env -> env { re_native_binders = extendVarSet (re_native_binders env) b }) thing_inside
{-# INLINE withNativeBinder #-}

-- | Extend the runtime relation together with its side-effect scope.
withNativeLifting :: LiftingContext -> Id -> RewriteM a -> RewriteM a
withNativeLifting lc b thing_inside =
  withRewriteEnv (\env -> env { re_native_lifting = lc }) (withNativeBinder b thing_inside)

-- | Skip external evidence during axiom-only reduction or under a runtime binder.
-- See Note [Solving retained function equalities] in GHC.Tc.Solver.Equality.
withoutExternalEvidence :: a -> RewriteM a -> RewriteM a
withoutExternalEvidence fallback thing_inside
  = mkRewriteM $ \env ->
    if not (re_fam_axioms_only env) && isEmptyVarSet (re_native_binders env)
    then do { mode <- getTcSMode
            ; if tcsmGivenOnly mode then return fallback
              else runRewriteM thing_inside env }
    else return fallback
{-# INLINE withoutExternalEvidence #-}

bumpReductionDepthRM :: Type -> RewriteM a -> RewriteM a
bumpReductionDepthRM ty (RewriteM thing_inside)
  = mkRewriteM $ \env -> do
      { loc' <- TcS.bumpReductionDepth (re_loc env) ty
      ; let !env' = env { re_loc = loc' }
            -- !env: bumpReductionDepth can be called a lot during rewriting
            -- so we force the new env to avoid accumulating thunks
      ; thing_inside env' }

recordRewriter :: CtEvidence -> RewriteM ()
-- ^ Record that we have rewritten the target with this (equality) evidence
--
-- See Note [Wanteds rewrite Wanteds: rewriter-sets] in GHC.Tc.Types.Constraint
--
-- Precondition: the CtEvidence is for an equality constraint
--
-- Also records the evidence coercion in 're_used_cos',
-- as per Note [Computing coercion dependencies].
recordRewriter (CtGiven (GivenCt { ctev_evar = evar })) = mkRewriteM $ \env ->
  updTcRef (re_used_cos env) (addUnivCoDepCoVar evar)
recordRewriter (CtWanted (WantedCt { ctev_dest = dest })) =
  case dest of
    HoleDest hole -> mkRewriteM $ \env ->
      do { updTcRef (re_rewriters env) (`addRewriter` hole)
         ; updTcRef (re_used_cos env) (addUnivCoDepHole hole) }
    other -> pprPanic "recordRewriter: non-equality constraint" (ppr other)

{- Note [Rewriter EqRels]
~~~~~~~~~~~~~~~~~~~~~~~~~
When rewriting, we need to know which equality relation -- nominal
or representational -- we should be respecting.  This is controlled
by the `re_eq_rel` field of RewriteEnv.

* When rewriting primitive /representational/ equalities, (t1 ~# t2),
  we set re_eq_rel=ReprEq.
* For all other constraints, we set re_eq_rel=NomEq

See Note [The rewrite-role of a constraint] in GHC.Tc.Types.Constraint.

The only difference is that when re_eq_rel=ReprEq
* we rewrite variables by representational equalities
* we unwrap newtypes

Note [Rewriter CtLoc]
~~~~~~~~~~~~~~~~~~~~~~
The rewriter does eager type-family reduction.
Type families might loop, and we
don't want GHC to do so. A natural solution is to have a bounded depth
to these processes. A central difficulty is that such a solution isn't
quite compositional. For example, say it takes F Int 10 steps to get to Bool.
How many steps does it take to get from F Int -> F Int to Bool -> Bool?
10? 20? What about getting from Const Char (F Int) to Char? 11? 1? Hard to
know and hard to track. So, we punt, essentially. We store a CtLoc in
the RewriteEnv and just update the environment when recurring. In the
TyConApp case, where there may be multiple type families to rewrite,
we just copy the current CtLoc into each branch. If any branch hits the
stack limit, then the whole thing fails.

A consequence of this is that setting the stack limits appropriately
will be essentially impossible. So, the official recommendation if a
stack limit is hit is to disable the check entirely. Otherwise, there
will be baffling, unpredictable errors.

Note [Phantoms in the rewriter]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Suppose we have

data Proxy p = Proxy

and we're rewriting (Proxy ty) w.r.t. ReprEq. Then, we know that `ty`
is really irrelevant -- it will be ignored when solving for representational
equality later on. So, we omit rewriting `ty` entirely. This may
violate the expectation of "xi"s for a bit, but the canonicaliser will
soon throw out the phantoms when decomposing a TyConApp. (Or, the
canonicaliser will emit an insoluble, in which case we get
a better error message anyway.)

-}

{- *********************************************************************
*                                                                      *
*      Externally callable rewriting functions                         *
*                                                                      *
************************************************************************
-}

-- | See Note [Rewriting].
--
-- If @(Reduction co xi, rws) <- rewrite ev ty@,
-- then @co :: ty ~r xi@, where @r@ is the role in @ev@ and @rws@ is the set of
-- coercion holes that have been used to rewrite (see Note [Wanteds rewrite Wanteds: rewriter-sets]
-- in GHC.Tc.Types.Constraint).
rewrite :: CtEvidence -> TcType
        -> TcS (Reduction, CoHoleSet)
rewrite ev ty
  = do { traceTcS "rewrite {" (ppr ty)
       ; result@(redn, _) <- runRewriteCtEv ev (rewrite_one ty)
       ; traceTcS "rewrite }" (ppr $ reductionReducedType redn)
       ; return result }

-- | Rewrite a nominal Wanted and return checked branch dependencies.
-- See Note [Committing checked source family branches].
rewriteWithSourceProofs :: CtEvidence -> TcType
                        -> TcS ((Reduction, [(Name, [SourceProofRule])]), CoHoleSet)
rewriteWithSourceProofs ev ty
  = do { traceTcS "rewrite {" (ppr ty)
       ; result@((redn, _), _) <- runRewriteCtEv ev $
           collectSourceProofs (rewrite_one ty)
       ; traceTcS "rewrite }" (ppr $ reductionReducedType redn)
       ; return result }

-- | Return the checked branches that supply part of this reduction.
collectSourceProofs :: RewriteM Reduction -> RewriteM (Reduction, [(Name, [SourceProofRule])])
collectSourceProofs action = do
  (redn, _, uses) <- collectSourceProofsAndTables action
  return (redn, uses)

-- | Return both private source-table applications and checked proof branches.
collectSourceProofsAndTables
  :: RewriteM Reduction
  -> RewriteM (Reduction, [(TyCon, [TcType])], [(Name, [SourceProofRule])])
collectSourceProofsAndTables action = do
  proof_ref <- liftTcS $ newTcRef (False, [])
  withRewriteEnv (\env -> env { re_source_proof = Just proof_ref }) $ do
    redn <- action
    (marked_family, synonyms) <- liftTcS $ readTcRef proof_ref
    let axioms = if marked_family
                 then sourceProofAxioms (not (null synonyms)) (reductionCoercion redn)
                 else []
        tables =
          [ (tc, args)
          | (BranchedAxiom axiom _, proof) <- axioms
          , let tc = coAxiomTyCon axiom
          , isMethodSourceFamily tc
          , Just (tc', args) <- [splitTyConAppNoView_maybe (coercionLKind proof)]
          , tc == tc' ]
    return (redn, tables, sourceProofUses axioms synonyms)

-- | See Note [Rewriting]
-- `rewriteForErrors` is a variant of 'rewrite' that rewrites
-- w.r.t. nominal equality only, as this is better than full rewriting
-- for error messages. (This was important when we flirted with rewriting
-- newtypes but perhaps less so now.)
rewriteForErrors :: CtEvidence -> TcType
                 -> TcS (Reduction, CoHoleSet)
rewriteForErrors ev ty
  = do { traceTcS "rewriteForErrors {" (ppr ty)
       ; result@(redn, rewriters) <-
           runRewrite False (ctEvLoc ev) (ctEvFlavour ev) NomEq (rewrite_one ty)
       ; traceTcS "rewriteForErrors }" (ppr $ reductionReducedType redn)
       ; return $ case ctEvRewriteEqRel ev of
           NomEq -> result
           ReprEq -> (mkSubRedn redn, rewriters) }

-- See Note [Rewriting]
rewriteArgsNom :: CtEvidence -> TyCon -> [TcType]
               -> TcS (Reductions, CoHoleSet)
-- Externally-callable, hence runRewrite
-- Rewrite a vector of types all at once; in fact they are
-- always the arguments of type family or class, so
--      ctEvFlavour ev = Nominal
-- and we want to rewrite all at nominal role
-- The kind passed in is the kind of the type family or class, call it T
-- The kind of T args must be constant (i.e. not depend on the args)
--
-- Final return value returned which Wanteds rewrote another Wanted
-- See Note [Wanteds rewrite Wanteds: rewriter-sets] in GHC.Tc.Types.Constraint
rewriteArgsNom ev tc tys
  = do { traceTcS "rewrite_args {" (vcat (map ppr tys))
       ; (ArgsReductions redns@(Reductions _ tys') kind_co, rewriters)
           <- runRewriteCtEv ev (rewrite_args_tc tc Nothing tys)
       ; massert (isReflMCo kind_co)
       ; traceTcS "rewrite }" (vcat (map ppr tys'))
       ; return (redns, rewriters) }

-- | Rewrite a type w.r.t. nominal equality. This is useful to rewrite
-- a type w.r.t. any givens. It does not do type-family reduction. This
-- will never emit new constraints. Call this when the inert set contains
-- only givens.
rewriteType :: CtLoc -> TcType -> TcS TcType
rewriteType loc ty
  = do { (redn, _) <- runRewrite False loc Given NomEq $
                       rewrite_one ty
                     -- use Given flavor so that it is rewritten
                     -- only w.r.t. Givens, never Wanteds
                     -- (Shouldn't matter, if only Givens are present
                     -- anyway)
       ; return $ reductionReducedType redn }

-- | Rewrite the arguments of an application at nominal role with Givens.
-- Keep its head. Callers that require no family reduction supply
-- family-free arguments and Givens.
rewriteTyConAppArgsNom :: CtLoc -> TyCon -> [TcType] -> TcS Reduction
rewriteTyConAppArgsNom loc tc args
  = do { (redn, rewriters) <- runRewrite False loc Given NomEq $
           withRewriteEnv (\env -> env { re_coercion_policy = disableZapAndTypeEval (re_coercion_policy env)
                                      , re_source_lets = emptyVarEnv })
             (rewrite_ty_con_app tc args)
       ; massert (isEmptyCoHoleSet rewriters)
       ; return redn }

-- | Reduce family axioms at nominal role with the solver reduction-depth limit.
-- See Note [Solving retained function equalities] in GHC.Tc.Solver.Equality.
rewriteFamilyAxioms :: CtLoc -> TcType -> TcS Reduction
rewriteFamilyAxioms loc ty = runFamilyAxioms loc (rewrite_one ty)

-- | Reduce family axioms and inert nominal Givens without TypeEval plugins,
-- Wanteds, or coercion zapping. Used when retained function binder domains
-- differ and contain free type variables that Givens may equate.
-- See Note [Solving retained function equalities] in GHC.Tc.Solver.Equality.
rewriteNominalGivens :: CtLoc -> TcType -> TcS Reduction
rewriteNominalGivens loc ty = do
  (result, rewriters) <- runRewrite False loc Given NomEq $
    withRewriteEnv (\env -> env { re_coercion_policy = disableZapAndTypeEval (re_coercion_policy env)
                                , re_source_lets = emptyVarEnv }) (rewrite_one ty)
  massert (isEmptyCoHoleSet rewriters)
  return result

-- | Also return source-table applications and checked branches selected by axiom-only reduction.
rewriteFamilyAxiomsWithSourceProofs
  :: CtLoc -> TcType
  -> TcS (Reduction, [(TyCon, [TcType])], [(Name, [SourceProofRule])])
rewriteFamilyAxiomsWithSourceProofs loc ty =
  runFamilyAxioms loc (collectSourceProofsAndTables (rewrite_one ty))

-- | Disable inert equalities, plugins and local definitions for this rewrite.
runFamilyAxioms :: CtLoc -> RewriteM a -> TcS a
runFamilyAxioms loc rewrite_action
  = do { (result, rewriters) <- runRewrite False loc Given NomEq $
           withRewriteEnv (\env -> env { re_fam_axioms_only = True
                                      , re_coercion_policy = KeepRewriteCoercions
                                      , re_source_lets = emptyVarEnv }) rewrite_action
       ; massert (isEmptyCoHoleSet rewriters)
       ; return result }

{- *********************************************************************
*                                                                      *
*           The main rewriting functions
*                                                                      *
********************************************************************* -}

{- Note [Rewriting]
~~~~~~~~~~~~~~~~~~~~
  rewrite ty  ==>  Reduction co xi
    where
      xi has no reducible type functions
         has no skolems that are mapped in the inert set
         has no filled-in metavariables
      co :: ty ~ xi (coercions in reductions are always left-to-right)

Key invariants:
  (F0) co :: zonk(ty') ~ xi   where zonk(ty') ~ zonk(ty)
  (F1) typeKind(xi) succeeds and returns a fully zonked kind
  (F2) typeKind(xi) `eqType` zonk(typeKind(ty))

Note that it is rewrite's job to try to reduce *every type function it sees*.

Rewriting also:
  * zonks, removing any metavariables, and
  * applies the substitution embodied in the inert set

Because rewriting zonks and the returned coercion ("co" above) is also
zonked, it's possible that (co :: ty ~ xi) isn't quite true. So, instead,
we can rely on this fact:

  (F0) co :: zonk(ty') ~ xi, where zonk(ty') ~ zonk(ty)

Note that the right-hand type of co is *always* precisely xi. The left-hand
type may or may not be ty, however: if ty has unzonked filled-in metavariables,
then the left-hand type of co will be the zonk-equal to ty.
It is for this reason that we occasionally have to explicitly zonk,
when (co :: ty ~ xi) is important even before we zonk the whole program.
For example, see the RTRNotFollowed case in rewriteTyVar.

Why have these invariants on rewriting? Because we sometimes use typeKind
during canonicalisation, and we want this kind to be zonked (e.g., see
GHC.Tc.Solver.Equality.canEqCanLHS).

Rewriting is always homogeneous. That is, the kind of the result of rewriting is
always the same as the kind of the input, modulo zonking. More formally:

  (F2) zonk(typeKind(ty)) `eqType` typeKind(xi)

This invariant means that the kind of a rewritten type might not itself be rewritten.

Note that we prefer to leave type synonyms unexpanded when possible,
so when the rewriter encounters one, it first asks whether its
transitive expansion contains any type function applications or is
forgetful -- that is, omits one or more type variables in its RHS.  If so,
it expands the synonym and proceeds; if not, it simply returns the
unexpanded synonym. See also Note [Rewriting synonyms].

Where do we actually perform rewriting within a type? See Note [Rewritable] in
GHC.Tc.Solver.InertSet.

Note [rewrite_args performance]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
In programs with lots of type-level evaluation, rewrite_args becomes
part of a tight loop. For example, see test perf/compiler/T9872a, which
calls rewrite_args a whopping 7,106,808 times. It is thus important
that rewrite_args be efficient.

Performance testing showed that the current implementation is indeed
efficient. It's critically important that zipWithAndUnzipM be
specialized to TcS, and it's also quite helpful to actually `inline`
it. On test T9872a, here are the allocation stats (Dec 16, 2014):

 * Unspecialized, uninlined:     8,472,613,440 bytes allocated in the heap
 * Specialized, uninlined:       6,639,253,488 bytes allocated in the heap
 * Specialized, inlined:         6,281,539,792 bytes allocated in the heap

To improve performance even further, rewrite_args_nom is split off
from rewrite_args, as nominal equality is the common case. This would
be natural to write using mapAndUnzipM, but even inlined, that function
is not as performant as a hand-written loop.

 * mapAndUnzipM, inlined:        7,463,047,432 bytes allocated in the heap
 * hand-written recursion:       5,848,602,848 bytes allocated in the heap

If you make any change here, pay close attention to the T9872{a,b,c} tests
and T5321Fun.

If we need to make this yet more performant, a possible way forward is to
duplicate the rewriter code for the nominal case, and make that case
faster. This doesn't seem quite worth it, yet.

Note [The family application cache]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
To speed up the compilation of type-family heavy programs, when reducing a type
family application, we /sometimes/ store the resulting reduction in a cache
(the family application cache) so that further computations that rewrite this
same type family application directly look up the result in the cache instead of
re-deriving the reduction from scratch.

Specifically:

  - when we rewrite a type family application, and then
    recursively rewrite the RHS of this reduction, obtaining

      F tys ~> Reduction co xi

  - and [Conditions for adding to the cache] are satisfied

then 'rewriteExactFamApp' stores the reduction 'redn = Reduction co xi'
into the cache ('inert_famapp_cache'), under the cache key 'F tys'.

For example, rewriting 'Length [5,11]' is a reduction chain of two steps:

  Length [5,11]
      --> 1 + Length [11]
      --> 2

in which the nested 'Length [11]' is rewritten by a separate (recursive) call to
'rewriteExactFamApp'. We then cache:
  - the whole chain 'Length [5,11] --> 2',
  - the nested chain 'Length [11] --> 1',
  - but nothing for the intermediate step '1 + Length [11] --> 2'.

Caching the entire chain of reductions, rather than each single reduction step,
was measured to reduce the number of type family reductions in T9872{a,b,c} by ~12%.

[Conditions for adding to the cache]

  We only store a reduction in the family application cache when /all/ of the
  following conditions are satisfied:

  (FAC_Flag)    The -ffamily-application-cache flag is on (which it is by default)

    The cache is just a performance optimisation. It is controlled by a flag to
    allow A/B testing its effect, and to let users turn it off if it causes issues.

  (FAC_Role)    The ambient role is Nominal

    Type family axioms have Nominal role, and Nominal cache entries can be
    downgraded to Representational when the ambient role is Representational.

    Storing Representational reductions would require storing the role in the
    cache key, for an unclear payoff.

  (FAC_Holes)   The reduction's coercion does not contain any coercion holes

    All coercion holes used when rewriting come from Wanteds in the inert set,
    but a Wanted may be removed from the inert set (e.g. by kick out), so we
    need to be careful when caching reductions that make use of inert Wanteds.

    For example, suppose we have an inert [W] cohole :: F alpha ~ Int, and
    that we are normalising [W] G (F alpha) ~ Bool. We rewrite 'F alpha --> Int'
    using the inert and add 'F alpha ~cohole~> Int' to the fam-app cache.
    Suppose that we then unify 'alpha', kicking out the previously-inert
      [W] cohole :: F alpha ~ Int
    When we come to solving it, we see 'F alpha --> Int' in the fam-app cache
    and thus solve the Wanted with itself. Bad!

    To avoid this problem, we simply insist that the fam-app cache never
    contains any coercion holes. The alternative would be to keep the fam-app
    cache in sync, e.g. when kicking out a Wanted, drop all entries in the cache
    that mention that Wanted (and similarly for other operations that remove a
    Wanted from the inert set).

  (FAC_WorthCaching) The reduction is "worth caching".

    See Note [When is a reduction worth caching?]

Note [When is a reduction worth caching?]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Whether a chain of type family reductions is "worth caching" is a heuristic
tuned for compiler performance. Currently, we consider a chain of type family
reductions "worth caching" precisely when at least one step in the chain has
one of the following shapes:

  (WorthCaching1)
    We succeeded in rewriting a type family application,
    but only after rewriting one of its arguments.
  (WorthCaching2)
    We rewrote a type family application using an exactly-matching inert.
  (WorthCaching3)
    We rewrote a type family application to a non-family-headed RHS (such as a
    promoted data constructor) and rewriting that RHS performed at least one
    nested type-family reduction. This caches recursive functions that build
    constructors around recursive calls (such as Length, plus, or fibPair)
    without caching trivial single-step base equations or stuck unfoldings.

In particular, if every step in the chain reduces immediately, using a type
family equation (or a previously cached reduction) without having to rewrite any
arguments first, then we don't add to the cache. This is the most important part
here; adding to the cache in such cases can have disastrous consequences, more
than doubling the allocations for T9872a.

Examples:

  Id Int ~> Int
    not worth caching: immediately reduces using an axiom; cheap

  (1 + 2) + 4 ~> 3 + 4 ~> 7
    worth caching: we had to rewrite (1+2) ~> 3 inside the first argument
    of the outer (+) in order to make progress

  Id (2 + 3) ~> 2 + 3 ~> 5
    not worth caching: we did not need to rewrite the argument to 'Id'
    before reducing it

This heuristic isn't particularly great, it's just what we have today.
Case in point:

  data Peano = Z | S Peano

  type Length :: [k] -> Peano
  type family Length xs where
    Length '[]       = 'Z
    Length (_ ': xs) = 'S (Length xs)

A reduction chain for this type family looks like:

  Length [x1, ..., x100]
    ~> 'S (Length [x2, ..., x100])
    ~> 'S ('S (Length [x3, ..., x100]))
    ~> ...
    ~> 100 (as a Peano natural number)

At no point do we rewrite an argument to a type family (given that S is a
promoted data constructor), so we don't cache any reduction at all in this entire
chain, and we will re-run the entire computation at every occurrence of
'Length [x1, ..., x100]'.

On the other hand, consider a reduction chain for factorial:

  type family Factorial n where
    Factorial 0 = 1
    Factorial n = n * Factorial (n - 1)

  Factorial 9
    ~>
      9 * Factorial (9 - 1)
        ~> (REWRITE-RESULT)
          362880

The (*) type family cannot reduce until its second argument is rewritten,
so this chain of reductions /will/ be cached.
The result reduction proceeds by rewriting the second argument to (*),
namely 'Factorial (9 - 1) ~> 40320', which will also be cached.
-}

{-# INLINE rewrite_args_tc #-}
rewrite_args_tc
  :: TyCon         -- T
  -> Maybe (Infinite Role)  -- Nothing: ambient role is Nominal; all args are Nominal
                   -- Otherwise: no assumptions; use roles provided
  -> [Type]
  -> RewriteM ArgsReductions -- See the commentary on rewrite_args
rewrite_args_tc tc m_roles tys
  = case kind_pi_shape tc_kind of
      KindNoNamedPi ->
        case m_roles of
          Nothing    -> rewrite_args_fast tys
          Just roles -> rewrite_args_roles_fast roles tys
      KindHasNamedPi
        -- Saturated fast path: avoid splitting tc_kind.
        -- See Note [Rewriting arguments with the TyCon binders].
        | tys `lengthAtLeast` tyConArity tc ->
          let !tc_bndrs = ty_con_binders_pi_tys (tyConBinders tc)
              (res_bndrs, res_inner_ki, _) = split_pi_tys' (tyConResKind tc)
              !all_bndrs = tc_bndrs `chkAppend` res_bndrs
          in rewrite_args_slow all_bndrs res_inner_ki emptyVarSet
               (fromMaybe (Inf.repeat Nominal) m_roles) tys
      _ ->
        let (kind_bndrs, kind_inner_ki, _) = split_pi_tys' tc_kind
            (res_bndrs, res_inner_ki, _) = split_pi_tys' (tyConResKind tc)
            tc_bndrs = tyConBindersPiTyBinders (tyConBinders tc)
            -- See Note [Rewriting arguments with the TyCon binders].
            (all_bndrs, inner_ki)
              | kind_bndrs `lengthAtLeast` length tc_bndrs
              = ( zipWith (\ (ma, _) bndr -> (ma, bndr)) kind_bndrs tc_bndrs
                  ++ res_bndrs
                , res_inner_ki )
              | otherwise
              = (kind_bndrs, kind_inner_ki)
        in rewrite_args_slow all_bndrs inner_ki emptyVarSet
             (fromMaybe (Inf.repeat Nominal) m_roles) tys
  where
    tc_kind = tyConKind tc

{- Note [Rewriting arguments with the TyCon binders]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
rewrite_args_tc gives each argument its binder in the kind of the TyCon. Take
the binders from tyConBinders, and split only tyConResKind, as stock GHC does.
Do not split tyConKind: a synonym in the kind can bind the same variable twice.
For example (polykinds/T19092):

  type PolyKinded res = forall (k :: Type). k -> res
  type (===) :: PolyKinded (PolyKinded Bool)

The expansion of the kind is forall k. k -> forall k. k -> Bool, with one
variable k for both foralls. simplifyArgsWorker binds each forall variable in
its lifting context. A reflexive coercion goes to the substitution, another
coercion goes to the coercion map, and a lookup tries the coercion map first.
So if the first kind argument rewrites and the second does not, the fourth
argument gets the coercion of the first kind argument. The result is an
ill-kinded coercion, and checkZappedRedn panics. The variables of
tyConBinders are distinct.

simplifyArgsWorker ignores the matchability of every consumed binder and reads
it only for unapplied binders when it builds final_kind. When the application
supplies at least tyConArity arguments and tc_kind has no dependent term
binder, every binder of tyConBinders is consumed. Use tyConBinders directly
with matchableDataConTy and split only tyConResKind, avoiding split_pi_tys' on
tc_kind on the hot path (see T9872d).

For an undersaturated application, take the matchability of each tyConBinder
from split_pi_tys' tc_kind so final_kind keeps the declared matchabilities.
split_pi_tys' does not split a dependent term binder (DepFunTy). When tc_kind
has such a binder and it stops the split before the end of tyConBinders, use
the split of tc_kind as before.
-}

data KindPiShape
  = KindNoNamedPi    -- ^ No ForAllTy, DepFunTy, or DepDictTy
  | KindHasNamedPi   -- ^ At least one ForAllTy, and no DepFunTy or DepDictTy
  | KindHasDepTermPi -- ^ Contains a DepFunTy or DepDictTy

-- | Zero-allocation classification of the outer binders of a 'Kind'.
kind_pi_shape :: Kind -> KindPiShape
kind_pi_shape = go False
  where
    go !has_fa (FunTy { ft_res = res })     = go has_fa res
    go _       (ForAllTy _ _ res)           = go True res
    go _       (DepFunTy {})                = KindHasDepTermPi
    go _       (DepDictTy {})               = KindHasDepTermPi
    go has_fa  ty | Just ty' <- coreView ty = go has_fa ty'
    go True    _                            = KindHasNamedPi
    go False   _                            = KindNoNamedPi

-- | Zero-allocation check that a 'Kind' has no dependent 'ForAllTy',
-- 'DepFunTy', or 'DepDictTy' binders.
no_named_pi :: Kind -> Bool
no_named_pi (FunTy { ft_res = res })     = no_named_pi res
no_named_pi (ForAllTy {})                = False
no_named_pi (DepFunTy {})                = False
no_named_pi (DepDictTy {})               = False
no_named_pi ty | Just ty' <- coreView ty = no_named_pi ty'
no_named_pi _                            = True

-- | Convert 'TyConBinder's to matchability-tagged 'PiTyBinder's for the
-- saturated path of 'rewrite_args_tc'.
ty_con_binders_pi_tys :: [TyConBinder] -> [(Type, PiTyBinder)]
ty_con_binders_pi_tys [] = []
ty_con_binders_pi_tys (Bndr tv vis : bs) =
  let !b = case vis of
             NamedTCB f -> Named (Bndr tv f)
             AnonTCBWith af -> Anon (tymult (varType tv)) af
      !rest = ty_con_binders_pi_tys bs
  in (matchableDataConTy, b) : rest

{-# INLINE rewrite_args_fast #-}
-- | fast path rewrite_args, in which none of the binders are named and
-- therefore we can avoid tracking a lifting context.
rewrite_args_fast :: [Type] -> RewriteM ArgsReductions
rewrite_args_fast orig_tys
  = fmap finish (iterate orig_tys)
  where

    iterate :: [Type] -> RewriteM Reductions
    iterate (ty : tys) = do
      Reduction  co  xi  <- rewrite_one ty
      Reductions cos xis <- iterate tys
      pure $ Reductions (co : cos) (xi : xis)
    iterate [] = pure $ Reductions [] []

    {-# INLINE finish #-}
    finish :: Reductions -> ArgsReductions
    finish redns = ArgsReductions redns MRefl

{-# INLINE rewrite_args_roles_fast #-}
-- | Fast path for non-Nominal rewriting when none of the binders are named.
rewrite_args_roles_fast :: Infinite Role -> [Type] -> RewriteM ArgsReductions
rewrite_args_roles_fast orig_roles orig_tys
  = fmap (`ArgsReductions` MRefl) (go orig_roles orig_tys)
  where
    go :: Infinite Role -> [Type] -> RewriteM Reductions
    go _ [] = pure $ Reductions [] []
    go (Inf.Inf r rs) (ty : tys) = do
      Reduction  co  xi  <- rewrite_arg_at_role r ty
      Reductions cos xis <- go rs tys
      pure $ Reductions (co : cos) (xi : xis)

{-# INLINE rewrite_arg_at_role #-}
rewrite_arg_at_role :: Role -> Type -> RewriteM Reduction
rewrite_arg_at_role Nominal ty
  = setEqRel NomEq $ rewrite_one ty
rewrite_arg_at_role Representational ty
  = setEqRel ReprEq $ rewrite_one ty
rewrite_arg_at_role Phantom ty
  -- See Note [Phantoms in the rewriter]
  = do { ty' <- liftTcS $ zonkTcType ty
       ; lc <- getRewriteEnvField re_native_lifting
       ; return $! mkReflRedn Phantom (lcSubstLeftRefl lc ty') }

{-# INLINE rewrite_args_slow #-}
-- | Slow path, compared to rewrite_args_fast, because this one must track
-- a lifting context.
rewrite_args_slow :: [(Type, PiTyBinder)] -> Kind -> TcTyCoVarSet
                  -> Infinite Role -> [Type]
                  -> RewriteM ArgsReductions
rewrite_args_slow binders inner_ki fvs roles tys
  = do { rewritten_args <- zipWithM rewrite_arg_at_role (Inf.toList roles) tys
       ; return $
           simplifyArgsWorker binders inner_ki fvs roles tys rewritten_args
       }

------------------
{- Note [Rewriting retained dependent functions]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A retained function has a local Many runtime binder of lifted type. Normalize
an open domain nominally before installing its relation in the common body
prefix. Keep a closed domain unchanged; see Note [Closed retained domains] in
GHC.Core.FamInstEnv. Still install the binder relation and rewrite its body.
DepFunCo binds that runtime Id and its nominal domain evidence in the proof.
Each endpoint can independently become an ordinary Many arrow. A bound runtime
index remains rigid. Do not inspect its definition or add a singleton witness.
Eligible ordinary function heads keep their separate fixed-domain policy.
See Note [Function-valued retained binders] in GHC.Core.Type.

The ordinary ForAllTy case recurses into its body, but it does not establish a
solver scope for runtime Ids. In particular, a plugin can emit a Wanted, and a
family cache can retain a reduction with a free occurrence of the inner Id.
An inert equality can also import evidence from outside the retained binder.
Wrapping the final proof in DepFunCo does not bind an Id in any such side effect.

Track every active retained runtime Id in re_native_binders throughout body
normalization. Nested binders extend this set. Leaving a body restores the
previous environment. A separate body Wanted inherits the TcS native binder
scope. See Note [Native runtime binder scopes] in GHC.Tc.Solver.Monad.
In this mode:

* Do not query or call rewriting plugins. They can emit Wanted constraints.
* Do not read or write the family application cache for applications whose
  arguments, reduct, or coercion dependencies mention an active retained Id
  or local source-let. Applications independent of those local binders may
  still use the cache safely.
* Do not rewrite family applications with inert equalities.
* A type variable can follow an inert Given only when its predicate, canonical
  RHS and evidence coercion have no deep free occurrence of an active retained
  Id. Include variable kinds and CoVar predicates in this check. Reject coercion
  holes in the predicate, RHS and these variable types: free-variable collection
  alone does not detect a hole. This allows an outer runtime index in the Given.
  Preserve eqCanRewriteFR, role conversion and recordRewriter. Do not follow
  Wanted evidence. This read-only path emits no new constraints.
* Do not zap coercions whose endpoints or dependencies mention an active
  retained Id or local source-let. Keep the explicit scoped DepFunCo proof,
  and do not run an intermediate lint check on a body whose runtime Id is not
  yet bound. Reductions independent of those local binders may still be zapped.

Global family axioms can still reduce. Ordinary type meta-variables can still be
read and zonked. These paths emit no new constraints or index assignments.
Coercions are only zonked, as in rewrite_co; do not rewrite CoVar predicates.
No runtime binder or local equality enters the outer inert set or a cache.
The existing depth, role, and location context remains active. Nested retained
binders inherit the same restrictions. Ordinary rewriting keeps its existing
evidence paths without the additional dependency scans. The scope checks are
inlined.

A retained index occurrence starts with a homogeneous reduction at the
left domain. When an earlier argument changes that domain, simplifyArgsWorker
applies the domain coercion. A heterogeneous reduction here would apply the
same coercion twice.

This rule supplies congruence for normalization. It does not enable retained
meta-variable assignment, inferred retained bindings, or structural unification.
Agda's context extension and conversion motivate the scoped rule (Norell, 2007;
Weirich et al., ICFP 2017). Haskell keeps explicit FC evidence and its own
evaluation rules; see Note [Retained dependent function coercions] in
GHC.Core.TyCo.Rep.
-}

{- Note [Rewriting checked local indices]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
In let { cells = r * c; count = S cells } the second equation gives
count ~ S cells. To check the final body at S (times r c), compose this
proof with the first one under S. Keep only the original, selected
source-let CoVars in a lexical solver environment. The RHS of each
nonrecursive definition can refer only to earlier definitions. Arbitrary
Given equalities do not enter this environment.

Install a proof after solving the Givens for its definition. Its scope
covers the remaining Wanteds and their nested implications. Later Givens
must use the same normal form as their Wanteds. For example, Flag cells
from a GADT match must still solve a request for Flag cells. Return the
actual coercion, weakened to the requested role, and rewrite the RHS by
the remaining definitions and global family axioms. A local Given in the
body can equate a family application to the alias itself. Following that
Given while expanding the RHS would reintroduce the alias. Static forms and shortcut instance solving start
without these local equations, like their ordinary Given environments.
Count each expansion against the reduction depth. Record
the CoVar as a dependency. Keep reductions with local definitions out of
the family cache and preserve their evidence without coercion zapping.
Axiom-only and retained-binder comparisons retain their existing scope.
-}

rewrite_source_let :: RewriteEnv -> TcType -> Role -> Id -> CoVar -> CoercionN
                   -> RewriteM Reduction
rewrite_source_let env ty role v proof nominal_co = do
  liftTcS $ updTcRef (re_used_cos env) (addUnivCoDepCoVar proof)
  let redn = downgradeRedn role Nominal (coercionRedn nominal_co)
      rhs_env = env { re_source_lets = delVarEnv (re_source_lets env) v
                    , re_index_expanding = extendVarSet (re_index_expanding env) v
                    , re_fam_axioms_only = True }
  withRewriteEnv (const rhs_env) (bumpReductionDepthRM ty (rewrite_reduction redn))

{- Note [Rewriting with a Given on a retained index]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A match on a retained index gives a Given equality between the index and
a constructor form. For example, matching Refl at i :~: S Z gives
`TermVarTy i ~# S Z`. Eisenberg's thesis (section 4.3.3, "Dependent pattern
match") describes "the equality assumption of interest ... between the
scrutinee and the constructor". In Pico (section 5.5.1), every match binds a
coercion variable that "witnesses the equality between the scrutinee ... and
the applied data constructor". A coercion can be used at every position of a
type, also in the argument of a type family.

`TermVarTy i` is not a CanEqLHS, so such a Given stays an inert irreducible.
The rewriter uses it in the same way as a Given equality on a type variable:
when it meets `TermVarTy i`, it looks for an inert Given that
'orientGivenTermIndex' orients to `i := rhs` ('findIndexGiven'), and rewrites
`i` to `rhs`. So `plus i i` becomes `plus (S Z) (S Z)`, which the axioms of
`plus` reduce. This also holds in Given-only mode, which the pattern-match
checker uses. The Given itself stays in the inert irreducibles, so the
other rules that read it still see it.

The orientation follows a Given on a type variable:
  * The right side must not mention `i`. So `i ~ S i` rewrites nothing.
  * For two retained indices, `i ~ j`, the index with the larger unique is
    the left side.
  * A Given `F args ~ i` with a type family call is a type-function equality.
    It is not an irreducible, so it does not rewrite `i`, as for a type
    variable.

Before such a Given becomes inert, 'kickOutForIndexGiven' in
GHC.Tc.Solver.Irred kicks out the inert constraints that mention `i`
('KOAfterAddingIndex'), as GHC does for a new equality on a type variable.
So the Givens `plus i i ~ j` and `i ~ S Z` give `j ~ S (S Z)` in both
orders. The Given itself is not in the inert set yet, so it is not kicked
out, and it does not rewrite itself.

While the rewriter expands the right side of a Given for `i`, it does not
expand `i` again ('re_index_expanding'). Each expansion also bumps the
reduction depth. So two Givens `i ~ S j` and `j ~ S i` cannot make the
rewriter loop. The lookup is off in a retained-function comparison and under
a lifting context, as for a checked local definition ('allowSourceLet'). It is
also off during axiom-only reduction ('re_fam_axioms_only').
-}

-- | The inert Given that fixes this retained index, if any.
-- See Note [Rewriting with a Given on a retained index].
lookupIndexGiven :: RewriteEnv -> Id -> RewriteM (Maybe (CtEvidence, Coercion))
lookupIndexGiven env v
  | not (allowSourceLet env v) || re_fam_axioms_only env
    || v `elemVarSet` re_index_expanding env
  = return Nothing
  | otherwise
  = do { inerts <- liftTcS getInertCans
       ; return (findIndexGiven (inert_irreds inerts) v) }

-- | Rewrite a retained index with its Given @co :: v ~ rhs@, and go on
-- rewriting @rhs@.
-- See Note [Rewriting with a Given on a retained index].
rewrite_index_given :: RewriteEnv -> TcType -> Role -> Id -> CtEvidence -> CoercionN
                    -> RewriteM Reduction
rewrite_index_given env ty role v ev co = do
  recordRewriter ev
  let redn = downgradeRedn role Nominal (coercionRedn co)
      rhs_env = env { re_index_expanding = extendVarSet (re_index_expanding env) v }
  withRewriteEnv (const rhs_env) (bumpReductionDepthRM ty (rewrite_reduction redn))

-- | Allow expanding a checked local definition outside binder-lifting scopes.
-- Inner Wanteds opened by 'can_eq_nc_depfun' carry their fresh binder in
-- 're_native_binders' with an empty lifting context, so outer definitions may
-- still unfold there without capturing the fresh binder.
allowSourceLet :: RewriteEnv -> Id -> Bool
allowSourceLet env v =
  not (v `elemVarSet` re_native_binders env)
  && case re_native_lifting env of
       LC _ tv_env native_env -> isEmptyVarEnv tv_env && isEmptyVarEnv native_env

rewrite_one :: TcType -> RewriteM Reduction
-- Rewrite a type to get rid of type function applications, returning
-- the new type-function-free type, and a collection of new equality
-- constraints.  See Note [Rewriting] for more detail.
--
-- Postcondition:
-- the role on the result coercion matches the EqRel in the RewriteEnv

rewrite_one ty
  | Just ty' <- rewriterView ty  -- See Note [Rewriting synonyms]
  = case checkedSynonymOrigin ty of
      Just origin -> rewrite_checked_synonym [origin] ty'
      Nothing -> rewrite_one ty'

  where
    -- Keep the origin only along this expansion, never in its arguments.
    rewrite_checked_synonym origins expanded
      | Just expanded' <- rewriterView expanded
      = rewrite_checked_synonym (maybe origins (: origins) (checkedSynonymOrigin expanded)) expanded'
      | TyConApp family args <- expanded
      , isMethodSourceFamily family, lengthIs args (tyConArity family)
      = rewriteExactFamAppWithOrigins origins family args
      | otherwise = rewrite_one expanded

-- Rewrite the value operand of a scoped class application by congruence, and
-- reduce Wanted ground or superclass applications when safe.
-- See Note [Reduction rules for scoped class applications] in GHC.Builtin.CoercionRules.
rewrite_one ty@ClassAppTy{}
  = do { ty' <- liftTcS $ zonkTcType ty
       ; case ty' of
           ClassAppTy sel insts (TermVarTy dict) op kind ->
             rewrite_class_app sel insts dict op kind
           _ -> liftTcS $ failTcS $ TcRnRetainedQuantificationError (RetainedSolverType ty') }
  where
    rewrite_class_app sel insts dict op kind = do
      env <- getRewriteEnv
      role <- getRole
      let lc = re_native_lifting env
      case ( traverse (lcOpaqueTypeRefl_maybe lc) insts
           , lcOpaqueTypeRefl_maybe lc (TermVarTy dict)
           , lcOpaqueTypeRefl_maybe lc kind ) of
        (Just insts_l, Just (TermVarTy dict_l), Just kind_l) -> do
          Reduction op_co op' <- setEqRel NomEq $ rewrite_one op
          let co_cong = mkClassAppCongCo sel insts_l dict_l op_co kind_l
              lhs_ty  = ClassAppTy sel insts_l (TermVarTy dict_l) op' kind_l
              keep_cong = return $! downgradeRedn role Nominal (mkReduction co_cong lhs_ty)
          case re_flavour env of
            Wanted
              | not (re_fam_axioms_only env)
              , allowSourceLet env dict_l -> do
                  mode <- liftTcS getTcSMode
                  if tcsmGivenOnly mode
                    then keep_cong
                    else reduce_class_app env role sel insts_l dict_l op' kind_l co_cong lhs_ty keep_cong
            _ -> keep_cong
        _ -> liftTcS $ failTcS $ TcRnRetainedQuantificationError
               (RetainedSolverType (ClassAppTy sel insts (TermVarTy dict) op kind))

    get_class_givens env = liftTcS $ do
      let ref = re_class_givens env
      cached <- readTcRef ref
      case cached of
        Just res -> return res
        Nothing -> do
          givens <- getInertGivens
          pairs <- sequence
            [ do { ev_id <- wrapTcS (TcM.liftZonkM (zonkId (ctEvEvId ev)))
                 ; let is_direct = case ctEvOrigin ev of
                                     GivenOrigin {} -> True
                                     _              -> False
                 ; return (ev_id, is_direct) }
            | CDictCan (DictCt { di_ev = ev }) <- givens ]
          let all_ids    = map fst pairs
              direct_ids = [ v | (v, True) <- pairs ]
              res        = (all_ids, direct_ids)
          writeTcRef ref (Just res)
          return res

    reduce_class_app env role sel insts_l dict_l op' kind_l co_cong lhs_ty keep_cong =
      case Core.nativeClassSelectorTys sel insts_l of
        Just (predicate, _domain, _result) -> do
          (all_given_ids, direct_given_ids) <- get_class_givens env
          if dict_l `elem` all_given_ids
            then keep_cong
            else
              -- First equate a Wanted direct dictionary with its unique lexical
              -- superclass Given so polymorphic superclass wrappers unify cleanly.
              -- Verify that the Wanted dictionary actually solves via a superclass
              -- projection from d_sub (either already bound or via DE_SourceSuper).
              case Core.projectUniqueClassDict predicate direct_given_ids of
                Core.ScopedSuperclassDict d_sub _
                  | idType dict_l `tcEqType` predicate
                  , d_sub /= dict_l
                  , let rhs_super = ClassAppTy sel insts_l (TermVarTy d_sub) op' kind_l
                  , Just co_super <- proveClassAppSuper lhs_ty rhs_super -> do
                      bindings <- liftTcS (getInScopeEvBindsVars >>= traverse getTcEvBindsMap)
                      case firstJusts (map (`lookupEvBind` dict_l) bindings) of
                        Just _ -> do
                          matches <- liftTcS (sourceSuperEvidenceMatches bindings dict_l d_sub)
                          if matches
                            then return $! downgradeRedn role Nominal (mkReduction (mkTransCo co_cong co_super) rhs_super)
                            else keep_cong
                        Nothing -> do
                          liftTcS (emitDelayedErrorTcS (DE_SourceSuper dict_l d_sub (idName sel) (re_loc env)))
                          return $! downgradeRedn role Nominal (mkReduction (mkTransCo co_cong co_super) rhs_super)
                _ | all (\t -> noFreeVarsOfType t && isTyFamFree t) insts_l
                  , not (any (\g -> varType g `tcEqType` predicate) all_given_ids)
                  , not (any (\g -> varType g `tcEqType` idType dict_l) all_given_ids)
                  -> do
                      mb_plan <- liftTcS (lookupSourceClassMethodCached sel insts_l)
                      case mb_plan of
                        Just plan
                          | not (any (\p -> any (\g -> varType g `tcEqType` p) all_given_ids) (smp_predicates plan)) -> do
                              mb_expected_tree <-
                                if idType dict_l `tcEqType` predicate
                                  then return (Just (smp_expected plan, []))
                                  else case (getClassPredTys_maybe (idType dict_l), Core.projectUniqueClassDict predicate [dict_l]) of
                                    (Just (sub_cls, sub_insts), Core.ScopedSuperclassDict d sc_expr)
                                      | d == dict_l ->
                                          liftTcS (wrapTcS (lookupSourceSubDFunTreeForSuper sub_cls sub_insts dict_l sc_expr sel (smp_expected plan)))
                                    _ -> return Nothing
                              case mb_expected_tree of
                                Just (expected_tree, extra_rule_ids)
                                  | let fam_ty = mkTyConApp (smp_table plan) (smp_prefix plan ++ [op'])
                                  , Just co_method <- proveClassAppMethod lhs_ty fam_ty -> do
                                      liftTcS (wrapTcS (recordSourceMethodPlan plan))
                                      liftTcS (wrapTcS (recordSourceDFunUses extra_rule_ids))
                                      liftTcS (emitDelayedErrorTcS (DE_SourceMethod dict_l expected_tree (idName sel) (re_loc env)))
                                      Reduction fam_co fam_nf <- bumpReductionDepthRM lhs_ty (rewrite_one fam_ty)
                                      let step_co = downgradeRole role Nominal (mkTransCo co_cong co_method)
                                      return $! mkReduction (mkTransCo step_co fam_co) fam_nf
                                _ -> keep_cong
                        _ -> keep_cong
                  | otherwise -> keep_cong
        _ -> keep_cong
rewrite_one ty@DepDictTy{}
  = do { ty' <- liftTcS $ zonkTcType ty
       ; role <- getRole
       ; lc <- getRewriteEnvField re_native_lifting
       ; case lcOpaqueTypeRefl_maybe lc ty' of
           Just left -> return $! mkReflRedn role left
           Nothing   -> liftTcS $ failTcS $ TcRnRetainedQuantificationError (RetainedSolverType ty') }

-- Nominal argument evidence gives forward congruence under the same head,
-- or unfolds a checked local function definition from re_source_lets.
-- See Note [Opaque native call indices] in GHC.Core.TyCo.Rep and
-- Note [Rewriting checked local indices].
rewrite_one ty@(TermAppTy f arg)
  | Just (domain, _) <- nativeIndexFunctionTys_maybe f
  , typeKind arg `eqType` domain
  = do { role <- getRole
       ; env <- getRewriteEnv
       ; Reduction arg_co arg' <- setEqRel NomEq $ rewrite_one arg
       ; case lookupVarEnv (re_source_lets env) f of
           Just proof | allowSourceLet env f ->
             rewrite_source_let env ty role f proof (mkAppCo (mkCoVarCo proof) arg_co)
           _ -> return $! downgradeRedn role Nominal $
                  mkReduction (mkTermAppCo f arg_co) (TermAppTy f arg') }
  | otherwise
  = liftTcS $ failTcS $ TcRnRetainedQuantificationError (RetainedSolverType ty)

rewrite_one ty@(TermVarTy v)
  | isNativeOpaqueValueId v || isNativeNamedOpaqueValueId v
  = do { role <- getRole
       ; env <- getRewriteEnv
       ; case lookupVarEnv (re_source_lets env) v of
           Just proof | allowSourceLet env v ->
             rewrite_source_let env ty role v proof (mkCoVarCo proof)
           _ -> do
             { mb_given <- lookupIndexGiven env v
             ; case mb_given of
                 Just (ev, co) -> rewrite_index_given env ty role v ev co
                 Nothing -> return $! mkReflRedn role
                   (coercionLKind (liftCoSubstNative (re_native_lifting env) role v)) } }
  -- Certified functions keep their identity unless unfolded via re_source_lets.
  | isNativeIndexFunctionId v
  = do { role <- getRole
       ; env <- getRewriteEnv
       ; case lookupVarEnv (re_source_lets env) v of
           Just proof | allowSourceLet env v ->
             rewrite_source_let env ty role v proof (mkCoVarCo proof)
           _ -> return $! mkReflRedn role ty }
  | otherwise
  = liftTcS $ failTcS $ TcRnRetainedQuantificationError (RetainedSolverType ty)
rewrite_one ty@(DepFunTy vis b body)
  -- See Note [Rewriting retained dependent functions].
  | isNativeOpaqueValueId b || isNativeIndexFunctionId b
  , tcIsLiftedTypeKind (typeKind body)
  = do { lc <- getRewriteEnvField re_native_lifting
       ; domain <- case retainedReflDomain_maybe lc (varType b) of
             Just ty -> return (mkReflRedn Nominal ty)
             Nothing -> setEqRel NomEq $ rewrite_one (varType b)
       ; let body_fvs = tyCoVarsOfType body `delVarSet` b
             lc_scoped = case lc of
               LC subst env native -> LC (extendSubstInScopeSet subst body_fvs) env native
             (lc', b', _) = liftCoSubstNativeBndrUsing reductionCoercion
                              (\_ _ -> domain) lc_scoped b
       -- Alpha-rename a shadowed retained binder in body before recursing
       -- so eager Step-1 family reductions see the fresh binder directly.
       ; (lc_body, body') <-
           if b' == b
             then return (lc', body)
             else do
               { body_z <- liftTcS $ zonkTcType body
               ; b_z    <- liftTcS $ wrapTcS (TcM.liftZonkM (zonkId b))
               ; if varType b' `eqType` varType b_z && idMult b' `eqType` idMult b_z
                   then let body_scope = lcInScopeSet lc'
                                           `extendInScopeSetSet` tyCoVarsOfType body_z
                                           `extendInScopeSet` b'
                            subst = mkIdSubst body_scope (unitVarEnv b (Core.varToCoreExpr b'))
                            delta = coToMCo (reductionCoercion domain)
                            lc_renamed = case lc_scoped of
                              LC s env native ->
                                extendLiftingContextNative
                                  (LC (extendSubstInScope s b') env native)
                                  b' b' delta
                        in return (lc_renamed, substTy subst body_z)
                   else return (lc', body) }
       ; Reduction body_co _ <- withNativeLifting lc_body b' $ rewrite_one body'
       ; let co = mkDepFunCoWithVis vis vis b' (coToMCo (reductionCoercion domain)) body_co
       -- Zonk the coercion RHS so xi satisfies Note [Rewriting] (F1): body_co
       -- can retain filled metavariables dropped as Refl by mkTransCo.
       ; rhs_ty <- liftTcS $ zonkTcType (coercionRKind co)
       ; return $! mkReduction co rhs_ty }
  | otherwise
  = liftTcS $ failTcS $ TcRnRetainedQuantificationError (RetainedSolverType ty)

-- Lift payload rewriting and enclosing runtime-binder domain rewrites under
-- an erased existential via existsCoRule.
rewrite_one ty@ExistsTy{}
  = do { ty' <- liftTcS $ zonkTcType ty
       ; role <- getRole
       ; lc <- getRewriteEnvField re_native_lifting
       ; case ty' of
           ExistsTy flag tv body
             | role /= Phantom
             , isTyVar tv
             , typeKind (varType tv) `eqType` liftedTypeKind
             , typeKind body `eqType` liftedTypeKind
             -> do { let in_scope = lcInScopeSet lc `extendInScopeSetSet` tyCoVarsOfType ty'
                         tv1 = uniqAway in_scope tv
                         body1 | tv1 == tv = body
                               | otherwise = substTyWith [tv] [mkTyVarTy tv1] body
                   ; Reduction scoped_co _ <- rewrite_one (existsCoScope tv1 body1)
                   ; if isReflCo scoped_co
                     then return $! mkReflRedn role (lcSubstLeftRefl lc ty')
                     else if typeKind (coercionRKind scoped_co) `eqType` liftedTypeKind
                          then do { let co = mkExistsCo flag role scoped_co
                                  -- Zonk the coercion RHS so xi satisfies Note [Rewriting] (F1).
                                  ; rhs_ty <- liftTcS $ zonkTcType (coercionRKind co)
                                  ; return $! mkReduction co rhs_ty }
                          else return $! mkReflRedn role (lcSubstLeftRefl lc ty') }
           _ -> return $! mkReflRedn role (lcSubstLeftRefl lc ty') }

rewrite_one xi@(LitTy {})
  = do { role <- getRole
       ; return $! mkReflRedn role xi }

rewrite_one (TyVarTy tv)
  = rewriteTyVar tv

rewrite_one (AppTy ty1 ty2)
  = rewrite_app_tys ty1 [ty2]

rewrite_one (TyConApp tc tys)
  -- If it's a type family application, try to reduce it
  | isTypeFamilyTyCon tc, tys `lengthAtLeast` tyConArity tc
  = rewrite_fam_app tc tys

  | otherwise -- We just recursively rewrite the arguments.
              -- See Note [Do not rewrite newtypes]
  = rewrite_ty_con_app tc tys

rewrite_one (FunTy { ft_af = vis, ft_ma = ma, ft_mult = mult, ft_arg = ty1, ft_res = ty2 })
  = do { ma_redn <- rewrite_nominal_closed ma
       ; arg_redn <- rewrite_one ty1
       ; res_redn <- rewrite_one ty2

        -- Important: look at the *reduced* type, so that any unzonked variables
        -- in kinds are gone and the getRuntimeRep succeeds.
        -- cf. Note [Decomposing FunTy] in GHC.Tc.Solver.Equality.
       ; let arg_rep = getRuntimeRep (reductionReducedType arg_redn)
             res_rep = getRuntimeRep (reductionReducedType res_redn)

       ; (w_redn, arg_rep_redn, res_rep_redn) <-
           liftA3 (,,) (rewrite_nominal_closed mult)
                       (rewrite_nominal_closed arg_rep)
                       (rewrite_nominal_closed res_rep)
       ; role <- getRole

       ; let arg_rep_co = reductionCoercion arg_rep_redn
             casted_arg_redn
               | isReflCo arg_rep_co = arg_redn
               | otherwise = mkCoherenceRightRedn role arg_redn
                               (mkTyConAppCo Nominal tYPETyCon [arg_rep_co])

             res_rep_co = reductionCoercion res_rep_redn
             casted_res_redn
               | isReflCo res_rep_co = res_redn
               | otherwise = mkCoherenceRightRedn role res_redn
                               (mkTyConAppCo Nominal tYPETyCon [res_rep_co])

          -- We must rewrite the representations, because that's what would
          -- be done if we used TyConApp instead of FunTy. These rewritten
          -- representations are seen only in casts of the arg and res, below.
          -- Forgetting this caused #19677.
       ; return $! mkFunRedn role vis ma_redn w_redn casted_arg_redn casted_res_redn }

rewrite_one (ForAllTy ma bndr@(Bndr tv vis) rho)
-- TODO (RAE): This is inadequate, as it doesn't rewrite the kind of
-- the bound tyvar. Doing so will require carrying around a substitution
-- and the usual substTyVarBndr-like silliness. Argh.

-- We allow for-alls when, but only when, no type function
-- applications inside the forall involve the bound type variables.
  | is_closed_matchability ma
  = let !(bndrs, body) = split_closed_foralls [(ma, bndr)] rho
    in mkHomoForAllRedn bndrs <$> rewrite_one body
  | otherwise
  = do { ma_redn <- setEqRel NomEq $ rewrite_one ma
       ; redn <- rewrite_one rho
       ; return $! mkForAllRedn vis tv ma_redn
                     (mkReflRedn Nominal (varType tv)) redn }
  where
    is_closed_matchability (TyConApp tc [])
      = tc == unmatchableDataConTyCon || tc == matchableDataConTyCon
    is_closed_matchability _ = False

    split_closed_foralls acc (ForAllTy ma' bndr' rest)
      | is_closed_matchability ma'
      = split_closed_foralls ((ma', bndr') : acc) rest
    split_closed_foralls acc rest = (reverse acc, rest)

rewrite_one (CastTy ty g)
  = do { redn <- rewrite_one ty
       ; g'   <- rewrite_co g
       ; role <- getRole
       ; return $! mkCastRedn1 role ty g' redn }
      -- This calls castCoercionKind1.
      -- It makes a /big/ difference to call castCoercionKind1 not
      -- the more general castCoercionKind2.
      -- See Note [castCoercionKind1] in GHC.Core.Coercion

rewrite_one (CoercionTy co)
  = do { co' <- rewrite_co co
       ; role <- getRole
       ; return $! mkReflCoRedn role co' }

rewrite_nominal_closed :: TcType -> RewriteM ReductionN
rewrite_nominal_closed ty@(TyConApp tc [])
  | tc == unmatchableDataConTyCon || tc == matchableDataConTyCon
    || tc == manyDataConTyCon || tc == oneDataConTyCon
  = pure $! mkReflRedn Nominal ty
rewrite_nominal_closed ty@(TyConApp tc [TyConApp lev []])
  | tc == boxedRepDataConTyCon
  , lev == liftedDataConTyCon || lev == unliftedDataConTyCon
  = pure $! mkReflRedn Nominal ty
rewrite_nominal_closed ty = setEqRel NomEq $ rewrite_one ty
{-# INLINE rewrite_nominal_closed #-}

-- | "Rewrite" a coercion. Really, just zonk it so we can uphold
-- (F1) of Note [Rewriting]
rewrite_co :: Coercion -> RewriteM Coercion
rewrite_co co = liftTcS $ zonkCo co

-- | Rewrite a reduction, composing the resulting coercions.
rewrite_reduction :: Reduction -> RewriteM Reduction
rewrite_reduction (Reduction co ty)
  = do { redn <- rewrite_one ty
       ; return $! co `mkTransRedn` redn }

-- rewrite (nested) AppTys
rewrite_app_tys :: Type -> [Type] -> RewriteM Reduction
-- commoning up nested applications allows us to look up the function's kind
-- only once. Without commoning up like this, we would spend a quadratic amount
-- of time looking up functions' types
rewrite_app_tys (AppTy ty1 ty2) tys = rewrite_app_tys ty1 (ty2:tys)
rewrite_app_tys fun_ty arg_tys
  = do { redn <- rewrite_one fun_ty
       ; rewrite_app_ty_args redn arg_tys }

-- Given a rewritten function (with the coercion produced by rewriting) and
-- a bunch of unrewritten arguments, rewrite the arguments and apply.
-- The coercion argument's role matches the role stored in the RewriteM monad.
--
-- The bang patterns used here were observed to improve performance. If you
-- wish to remove them, be sure to check for regressions in allocations.
rewrite_app_ty_args :: Reduction -> [Type] -> RewriteM Reduction
rewrite_app_ty_args redn []
  -- this will be a common case when called from rewrite_fam_app, so shortcut
  = return redn
rewrite_app_ty_args fun_redn@(Reduction fun_co fun_xi) arg_tys
  = do { het_redn <- case tcSplitTyConApp_maybe fun_xi of
           Just (tc, xis) ->
             do { let tc_roles  = tyConRolesRepresentational tc
                      arg_roles = Inf.dropList xis tc_roles
                ; ArgsReductions (Reductions arg_cos arg_xis) kind_co
                    <- rewrite_vector (typeKind fun_xi) arg_roles arg_tys

                  -- We start with a reduction of the form
                  --   fun_co :: ty ~ T xi_1 ... xi_n
                  -- and further arguments a_1, ..., a_m.
                  -- We rewrite these arguments, and obtain coercions:
                  --   arg_co_i :: a_i ~ zeta_i
                  -- Now, we need to apply fun_co to the arg_cos. The problem is
                  -- that using mkAppCo is wrong because that function expects
                  -- its second coercion to be Nominal, and the arg_cos might
                  -- not be. The solution is to use transitivity:
                  -- fun_co <a_1> ... <a_m> ;; T <xi_1> .. <xi_n> arg_co_1 ... arg_co_m
                ; eq_rel <- getEqRel
                ; let app_xi = mkTyConApp tc (xis ++ arg_xis)
                      app_co = case eq_rel of
                        NomEq  -> mkAppCos fun_co arg_cos
                        ReprEq -> mkAppCos fun_co (map mkNomReflCo arg_tys)
                                  `mkTransCo`
                                  mkTyConAppCo Representational tc
                                    (zipWith mkReflCo (Inf.toList tc_roles) xis ++ arg_cos)

                ; return $
                    mkHetReduction
                      (mkReduction app_co app_xi )
                      kind_co }
           Nothing ->
             do { ArgsReductions redns kind_co
                    <- rewrite_vector (typeKind fun_xi) (Inf.repeat Nominal) arg_tys
                ; return $ mkHetReduction (mkAppRedns fun_redn redns) kind_co }

       ; role <- getRole
       ; let redn = homogeniseHetRedn role het_redn
       ; case tcSplitTyConApp_maybe fun_xi of
           Just (tc, prefix)
             | isTypeFamilyTyCon tc
             , let missing = tyConArity tc - length prefix
             , missing > 0, arg_tys `lengthAtLeast` missing ->
                 rewrite_reduction redn
           _ -> return redn }

rewrite_ty_con_app :: TyCon -> [TcType] -> RewriteM Reduction
rewrite_ty_con_app tc tys
  = do { role <- getRole
       ; let m_roles | Nominal <- role = Nothing
                     | otherwise       = Just $ tyConRolesX role tc
       ; ArgsReductions redns kind_co <- rewrite_args_tc tc m_roles tys
       ; let tyconapp_redn
                = mkHetReduction
                    (mkTyConAppRedn role tc redns)
                    kind_co
       ; return $ homogeniseHetRedn role tyconapp_redn }

-- Rewrite a vector (list of arguments).
rewrite_vector :: Kind   -- of the function being applied to these arguments
               -> Infinite Role -- If we're rewriting w.r.t. ReprEq, what roles do the
                         -- args have?
               -> [Type] -- the args to rewrite
               -> RewriteM ArgsReductions
rewrite_vector ki roles tys
  | no_named_pi ki
  = do { eq_rel <- getEqRel
       ; case eq_rel of
           NomEq  -> rewrite_args_fast tys
           ReprEq -> rewrite_args_roles_fast roles tys }
  | otherwise
  = do { eq_rel <- getEqRel
       ; let (bndrs, inner_ki, _) = split_pi_tys' ki
             fvs                  = tyCoVarsOfType ki
             eff_roles            = case eq_rel of { NomEq -> Inf.repeat Nominal; ReprEq -> roles }
       ; rewrite_args_slow bndrs inner_ki fvs eff_roles tys }
{-# INLINE rewrite_vector #-}


{- Note [Do not rewrite newtypes]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
We flirted with unwrapping newtypes in the rewriter -- see GHC.Tc.Solver.Equality
Note [Unwrap newtypes first]. But that turned out to be a bad idea because
of recursive newtypes, as that Note says.  So be careful if you re-add it!

Note [Rewriting synonyms]
~~~~~~~~~~~~~~~~~~~~~~~~~~
Not expanding synonyms aggressively improves error messages, and
keeps types smaller. But we need to take care.

Suppose
   type Syn a = Int
   type instance F Bool = Syn (F Bool)
   [G] F Bool ~ Syn (F Bool)

If we don't expand the synonym, we'll get a spurious occurs-check
failure. This is normally what occCheckExpand takes care of, but
the LHS is a type family application, and occCheckExpand (already
complex enough as it is) does not know how to expand to avoid
a type family application.

In addition, expanding the forgetful synonym like this
will generally yield a *smaller* type. To wit, if we spot
S ( ... F tys ... ), where S is forgetful, we don't want to bother
doing hard work simplifying (F tys). We thus expand forgetful
synonyms, but not others.

isForgetfulSynTyCon returns True more often than it needs to, so
we err on the side of more expansion.

We also, of course, must expand type synonyms that mention type families,
so those families can get reduced.

Consider Consume f = f True. Substituting an unsaturated family for f
can expose a redex. Include an application at a possibly unmatchable
arrow when computing the family-free summary of a synonym RHS. This
also covers an equality that fixes f after checking the synonym.
For Id f = f the application can come entirely from oversaturation:
Id Flip True must reduce Flip True. Inspect the extra arguments in
synAppCanReduce. Use the same condition for pure type normalisation.

************************************************************************
*                                                                      *
             Rewriting a type-family application
*                                                                      *
************************************************************************

Note [How to normalise a family application]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
To normalise an exactly saturated type family application 'F tys', we proceed
as follows:

  - 'rewrite_exact_fam_app' tries to reduce 'F tys'.
    If it succeeds, say reducing to 'rhs', we then recursively rewrite 'rhs'
    as it may contain further type family applications (see REWRITE-RESULT below).

  - 'rewriteExactFamApp' wraps 'rewrite_exact_fam_app' and decides what to do
    with the chain of reductions it produces: it may zap it, and it may add it
    to the family application cache.

    NB: we deliberately cache the chain of reductions as a whole instead of
    caching individual steps; see Note [The family application cache].

To reduce a single type family application, we proceed in two phases (in
'rewrite_exact_fam_app'): first try reducing the type family application without
rewriting its arguments (to avoid doing unnecessary work), and then try again
after having rewritten the arguments.

STEP 1a. Call the rewriting plugins. If any plugin rewrites the type family
application, jump to REWRITE-RESULT.

STEP 1b. Try the famapp-cache. If we get a cache hit, jump to REWRITE-RESULT.

STEP 1c. Try top-level instances. Remember: we haven't simplified the arguments
  yet. Example:
    type instance F (Maybe a) = Int
    target: F (Maybe (G Bool))
  Instead of first trying to simplify (G Bool), we use the instance first. This
  avoids the work of simplifying G Bool.

  If an instance is found, jump to REWRITE-RESULT.

STEP 2: At this point we rewrite all arguments. This might expose more
  information, which might allow plugins to make progress, or allow us to
  pick up a top-level instance.

STEP 3. Try the inerts. Note that we try the inerts *after* rewriting the
  arguments, because the inerts will have rewritten LHSs. That is, trying the
  inerts is not part of Step 1.

  If an inert is found, jump to REWRITE-RESULT.

Next, we try STEP 1 again, as we might be able to make further progress after
having rewritten the arguments:

STEP 4a (like STEP 1a). Query the rewriting plugins again.

  If any plugin supplies a rewriting, jump to REWRITE-RESULT.

STEP 4b (like STEP 1b). Try the famapp-cache again.

  If we get a cache hit, jump to REWRITE-RESULT.

STEP 4c (like STEP 1c). Try top-level instances again.

  If an instance is found, jump to REWRITE-RESULT.

After the checked filter guard fallback, query a type-evaluation plugin if
one is available. See Note [Type-evaluation plugins] in GHC.Tc.Gen.OpenTypeEval.

STEP 5: GIVEUP. No progress to be made. Return what we have.
  (Do not REWRITE-RESULT.)

REWRITE-RESULT. The type family application reduced to 'rhs'.
  Recursively rewrite 'rhs': if it is itself a family application, go
  round the loop again from STEP 1; otherwise hand it to the general rewriter.
  Stop when there is no more work to do (or we hit the rewriter's depth limit).
  We then return the composite reduction.

Because STEP 1{a,b,c} and STEP 4{a,b,c} happen the same way, they are abstracted into
try_to_reduce.
-}

-- | Split the arguments of a (possibly oversaturated) type family application
-- into the arguments that exactly saturate the 'TyCon', and the remaining
-- arguments.
splitFamAppArgs :: TyCon -> [TcType] -> ([TcType], [TcType])
splitFamAppArgs tc tys
    -- Type functions are saturated, but might be *over* saturated,
    -- in which case the remaining arguments are dealt with by AppTys.
  = assertPpr (tys `lengthAtLeast` arity) (ppr tc $$ ppr arity $$ ppr tys) $
    splitAt arity tys
  where
    arity = tyConArity tc

-- | Rewrite a (possibly oversaturated) type family application.
rewrite_fam_app :: TyCon -> [TcType] -> RewriteM Reduction
rewrite_fam_app tc tys
  = do { let (tys1, tys_rest) = splitFamAppArgs tc tys
       ; redn <- rewriteExactFamApp tc tys1
       ; rewrite_app_ty_args redn tys_rest }

-- | Rewrite an exactly-saturated family application.
--
-- This dispatches to 'rewrite_exact_fam_app' to rewrite the family application
-- and recursively rewrite its result, handling:
--
--  - dependency tracking (Note [Computing coercion dependencies]),
--  - zapping (Note [Coercion zapping]),
--  - extending the family application cache (Note [The family application cache])
rewriteExactFamApp
  :: TyCon      -- ^ @F@
  -> [TcType]   -- ^ @tys@, exactly saturating @F@
  -> RewriteM Reduction
rewriteExactFamApp = rewriteExactFamAppWithOrigins []

-- | Rewrite a family application reached through checked synonym expansion.
rewriteExactFamAppWithOrigins :: [(Name, [SourceProofRule])] -> TyCon -> [TcType] -> RewriteM Reduction
rewriteExactFamAppWithOrigins origins tc tys =
  do { let !fam_ty = mkTyConApp tc tys
     ; env <- getRewriteEnv
     ; !ev0 <- case re_coercion_policy env of
         TrackDependentRewrite _ ev_ref   -> liftTcS (readTcRef ev_ref)
         TrackTypeEvalEvidence _ _ ev_ref -> liftTcS (readTcRef ev_ref)
         _                                -> pure noTypeEvalEvents
     ; (deps, res) <- trackingDependencies $
                      rewrite_exact_fam_app origins fam_ty tc tys
     ; case res of
         FamAppNotReduced redn ->
            -- We only rewrote the arguments: nothing to zap nor cache.
           return redn
         FamAppReduced redn worth_caching _ ->
           do { -- Zap the reduction (when -fzap-coercions is on and no
                -- type-evaluation plugin step contributed to it).
                -- See Note [Type-evaluation plugins and rewrite caching].
              ; source_proof <- not . null <$> reductionSourceAxioms redn
              ; (has_type_eval, stuck_seen, plugin_accepted, closed_eval_seen) <- case re_coercion_policy env of
                  TrackDependentRewrite _ ev_ref -> do
                    !ev1 <- liftTcS (readTcRef ev_ref)
                    pure ( False
                         , False
                         , False
                         , tee_closed_eval ev1 /= tee_closed_eval ev0 )
                  TrackTypeEvalEvidence _ _ ev_ref -> do
                    !ev1 <- liftTcS (readTcRef ev_ref)
                    pure ( True
                         , tee_stuck ev1 /= tee_stuck ev0
                         , tee_accepted ev1 /= tee_accepted ev0
                         , tee_closed_eval ev1 /= tee_closed_eval ev0 )
                  _ -> pure (False, False, False, False)
              ; let cache_eligible =
                      worth_caching && not source_proof && not (isMarkedSourceFamily tc)
                      && not (re_keep_evidence env)    -- the cache holds only zapped coercions
                      && not closed_eval_seen
                      && (isNothing (re_closed_eval_ref env) || not (isUninterpretedTermFam tc))
                      && not (re_fam_axioms_only env)
                      && re_eq_rel env == NomEq        -- (FAC_Role)
                      && not (univCoDepsHasHoles deps) -- (FAC_Holes)
                      && not stuck_seen
                      && (not has_type_eval || noFreeVarsOfTypes tys)
              ; can_zap <- if (not source_proof && not plugin_accepted && re_zap_coercions env) || cache_eligible
                           then liftTcS $ canZapInScopeM env deps fam_ty (reductionReducedType redn)
                           else return False
              ; zapped_redn <- if source_proof || plugin_accepted || not can_zap
                               then return redn
                               else zapRedn deps fam_ty redn

                -- See Note [The family application cache]
              ; when (cache_eligible && can_zap) $ do
                  { mode <- liftTcS getTcSMode
                  ; when (not (tcsmGivenOnly mode)) $
                      -- NB: (FAC_Flag) is checked in 'extendFamAppCache'.
                      liftTcS $ extendFamAppCache tc tys zapped_redn
                  }

              ; return zapped_redn
              }}

-- | Inspect the coercion only after a relevant family reduced.
-- See Note [Committing checked source family branches].
reductionSourceAxioms :: Reduction -> RewriteM [(CoAxiomRule, Coercion)]
reductionSourceAxioms redn = mkRewriteM $ \env ->
    case re_source_proof env of
      Nothing -> return []
      Just ref -> do
        (marked_family, synonyms) <- readTcRef ref
        return $ if marked_family
                 then sourceProofAxioms (not (null synonyms)) (reductionCoercion redn)
                 else []

-- | Collect selected branches and private source-family axioms in a reduction.
sourceProofAxioms :: Bool -> Coercion -> [(CoAxiomRule, Coercion)]
sourceProofAxioms has_synonyms co = go co []
  where
    go proof@(AxiomCo rule args) rest =
      let arg_uses = foldr go rest args
      in if has_synonyms || relevant rule then (rule, proof) : arg_uses else arg_uses
    go (TyConAppCo _ _ args) rest = foldr go rest args
    go (AppCo fun arg) rest = go fun (go arg rest)
    go (TermAppCo _ arg) rest = go arg rest
    go (DepFunCo _ _ _ domain body) rest = go_mco domain (go body rest)
    go (ForAllCo { fco_ma = ma, fco_kind = kind, fco_body = body }) rest =
      go ma (go_mco kind (go body rest))
    go (FunCo { fco_ma = ma, fco_mult = mult, fco_arg = arg, fco_res = res }) rest =
      go ma (go mult (go arg (go res rest)))
    go (GRefl _ _ kind) rest = go_mco kind rest
    go (SymCo inner) rest = go inner rest
    go (TransCo first second) rest = go first (go second rest)
    go (SelCo _ inner) rest = go inner rest
    go (LRCo _ inner) rest = go inner rest
    go (InstCo inner arg) rest = go inner (go arg rest)
    go (KindCo inner) rest = go inner rest
    go (SubCo inner) rest = go inner rest
    go Refl{} rest = rest
    go CoVarCo{} rest = rest
    go HoleCo{} rest = rest
    go UnivCo{} rest = rest

    go_mco MRefl rest = rest
    go_mco (MCo inner) rest = go inner rest

    relevant rule@(BranchedAxiom axiom _) =
      isMethodSourceFamily (coAxiomTyCon axiom) || not (null (sourceProofAxiomRules rule))
    relevant _ = False

-- | Collect checked synonyms whose expansion is required to equate two equal types.
expandedProofSynonyms :: Type -> Type -> [(Name, [SourceProofRule])]
expandedProofSynonyms = go Nothing
  where
    eq_under Nothing  a b = a `tcEqType` b
    eq_under (Just e) a b = eqTypeX e a b

    init_env a b = mkRnEnv2 (mkInScopeSet (tyCoVarsOfTypes [a, b]))
    bind_env mb a b v1 v2 = rnBndr2 (fromMaybe (init_env a b) mb) v1 v2

    go env (CastTy t1 _) t2 = go env t1 t2
    go env t1 (CastTy t2 _) = go env t1 t2
    go env (TyConApp tc1 as1) (TyConApp tc2 as2)
      | tc1 == tc2
      , equalLength as1 as2
      , and (zipWith (eq_under env) as1 as2)
      = concat (zipWith (go env) as1 as2)
    go env t1 t2
      | Just t1' <- coreView t1 = maybeToList (reduced_origin t1) ++ go env t1' t2
      | Just t2' <- coreView t2 = maybeToList (reduced_origin t2) ++ go env t1 t2'
    go env (TyConApp _ as1) (TyConApp _ as2)
      = concat (zipWith (go env) as1 as2)
    go env (FunTy _ ma1 m1 a1 r1) (FunTy _ ma2 m2 a2 r2)
      = go env ma1 ma2 ++ go env m1 m2 ++ go env a1 a2 ++ go env r1 r2
    go env t1@(ForAllTy ma1 (Bndr tv1 _) b1) t2@(ForAllTy ma2 (Bndr tv2 _) b2)
      = go env ma1 ma2 ++ go env (varType tv1) (varType tv2)
        ++ go (Just (bind_env env t1 t2 tv1 tv2)) b1 b2
    go env t1@(DepFunTy _ v1 b1) t2@(DepFunTy _ v2 b2)
      = go env (idMult v1) (idMult v2) ++ go env (varType v1) (varType v2)
        ++ go (Just (bind_env env t1 t2 v1 v2)) b1 b2
    go env t1@(ExistsTy _ tv1 b1) t2@(ExistsTy _ tv2 b2)
      = go env (varType tv1) (varType tv2)
        ++ go (Just (bind_env env t1 t2 tv1 tv2)) b1 b2
    go env t1@(DepDictTy v1 b1) t2@(DepDictTy v2 b2)
      = go env (varType v1) (varType v2)
        ++ go (Just (bind_env env t1 t2 v1 v2)) b1 b2
    go env (TermAppTy f1 a1) (TermAppTy f2 a2)
      = go env (varType f1) (varType f2) ++ go env a1 a2
    go env (ClassAppTy _ as1 d1 x1 k1) (ClassAppTy _ as2 d2 x2 k2)
      = concat (zipWith (go env) (as1 ++ [d1, x1, k1]) (as2 ++ [d2, x2, k2]))
    go env t1 t2
      | Just (f1, a1) <- splitAppTyNoView_maybe t1
      , Just (f2, a2) <- splitAppTyNoView_maybe t2
      = go env f1 f2 ++ go env a1 a2
      | otherwise = []

    reduced_origin t@(TyConApp tc _)
      | isReducedProofSynonym tc = checkedSynonymOrigin t
    reduced_origin _ = Nothing

-- | The private family that implements a checked source method.
isMethodSourceFamily :: TyCon -> Bool
isMethodSourceFamily = isJust . sourceTableTermOcc . nameOccName . tyConName

-- | True when a checked proof synonym's RHS already embeds a completed
-- reduction rather than naming an unreduced source-method family application.
isReducedProofSynonym :: TyCon -> Bool
isReducedProofSynonym tc
  | not (null (synTyConSourceProofRules tc))
  , Just (_, rhs) <- synTyConDefn_maybe tc
  = not (unreduced rhs)
  | otherwise = False
  where
    unreduced (CastTy ty _) = unreduced ty
    unreduced ty
      | Just ty' <- coreView ty = unreduced ty'
      | TyConApp family args <- ty
      = isMethodSourceFamily family && lengthIs args (tyConArity family)
      | otherwise = False

-- | Report the provenance carried by a synonym, if any.
checkedSynonymOrigin :: TcType -> Maybe (Name, [SourceProofRule])
checkedSynonymOrigin (TyConApp synonym _)
  | deps@(_ : _) <- synTyConSourceProofRules synonym = Just (tyConName synonym, deps)
checkedSynonymOrigin _ = Nothing

-- | Attribute uses to the selected axioms and to the synonyms whose
-- selected applications occur in the reduction proof.
sourceProofUses :: [(CoAxiomRule, Coercion)]
                -> [(CoAxiomRule, Coercion, Name, [SourceProofRule])]
                -> [(Name, [SourceProofRule])]
sourceProofUses axioms synonyms =
    [ (coAxiomName axiom, deps)
    | (rule@(BranchedAxiom axiom _), _) <- axioms
    , deps@(_ : _) <- [sourceProofAxiomRules rule] ] ++
    [ (owner, deps) | (rule, proof, owner, deps) <- synonyms
                    , any (matches rule proof) axioms ]
  where
    matches rule proof (other_rule, other_proof) = rule == other_rule && eqCoercion proof other_proof

{- Note [Committing checked source family branches]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Reading back a checked method call can give the same type as a literal.
Keep the selected family axiom in the coercion. Its branch index tells
us which equation supplied the result. If a reduction first rewrites a
family argument, that argument's proof is part of the reduction too.

Follow the explicit coercion operands of congruence, casts,
composition, substitution and projection. A forall or dependent
function can carry proofs in its domain or body. Collect branch names
and dependencies, which do not refer to local binders. Do not inspect
endpoint types, coercion variables, holes or universal coercion
dependency sets. They do not identify the family equation selected by
this rewrite. A proof-irrelevant coercion type uses reflexivity and
does not itself select an equation.

A checked synonym such as Mapped f x can expand to a private source
family. Pass its origin to the reduction of that application only.
Record the origin when that reduction selects a family equation.
The final proof must contain that axiom application. This also covers
a reduction that rewrites x before selecting an equation, or an
enclosing family that must inspect the synonym's result. An enclosing
family with an eager constant equation never rewrites the argument.
Naming the synonym or proving reflexivity can succeed without using
the equation.

A successful reduction of a relevant family sets a flag for the
current rewrite. This lets ordinary rewrites leave coercions lazy.
Preserve selected axioms through zapping and keep these reductions
out of the cache. A cache hit would otherwise hide their selection.

Rewriting can be speculative. The nominal equality solver records
dependencies at the original Wanted when the rewritten equality
is solved by reflexivity.
-}

-- | Reduce an exactly-saturated type family application.
--
-- See Note [How to normalise a family application].
rewrite_exact_fam_app :: [(Name, [SourceProofRule])] -> TcType -> TyCon -> [TcType] -> RewriteM FamAppRewrite
rewrite_exact_fam_app origins fam_ty tc tys
  = assertPpr (fam_ty `eqType` mkTyConApp tc tys)
              (ppr fam_ty $$ ppr tc $$ ppr tys) $
    do { step <- rewrite_exact_fam_app_step origins tc tys
       ; case step of
           -- STEP 5 (GIVEUP): the type family application did not reduce.
           FamAppNotReduced {} -> return step
           -- REWRITE-RESULT: 'F tys' rewrote to 'rhs'; now rewrite 'rhs'.
           FamAppReduced (Reduction co rhs) worth_caching evidence_args
             -> do { liftTcS bumpFamStepCountTcS
                   ; (rest_redn, rest_worth_caching)
                       <- withFamilyEvidence tc evidence_args $
                          bumpReductionDepthRM fam_ty $ rewrite_rhs rhs
                   ; return $! FamAppReduced (co `mkTransRedn` rest_redn)
                                             (worth_caching || rest_worth_caching) Nothing } }
  where
    -- Rewrite the right-hand side of a type family reduction.
    -- Also returns whether the reduction is worth adding to the famapp cache.
    rewrite_rhs :: TcType -> RewriteM (Reduction, Bool)
    rewrite_rhs rhs
      | Just (fam_ty', tc', tys', tys_rest) <- splitTyFamApp_maybe rhs
      -- Another family application: go round the loop again.
      = do { res <- rewrite_exact_fam_app [] fam_ty' tc' tys'
           ; let (redn, worth_caching) = famAppRewriteRedn res
           ; redn' <- rewrite_app_ty_args redn tys_rest
           ; return (redn', worth_caching) }
      | otherwise
      -- See (WorthCaching3) in Note [When is a reduction worth caching?].
      = case rhs of
          TyVarTy {}    -> (, False) <$> rewrite_one rhs
          LitTy {}      -> (, False) <$> rewrite_one rhs
          TermVarTy {}  -> (, False) <$> rewrite_one rhs
          TyConApp _ [] -> (, False) <$> rewrite_one rhs
          _ -> do { steps0 <- liftTcS getFamStepCountTcS
                  ; redn <- rewrite_one rhs
                  ; steps1 <- liftTcS getFamStepCountTcS
                  ; return (redn, steps1 > steps0) }

-- | Try to reduce the an exactly-saturated type family application once:
-- STEPs 1-5 of Note [How to normalise a family application].
rewrite_exact_fam_app_step :: [(Name, [SourceProofRule])] -> TyCon -> [TcType] -> RewriteM FamAppRewrite
rewrite_exact_fam_app_step origins tc tys
  = do { -- Query the typechecking plugins for all their rewriting functions
         -- which apply to a type family application headed by the TyCon 'tc'.
       ; tc_rewriters <- getTcPluginRewritersForTyCon tc

       -- STEP 1. Try to reduce without reducing arguments first.
       ; result1 <- try_reduce tys tc_rewriters
       ; case result1 of
             -- We reduced without rewriting any arguments: not worth caching.
             -- See Note [When is a reduction worth caching?]
         { FreshReduction redn -> return $! FamAppReduced redn False Nothing
         ; CachedReduction redn -> return $! FamAppReduced redn False (Just tys)
         ; NoFamilyReduction ->

        -- That didn't work. So reduce the arguments, in STEP 2.
    do { eq_rel <- getEqRel
          -- checking eq_rel == NomEq saves ~0.5% in T9872a
       ; ArgsReductions (Reductions cos xis) kind_co <-
            if eq_rel == NomEq
            then rewrite_args_tc tc Nothing tys
            else setEqRel NomEq $
                 rewrite_args_tc tc Nothing tys

         -- If we manage to rewrite the type family application after
         -- rewriting the arguments, we will need to compose these
         -- reductions.
         --
         -- We have:
         --
         --   arg_co_i :: ty_i ~ xi_i
         --   fam_co :: F xi_1 ... xi_n ~ zeta
         --
         -- The full reduction is obtained as a composite:
         --
         --   full_co :: F ty_1 ... ty_n ~ zeta
         --   full_co = F co_1 ... co_n ;; fam_co
       ; let
           role    = eqRelRole eq_rel
           args_co = mkTyConAppCo role tc cos
       ;  let
            -- Compose the argument reductions with the given reduction, then homogenise
            redn_args_and_then :: Reduction -> Reduction
            redn_args_and_then redn
              = homogeniseHetRedn role
              $ mkHetReduction
                  (args_co `mkTransRedn` redn)
                  kind_co

            give_up :: Reduction
            give_up = redn_args_and_then $ mkReflRedn role reduced
              where reduced = mkTyConApp tc xis

         -- STEP 3: try the inerts
       ; flavour <- getFlavour
       ; mb_eq <- withoutExternalEvidence Nothing $
                    lookupOnceAtFamilyApp tc xis $
                      lookupInertFamilyReduction (flavour, eq_rel) tc xis
       ; case mb_eq of
         { Just (EqCt { eq_ev = inert_ev, eq_rhs = inert_rhs, eq_eq_rel = inert_eq_rel }, mb_head_co)
             -> do { traceRewriteM "rewrite family application with inert"
                                (ppr tc <+> ppr xis $$ ppr redn)
                   ; recordRewriter inert_ev
                     -- (WorthCaching2) in Note [When is a reduction worth caching?]
                   ; return $! FamAppReduced (redn_args_and_then downgraded_redn)
                                             (isNothing mb_head_co) (Just xis) }
               -- This will sometimes duplicate an inert in the cache,
               -- but avoiding doing so had no impact on performance, and
               -- it seems easier not to weed out that special case
             where
               inert_redn      = mkReduction (ctEvCoercion inert_ev) inert_rhs
               redn            = maybe inert_redn (`mkTransRedn` inert_redn) mb_head_co
               inert_role      = eqRelRole inert_eq_rel
               role            = eqRelRole eq_rel
               downgraded_redn = downgradeRedn role inert_role redn

         ; _ ->

         -- Inerts didn't work. Try to reduce again, in STEP 4.
    do { result3 <- try_reduce xis tc_rewriters
       ; case result3 of
           -- (WorthCaching1) in Note [When is a reduction worth caching?]
           FreshReduction redn -> return $! FamAppReduced (redn_args_and_then redn) True Nothing
           CachedReduction redn -> return $! FamAppReduced (redn_args_and_then redn) True (Just xis)
           NoFamilyReduction -> do
             guarded <- rewriteFilterGuard tc xis tc_rewriters
             case guarded of
               Just redn -> return $! FamAppReduced (redn_args_and_then redn) True Nothing
               Nothing -> do
                 plugin <- tryTypeEvalReduction tc xis
                 return $! case plugin of
                   Just redn -> FamAppReduced (redn_args_and_then redn) False Nothing
                   -- We have made no progress at all: STEP 5 (GIVEUP).
                   Nothing -> FamAppNotReduced give_up }}}}}
  where
    try_reduce args rewriters = do
      result <- try_to_reduce tc args rewriters
      case result of
        FreshReduction (Reduction co _) -> do
          mb_ref <- getRewriteEnvField re_source_proof
          case (mb_ref, axiom_step co) of
            (Just ref, Just (rule, proof)) -> do
              let arg_syns = expandedProofSynonyms (mkTyConApp tc args) (coercionLKind proof)
                  recorded = (if matches_origin rule then origins else []) ++ arg_syns
              unless (null recorded) $
                liftTcS $ updTcRef ref $ \(_, syns) ->
                  (True, [(rule, proof, owner, deps) | (owner, deps) <- recorded] ++ syns)
            _ -> return ()
        _ -> return ()
      return result
      where
        axiom_step proof@(AxiomCo rule _) = Just (rule, proof)
        axiom_step (TransCo _ proof@(AxiomCo rule _)) = Just (rule, proof)
        axiom_step _ = Nothing

        matches_origin (BranchedAxiom axiom _) = coAxiomTyCon axiom == tc
        matches_origin _ = False

{- Note [Type-evaluation plugins and rewrite caching]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
When a module enables DependentTypes and installs type-evaluation plugins,
ordinary native type-family reductions must stay fast. Disabling coercion
zapping and the family application cache globally adds large allocation
overhead even when no plugin callback fires.

Instead, 'runRewrite' allocates a per-rewrite 'TypeEvalEvents' reference when
DependentTypes is enabled: inside 'TrackDependentRewrite' when no type-evaluation
plugins are installed, and inside 'TrackTypeEvalEvidence' when plugins are
installed. It records three monotonic counters:

  1. 'tee_stuck': incremented at STEP 5 ('tryTypeEvalReduction') whenever a
     saturated family application fails all native reducers. This runs even in
     Given or representational rewrites where plugin dispatch is inactive, and
     even when a plugin declines.
  2. 'tee_accepted': incremented when a type-evaluation plugin returns a valid
     reduction that makes progress.
  3. 'tee_closed_eval': incremented in 'tryClosedUninterpFam' when ground
     compile-time evaluation reduces an imported uninterpreted term family
     @U:f@.

'rewriteExactFamAppWithOrigins' compares the counters before and after reducing
a family application:

  - Coercion zapping stays enabled unless 'tee_accepted' increased inside this
    reduction. Any reduction that uses accepted plugin evidence, and every
    enclosing family reduction around it, keeps its unzapped nominal proof.
    Pure native reductions (including earlier argument reductions) still zap
    normally without peeking at the lazy coercion field.
  - Family application cache insertion requires that 'tee_closed_eval' did not
    increase, that 'tee_stuck' did not increase, and (when type-evaluation
    plugins are installed) that the cache key arguments have no free variables
    ('noFreeVarsOfTypes'). A reduction whose sub-tree invoked closed-eval or hit
    a stuck family (even with a declining plugin or under a Given rewrite) is
    never cached, so a later occurrence still invokes closed-eval or the plugin
    with the same arguments and fuel. Requiring ground arguments with plugins
    prevents a later metavariable unification or nested skolem Given equality
    from introducing a stuck family behind a cached key. Because canonical
    Givens already reduce ground family heads, a ground stuck-free entry cannot
    suppress a plugin call in any consistent inert extension.

The per-rewrite 'TypeEvalEvents' record also caches the zonked inert Given
scope ('tee_given_scope') across stuck family applications in the same rewrite.
-}

-- | Offer a stuck, saturated family application to a type-evaluation plugin.
-- The RHS goes through the normal rewriter and consumes one solver depth step.
-- See Note [Type-evaluation plugins and rewrite caching].
tryTypeEvalReduction :: TyCon -> [TcType] -> RewriteM (Maybe Reduction)
tryTypeEvalReduction tc tys = mkRewriteM $ \env -> case re_coercion_policy env of
  TrackTypeEvalEvidence _ plugins ev_ref -> do
    updTcRef ev_ref (\e -> e { tee_stuck = tee_stuck e + 1 })
    case plugins of
      (_ : _) | re_eq_rel env == NomEq ->
        runRewriteM (withoutExternalEvidence Nothing (liftTcS (try_plugins env plugins ev_ref))) env
      _ -> pure Nothing
  _ -> pure Nothing
  where
    try_plugins env plugins ev_ref = do
      dflags <- getDynFlags
      let loc = re_loc env
          limit | reductionDepth dflags == infinity = mkIntWithInf mAX_REDUCTION_DEPTH
                | otherwise = reductionDepth dflags
          fuel = subGoalDepthRemaining limit (ctLocDepth loc)
          lhs = mkTyConApp tc tys
      ev <- readTcRef ev_ref
      given_scope <- case tee_given_scope ev of
        Just scope -> pure scope
        Nothing -> do
          givens <- getInertGivens
          let covars = filter isCoVar (map ctEvId givens)
          scope <- if null covars
                   then pure emptyVarSet
                   else do
                     checked <- mapM TcS.zonkTyCoVarKind covars
                     pure $! mkVarSet checked `unionVarSet` tyCoVarsOfTypes (map varType checked)
          updTcRef ev_ref (\e -> e { tee_given_scope = Just scope })
          pure scope
      result <- wrapTcS $ TcM.setCtLocM loc $ tryTypeEvalPlugin plugins fuel given_scope lhs
      forM_ result $ \redn -> do
        -- Like the built-in matcher, report exhaustion only if a step
        -- would reduce this type. A plugin that declines leaves it stuck.
        when (intGtLimit 1 fuel) $
          wrapTcS $ TcM.setCtLocM loc $
            TcM.failWithTc (TcRnOpenTypeEval (tyConName tc) Nothing
              "The type-evaluation plugin reduction budget is exhausted.")
        traceTcS "Type-evaluation plugin accepted a rewrite" (ppr lhs $$ ppr (reductionReducedType redn))
        updTcRef ev_ref (\e -> e { tee_accepted = tee_accepted e + 1 })
        updTcRef (re_used_cos env) (`addUnivCoDep` reductionCoercion redn)
      pure result

{- Note [Rewriting with a scoped lambda Given]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Two modules that pass the same matchable function to an unmatchable
parameter can generate different eta family Names. The exact inert
lookup cannot find a Given for one application when the Wanted has
the other lambda as its argument.

After an exact lookup miss, a nominal Wanted under DependentTypes can
look for a nominal Given with the same outer family. For every argument
that differs, construct checked nominal evidence for two generated
type lambda roots. Use congruence to compose that evidence with the
Given. Its RHS does not participate in the comparison. Opaque families,
retained-sum decision helpers and non-lambda arguments keep ordinary
nominal identity. See Note [Scoped retained sum codomains] in
GHC.Core.TyCo.Compare.

Use the same evidence scope and cycle check as the exact lookup. The
family evidence path tracks the actual Wanted application. The
additional lookup does not by itself make a reduction worth caching.
-}

-- | Find an inert family equality and, if necessary, evidence from
-- the requested application to the Given's left-hand side.
lookupInertFamilyReduction :: CtFlavourRole -> TyCon -> [TcType]
                           -> TcS (Maybe (EqCt, Maybe CoercionN))
lookupInertFamilyReduction fr fam_tc args = do
  exact <- lookupFamAppInert (`eqCanRewriteFR` fr) fam_tc args
  case exact of
    Just eq -> pure (Just (eq, Nothing))
    Nothing
      | fr == (Wanted, NomEq) -> do
          dflags <- getDynFlags
          if xopt LangExt.DependentTypes dflags && any isLambdaRoot args
            then do
              inerts <- getInertCans
              pure (listToMaybe (mapMaybe match (concat (findFunEqsByTyCon (inert_funeqs inerts) fam_tc))))
            else pure Nothing
      | otherwise -> pure Nothing
  where
    app = mkTyConApp fam_tc args

    match eq@EqCt{ eq_lhs = TyFamLHS tc given_args, eq_rhs = rhs }
      | eqCtFlavourRole eq == (Given, NomEq)
      , fam_tc == tc
      , equalLength args given_args
      , not (app `eqType` rhs)
      , typeKind app `eqType` typeKind (mkTyConApp tc given_args)
      = do
          cos <- zipWithM matchArg args given_args
          pure (eq, Just (mkTyConAppCo Nominal fam_tc cos))
    match _ = Nothing

    matchArg arg given_arg
      | arg `eqType` given_arg = Just (mkNomReflCo arg)
      | isLambdaRoot arg && isLambdaRoot given_arg
      = proveScopedLambdaClosure arg given_arg
      | otherwise = Nothing

    isLambdaRoot ty
      | Just (tc, args') <- splitTyConApp_maybe ty
      , Just (owner, False) <- closedFamilyScope_maybe tc
      = owner == tyConName tc && isUnsaturatedUserFamily tc args'
      | otherwise = False

-- | Follow inert or cached family evidence while rewriting its right-hand side.
-- See Note [Mixed-flavour family rewrite cycles].
withFamilyEvidence :: TyCon -> Maybe [TcType] -> RewriteM a -> RewriteM a
withFamilyEvidence _ Nothing action = action
withFamilyEvidence tc (Just args) action =
  withRewriteEnv (\env -> env { re_evidence_path = (re_eq_rel env, mkTyConApp tc args) : re_evidence_path env }) action

-- | Look up family evidence that this path has yet to use.
lookupFamilyEvidence :: EqRel -> FamilyEvidencePath -> TyCon -> [TcType]
                     -> TcS (Maybe a) -> TcS (Maybe a)
lookupFamilyEvidence eq_rel path tc args lookup_evidence = do
  { evidence <- lookup_evidence
  ; case evidence of
      Just _ | any same_key path -> return Nothing
      _ -> return evidence }
  where
    app = mkTyConApp tc args
    same_key (role, ty) = role == eq_rel && app `eqType` ty

-- | Look up family evidence in the current rewriting context.
lookupOnceAtFamilyApp :: TyCon -> [TcType] -> TcS (Maybe a) -> RewriteM (Maybe a)
lookupOnceAtFamilyApp tc args lookup_evidence = mkRewriteM $ \env ->
  lookupFamilyEvidence (re_eq_rel env) (re_evidence_path env) tc args lookup_evidence

{- Note [Mixed-flavour family rewrite cycles]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Suppose the inert set contains [G] F p ~ F q and [W] q ~ p. When
rewriting a Wanted that mentions F q, the Wanted in the inert set can
rewrite the argument q to p. The Given then rewrites F p back to F q.
Wanted equalities cannot rewrite or kick out the Given, so the two
rules can coexist even though they cycle when applied to this Wanted.
See Note [inert_eqs: the inert equalities] in GHC.Tc.Solver.InertSet.

Keep the family application and equality relation used by an inert or
cached reduction on the path while rewriting its result. If we reach
the same key again, leave the inert or cached evidence alone. We can
still use a family axiom or a plugin rewrite, and the reduction-depth
limit still applies to those rewrites. The path is local to the right-hand side:
another occurrence in the enclosing type can use the same evidence.
The returned coercion and its rewriter set contain only the reductions
we performed.
-}

{- Note [Given results of checked filter predicates]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The cons equation for checked filter calls a private family with arguments
`(p x), p, x, xs`. A nominal Given for the Boolean result of `p x` can
select its branch. Canonicalization keeps that Given as an irreducible
equality. Its left side is neither a variable nor a family application.

Use that coercion only on the first visible argument of the guard. Lift
it through the guard family, then apply its ordinary family axiom.
Keep the predicate, head, and tail unchanged. In particular, a proof
about a different application supplies no equation here. See
Note [Decomposing AppTy equalities] in GHC.Tc.Solver.Equality.

Record the Given with the rewriter. This keeps the coercion dependency
for zapping and caching. Skip the lookup during axiom-only reduction.
-}

-- | Use an exact nominal Given to select a checked filter branch.
-- See Note [Given results of checked filter predicates].
rewriteFilterGuard :: TyCon -> [TcType] -> [TcPluginRewriter] -> RewriteM (Maybe Reduction)
rewriteFilterGuard tc tys tc_rewriters
  | isSourceFilterGuard tc
  , let (params, operands) = splitAt (tyConArity tc - 4) tys
  , test@(AppTy fun arg) : rest@[predicate, head_ty, _] <- operands
  , not (isMatchableFunTy (typeKind fun))
  , fun `tcEqType` predicate, arg `tcEqType` head_ty
  = withoutExternalEvidence Nothing $ do
      inerts <- liftTcS getInertCans
      case firstJusts (map (givenResult test . irredCtEvidence) (bagToList (inert_irreds inerts))) of
        Nothing -> return Nothing
        Just (ev, result, co) -> do
          reduced <- try_to_reduce tc (params ++ (result : rest)) tc_rewriters
          case reduced of
            NoFamilyReduction -> return Nothing
            FreshReduction redn -> Just <$> compose ev co params rest redn
            CachedReduction redn -> Just <$> compose ev co params rest redn
  | otherwise = return Nothing
  where
    givenResult test ev
      | isGiven ev
      , EqPred NomEq lhs rhs <- classifyCtEvidence ev
      , lhs `tcEqType` test, isResult rhs = Just (ev, rhs, ctEvCoercion ev)
      | isGiven ev
      , EqPred NomEq lhs rhs <- classifyCtEvidence ev
      , rhs `tcEqType` test, isResult lhs = Just (ev, lhs, mkSymCo (ctEvCoercion ev))
      | otherwise = Nothing

    isResult ty = ty `tcEqType` mkTyConTy (promoteDataCon falseDataCon)
               || ty `tcEqType` mkTyConTy (promoteDataCon trueDataCon)

    compose ev co params rest redn = do
      recordRewriter ev
      role <- getRole
      let args_co = mkTyConAppCo role tc (map mkNomReflCo params ++ (co : map mkNomReflCo rest))
      return $! args_co `mkTransRedn` redn

-- | The result of rewriting an exactly-saturated type family application.
--
-- See Note [How to normalise a family application].
data FamAppRewrite
  -- | The type family application was reduced.
  = FamAppReduced
      !Reduction -- ^ the type family reduction @F tys ~ rhs@
      !Bool -- ^ is this reduction worth caching?
            -- See (FAC_WorthCaching) in Note [The family application cache].
      !(Maybe [TcType]) -- ^ arguments used to find inert or cached evidence

  -- | The type family application was not reduced, but we have rewritten
  -- its arguments.
  | FamAppNotReduced !Reduction

-- | The 'Reduction' obtained by rewriting a type family application, together
-- with whether it is worth recording in the family application cache.
famAppRewriteRedn :: FamAppRewrite -> (Reduction, Bool)
famAppRewriteRedn (FamAppReduced redn worth_caching _) = (redn, worth_caching)
famAppRewriteRedn (FamAppNotReduced redn)            = (redn, False)

-- | Is this type a (possibly oversaturated) type family application?
--
-- Returns the exactly-saturated application, its 'TyCon', the arguments that
-- saturate it, and any remaining arguments (in case of over-saturation).
splitTyFamApp_maybe :: TcType -> Maybe (TcType, TyCon, [TcType], [TcType])
splitTyFamApp_maybe ty
  | Just ty' <- rewriterView ty  -- See Note [Rewriting synonyms]
  , Nothing <- checkedSynonymOrigin ty
  = splitTyFamApp_maybe ty'
  | TyConApp tc tys <- ty
  , isTypeFamilyTyCon tc
  , tys `lengthAtLeast` tyConArity tc
  = Just $! case splitFamAppArgs tc tys of
      (_   , [])       -> (ty                , tc, tys , [])
      (tys1, tys_rest) -> (mkTyConApp tc tys1, tc, tys1, tys_rest)
  | otherwise
  = Nothing

-- | Collect all dependent coercions used within a rewriting action.
--
-- Continues to record all inner dependencies in the outer action.
--
-- See Note [Computing coercion dependencies].
trackingDependencies :: RewriteM a -> RewriteM (UnivCoDeps, a)
trackingDependencies thing_inside = mkRewriteM $ \env ->
  do { let ref = re_used_cos env
     ; outer_deps <- readTcRef ref
     ; unless (isEmptyUnivCoDeps outer_deps) $
         writeTcRef ref emptyUnivCoDeps
     ; res  <- runRewriteM thing_inside env
     ; deps <- readTcRef ref
       -- Restore the outer dependencies, adding on the inner ones.
     ; unless (isEmptyUnivCoDeps outer_deps) $
         writeTcRef ref $! outer_deps `unionUnivCoDeps` deps
     ; return (deps, res) }
{-# INLINE trackingDependencies #-} -- avoid allocating the return pair

{- Note [Family steps in logical evidence]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A logical proof can need a step of a type family:

  isZero :: Nat -> Bool
  reuse  :: foreach (b %L :: Bool) -> (b :~: True) %L -> b :~: True

  f b (p :: isZero k :~: b) (q :: k :~: Zero) =
    case p of Refl -> case q of Refl -> reuse b Refl

Here b ~ isZero k ~ isZero Zero ~ True, and the last step is an equation of isZero. With
-fzap-coercions, the rewriter replaces this step by a UnivCo. Core Lint does not accept a UnivCo
as evidence for a logical argument, so the user would get a Lint error for a valid program.

So the rewriter keeps the coercions in a module that can contain a logical proof. Such a module
has a logical extension, or it has loaded an interface with logical declarations. A module calls a
function with a logical argument only after GHC has loaded the type of this function, so a client
without an extension is covered too.

It is not enough to keep the coercions of the logical argument itself. The step above comes from
the Given p, and GHC rewrites this Given before it reaches the argument.

The family application cache stores only zapped coercions. So these modules do not use it.
-}

{- Note [Coercion zapping]
~~~~~~~~~~~~~~~~~~~~~~~~~~
When typechecking programs that involve long chains of type family reductions,
the rewriter naturally produces large proof terms witnessing the reductions.

Two examples illustrate the problem:

  Example A.

    data Nat = Z | S Nat

    type F :: Nat -> Nat
    type family F n where
      F Z = Z
      F (S n) = F n

    co :: F ( S ( S ( S Z ) ) ) ~ Z
    co = AxiomCo F[1] <S(S Z)>   -- F (S(S(S Z))) ~ F (S(S Z))
       ; AxiomCo F[1] <S Z>      -- F (S(S Z))    ~ F (S Z)
       ; AxiomCo F[1] <Z>        -- F (S Z)       ~ F Z
       ; AxiomCo F[0]            -- F Z           ~ Z

    The proof is a composition of a linear number of type family reduction steps.
    However, the stored sizes also grow linearly, giving rise to a typical
    triangular shape, with a total coercion size ≈ O(n²).

  Example B.

    type (++) :: [k] -> [k] -> [k]
    type family xs ++ ys where
      '[] ++ ys = ys
      (x ': xs) ++ ys = x ': (xs ++ ys)

    co :: ([x1, x2, x3] ++ ys) ~ (x1 ': x2 ': x3 ': ys)
    co = AxiomCo (++)[1] <x1> <[x2, x3]> <ys>  -- Reduce at the top
       ; TyConAppCo (:) <k> <x1>
         ( AxiomCo (++)[1] <x2> <[x3]> <ys>    -- reduce under (x1:)
         ; TyConAppCo (:) <k> <x2>
           ( AxiomCo (++)[1] <x3> <[]> <ys>    -- reduce under (x1:x2:)
           ; TyConAppCo (:) <k> <x3>
             ( AxiomCo (++)[0] <ys> )          -- reduce under (x1:x2:x3:)
           )
         )

    This time, the proof interleaves AxiomCo and TyConAppCo. It otherwise has
    a similar shape as above, with the stored types giving rise to a total
    coercion size ≈ O(n²).

These large coercions cause significant slowdown (e.g. the simplifier needs to
traverse them when substituting). To solve this, we need a smaller
representation of these proof terms. Today, GHC does this by /coercion zapping/.

To /zap/ a coercion is to replace it with a 'UnivCo' with 'ZappedProv' provenance.
That is, we discard the proof, keeping only the LHS and RHS types it relates,
together with its dependencies (as required by
Note [The importance of tracking UnivCo dependencies] in GHC.Core.TyCo.Rep).

Specifically, zapped coercions are created in exactly one place in the compiler:

  (ZapRewrite)

    When -fzap-coercions is on (which it is by default), each time the rewriter
    produces a chain of type family reductions (see Note [How to normalise a family application]),
    we zap the coercion stored in the reduction returned by the rewriter
    (see 'rewriteExactFamApp').

    The zapped coercion thus relates the original type family application with
    its final reduct, not storing any intermediate types.

    In both Example A and Example B, we end up with a single 'UnivCo' relating
    the two endpoints, of size O(n).

    The rewriter is the right place to create zapped coercions, because of
    Wrinkle [Don't look at what you are about to zap].

    A mild bonus of storing both the LHS and RHS types is that 'coercionKind' of
    a zapped coercion is O(1), which is a boon to 'isReflexiveCo_maybe'.

We make sure to lint the coercion we are about to zap to check we have a valid
proof before we throw it away forevermore. See Note [Core Lint and zapped coercions].

Wrinkle [We also propagate zappedness]

  The rewriter is the unique birth place of zapped coercions, but the coercion
  optimiser also /propagates/ zappedness in transitive chains of coercions,
  regardless of -fzap-coercions.
  This is a small optimisation that is not at all central to the implementation
  of coercion zapping. See Note [Propagating zappedness] in GHC.Core.Coercion.Opt.

Wrinkle [Don't look at what you are about to zap]

  The 'Coercion' field of 'Reduction' is deliberately kept lazy so that we don't
  pay to build a coercion we don't need. It is /critical/ that we never so much
  as peek at the 'Coercion' we are about to zap. This is because, in practice,
  the coercions built up by the rewriter are often large trees of smart
  constructors (particularly 'mkTyConAppCo' and 'mkTransCo').
  Empirically, compiling T9872a generates about 170k calls to 'mkTyConAppCo'
  even though we end up zapping only ~1300 coercions in total. Moreover,
  forcing such trees of smart constructors can be surprisingly expensive
  (e.g. reflexivity checks).

  This is why zapping in the rewriter is a good fit: we already have in our
  hands everything we need to produce the zapped coercion, without looking at
  the coercion we are about to zap:

    - The LHS and RHS types are the type family application we started with
      and its final reduct (computed by the rewriter).

    - The dependencies are accumulated in the rewriter monad during rewriting,
      as explained in Note [Computing coercion dependencies].

  In contrast, zapping coercions after the fact (e.g. when zonking, as was
  attempted in MR !3792) requires traversing the big coercion in order to
  compute its kind and its dependencies.

  The only exception to this rule is that we do look at the coercion we are
  about to zap when running Core Lint.

Wrinkle [Zapping a coercion may increase its size]

  Perhaps surprisingly, zapping a coercion may **increase** its size, because
  a 'UnivCo' must store both its LHS and RHS types.

  For example, if we have:
    type family F a where F Int = (Int, Bool, Char, [Word], ...) -- some huge type
  then 'AxiomCo F[0] <Int>' is a much smaller coercion than
    UnivCo { uco_lty = F Int, uco_rty = (Int, Bool, Char, [Word], ...) }

  You might naively think this can be trivially solved by ad-hoc logic such as
  "if the zapped coercion is larger, don't zap", but this /does not work/:
  computing 'coercionSize' traverses the big coercion, which contravenes
  Wrinkle [Don't look at what you are about to zap]. The same goes for
  a budgeted traversal (bail out and zap once the coercion looks big).

  We don't have a convincing answer to this today. What limits the damage is
  that we are careful about which coercions we zap, only zapping entire chains
  of type family reductions in the rewriter.

  This ensures that, in the following example (taken from T3064), we zap the
  type family reduction but not the 'TyConAppCo' around it:

    -- all types stored are small
    ResourceT <[Ch]> <(s,c)> (UnivCo { uco_lty = CtxLabel (CAT s c m), uco_rty = c })

  If we propagated zappedness in 'mkTyConAppCo', we would instead end up with:

    -- very big stored types
    UnivCo { uco_lty = ResourceT [Ch] (..., CtxLabel (ResourceT ...))
           , uco_rty = ResourceT [Ch] (..., ...)
           }

  which would unacceptably regress coercion sizes.

  A more comprehensive potential solution to the problem described here is
  provided in Note [Directed coercions].

Note [Core Lint and zapped coercions]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
When zapping a coercion, we are turning a proof (checkable by Core Lint) into
a "trust me" atom.
As a belt-and-braces check, when -dcore-lint is on, we run Core Lint on the
coercion we are about to zap to ensure that the coercion we are discarding
really is a valid proof.

The checks are performed in 'checkZappedRedn' called by 'zapRedn', when
Core Lint is enabled. We check the following:

  (ZapCheck1)
    The coercion we are about to zap proves what it claims to: it has the right
    role, and its LHS (RHS) type equals the redex we are rewriting (respectively,
    the rewritten type), up to zonking.

    Zonk the rewritten type too, not only the redex and the coercion. The
    rewritten type can contain a cast whose coercion contains an earlier zapped
    'UnivCo'. 'zapRedn' gives that 'UnivCo' the redex as its LHS, without a
    zonk. Thus the kind of the cast can mention filled metavariables. 'eqType'
    compares the kinds of two types that contain casts, and an unzonked kind
    does not match the zonked kind of the coercion. For example, the rewriter
    rewrites the reduct 'B (F a) (G a) :: hom (F a) (G a)'. An inert equality
    rewrites 'F a', and the rewriter casts the result back to the kind
    'hom (F a) (G a)'.

  (ZapCheck2)
    The dependencies we are about to declare (the 'UnivCoDeps'), together with
    the LHS and RHS types of the 'UnivCo' we are about to build, cover every
    CoVar mentioned in the coercion we are about to zap.

  (ZapCheck3)
    The coercion we are about to zap is a valid coercion: it passes Core Lint.
    This makes sure e.g. that all types line up in 'TransCo' chains, etc.

    Traditionally, Core Lint only runs after typechecking is complete. To allow
    us to run Core Lint in the rewriter, on a coercion that may contain unfilled
    coercion holes and metavariables, we run a pared-down version of Core Lint
    which tolerates unfilled coercion holes, using the 'lf_tc_coercion' flag.

This checks every 'ZappedProv' 'UnivCo' at birth, in the rewriter.
Note that, even with -fno-zap-coercions, Core Lint may still encounter zapped
coercions (e.g. loaded from interface files that were produced with
-fzap-coercions). That's fine: Core Lint treats them like any other 'UnivCo'.

The coercion optimiser also discards proofs when it collapses (zapped_co ; co)
into a single zapped coercion, and performs similar checks when Core Lint is
enabled. See Wrinkle [Core Lint and propagated zappedness] in
Note [Propagating zappedness] in GHC.Core.Coercion.Opt.

Note [Computing coercion dependencies]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Two situations require us to compute the dependencies of a coercion produced by
the rewriter:

  1. When we add a reduction to the type family application cache, we must
     ensure it does not contain any coercion holes.
     See (FAC_Holes) in Note [The family application cache].

  2. When we zap a coercion, we need to populate the 'uco_deps' field of
     the 'ZappedProv' 'UnivCo' we are building.

(1) only requires us to know whether there are coercion holes or not, while (2)
requires a precise accounting of the exact set of dependencies. That is,
if we zap 'co :: lhs ~ xi' to 'UnivCo ZappedProv deps lhs xi', then 'deps' must
be exactly the dependencies of 'co', no less and no more.
See the explanation in Wrinkle [Coercion dependencies must be exact].

As explained in Wrinkle [Don't look at what you are about to zap]
in Note [Coercion zapping], we must compute 'deps' without inspecting the
coercion 'co' we are about to zap (e.g. we /must not/ call 'coVarsOfCo co').
We do so by keeping track, in the rewriter monad, of the inert equalities used
during rewriting, in the field 're_used_cos' of GHC.Tc.Types.RewriteEnv. Such
inert equalities can be used in the following ways, each recording the
dependency in 're_used_cos':

  - Directly, when the rewriter rewrites using an inert equality (either
    Given or Wanted); see 'recordRewriter'.
  - Indirectly via a reduction that was stashed in the family application cache
    and that used an inert equality; see 'lookupFamAppCache'.
  - Indirectly via a typechecker plugin, which has the obligation to declare
    dependencies on used inert equalities; see 'runTcPluginRewriters'.

The dependency tracking mechanism is scoped to individual chains of type family
reductions, in the sense of Note [How to normalise a family application].
That is, each call to 'rewriteExactFamApp' has its own dependency tracking
scope (see 'trackingDependencies'), which also means there is exactly one scope
per zapping site.

These scopes can nest: for example, we may rewrite 'F (G a)' by first rewriting
the argument 'G a', and the latter is its own chain of type family reductions,
with its own dependency tracking scope. As the reduction for 'G a' is part of
the overall reduction of 'F (G a)', everything recorded in the inner scope is
also added on to the outer scope.

The dependencies recorded in a scope tell us whether the reduction mentions any
coercion holes, as needed for (1). This is why we track dependencies even with
-fno-zap-coercions. (This solves #27518.)

When we come to zapping a coercion 'co :: lhs ~ xi' (in 'zapRedn'), we set

  uco_deps = re_used_cos ∪ shallowCoVarsOfTypes [lhs, xi]

NB: we union-in the shallow CoVars (and coercion holes) of the LHS and RHS
types to satisfy (UnivCoDepsInv) from Note [UnivCoDepsInv] in GHC.Core.TyCo.Rep.

Wrinkle [Coercion dependencies must be exact]

  When we zap 'co :: lhs ~ xi' to 'UnivCo ZappedProv deps lhs xi', we must
  certainly not under-estimate the dependencies, as explained in
  Note [The importance of tracking UnivCo dependencies] in GHC.Core.TyCo.Rep.
  So we must have:

    (NoMissingDeps)   coVarsOfCo co  ⊆  deps

  This is checked by Core Lint: see (ZapCheck2) in
  Note [Core Lint and zapped coercions].
  Perhaps more surprisingly, we in fact need the converse containment:

    (NoSpuriousDeps)       deps      ⊆ coVarsOfCo co

  This is because over-estimating the set of dependencies, while sound,
  can cause us to reject valid programs. See
  Wrinkle [Spurious dependencies can cause a program to be rejected].

  The dependency tracking scheme outlined above upholds (NoMissingDeps) because
  every coercion variable or coercion hole appearing in a coercion produced by
  the rewriter was either:

    - introduced by using an inert equality, which was recorded in one of the
      three ways listed above, or
    - already present in the type being rewritten, in which case it appears
      in 'lhs' (up to zonking), and is thus added to 'deps' by (UnivCoDepsInv).

  It is vitally important that the recording sites stay exhaustive, as missing a
  dependency risks re-introducing #23923.

  (NoSpuriousDeps) is also upheld. This is clear for the dependencies that come
  from 'lhs' and 'xi', which are the LHS and RHS types of 'co'. As for the
  recorded dependencies, every dependency recorded in a scope really is
  a dependency of the coercion zapped at the end of it:

    a. Every dependency recorded inside a scope ends up stored into a
       Reduction that is then incorporated (via some Reduction smart constructor)
       into the final Reduction returned at the end of the scope.
    b. None of the reduction combinators (mkTransRedn, mkAppRedns...) ever
       discard any part of a coercion.

  (NB: (b) is not entirely true: for example, 'mkUnivCo' may optimise a
  reflexive coercion to 'Refl', discarding any inner 'CoVar's or 'CoercionHole's.
  This infelicity is not specific to zapping, so we accept it.)

Wrinkle [Spurious dependencies can cause a program to be rejected]

  Over-estimating the dependencies may cause a spurious occurs-check failure.
  This is quite tricky to trigger, but an example is the ZapDeps test. The
  constraint solving derivation is incredibly painful to write out in full, but
  it goes roughly like this:

    [W] {hole} :: F (F x) ~ x
    [G] g1 :: FX xs ~# '[x]

    [G] g2 :: FX (FX xs) ~# xs

      ==> rewrite using g1

      [G] g3 :: FX '[x] ~# xs

      ==> type family reductions (no Givens used)

      [G] g4 :: (F x ': (FX @[Type] '[] |> γ)) ~# xs

        -- here 'γ' is made up entirely of TyConAppCo/CoAxiom/TransCo
        -- it does not contain a single CoVar (no Givens used)

      ==> re-orient to get a TyVarLHS

      [G] g5 :: xs ~# (F x ': (FX @[Type] '[] |> γ))

  Now, if, in the process of producing the kind coercion 'γ', the rewriter
  makes the mistake of recording 'g1' as a dependency of 'γ' (e.g. because
  all dependencies were recorded in a single global scope), this causes an
  occurs-check failure, because the LHS 'xs' of 'g5' occurs in 'g1'. In this
  case 'g5' becomes an IrredCt, so we can't use it to now rewrite 'g1'. This
  stops us from solving the Wanted; that would otherwise proceed as follows
  (omitting all casts for simplicity):

    [G] g1 :: FX xs ~# '[x]

      ==> rewrite using g5

      [G] g6 :: FX (F x : FX '[]) ~# '[x]

      ==> type family reductions

      [G] g7 :: F ( F x ) ': [] ~# '[x]

      ==> decomposing

      [G] g8 :: F ( F x ) ~ x

  which allows us to solve the Wanted {hole} := g8.

Graveyard: rejected ways to compute coercion dependencies.

  Alternative 1: compute dependencies using 'coVarsOfCo'.

    When zapping, we have the coercion 'co' produced by the rewriter in hand.
    We could just call 'coVarsOfCo co' to get its dependencies and store that
    in the zapped coercion.

    The problem with this approach is that it evaluates the coercion, which
    is exactly what Wrinkle [Don't look at what you are about to zap]
    in Note [Coercion zapping] warns against.

    Empirically, this approach added ~250MB allocations (~+15%) when compiling
    T9872a, and ~+35% runtime.

  Alternative 2: store the dependencies in the 'Reduction'.

    Instead of keeping track of dependencies in the rewriter monad, we could
    store them in the 'Reduction' datatype, updating the combinators to union
    these dependencies when combining coercions.

    There are two ways we could proceed here:

      2A: Store the dependencies alongside the coercion.

        This is workable, but it is a much bigger amount of code to change for
        no gain, given that this computes the exact same set of dependencies as
        the monadic approach. In particular, making sure that the extra field of
        'Reduction' does not result in extra allocations, while possible,
        requires a fair amount of delicately crafted code.

      2B: Store the dependencies, don't store the coercion at all.

        It seems wasteful for the rewriter to accumulate a big thunk for the
        coercion if we are not even going to look at it. This suggests removing
        the 'Coercion' field of 'Reduction' entirely, replacing it with a set of
        dependencies.

        However, we only want to zap chains of type family reductions, not
        arbitrary coercions. So if we tried something like:

          data Reduction = Reduction  Coercion   !Type
                         | ZappedRedn UnivCoDeps !Type

        the combinators (such as 'mkTyConAppRedn') would have to be implemented
        either by materialising intermediate UnivCos with possibly large types,
        or by infectiously propagating zappedness (which would end up zapping
        way more coercions than we bargained for and bloat coercion sizes
        as explained in Wrinkle [Zapping a coercion may increase its size]
        in Note [Coercion zapping]).

Note [Directed coercions]
~~~~~~~~~~~~~~~~~~~~~~~~~
This note describes a **non-implemented** alternative design to solve the issues
described in Note [Coercion zapping], in particular addressing
Wrinkle [Zapping a coercion may increase its size].

As Example A and Example B from that Note show, the coercions only grow
quadratically in size because of the types stored therein.

The idea of directed coercions is to use a different coercion representation in
which we no longer store the LHS type. It becomes implicit from the context
(e.g. the input type in a reduction). Instead of

  coercionRKind :: Coercion -> Type

one gets:

  dcoercionRKind :: Role -> Type -> DCoercion -> Type
  dcoercionRKind r lhs_ty dco =
    case dco of
      DRefl -> lhs_ty
      (dco1 ; dco2) ->
        let mid_ty = dcoercionRKind r lhs_ty dco1
        in dcoercionRKind r mid_ty dco2
      ...

The benefit of this approach compared to coercion zapping is that the full proofs
are retained in Core Lint (no "trust me" 'UnivCo's), and we avoid the problem
where the zapped coercion may be larger than the original coercion.

This approach was attempted in MR !6476, but that work stalled due to
difficulties in implementing coercion optimisation (and also due to the
significant implementation cost).
-}

-- | When @-fzap-coercions@ is enabled: zap the 'Coercion' stored in the
-- 'Reduction', replacing it with a 'UnivCo' with 'ZappedProv' provenance.
--
-- See (ZapRewrite) in Note [Coercion zapping].
--
-- No-op under @-fno-zap-coercions@.
-- | Check whether a family reduction is independent of active local retained
-- binders and local source-let definitions, so that zapping and caching are
-- safe. Zonk 'lhs', 'xi', and dependency 'CoVar' types when local binders or
-- source-lets are active so filled metavariables cannot hide a local binder.
-- See Note [Rewriting retained dependent functions].
canZapInScopeM :: RewriteEnv -> UnivCoDeps -> TcType -> TcType -> TcS Bool
canZapInScopeM env deps lhs xi
  | isEmptyVarSet native_binders && isEmptyVarEnv source_lets
  = return True
  | otherwise
  = do { lhs' <- zonkTcType lhs
       ; let bad_type ty =
               (not (isEmptyVarSet native_binders) && mentions_native ty)
               || (not (isEmptyVarEnv source_lets) && mentions_source_let ty)
       ; if bad_type lhs'
           then return False
           else do
             { xi' <- zonkTcType xi
             ; if bad_type xi'
                 then return False
                 else if isEmptyVarSet dep_cvs
                   then return True
                   else do
                     { let direct_bad =
                             (not (isEmptyVarSet native_binders)
                              && not (disjointVarSet native_binders dep_cvs))
                             || (not (isEmptyVarEnv source_lets)
                                 && any (`elemVarSet` dep_cvs) (nonDetEltsUFM source_lets))
                     ; if direct_bad
                         then return False
                         else do
                           { dep_tys <- mapM (zonkTcType . varType) (nonDetEltsUniqSet dep_cvs)
                           ; return (not (any bad_type dep_tys)) } } } }
  where
    native_binders      = re_native_binders env
    source_lets         = re_source_lets env
    dep_cvs             = univCoDepsDeepCoVars deps
    mentions_native     = anyFreeVarsOfType (`elemVarSet` native_binders)
    mentions_source_let = anyFreeVarsOfType (`elemVarEnv` source_lets)

zapRedn :: UnivCoDeps -- ^ dependencies of the coercion being zapped
        -> TcType     -- ^ LHS type of the reduction
        -> Reduction
        -> RewriteM Reduction
zapRedn deps lhs redn@(Reduction _co xi) = mkRewriteM $ \env ->
  if not (re_zap_coercions env)
  then return redn
  else
  do { let
         -- See Note [Bangs in zapRedn]
         !r = eqRelRole $ re_eq_rel env

       -- When Core Lint is enabled: check the zapping is valid while we still
       -- have the proof in hand. See Note [Core Lint and zapped coercions].
     ; dflags <- getDynFlags
     ; when (gopt Opt_DoCoreLinting dflags) $
         checkZappedRedn dflags deps r lhs redn

       -- Crucially, nothing here (save for the check above) inspects
       -- the reduction's coercion at all.
       -- See Wrinkle [Don't look at what you are about to zap]
       -- in Note [Coercion zapping].
     ; return $! -- See Note [Bangs in zapRedn]
         mkReduction
           (mkUnivCoAddTypeDeps ZappedProv deps r lhs xi) xi
     }

{- Note [Bangs in zapRedn]
~~~~~~~~~~~~~~~~~~~~~~~~~~
zapRedn is on a hot path, being hammered by the rewriter when reducing type
family applications.

It's important to make it allocate as little as possible. The bangs in 'zapRedn'
were measured to shave off about 1% of allocations in T9872{a,b,c}, as they
avoid allocating intermediate thunks that would end up being forced anyway.

These banging opportunities were found with the usual strategy:
use -ddump-stg-final and hunt for naughty allocating 'let' bindings.

checkZappedRedn still ends up costing a ~0.3% increase in allocations in those
tests when Core Lint is off (so the check is skipped), but so be it.
-}

{-# NOINLINE checkZappedRedn #-} -- cold code (only for Core Lint)

-- | Check that the coercion we are about to zap is valid.
--
-- See Note [Core Lint and zapped coercions].
checkZappedRedn :: DynFlags -> UnivCoDeps -> Role -> TcType -> Reduction -> TcS ()
checkZappedRedn dflags deps r lhs_ty (Reduction co xi)
  = do { -- Zonk to handle metavariables that the rewriter looked through.
         -- See (F0) in Note [Rewriting].
         lhs_ty <- zonkTcType lhs_ty
       ; co     <- zonkCo co
         -- The kind of a cast in xi can mention filled metavariables.
         -- See (ZapCheck1) in Note [Core Lint and zapped coercions].
       ; xi     <- zonkTcType xi

       ; let (Pair co_lhs co_rhs, co_role) = coercionKindRole co

             checkEq :: Outputable a => (a -> a -> Bool) -> SDoc -> a -> a -> Maybe SDoc
             checkEq eq what expected actual
               | expected `eq` actual
               = Nothing
               | otherwise
               = Just $
                   hang (text "coercion has incorrect" <+> what)
                      2 $ vcat [ text "expected:" <+> ppr expected
                               , text "  actual:" <+> ppr actual ]

             -- The CoVars and CoercionHoles of the LHS and RHS types count as
             -- declared: they are stored in the 'UnivCo' we are about to build.
             deep_deps =
                univCoDepsDeepCoVars deps
                  `unionVarSet` coVarsOfTypes [lhs_ty, xi]
             co_cvs = coVarsOfCo co
             deep_holes =
                univCoDepsDeepHoles deps
                  `unionCoHoleSet` coHolesOfTypes [lhs_ty, xi]
             co_holes = coHolesOfCo co

             (_warns, lint_errs) = lintTcCoercion (initLintConfig dflags []) co

             errs =
              catMaybes
                -- (ZapCheck1): the coercion proves what we want it to prove.
                [ checkEq eqType (text "LHS")  lhs_ty co_lhs
                , checkEq eqType (text "RHS")  xi     co_rhs
                , checkEq (==)   (text "role") r      co_role

                -- (ZapCheck2): the declared dependencies cover the actual dependencies
                , if co_cvs `subVarSet` deep_deps
                  then Nothing
                  else
                    Just $
                      hang (text "unrecorded coercion dependency") 2 $
                        vcat [ text "coercion CoVars:" <+> ppr co_cvs
                             , text "declared deps:" <+> ppr deps
                             , text " missing deps:" <+> ppr (co_cvs `minusVarSet` deep_deps)
                             ]
                , if co_holes `subCoHoleSet` deep_holes
                  then Nothing
                  else
                    Just $
                      hang (text "unrecorded coercion hole dependency") 2 $
                        vcat [ text "coercion holes:" <+> ppr co_holes
                             , text "declared deps:" <+> ppr deps
                             , text "missing holes:" <+> ppr (co_holes `minusCoHoleSet` deep_holes)
                             ]
                ]
              ++
                -- (ZapCheck3): the coercion we are zapping is valid (passes Core Lint).
                [ hang (text "ill-formed coercion")
                     2 (vcat $ bagToList lint_errs)
                | not $ isEmptyBag lint_errs ]

       ; case errs of
           []  -> return ()
           _:_ -> pprPanic "checkZappedRedn" $
                    vcat [ text "  co:" <+> ppr co
                         , text "deps:" <+> ppr deps
                         , vcat errs
                         ]
       }

-- | Record whether a family reduction uses a cached equality.
data FamilyReduction = NoFamilyReduction
                     | FreshReduction !Reduction
                     | CachedReduction !Reduction

-- | Try to reduce a type family application at the current role.
-- | True when a closed type family carries source-proof rules or method
-- source equations that must remain visible in the coercion rather than
-- hidden behind 'inert_famapp_cache'.
isMarkedSourceFamily :: TyCon -> Bool
isMarkedSourceFamily tc = case closedFamilyTyConCoAxiom_maybe tc of
  Just ax -> isMethodSourceFamily tc || not (null (co_ax_source_proof_rules ax))
  Nothing -> False

-- | Try to reduce a saturated type family application with plugins,
-- the family application cache, or top-level family instances.
-- See Note [How to normalise a family application].
try_to_reduce :: TyCon -> [TcType] -> [TcPluginRewriter] -> RewriteM FamilyReduction
try_to_reduce tc tys tc_rewriters = mkRewriteM $ \env ->
  do { let eq_rel = re_eq_rel env

           finish origin redn = do
             { traceTcS "Eager T.F. reduction success" (vcat [ppr tc, ppr tys, ppr redn])
             ; case re_source_proof env of
                 Just ref
                   | isMarkedSourceFamily tc ->
                     updTcRef ref (\(_, syns) -> (True, syns))
                 _ -> return ()
             ; return $! origin $! case eq_rel of
                 NomEq  -> redn
                 ReprEq -> mkSubRedn redn }

           use_external origin redn = do
             { wrapTcS $ TcM.setCtLocM (re_loc env) $ sourceTableFamilyAppUse tc tys
             ; updTcRef (re_used_cos env) (`addUnivCoDep` reductionCoercion redn)
             ; finish origin redn }

           match_fam
             | re_fam_axioms_only env, isJust (re_source_proof env) = do
                 fam_envs <- TcS.getFamInstEnvs
                 maybe (return NoFamilyReduction) (finish FreshReduction)
                   (reduceTyFamApp_maybe fam_envs Nominal tc tys)
             | otherwise = do
                 match <- wrapTcS $ TcM.setCtLocM (re_loc env) $ matchFamTcM tc tys
                 case match of
                   Just redn -> finish FreshReduction redn
                   Nothing   -> do
                     closed <- tryClosedUninterpFam env tc tys
                     case closed of
                       Nothing   -> return NoFamilyReduction
                       Just redn -> do
                         forM_ (re_closed_eval_ref env) $ \ev_ref ->
                           updTcRef ev_ref (\e -> e { tee_closed_eval = tee_closed_eval e + 1 })
                         finish FreshReduction redn

           no_scoped_vars
             = (isEmptyVarSet (re_native_binders env)
                || not (anyFreeVarsOfTypes (`elemVarSet` re_native_binders env) tys))
               && (isEmptyVarEnv (re_source_lets env)
                   || not (anyFreeVarsOfTypes (`elemVarEnv` re_source_lets env) tys))

           can_use_cache
             = not (re_fam_axioms_only env)
               && (isNothing (re_source_proof env) || not (isMarkedSourceFamily tc))
               && (isNothing (re_closed_eval_ref env) || not (isUninterpretedTermFam tc))
               && no_scoped_vars

           -- STEP 1b & STEP 4b, followed by the top-level instances.
           try_cache
             | can_use_cache = do
               { cached <- lookupFamilyEvidence eq_rel (re_evidence_path env) tc tys (lookupFamAppCache tc tys)
               ; maybe match_fam (use_external CachedReduction) cached }
             | otherwise = match_fam

       ; if re_fam_axioms_only env || not (isEmptyVarSet (re_native_binders env))
         -- See Note [Rewriting retained dependent functions].
         then try_cache
         else case tc_rewriters of
                [] -> try_cache
                _  -> do { plugin <- runTcPluginRewriters env tc_rewriters tys
                         ; maybe try_cache (use_external FreshReduction) plugin } }

{- Note [Ground evaluation of uninterpreted term families]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
An open type-level call to an imported function without a source table (such
as @Data.Char.toUpper c@ or @type Space c = Data.Char.isSpace c@) elaborates
to an equationless closed type family @U:f@. Later, a Given equality such as
@c ~ 'q'@ or a synonym instantiation such as @Space ' '@ can ground every
argument of @U:f@.

When normal family matching finds no equations for an equationless closed
family @U:f@ whose owner is an imported function without a source table and
without a withheld body, 'tryClosedUninterpFam' runs compile-time evaluation
through "GHC.Tc.Gen.ClosedEval" once all arguments and the result kind are
ground and family-free. It enforces the same safety and policy boundaries as
direct closed calls:
  * Skip when @re_fam_axioms_only@ or @tcsmGivenOnly@ is active, or when
    @DependentTypes@ is disabled.
  * Skip same-module and interactive owners so incomplete local definitions
    are never executed during constraint solving.
  * Skip withheld bodies ('isWithheldBodyId'), functions that already have a
    source table ('sourceTableId_maybe'), class methods, and functions with
    invisible retained binders or dependent dictionaries.
  * Check 'tcHasClosedCallExecutable' (which rejects Safe Haskell,
    @ExplicitLevelImports@, quotations/splices, boot/signature files, and
    missing bytecode) and 'tcHasClosedValueShape' before invoking
    'tcPrepareClosedApplication' and 'tcPrepareClosedResult' (which check
    rewrite rules, withheld provider interfaces, and Safe inference).
  * Keep @U:f@ and any enclosing family application whose reduction invokes
    'tryClosedUninterpFam' (tracked via 'tee_closed_eval' in 'TypeEvalEvents')
    out of 'inert_famapp_cache' so 'scs_closed_eval_cache' handles memoization
    while replaying rule-proof dependencies and evaluated uses for every
    binding.
  * Catch evaluation or decode failures cleanly via 'tryTcDiscardingErrs' so
    unevaluable or diverging calls stay stuck rather than aborting unrelated
    reflexive equalities.

Because the application and its reduct are closed and family-free, the
resulting nominal coercion @UnivCo (PluginProv "closed-eval") [] Nominal@ has
no coercion variable or hole dependencies and passes Core Lint and zapping.
-}

-- | Fast check whether a 'TyCon' is an equationless uninterpreted term family @U:f@.
isUninterpretedTermFam :: TyCon -> Bool
isUninterpretedTermFam tc
  | Just (CTF Nothing) <- closedTypeFamily_maybe tc
  = isJust (uninterpretedTermOcc (nameOccName (tyConName tc)))
  | otherwise = False

-- | Reduce a ground application of an imported uninterpreted term family
-- @U:f@ via compile-time evaluation.
-- See Note [Ground evaluation of uninterpreted term families].
tryClosedUninterpFam :: RewriteEnv -> TyCon -> [TcType] -> TcS (Maybe ReductionN)
tryClosedUninterpFam env tc tys
  | isJust (re_closed_eval_ref env)
  , not (re_fam_axioms_only env)
  , Just (CTF Nothing) <- closedTypeFamily_maybe tc
  , let nm = tyConName tc
  , Just term_occ <- uninterpretedTermOcc (nameOccName nm)
  , Just def_mod <- nameModule_maybe nm
  , not (isInteractiveModule def_mod)
  , let tc_bndrs = tyConBinders tc
  , tys `equalLength` tc_bndrs
  , all (\t -> noFreeVarsOfType t && isFamFreeTy t) tys
  , let val_args = [arg | (bndr, arg) <- zip tc_bndrs tys, isVisibleTyConBinder bndr]
  , not (null val_args)
  , let app_ty = mkTyConApp tc tys
        result_kind = typeKind app_ty
  , noFreeVarsOfType result_kind
  , isFamFreeTy result_kind
  = do
      mode <- getTcSMode
      if tcsmGivenOnly mode
        then pure Nothing
        else wrapTcS $ TcM.setCtLocM (re_loc env) $ do
          gbl <- TcM.getGblEnv
          if def_mod == tcg_semantic_mod gbl
            then pure Nothing
            else do
              orig_name <- lookupOrig def_mod term_occ
              mb_thing <- TcM.tryTcDiscardingErrs (pure Nothing) (Just <$> tcLookupGlobal orig_name)
              case mb_thing of
                Just (AnId fun)
                  | not (isWithheldBodyId fun)
                  , isNothing (sourceTableId_maybe fun)
                  , isNothing (isClassOpId_maybe fun)
                  , is_ordinary_uninterp_fn (idType fun) -> do
                      can_exec <- tcHasClosedCallExecutable orig_name
                      if not can_exec
                        then pure Nothing
                        else TcM.tryTcDiscardingErrs (pure Nothing) $ do
                          shape_ok <- tcHasClosedValueShape orig_name result_kind
                          if not shape_ok
                            then pure Nothing
                            else do
                              mb_exprs <- mapM (tcDecodeClosedCallOperand orig_name) val_args
                              case sequence mb_exprs of
                                Nothing -> pure Nothing
                                Just arg_exprs -> do
                                  let domains = map exprType arg_exprs
                                  apply <- tcPrepareClosedApplication fun domains result_kind
                                             (replicate (length arg_exprs) True)
                                  reify <- tcPrepareClosedResult orig_name result_kind
                                  res_ty <- apply arg_exprs >>= reify
                                  if typeKind res_ty `tcEqType` result_kind
                                    then let co = mkUnivCo (PluginProv "closed-eval") [] Nominal app_ty res_ty
                                         in pure (Just (mkReduction co res_ty))
                                    else pure Nothing
                _ -> pure Nothing
  | otherwise = pure Nothing
  where
    is_ordinary_uninterp_fn ty = case coreFullView ty of
      ForAllTy _ (Bndr _ (Invisible _)) rest -> is_ordinary_uninterp_fn rest
      FunTy FTF_T_T _ mult _ rest | isManyTy mult -> is_ordinary_uninterp_fn rest
      DepFunTy (VisibleDepFun _) _ rest -> is_ordinary_uninterp_fn rest
      DepFunTy InvisibleDepFun{} _ _ -> False
      DepDictTy{} -> False
      _ -> True

-- Retrieve all type-checking plugins that can rewrite a (saturated) type-family application
-- headed by the given 'TyCon`.
getTcPluginRewritersForTyCon :: TyCon -> RewriteM [TcPluginRewriter]
getTcPluginRewritersForTyCon tc
  = withoutExternalEvidence [] $
    liftTcS $ do { tcg_env <- getGblEnv
                 ; plugins <- readTcRef (tcg_plugins tcg_env)
                 ; let rewriters = rewriterTcMPlugins plugins
                 ; return (lookupWithDefaultUFM rewriters [] tc) }

-- Run a collection of rewriting functions obtained from type-checking plugins,
-- querying in sequence if any plugin wants to rewrite the type family
-- applied to the given arguments.
--
-- Note that the 'TcPluginRewriter's provided all pertain to the same type family
-- (the 'TyCon' of which has been obtained ahead of calling this function).
runTcPluginRewriters :: RewriteEnv
                     -> [TcPluginRewriter]
                     -> [TcType]
                     -> TcS (Maybe Reduction)
runTcPluginRewriters rewriteEnv rewriterFunctions tys
  | null rewriterFunctions
  = return Nothing -- short-circuit for common case
  | otherwise
  = do { givens <- getInertGivens
       ; runRewriters givens rewriterFunctions }
  where
  runRewriters :: [Ct] -> [TcPluginRewriter] -> TcS (Maybe Reduction)
  runRewriters _ []
    = return Nothing
  runRewriters givens (rewriter:rewriters)
    = do
        rewriteResult <- runTcPluginTcS $ rewriter rewriteEnv givens tys
        case rewriteResult of
           TcPluginRewriteTo
             { tcPluginReduction    = redn
             , tcRewriterNewWanteds = wanteds
             } -> do { emitWork (listToBag wanteds); return $ Just redn }
           TcPluginNoRewrite {} -> runRewriters givens rewriters

{-
************************************************************************
*                                                                      *
             Rewriting a type variable
*                                                                      *
********************************************************************* -}

-- | The result of rewriting a tyvar "one step".
data RewriteTvResult
  = RTRNotFollowed
      -- ^ The inert set doesn't make the tyvar equal to anything else

  | RTRFollowed !Reduction
      -- ^ The tyvar rewrites to a not-necessarily rewritten other type.
      -- The role is determined by the RewriteEnv.
      --
      -- With Quick Look, the returned TcType can be a polytype;
      -- that is, in the constraint solver, a unification variable
      -- can contain a polytype.  See GHC.Tc.Gen.App
      -- Note [Instantiation variables are short lived]

rewriteTyVar :: TyVar -> RewriteM Reduction
rewriteTyVar tv
  = do { mb_yes <- rewrite_tyvar1 tv
       ; case mb_yes of
           RTRFollowed redn -> rewrite_reduction redn

           RTRNotFollowed   -- Done, but make sure the kind is zonked
                            -- Note [Rewriting] invariant (F0) and (F1)
             -> do { tv' <- liftTcS $ updateTyVarKindM zonkTcType tv
                   ; role <- getRole
                   ; let ty' = mkTyVarTy tv'
                   ; return $! mkReflRedn role ty' } }

rewrite_tyvar1 :: TcTyVar -> RewriteM RewriteTvResult
-- "Rewriting" a type variable means to apply the substitution to it
-- Specifically, look up the tyvar in
--   * the internal MetaTyVar box
--   * the inerts
-- See also the documentation for RewriteTvResult

rewrite_tyvar1 tv
  = do { mb_ty <- liftTcS $ isFilledMetaTyVar_maybe tv
       ; case mb_ty of
           Just ty -> do { traceRewriteM "Following filled tyvar"
                             (ppr tv <+> equals <+> ppr ty)
                         ; role <- getRole
                         ; return $! RTRFollowed $!
                             mkReflRedn role ty }
           Nothing -> do { traceRewriteM "Unfilled tyvar" (pprTyVar tv)
                         ; fr <- getFlavourRole
                         ; rewrite_tyvar2 tv fr } }

rewrite_tyvar2 :: TcTyVar -> CtFlavourRole -> RewriteM RewriteTvResult
-- The tyvar is not a filled-in meta-tyvar
-- Try in the inert equalities
-- See Definition [Applying a generalised substitution] in GHC.Tc.Solver.Monad
-- See Note [Stability of rewriting] in GHC.Tc.Solver.Monad

rewrite_tyvar2 tv fr@(_, eq_rel)
  = do { axioms_only <- getRewriteEnvField re_fam_axioms_only
       ; native_binders <- getRewriteEnvField re_native_binders
       ; expanding <- getRewriteEnvField re_index_expanding
       ; ieqs <- liftTcS $ getInertEqs
       ; case lookupDVarEnv ieqs tv of
           Just equal_ct_list
             | not axioms_only || not (isEmptyVarSet expanding)
             , Just ct <- find (can_rewrite axioms_only native_binders expanding) equal_ct_list
             , EqCt { eq_ev = ctev, eq_lhs = TyVarLHS tv
                    , eq_rhs = rhs_ty, eq_eq_rel = ct_eq_rel } <- ct
             -> do { traceRewriteM "Following inert tyvar" $
                        vcat [ ppr tv <+> equals <+> ppr rhs_ty
                             , ppr ctev ]
                   ; recordRewriter ctev
                         -- See Note [Wanteds rewrite Wanteds: rewriter-sets]
                         -- in GHC.Tc.Types.Constraint

                   ; let rewriting_co1 = ctEvCoercion ctev
                         rewriting_co  = case (ct_eq_rel, eq_rel) of
                            (ReprEq, _rel)  -> assert (_rel == ReprEq)
                                    -- if this assert fails, then
                                    -- eqCanRewriteFR answered incorrectly
                                               rewriting_co1
                            (NomEq, NomEq)  -> rewriting_co1
                            (NomEq, ReprEq) -> mkSubCo rewriting_co1

                   ; return $! RTRFollowed $! mkReduction rewriting_co rhs_ty }

           _other -> return RTRNotFollowed }

  where
    can_rewrite :: Bool -> VarSet -> VarSet -> EqCt -> Bool
    can_rewrite axioms_only native_binders expanding ct
      = eqCtFlavourRole ct `eqCanRewriteFR` fr
        && (not axioms_only || (isGiven ev && disjointVarSet expanding fvs))
        && (isEmptyVarSet native_binders
            || (isGiven ev
                && disjointVarSet native_binders fvs
                && not (hasCoercionHole predicate || hasCoercionHole rhs
                        || anyVarSet (hasCoercionHole . varType) fvs)))
      -- This is THE key call of eqCanRewriteFR
      -- See Note [Rewriting retained dependent functions].
      where
        ev = eq_ev ct
        predicate = ctEvPred ev
        rhs = eq_rhs ct
        fvs = tyCoVarsOfTypes [predicate, rhs]
              `unionVarSet` tyCoVarsOfCo (ctEvCoercion ev)

{-
Note [An alternative story for the inert substitution]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
(This entire note is just background, left here in case we ever want
 to return the previous state of affairs)

We used (GHC 7.8) to have this story for the inert substitution inert_eqs

 * 'a' is not in fvs(ty)
 * They are *inert* in the weaker sense that there is no infinite chain of
   (i1 `eqCanRewrite` i2), (i2 `eqCanRewrite` i3), etc

This means that rewriting must be recursive, but it does allow
  [G] a ~ [b]
  [G] b ~ Maybe c

This avoids "saturating" the Givens, which can save a modest amount of work.
It is easy to implement, in GHC.Tc.Solver.InertSet.kickOutRewritableLHS, by
only kicking out an inert only if
        (a) the work item can rewrite the inert AND
        (b) the inert cannot rewrite the work item

This is significantly harder to think about. It can save a LOT of work
in occurs-check cases, but we don't care about them much.  #5837
is an example, but it causes trouble only with the old (pre-Fall 2020)
rewriting story. It is unclear if there is any gain w.r.t. to
the new story.

-}

--------------------------------------
-- Utilities

-- | Like 'splitPiTys'' but comes with a 'Bool' which is 'True' iff there is at
-- least one named binder.
split_pi_tys' :: Type -> ([(Type, PiTyBinder)], Type, Bool)
split_pi_tys' ty = split ty ty
  where
     -- put common cases first
  split _       (ForAllTy ma b res) = let -- This bang is necessary lest we see rather
                                       -- terrible reboxing, as noted in #19102.
                                       !(bs, ty, _) = split res res
                                   in  ((ma, Named b) : bs, ty, True)
  split _       (FunTy { ft_af = af, ft_ma = ma, ft_mult = w, ft_arg = arg, ft_res = res })
                                 = let -- See #19102
                                       !(bs, ty, named) = split res res
                                   in  ((ma, Anon (mkScaled w arg) af) : bs, ty, named)

  split orig_ty ty | Just ty' <- coreView ty = split orig_ty ty'
  split orig_ty _                = ([], orig_ty, False)
{-# INLINE split_pi_tys' #-}
