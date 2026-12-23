{-
(c) The GRASP/AQUA Project, Glasgow University, 1993-1998

\section[WorkWrap]{Worker/wrapper-generating back-end of strictness analyser}
-}


module GHC.Core.Opt.WorkWrap
 ( WwOpts (..)
 , wwTopBinds
 )
where

import GHC.Prelude

import GHC.Core
import GHC.Core.Unfold.Make
import GHC.Core.Utils  ( bindNonRec, exprIsHNF, exprOkForSpeculation, exprType )
import GHC.Core.Type
import GHC.Core.Predicate ( isPredTy )
import GHC.Core.TyCon ( tyConClass_maybe )
import GHC.Core.TyCo.Rep ( Type(..), Coercion(..), MCoercion(..), DepFunTyFlag(..), FunTyFlag(..) )
import GHC.Core.Opt.OccurAnal (SimplCoreMode(..))
import GHC.Core.Termination (isCoreTotalLogicalFn, isLogicalProofType, isPublishedLogicalConstructorFn)
import GHC.Core.FVs (bindsAnnotationVars, bndrRuleAndUnfoldingVars, exprAnnotationFreeVars, exprFreeVars, idRuleVars)
import GHC.Core.Subst ( cloneBndr, cloneBndrsM, cloneRecIdBndrsM
                      , extendCvSubst, extendIdSubst, extendTvSubst
                      , lookupIdSubst, mkEmptySubst, substCo, substExpr, substTy )
import GHC.Core.TyCo.FVs (tyCoVarsOfCo, tyCoVarsOfCos, tyCoVarsOfType, univCoDepsCoercions)
import GHC.Core.Opt.WorkWrap.Utils
import GHC.Core.SimpleOpt

import GHC.Builtin.KnownKeys ( wildCardKey )
import GHC.Builtin.WiredIn.Size ( isAnySizeKind )
import GHC.Data.FastString

import GHC.Hs.Extension (GhcPass, GhcTc)

import GHC.Types.Tickish ( GenTickish(Breakpoint) )
import GHC.Types.Var
import GHC.Types.Var.Env ( emptyVarEnv, extendVarEnv_C, lookupWithDefaultVarEnv, mkInScopeSet, mkVarEnv )
import GHC.Types.Var.Set
import GHC.Types.Id
import GHC.Types.Id.Info
import GHC.Types.InlinePragma
import GHC.Types.Unique.Supply
import GHC.Types.Basic
import GHC.Types.Demand
import GHC.Types.Cpr
import GHC.Types.SourceText
import GHC.Types.Unique

import GHC.Utils.Misc
import GHC.Utils.Outputable
import GHC.Utils.Panic
import GHC.Utils.Monad
import GHC.Core.DataCon

import Control.Monad ( zipWithM )
import Data.Maybe ( isJust )

{-
We take Core bindings whose binders have:

\begin{enumerate}

\item Strictness attached (by the front-end of the strictness
analyser), and / or

\item Constructed Product Result information attached by the CPR
analysis pass.

\end{enumerate}

and we return some ``plain'' bindings which have been
worker/wrapper-ified, meaning:

\begin{enumerate}

\item Functions have been split into workers and wrappers where
appropriate.  If a function has both strictness and CPR properties
then only one worker/wrapper doing both transformations is produced;

\item Binders' @IdInfos@ have been updated to reflect the existence of
these workers/wrappers (this is where we get STRICTNESS and CPR pragma
info for exported values).
\end{enumerate}
-}

wwTopBinds :: SimplCoreMode -> WwOpts -> UniqSupply -> CoreProgram -> CoreProgram

wwTopBinds mode ww_opts us top_binds
  = initUs_ us $ concatMapM (wwBind opts) top_binds
  where
    opts | RetainedCore <- mode
         = ww_opts { wo_core_mode = mode
                   , wo_index_uses = bindsAnnotationVars top_binds }
         | otherwise = ww_opts

{-
************************************************************************
*                                                                      *
\subsection[wwBind-wwExpr]{@wwBind@ and @wwExpr@}
*                                                                      *
************************************************************************

@wwBind@ works on a binding, trying each \tr{(binder, expr)} pair in
turn.  Non-recursive case first, then recursive...
-}

wwBind  :: WwOpts
        -> CoreBind
        -> UniqSM [CoreBind]    -- returns a WwBinding intermediate form;
                                -- the caller will convert to Expr/Binding,
                                -- as appropriate.

wwBind ww_opts (NonRec binder rhs) = do
    new_rhs   <- wwExpr ww_opts rhs
    new_pairs <- tryWW ww_opts NonRecursive binder new_rhs
    return [NonRec b e | (b,e) <- new_pairs]
      -- Generated bindings must be non-recursive
      -- because the original binding was.

wwBind ww_opts (Rec pairs)
  = return . Rec <$> concatMapM do_one pairs
  where
    do_one (binder, rhs) = do new_rhs <- wwExpr ww_opts rhs
                              tryWW ww_opts Recursive binder new_rhs

{-
@wwExpr@ basically just walks the tree, looking for appropriate
annotations that can be used. Remember it is @wwBind@ that does the
matching by looking for strict arguments of the correct type.
@wwExpr@ is a version that just returns the ``Plain'' Tree.
-}

wwExpr :: WwOpts -> CoreExpr -> UniqSM CoreExpr

wwExpr _ e@(Type {}) = return e
wwExpr _ e@(Coercion {}) = return e
wwExpr _ e@(Lit  {}) = return e
wwExpr _ e@(Var  {}) = return e

wwExpr ww_opts (Lam binder expr)
  = Lam new_binder <$> wwExpr ww_opts expr
  where new_binder | isId binder = zapIdUsedOnceInfo binder
                   | otherwise   = binder
  -- See Note [Zapping Used Once info in WorkWrap]

wwExpr ww_opts (App f a)
  = App <$> wwExpr ww_opts f <*> wwExpr ww_opts a

wwExpr ww_opts (Pack schema witness payload)
  = Pack schema witness <$> wwExpr ww_opts payload

wwExpr ww_opts (Unpack witness binder package body)
  = Unpack witness (zapIdUsedOnceInfo binder)
      <$> wwExpr ww_opts package <*> wwExpr ww_opts body
  -- See Note [Zapping Used Once info in WorkWrap]

wwExpr ww_opts (Tick note expr)
  = Tick note <$> wwExpr ww_opts expr

wwExpr ww_opts (Cast expr co) = do
    new_expr <- wwExpr ww_opts expr
    return (Cast new_expr co)

wwExpr ww_opts (Let bind expr)
  = mkLets <$> wwBind ww_opts bind <*> wwExpr ww_opts expr

wwExpr ww_opts (Case expr binder ty alts) = do
    new_expr <- wwExpr ww_opts expr
    new_alts <- mapM ww_alt alts
    let new_binder = zapIdUsedOnceInfo binder
      -- See Note [Zapping Used Once info in WorkWrap]
    return (Case new_expr new_binder ty new_alts)
  where
    ww_alt (Alt con binders rhs) = do
        new_rhs <- wwExpr ww_opts rhs
        let new_binders = [ if isId b then zapIdUsedOnceInfo b else b
                          | b <- binders ]
           -- See Note [Zapping Used Once info in WorkWrap]
        return (Alt con new_binders new_rhs)

{-
************************************************************************
*                                                                      *
\subsection[tryWW]{@tryWW@: attempt a worker/wrapper pair}
*                                                                      *
************************************************************************

@tryWW@ just accumulates arguments, converts strictness info from the
front-end into the proper form, then calls @mkWwBodies@ to do
the business.

The only reason this is monadised is for the unique supply.

Note [Don't w/w INLINE things]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
It's very important to refrain from w/w-ing an INLINE function (ie one
with a stable unfolding) because the wrapper will then overwrite the
old stable unfolding with the wrapper code.

Furthermore, if the programmer has marked something as INLINE,
we may lose by w/w'ing it.

If the strictness analyser is run twice, this test also prevents
wrappers (which are INLINEd) from being re-done.  (You can end up with
several liked-named Ids bouncing around at the same time---absolute
mischief.)

Notice that we refrain from w/w'ing an INLINE function even if it is
in a recursive group.  It might not be the loop breaker.  (We used to
test for loop-breaker-hood, but see (CWW4) in Note [Cast worker/wrapper]
in GHC.Core.Opt.Simplify.Iteration.)

Note [Worker/wrapper for INLINABLE functions]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
If we have
  {-# INLINABLE f #-}
  f :: Ord a => [a] -> Int -> a
  f x y = ....f....

where f is strict in y, we might get a more efficient loop by w/w'ing
f.  But that would make a new unfolding which would overwrite the old
one! So the function would no longer be INLINABLE, and in particular
will not be specialised at call sites in other modules.

This comes up in practice (#6056).

Solution:

* Do the w/w for strictness analysis, even for INLINABLE functions

* Transfer the Stable unfolding to the *worker*.  How do we "transfer
  the unfolding"? Easy: by using the old one, wrapped in work_fn! See
  GHC.Core.Unfold.Make.mkWorkerUnfolding.

* We use the /original, user-specified/ function's InlineSpec pragma
  for both the wrapper and the worker (see `mkStrWrapperInlinePrag`).
  So if f is INLINEABLE, both worker and wrapper will get an InlineSpec
  of (Inlinable "blah").

  It's important that both get this, because the specialiser uses
  the existence of a /user-specified/ INLINE/INLINABLE pragma to
  drive specialisation of imported functions.  See  GHC.Core.Opt.Specialise
  Note [Specialising imported functions]

* Remember, the subsequent inlining behaviour of the wrapper is expressed by
  (a) the stable unfolding
  (b) the unfolding guidance of UnfWhen
  (c) the inl_act activation (see Note [Wrapper activation]

For our {-# INLINEABLE f #-} example above, we will get something a
bit like like this:

  {-# Has stable unfolding, active in phase 2;
      plus InlineSpec = INLINEABLE #-}
  f :: Ord a => [a] -> Int -> a
  f d x y = case y of I# y' -> fw d x y'

  {-# Has stable unfolding, plus InlineSpec = INLINEABLE #-}
  fw :: Ord a => [a] -> Int# -> a
  fw d x y' = let y = I# y' in ...f...


(Historical note: we used to always give the wrapper an INLINE pragma,
but CSE will not happen if there is a user-specified pragma, but
should happen for w/w’ed things (#14186).  But now we simply propagate
any user-defined pragma info, so we'll defeat CSE (rightly) only when
there is a user-supplied INLINE/INLINEABLE pragma.)

Note [No worker/wrapper for record selectors]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
We sometimes generate a lot of record selectors, and generally the
don't benefit from worker/wrapper.  Yes, mkWwBodies would find a w/w split,
but it is then suppressed by the certainlyWillInline test in splitFun.

The wasted effort in mkWwBodies makes a measurable difference in
compile time (see MR !2873), so although it's a terribly ad-hoc test,
we just check here for record selectors, and do a no-op in that case.

I did look for a generalisation, so that it's not just record
selectors that benefit.  But you'd need a cheap test for "this
function will definitely get a w/w split" and that's hard to predict
in advance...the logic in mkWwBodies is complex. So I've left the
super-simple test, with this Note to explain.

NB: record selectors are ordinary functions, inlined iff GHC wants to,
so won't be caught by the preceding isInlineUnfolding test in tryWW.

Note [Worker/wrapper for NOINLINE functions]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
We used to disable worker/wrapper for NOINLINE things, but it turns out
this can cause unnecessary reboxing of values. Consider

  {-# NOINLINE f #-}
  f :: Int -> a
  f x = error (show x)

  g :: Bool -> Bool -> Int -> Int
  g True  True  p = f p
  g False True  p = p + 1
  g b     False p = g b True p

the strictness analysis will discover f and g are strict, but because f
has no wrapper, the worker for g will rebox p. So we get

  $wg x y p# =
    let p = I# p# in  -- Yikes! Reboxing!
    case x of
      False ->
        case y of
          False -> $wg False True p#
          True -> +# p# 1#
      True ->
        case y of
          False -> $wg True True p#
          True -> case f p of { }

  g x y p = case p of (I# p#) -> $wg x y p#

Now, in this case the reboxing will float into the True branch, and so
the allocation will only happen on the error path. But it won't float
inwards if there are multiple branches that call (f p), so the reboxing
will happen on every call of g. Disaster.

Solution: do worker/wrapper even on NOINLINE things; but move the
NOINLINE pragma to the worker.

(See #13143 for a real-world example.)

It is crucial that we do this for *all* NOINLINE functions. #10069
demonstrates what happens when we promise to w/w a (NOINLINE) leaf
function, but fail to deliver:

  data C = C Int# Int#

  {-# NOINLINE c1 #-}
  c1 :: C -> Int#
  c1 (C _ n) = n

  {-# NOINLINE fc #-}
  fc :: C -> Int#
  fc c = 2 *# c1 c

Failing to w/w `c1`, but still w/wing `fc` leads to the following code:

  c1 :: C -> Int#
  c1 (C _ n) = n

  $wfc :: Int# -> Int#
  $wfc n = let c = C 0# n in 2 #* c1 c

  fc :: C -> Int#
  fc (C _ n) = $wfc n

Yikes! The reboxed `C` in `$wfc` can't cancel out, so we are in a bad place.
This generalises to any function that derives its strictness signature from
its callees, so we have to make sure that when a function announces particular
strictness properties, we have to w/w them accordingly, even if it means
splitting a NOINLINE function.

Note [Worker activation]
~~~~~~~~~~~~~~~~~~~~~~~~
Follows on from Note [Worker/wrapper for INLINABLE functions]

It is *vital* that if the worker gets an INLINABLE pragma (from the
original function), then the worker has the same phase activation as
the wrapper (or later).  That is necessary to allow the wrapper to
inline into the worker's unfolding: see GHC.Core.Opt.Simplify.Utils
Note [Simplifying inside stable unfoldings].

If the original is NOINLINE, it's important that the worker inherits the
original activation. Consider

  {-# NOINLINE expensive #-}
  expensive x = x + 1

  f y = let z = expensive y in ...

If expensive's worker inherits the wrapper's activation,
we'll get this (because of the compromise in point (2) of
Note [Wrapper activation])

  {-# NOINLINE[Final] $wexpensive #-}
  $wexpensive x = x + 1
  {-# INLINE[Final] expensive #-}
  expensive x = $wexpensive x

  f y = let z = expensive y in ...

and $wexpensive will be immediately inlined into expensive, followed by
expensive into f. This effectively removes the original NOINLINE!

Otherwise, nothing is lost by giving the worker the same activation as the
wrapper, because the worker won't have any chance of inlining until the
wrapper does; there's no point in giving it an earlier activation.

Note [Don't w/w inline small non-loop-breaker things]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
In general, we refrain from w/w-ing *small* functions, which are not
loop breakers, because they'll inline anyway.  But we must take care:
it may look small now, but get to be big later after other inlining
has happened.  So we take the precaution of adding a StableUnfolding
for any such functions.

I made this change when I observed a big function at the end of
compilation with a useful strictness signature but no w-w.  (It was
small during demand analysis, we refrained from w/w, and then got big
when something was inlined in its rhs.) When I measured it on nofib,
it didn't make much difference; just a few percent improved allocation
on one benchmark (bspt/Euclid.space).  But nothing got worse.

There is an infelicity though.  We may get something like
      f = g val
==>
      g x = case gw x of r -> I# r

      f {- InlineStable, Template = g val -}
      f = case gw x of r -> I# r

The code for f duplicates that for g, without any real benefit. It
won't really be executed, because calls to f will go via the inlining.

Note [Don't w/w join points for CPR]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
There's no point in exploiting CPR info on a join point. If the whole function
is getting CPR'd, then the case expression around the worker function will get
pushed into the join point by the simplifier, which will have the same effect
that w/w'ing for CPR would have - the result will be returned in an unboxed
tuple.

  f z = let join j x y = (x+1, y+1)
        in case z of A -> j 1 2
                     B -> j 2 3

  =>

  f z = case $wf z of (# a, b #) -> (a, b)
  $wf z = case (let join j x y = (x+1, y+1)
                in case z of A -> j 1 2
                             B -> j 2 3) of (a, b) -> (# a, b #)

  =>

  f z = case $wf z of (# a, b #) -> (a, b)
  $wf z = let join j x y = (# x+1, y+1 #)
          in case z of A -> j 1 2
                       B -> j 2 3

Note that we still want to give `j` the CPR property, so that `f` has it. So
CPR *analyse* join points as regular functions, but don't *transform* them.

We could retain the CPR /signature/ on the worker after W/W, but it would
become outright wrong if the Simplifier pushes a non-trivial continuation
into it. For example:
    case (let $j x = (x,x) in ...) of alts
    ==>
    let $j x = case (x,x) of alts in case ... of alts
Before pushing the case in, `$j` has the CPR property, but not afterwards.

So we simply zap the CPR signature for join pints as part of the W/W pass.
The signature served its purpose during CPR analysis in propagating the
CPR property of `$j`.

Doing W/W for returned products on a join point would be tricky anyway, as the
worker could not be a join point because it would not be tail-called. However,
doing the *argument* part of W/W still works for join points, since the wrapper
body will make a tail call:

  f z = let join j x y = x + y
        in ...

  =>

  f z = let join $wj x# y# = x# +# y#
                 j x y = case x of I# x# ->
                         case y of I# y# ->
                         $wj x# y#
        in ...

Note [Wrapper activation]
~~~~~~~~~~~~~~~~~~~~~~~~~
When should the wrapper inlining be active?

1. It must not be active earlier than the current Activation of the Id,
   because we must give rewrite rules mentioning the wrapper and
   specialisation a chance to fire.
   See Note [Worker/wrapper for INLINABLE functions]
   and Note [Worker activation]

2. It should be active at some point, despite (1) because of
   Note [Worker/wrapper for NOINLINE functions]

3. For ordinary functions with no pragmas we want to inline the
   wrapper as early as possible (#15056).  Suppose another module
   defines    f !x xs = ... foldr k z xs ...
   and suppose we have the usual foldr/build RULE.  Then if we have
   a call `f x [1..x]`, we'd expect to inline f and the RULE will fire.
   But if f is w/w'd (which it might be), we want the inlining to
   occur just as if it hadn't been.

   (This only matters if f's RHS is big enough to w/w, but small
   enough to inline given the call site, but that can happen.)

4. We do not want to inline the wrapper before specialisation.
         module Foo where
           f :: Num a => a -> Int -> a
           f n 0 = n              -- Strict in the Int, hence wrapper
           f n x = f (n+n) (x-1)

           g :: Int -> Int
           g x = f x x    -- Provokes a specialisation for f
                          -- but not for $wf because w/w happens
                          -- after specialisation
         module Bar where
           import Foo

           h :: Int -> Int
           h x = f 3 x

   In module Bar we want to give f's specialisation a chance to fire
   before inlining f's wrapper.

   (Historical note: At one stage I tried making the wrapper inlining
   always-active, and that had a very bad effect on nofib/imaginary/x2n1;
   a wrapper was inlined before the specialisation fired.)

4a. If we have
      {-# SPECIALISE foo :: (Int,Int) -> Bool -> Int #-}
      {-# NOINLINE [n] foo #-}
    then specialisation will generate a SPEC rule active from Phase n.
    See Note [Specialise: rule activation] in GHC.Core.Opt.Specialise
    This SPEC specialisation rule will compete with inlining, but we don't
    mind that, because if inlining succeeds, it should be better.

    Now, if we w/w foo, we must ensure that the wrapper (which is very
    keen to inline) has a phase /after/ 'n', else it'll always "win" over
    the SPEC rule -- disaster (#20709).

Conclusion: the activation for the wrapper should be the /later/ of
  (a) the current activation of the function, or FinalPhase if it is NOINLINE
  (b) one phase /after/ the activation of any rules
This is implemented by mkStrWrapperInlinePrag.

Reminder: Note [Don't w/w INLINE things], so we don't need to worry
          about INLINE things here.


What if `foo` has no specialisations, is worker/wrappered (with the
wrapper inlining very early), and exported; and then in an importing
module we have {-# SPECIALISE foo : ... #-}?

Well then, we'll specialise foo's wrapper, which will expose a
specialisation for foo's worker, which we will do too.  That seems
fine.  (To work reliably, `foo` would need an INLINABLE pragma,
in which case we don't unpack dictionaries for the worker; see
see Note [Do not unbox class dictionaries].)

Note [Drop absent bindings]
~~~~~~~~~~~~~~~~~~~~~~~~~~~
Consider (#19824):
   let t = ...big...
   in ...(f t x)...

were `f` ignores its first argument.  With luck f's wrapper will inline
thereby dropping `t`, but maybe not: the arguments to f all look boring.

So we pre-empt the problem by replacing t's RHS with an absent filler.
Simple and effective.
-}

tryWW   :: WwOpts
        -> RecFlag
        -> Id                           -- The fn binder
        -> CoreExpr                     -- The bound rhs; its innards
                                        --   are already ww'd
        -> UniqSM [(Id, CoreExpr)]      -- either *one* or *two* pairs;
                                        -- if one, then no worker (only
                                        -- the orig "wrapper" lives on);
                                        -- if two, then a worker and a
                                        -- wrapper.
tryWW ww_opts is_rec fn_id rhs
  | fn_id `elemVarSet` wo_index_uses ww_opts
  = return [(new_fn_id, rhs)]
    -- See Note [Runtime index references in worker/wrapper].

  | (wo_core_mode ww_opts == RetainedCore
     && isNonRec is_rec
     && isPublishedLogicalConstructorFn fn_id)
    || isCoreTotalLogicalFn fn_id
  = return [(new_fn_id, rhs)]
    -- See Note [Published logical constructor functions] and
    -- Note [Totality-certified logical return values] in GHC.Core.Termination.

  -- See Note [Drop absent bindings]
  | isAbsDmd (demandInfo fn_info)
  , not (isJoinId fn_id)
  -- A mark can mention this proof. See Note [Proofs without a size] in GHC.Builtin.WiredIn.Ids.
  , not (isLogicalProofType (idType fn_id))
  , Just filler <- mkAbsentFiller (wo_module ww_opts) fn_id NotMarkedStrict
  = return [(new_fn_id, filler)]

  -- See Note [Don't w/w INLINE things]
  | hasInlineUnfolding fn_info
  = return [(new_fn_id, rhs)]

  -- See Note [No worker/wrapper for record selectors]
  | isRecordSelector fn_id
  = return [ (new_fn_id, rhs ) ]

  -- Don't w/w OPAQUE things
  -- See Note [OPAQUE pragma]
  --
  -- Whilst this check might seem superfluous, since we strip boxity
  -- information in GHC.Core.Opt.DmdAnal.finaliseArgBoxities and
  -- CPR information in GHC.Core.Opt.CprAnal.cprAnalBind, it actually
  -- isn't. That is because we would still perform w/w when:
  --
  -- - An argument is used strictly, and -fworker-wrapper-cbv is
  --   enabled, or,
  -- - When demand analysis marks an argument as absent.
  --
  -- In a debug build we do assert that boxity and CPR information
  -- are actually stripped, since we want to prevent callers of OPAQUE
  -- things to do reboxing. See:
  -- - Note [The OPAQUE pragma and avoiding the reboxing of arguments]
  -- - Note [The OPAQUE pragma and avoiding the reboxing of results]
  | isOpaquePragma (inlinePragInfo fn_info)
  = assertPpr (isStrippedDmdSig (dmdSigInfo fn_info) &&
               isStrippedCprSig (cprSigInfo fn_info))
              (text "OPAQUE fun with boxity" $$
               ppr new_fn_id $$
               ppr (dmdSigInfo fn_info) $$
               ppr (cprSigInfo fn_info) $$
               ppr rhs) $
    return [ (new_fn_id, rhs) ]

  -- Do this even if there is a NOINLINE pragma
  -- See Note [Worker/wrapper for NOINLINE functions]
  | is_fun
  = splitFun ww_opts is_rec new_fn_id rhs

  -- See Note [Thunk splitting]
  | isNonRec is_rec     -- See (TS4)
  , is_thunk  -- All join points go via splitFun
  , not (hasRulesOrInline (fn_info))  -- See (TS9)
  = do { -- Try strictness then CPR; see (TS5)
         rhs' <- splitThunkStr ww_opts new_fn_id rhs `orElseM`
                 splitThunkCpr ww_opts new_fn_id rhs `orElseM`
                 return rhs
       ; return [ (new_fn_id, rhs') ] }

  | otherwise
  = return [ (new_fn_id, rhs) ]

  where
    is_join        = isJoinId fn_id
    fn_info        = idInfo fn_id
    (wrap_dmds, _) = splitDmdSig (dmdSigInfo fn_info)
    new_fn_id      = zap_join_cpr $ zap_usage fn_id

    zap_usage = zapIdUsedOnceInfo . zapIdUsageEnvInfo
        -- See Note [Zapping DmdEnv after Demand Analyzer] and
        -- See Note [Zapping Used Once info in WorkWrap]

    zap_join_cpr id | is_join   = id `setIdCprSig` topCprSig
                    | otherwise = id
        -- See Note [Don't w/w join points for CPR]

    is_fun     = notNull wrap_dmds || is_join
    is_thunk   = not (exprIsHNF rhs)
                 && not (isUnliftedType (idType fn_id))

{-
Note [Zapping DmdEnv after Demand Analyzer]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
In the worker-wrapper pass we zap the DmdEnv.  Why?
 (a) it is never used again
 (b) it wastes space
 (c) it becomes incorrect as things are cloned, because
     we don't push the substitution into it

Why here?
 * Because we don’t want to do it in the Demand Analyzer, as we never know
   there when we are doing the last pass.
 * We want them to be still there at the end of DmdAnal, so that
   -ddump-str-anal contains them.
 * We don’t want a second pass just for that.
 * WorkWrap looks at all bindings anyway.

We also need to do it in TidyCore.tidyLetBndr to clean up after the
final, worker/wrapper-less run of the demand analyser (see
Note [Final Demand Analyser run] in GHC.Core.Opt.DmdAnal).

Note [Zapping Used Once info in WorkWrap]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
During the work/wrap pass, using zapIdUsedOnceInfo, we zap the "used once" info
* on every binder (let binders, case binders, lambda binders)
* in both demands and in strictness signatures
* recursively

Why?
 * The simplifier may happen to transform code in a way that invalidates the
   data (see #11731 for an example).
 * It is not used in later passes, up to code generation.

At first it's hard to see how the simplifier might invalidate it (and
indeed for a while I thought it couldn't: #19482), but it's not quite
as simple as I thought.  Consider this:
  {-# STRICTNESS SIG <SP(M,A)> #-}
  f p = let v = case p of (a,b) -> a
        in p `seq` (v,v)

I think we'll give `f` the strictness signature `<SP(M,A)>`, where the
`M` says that we'll evaluate the first component of the pair at most
once.  Why?  Because the RHS of the thunk `v` is evaluated at most
once.

But now let's worker/wrapper f:
  {-# STRICTNESS SIG <M> #-}
  $wf p1 = let p2 = absentError "urk" in
           let p = (p1,p2) in
           let v = case p of (a,b) -> a
           in p `seq` (v,v)

where I've gotten the demand on `p1` by decomposing the P(M,A) argument demand.
This rapidly simplifies to
  {-# STRICTNESS SIG <M> #-}
  $wf p1 = let v = p1 in
           (v,v)

and thence to `(p1,p1)` by inlining the trivial let. Now the demand on `p1` should
not be at most once!!

Conclusion: used-once info is fragile to simplification, because of
the non-monotonic behaviour of let's, which turn used-many into
used-once.  So indeed we should zap this info in worker/wrapper.

Conclusion: kill it during worker/wrapper, using `zapUsedOnceInfo`.
Both the *demand signature* of the binder, and the *demand-info* of
the binder.  Moreover, do so recursively.

You might wonder: why do we generate used-once info if we then throw
it away.  The main reason is that we do a final run of the demand analyser,
immediately before CoreTidy, which is /not/ followed by worker/wrapper; it
is there only to generate used-once info for single-entry thunks.

Note [Don't eta expand in w/w]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A binding where the manifestArity of the RHS is less than idArity of
the binder means GHC.Core.Opt.Arity didn't eta expand that binding
When this happens, it does so for a reason (see Note [Arity invariants for bindings]
in GHC.Core.Opt.Arity) and we probably have a PAP, cast or trivial expression
as RHS.

Below is a historical account of what happened when w/w still did eta expansion.
Nowadays, it doesn't do that, but will simply w/w for the wrong arity, unleashing
a demand signature meant for e.g. 2 args to be unleashed for e.g. 1 arg
(manifest arity). That's at least as terrible as doing eta expansion, so don't
do it.
---
When worker/wrapper did eta expansion, it implictly eta expanded the binding to
idArity, overriding GHC.Core.Opt.Arity's decision. Other than playing fast and loose with
divergence, it's also broken for newtypes:

  f = (\xy.blah) |> co
    where
      co :: (Int -> Int -> Char) ~ T

Then idArity is 2 (despite the type T), and it can have a DmdSig based on a
threshold of 2. But we can't w/w it without a type error.

The situation is less grave for PAPs, but the implicit eta expansion caused a
compiler allocation regression in T15164, where huge recursive instance method
groups, mostly consisting of PAPs, got w/w'd. This caused great churn in the
simplifier, when simply waiting for the PAPs to inline arrived at the same
output program.

Note there is the worry here that such PAPs and trivial RHSs might not *always*
be inlined. That would lead to reboxing, because the analysis tacitly assumes
that we W/W'd for idArity and will propagate analysis information under that
assumption. So far, this doesn't seem to matter in practice.
See https://gitlab.haskell.org/ghc/ghc/merge_requests/312#note_192064.

Note [Inline pragma for certainlyWillInline]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Consider this (#19824 comment on 15 May 21):
  f _ (x,y) = ...big...
  v = ...big...
  g x = f v x + 1

So `f` will generate a worker/wrapper split; and `g` (since it is small)
will trigger the certainlyWillInline case of splitFun.  The danger is that
we end up with
  g {- StableUnfolding = \x -> f v x + 1 -}
    = ...blah...

Since (a) that unfolding for g is AlwaysActive
      (b) the unfolding for f's wrapper is ActiveAfterInitial
the call of f will never inline in g's stable unfolding, thereby
keeping `v` alive.

I thought of changing g's unfolding to be ActiveAfterInitial, but that
too is bad: it delays g's inlining into other modules, which makes fewer
specialisations happen. Example in perf/should_run/DeriveNull.

So I decided to live with the problem.  In fact v's RHS will be replaced
by LitRubbish (see Note [Drop absent bindings]) so there is no great harm.
-}


{- Note [Runtime index references in worker/wrapper]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Demand analysis may report an Id as absent even when a type or coercion
names it. Keep such a let binder's RHS. Both dropping the binding and
splitting the thunk can otherwise introduce an absent filler.

Keep a manifest argument when a later argument annotation, the result type,
or any annotation in the body names it. Also check the corresponding argument
of the stable template, which can use different Ids. Keep these arguments
unchanged in the worker unless they qualify for promotion to erased type
variables; see Note [Promoting dead retained indices to type variables] in
GHC.Core.Opt.WorkWrap.Utils. A vacuous absent retained argument that appears in
none of those annotations can be dropped safely without violating Core Lint.
Ordinary absent arguments can still be dropped and strict arguments can still
be unboxed.

Retained worker and wrapper unfoldings need the same scope discipline
as their RHSs. Ordinary SimpleOpt and ordinary occurrence analysis can
drop a local binder that is only used in an annotation.
-}

---------------------
splitFun :: WwOpts -> RecFlag -> Id -> CoreExpr -> UniqSM [(Id, CoreExpr)]
splitFun ww_opts is_rec fn_id rhs
  | Just (arg_vars, body) <- collectNValBinders_maybe ww_arity rhs
  = warnPprTrace (not (wrap_dmds `lengthIs` (arityInfo fn_info)))
                 "splitFun"
                 (ppr fn_id <+> (ppr wrap_dmds $$ ppr cpr)) $
    do { let res_ty = exprType body
             kept_args = retainedArgs arg_vars body res_ty
             (promote_args, self_rec_promote) =
               promotableRetainedArgs arg_vars body kept_args
         ; mb_stuff <- mkWwBodies ww_opts fn_id ww_arity arg_vars kept_args promote_args res_ty wrap_dmds cpr
       ; case mb_stuff of
            Nothing -> -- No useful wrapper; leave the binding alone
                       return [(fn_id, rhs)]

            Just stuff
              | let opt_wwd_rhs = mkLams arg_vars $
                                  optWwBody body
                  -- Run the simple optimiser on the WW'd body, to get rid of
                  -- junk. Keep all the original `arg_vars` binders though: this
                  -- might be a join point, and we don't want to lose the
                  -- one-shot annotations.  At least I think that's the reason
                  -- (honestly, I have forgottne), but doing it this way
                  -- certainly does no harm and is slightly more efficient.

              , Just stable_unf <- certainlyWillInline (wo_core_mode ww_opts) uf_opts fn_info opt_wwd_rhs
                -- We could make a w/w split, but in fact the RHS is small
                -- See Note [Don't w/w inline small non-loop-breaker things]

              , let id_w_unf = fn_id `setIdUnfolding` stable_unf
                -- See Note [Inline pragma for certainlyWillInline]
              ->  return [ (id_w_unf, rhs) ]

              | otherwise
              -> do { work_uniq <- getUniqueM
                    ; mkWWBindPair ww_opts fn_id fn_info arg_vars kept_args
                                   promote_args self_rec_promote body
                                   work_uniq div stuff } }

  | otherwise    -- See Note [Don't eta expand in w/w]
  = return [(fn_id, rhs)]

  where
    optWwBody
      | wo_core_mode ww_opts == RetainedCore = simpleOptNativeExpr
      | otherwise = simpleOptExpr (wo_simple_opts ww_opts)

    -- | Find the binders in 'arg_list' referenced in a later binder's type or
    -- multiplicity, in 'result_ty', or in any Core annotation of 'body_expr'.
    -- See Note [Runtime index references in worker/wrapper].
    usedInScopeAnnotations :: [Var] -> CoreExpr -> Type -> VarSet
    usedInScopeAnnotations arg_list body_expr result_ty =
      fst $ foldr step (emptyVarSet, init_used) arg_list
      where
        init_used = exprAnnotationFreeVars body_expr `unionVarSet` tyCoVarsOfType result_ty
        step v (kept, after_vars) =
          let kept'
                | isId v && v `elemVarSet` after_vars = extendVarSet kept v
                | otherwise                           = kept
              v_ann = tyCoVarsOfType (varType v) `unionVarSet`
                      maybe emptyVarSet tyCoVarsOfType (varMultMaybe v)
          in (kept', after_vars `unionVarSet` v_ann)

    retainedArgs args rhs_body res_ty
      | wo_core_mode ww_opts == RetainedCore
      = let rhs_kept = usedInScopeAnnotations args rhs_body res_ty
        in case realIdUnfolding fn_id of
             CoreUnfolding { uf_src = src, uf_tmpl = tmpl }
               | isStableSource src
               -> case collectNValBinders_maybe ww_arity tmpl of
                    Just (unf_args, unf_body)
                      | equalLength args unf_args
                      -> let unf_kept = usedInScopeAnnotations unf_args unf_body (exprType unf_body)
                             keep v u = v `elemVarSet` rhs_kept || u `elemVarSet` unf_kept
                         in mkVarSet [v | (v, u) <- zip args unf_args, keep v u]
                    _ -> let tmpl_has_term_ann =
                               anyVarSet isNonCoVarId
                                         (bindsAnnotationVars [NonRec (zapIdUnfolding fn_id) tmpl])
                         in if tmpl_has_term_ann
                            then mkVarSet [ v | v <- args
                                          , v `elemVarSet` rhs_kept
                                            || (isId v && (isNativeOpaqueValueId v
                                                           || isNativeClassDictionaryId v
                                                           || isCoVar v)) ]
                            else rhs_kept
             _ -> rhs_kept
      | otherwise = emptyVarSet

    -- | Select absent retained binders that can safely be promoted to erased
    -- type variables in the worker.
    -- See Note [Promoting dead retained indices to type variables] in
    -- GHC.Core.Opt.WorkWrap.Utils.
    promotableRetainedArgs args rhs_body kept_set
      | wo_core_mode ww_opts /= RetainedCore || isEmptyVarSet kept_set
        || null raw_cands
      = (emptyVarSet, False)
      | otherwise
      = let bad_rhs = unsupportedPromoteVars rhs_body
            (allow_self_rec, tmpl_ok) = case realIdUnfolding fn_id of
              CoreUnfolding { uf_src = src, uf_tmpl = tmpl }
                | isStableSource src ->
                    case collectNValBinders_maybe ww_arity tmpl of
                      Just (unf_args, unf_body)
                        | equalLength args unf_args
                        , and (zipWith (\a u -> isTyVar a == isTyVar u) args unf_args)
                        -> let unf_val_fvs = exprValueFreeIds unf_body
                               unf_bad = unsupportedPromoteVars unf_body
                               ok_map = mkVarSet
                                 [ v | (v, u) <- zip args unf_args
                                 , not (u `elemVarSet` unf_val_fvs)
                                 , not (u `elemVarSet` unf_bad) ]
                           in (False, (`elemVarSet` ok_map))
                      _ -> (False, const False)
              _ -> ( isRec is_rec
                     && not (isJoinId fn_id)
                     && null (ruleInfoRules (ruleInfo fn_info))
                   , const True )

            init_cands = mkVarSet [ v | v <- raw_cands
                                  , not (v `elemVarSet` bad_rhs)
                                  , tmpl_ok v ]
            body_val_fvs = exprValueFreeIds rhs_body
            kept_mask = map (`elemVarSet` kept_set) args

            no_unpromoted_id_in_kind cur v
              = not (anyVarSet (\x -> isId x && not (x `elemVarSet` cur))
                               (tyCoVarsOfType (varType v)))

            prune cur
              | isEmptyVarSet cur = emptyVarSet
              | otherwise =
                  let prom_mask = map (`elemVarSet` cur) args
                      ok v = no_unpromoted_id_in_kind cur v
                             && if allow_self_rec
                                then onlyInPromotedSelfCalls fn_id args prom_mask kept_mask rhs_body v
                                else not (v `elemVarSet` body_val_fvs)
                      next = filterVarSet ok cur
                  in if sizeVarSet next == sizeVarSet cur then next else prune next

            promoted = prune init_cands
            needs_self_rewrite = allow_self_rec && anyVarSet (`elemVarSet` body_val_fvs) promoted
        in (promoted, needs_self_rewrite)
      where
        raw_cands = filter is_promotable_bndr args
        is_promotable_bndr v
          = isId v
            && v `elemVarSet` kept_set
            && isAbsDmd (idDemandInfo v)
            && isManyTy (idMult v)
            && isNativeOpaqueValueId v
            && not (isNativeIndexFunctionId v)
            && not (isNativeDepFunctionId v)
            && not (isNativeClassDictionaryId v)
            && not (isPredTy (varType v))
            && not (isAnySizeKind (varType v))

    uf_opts  = so_uf_opts (wo_simple_opts ww_opts)
    fn_info  = idInfo fn_id
    ww_arity = workWrapArity fn_id rhs
      -- workWrapArity: see (4) in Note [Worker/wrapper arity and join points] in DmdAnal

    (wrap_dmds, div) = splitDmdSig (dmdSigInfo fn_info)

    cpr_ty = cprSigType (cprSigInfo fn_info)
    -- Arity of the CPR sig should match idArity when it's not a join point.
    -- See Note [Arity trimming for CPR signatures] in GHC.Core.Opt.CprAnal
    cpr = assertPpr (isJoinId fn_id || cpr_ty == topCprType || ct_arty cpr_ty == arityInfo fn_info)
                    (ppr fn_id <> colon <+> text "ct_arty:" <+> int (ct_arty cpr_ty)
                      <+> text "arityInfo:" <+> ppr (arityInfo fn_info)) $
          ct_cpr cpr_ty

mkWWBindPair :: WwOpts -> Id -> IdInfo
             -> [Var] -> VarSet -> VarSet -> Bool -> CoreExpr -> Unique -> Divergence
             -> ([Demand], JoinArity, Type, Id -> CoreExpr, Expr CoreBndr -> CoreExpr, Maybe PromotedPruneInfo)
             -> UniqSM [(Id, CoreExpr)]
mkWWBindPair ww_opts fn_id fn_info fn_args kept_args promote_args self_rec_promote
             fn_body work_uniq div
             (work_demands, join_arity, work_ty, wrap_fn, work_fn, mb_prune)
  = do { let (work_id, wrap_id, wrap_rhs) =
               mk_pair work_demands join_arity work_ty wrap_fn work_fn
       ; fn_body' <-
           if self_rec_promote
           then rewriteSelfCalls fn_id fn_args promote_mask kept_mask wrap_rhs fn_body
           else return fn_body
       ; case mb_prune of
           Nothing ->
             return [(work_id, work_fn (mkLams fn_args fn_body')), (wrap_id, wrap_rhs)]
           Just ppi -> do
             let fold_body e = case ppi_cpr_plan ppi of
                   Just plan -> foldCprUnpackPlan plan e
                   Nothing   -> return e
             work_body_0 <- fold_body (ppi_call_rhs ppi (mkLams fn_args fn_body'))
             mb_tmpl_0 <- case fn_unfolding of
               CoreUnfolding { uf_src = src, uf_tmpl = tmpl }
                 | isStableSource src -> Just <$> fold_body (ppi_call_rhs ppi tmpl)
               _ -> return Nothing
             let prom_tvs = ppi_prom_tvs ppi
                 (outside_fvs, slot_deps)
                   | self_rec_promote
                   = collectWorkBodyDeps work_id (ppi_work_args ppi) prom_tvs work_body_0
                   | otherwise
                   = (exprFreeVars work_body_0 `intersectVarSet` prom_tvs, [])
                 non_prom_fvs = unionVarSets
                   [ tyCoVarsOfType (varType v)
                     `unionVarSet` maybe emptyVarSet tyCoVarsOfType (varMultMaybe v)
                   | v <- ppi_work_args ppi
                   , not (v `elemVarSet` prom_tvs) ]
                 tmpl_fvs = maybe emptyVarSet exprFreeVars mb_tmpl_0
                 seed = (outside_fvs
                         `unionVarSet` tyCoVarsOfType (ppi_work_res_ty ppi)
                         `unionVarSet` non_prom_fvs
                         `unionVarSet` tmpl_fvs)
                        `intersectVarSet` prom_tvs
                 prom_tv_list = [v | v <- ppi_work_args ppi, v `elemVarSet` prom_tvs]
                 live_prom_tvs = closePromotedLiveness prom_tvs prom_tv_list seed slot_deps
                 dropped = prom_tvs `minusVarSet` live_prom_tvs
             if isEmptyVarSet dropped
               then return [(work_id, work_fn (mkLams fn_args fn_body')), (wrap_id, wrap_rhs)]
               else do
                 let (w_dmds', w_ja', w_ty', w_wrap_fn', w_lam_args', w_seq_flds')
                       = ppi_rebuild ppi dropped
                     w_unf_fn' tmpl = case mb_tmpl_0 of
                       Just tmpl_0 -> mkLams w_lam_args' (w_seq_flds' tmpl_0)
                       Nothing     -> work_fn tmpl
                     (work_id', wrap_id', wrap_rhs')
                       = mk_pair w_dmds' w_ja' w_ty' w_wrap_fn' w_unf_fn'
                 final_work_body <-
                   if self_rec_promote
                     then do
                       fn_body_pruned <-
                         rewriteSelfCalls fn_id fn_args promote_mask kept_mask wrap_rhs' fn_body
                       fold_body (ppi_call_rhs ppi (mkLams fn_args fn_body_pruned))
                     else return work_body_0
                 let leaked_body = exprFreeVars final_work_body `intersectVarSet` dropped
                     leaked_tmpl = maybe emptyVarSet ((`intersectVarSet` dropped) . exprFreeVars) mb_tmpl_0
                 if isEmptyVarSet leaked_body && isEmptyVarSet leaked_tmpl
                   then return
                          [ (work_id', mkLams w_lam_args' (w_seq_flds' final_work_body))
                          , (wrap_id', wrap_rhs') ]
                   else return [(work_id, work_fn (mkLams fn_args fn_body')), (wrap_id, wrap_rhs)]
       }
     -- Worker first, because wrapper mentions it
  where
    promote_mask = map (`elemVarSet` promote_args) fn_args
    kept_mask    = map (`elemVarSet` kept_args) fn_args

    arity = arityInfo fn_info
            -- The arity is set by the simplifier using exprEtaExpandArity
            -- So it may be more than the number of top-level-visible lambdas

    simpl_opts = wo_simple_opts ww_opts

    work_act = case fn_inline_spec of  -- See Note [Worker activation]
                   NoInline -> inl_act fn_inl_prag
                   _        -> inl_act wrap_prag

    srcTxt = SourceText $ fsLit "{-# INLINE"
    work_prag = InlinePragma { inl_ext = XInlinePragmaGhc srcTxt AnySaturation
                             , inl_inline = fn_inline_spec
                             , inl_act    = work_act
                             , inl_rule   = FunLike }
      -- inl_inline: copy from fn_id; see Note [Worker/wrapper for INLINABLE functions]
      -- inl_act:    see Note [Worker activation]
      -- inl_rule:   it does not make sense for workers to be constructorlike.

    -- See Note [Demand on the worker]
    single_call = saturatedByOneShots arity (demandInfo fn_info)

    wrap_prag = mkStrWrapperInlinePrag fn_inl_prag fn_rules
    wrap_src | isRetainedUserUnfolding fn_unfolding = RetainedUserSrc
             | otherwise                           = StableSystemSrc
      -- The wrapper can introduce a call to a marked worker. Select the
      -- retained pipeline before either template can enter the caller.

    mk_pair w_dmds w_join_arity w_ty w_wrap_fn w_work_unf_fn =
      let w_arity = length w_dmds
          w_join  | isJoinId fn_id = JoinPoint w_join_arity
                  | otherwise      = NotJoinPoint
            -- worker is join point iff wrapper is join point
            -- (see Note [Don't w/w join points for CPR])
          w_dmd   | single_call = mkWorkerDemand w_arity
                  | otherwise   = topDmd
          w_id    = setCbvCandidate $
                    mkWorkerId work_uniq fn_id w_ty
                      `setIdOccInfo` occInfo fn_info
                              -- Copy over occurrence info from parent
                              -- Notably whether it's a loop breaker
                              -- Doesn't matter much, since we will simplify next, but
                              -- seems right-er to do so

                      `setInlinePragma` work_prag

                      `setIdUnfolding` mkWorkerUnfolding (wo_core_mode ww_opts) simpl_opts w_work_unf_fn fn_unfolding
                              -- See Note [Worker/wrapper for INLINABLE functions]

                      `setIdDmdSig` mkClosedDmdSig w_dmds div
                              -- Even though we may not be at top level,
                              -- it's ok to give it an empty DmdEnv

                      `setIdCprSig` topCprSig

                      `setIdDemandInfo` w_dmd

                      `setIdArity` w_arity
                              -- Set the arity so that the Core Lint check that the
                              -- arity is consistent with the demand type goes
                              -- through

                      `asJoinId_maybe` w_join
          wr_rhs  = w_wrap_fn w_id
          wr_unf  = mkWrapperUnfolding (wo_core_mode ww_opts) simpl_opts wrap_src wr_rhs arity
          wr_id   = fn_id `setIdUnfolding`  wr_unf
                          `setInlinePragma` wrap_prag
                          `setIdOccInfo`    noOccInfo
                            -- Zap any loop-breaker-ness, to avoid bleating from Lint
                            -- about a loop breaker with an INLINE rule
      in (w_id, wr_id, wr_rhs)

    fn_inl_prag     = inlinePragInfo fn_info
    fn_inline_spec  = inl_inline fn_inl_prag
    fn_unfolding    = realUnfoldingInfo fn_info
    fn_rules        = ruleInfoRules (ruleInfo fn_info)

-- | Compute the least subset of @prom_tvs@ that must remain in the worker
-- telescope given initial uses @seed@ and recursive promoted-slot dependencies.
-- See Note [Promoting dead retained indices to type variables] in
-- GHC.Core.Opt.WorkWrap.Utils.
closePromotedLiveness :: VarSet -> [TyVar] -> VarSet -> [(TyVar, VarSet)] -> VarSet
closePromotedLiveness prom_tvs prom_tv_list seed slot_deps = go seed
  where
    kind_deps = mkVarEnv
      [ (tv, tyCoVarsOfType (varType tv) `intersectVarSet` prom_tvs)
      | tv <- prom_tv_list ]
    slot_dep_env = foldl' (\env (tv, ds) -> extendVarEnv_C unionVarSet env tv ds)
                          emptyVarEnv slot_deps
    go cur =
      let extra = unionVarSets
            [ lookupWithDefaultVarEnv kind_deps emptyVarSet tv
              `unionVarSet` lookupWithDefaultVarEnv slot_dep_env emptyVarSet tv
            | tv <- prom_tv_list
            , tv `elemVarSet` cur ]
          next = cur `unionVarSet` extra
      in if sizeVarSet next == sizeVarSet cur then cur else go next

-- | Collect free occurrences of @prom_tvs@ outside promoted argument slots of
-- saturated self-calls to @work_id@, together with per-slot dependencies
-- @(slot_tv, arg_prom_fvs)@.
collectWorkBodyDeps
  :: Id -> [Var] -> VarSet -> CoreExpr -> (VarSet, [(TyVar, VarSet)])
collectWorkBodyDeps work_id work_args prom_tvs = go
  where
    n_work_args   = length work_args
    prom_slot_tvs = [ if v `elemVarSet` prom_tvs then Just v else Nothing
                    | v <- work_args ]

    empty_res = (emptyVarSet, [])
    combine (f1, d1) (f2, d2) = (f1 `unionVarSet` f2, d1 ++ d2)
    combines = foldl' combine empty_res

    ty_prom ty = tyCoVarsOfType ty `intersectVarSet` prom_tvs
    co_prom co = tyCoVarsOfCo co `intersectVarSet` prom_tvs
    bndr_prom b =
      ty_prom (varType b)
      `unionVarSet` maybe emptyVarSet ty_prom (varMultMaybe b)
    rule_unf_prom b
      | isId b    = bndrRuleAndUnfoldingVars b `intersectVarSet` prom_tvs
      | otherwise = emptyVarSet

    go e
      | (Var f, call_args) <- collectArgs e
      , f == work_id
      , length call_args >= n_work_args
      = let (sat_args, extra_args) = splitAt n_work_args call_args
            step (mb_tv, arg) = case (mb_tv, arg) of
              (Just tv, Type arg_ty) -> (emptyVarSet, [(tv, ty_prom arg_ty)])
              (Just _, _)            -> (prom_tvs, [])
              (Nothing, _)           -> go arg
        in combine (combines (map step (zip prom_slot_tvs sat_args)))
                   (combines (map go extra_args))

    go (Var v)
      | v == work_id = (prom_tvs, [])
      | otherwise    = empty_res
    go (Lit _)       = empty_res
    go (Type ty)     = (ty_prom ty, [])
    go (Coercion co) = (co_prom co, [])
    go (App f a)     = combine (go f) (go a)
    go (Lam b body)
      | b == work_id = (bndr_prom b `unionVarSet` (exprFreeVars body `intersectVarSet` prom_tvs), [])
      | otherwise    = combine (bndr_prom b, []) (go body)
    go (Let (NonRec b r) body) =
      let body_res
            | b == work_id = (exprFreeVars body `intersectVarSet` prom_tvs, [])
            | otherwise    = go body
      in combines [(bndr_prom b `unionVarSet` rule_unf_prom b, []), go r, body_res]
    go (Let (Rec prs) body)
      | any ((== work_id) . fst) prs =
          let fvs = unionVarSets
                [ bndr_prom b `unionVarSet` rule_unf_prom b
                  `unionVarSet` (exprFreeVars r `intersectVarSet` prom_tvs)
                | (b, r) <- prs ]
                `unionVarSet` (exprFreeVars body `intersectVarSet` prom_tvs)
          in (fvs, [])
      | otherwise =
          combine (combines [combine (bndr_prom b `unionVarSet` rule_unf_prom b, []) (go r)
                            | (b, r) <- prs])
                  (go body)
    go (Case s b ty alts) =
      let alt_res
            | b == work_id =
                (unionVarSets [ unionVarSets (map bndr_prom bs)
                                `unionVarSet` (exprFreeVars rhs `intersectVarSet` prom_tvs)
                              | Alt _ bs rhs <- alts ], [])
            | otherwise = combines (map go_alt alts)
      in combines [go s, (ty_prom ty `unionVarSet` bndr_prom b, []), alt_res]
    go (Cast e co) = combine (go e) (co_prom co, [])
    go (Tick _ e)  = go e
    go (Pack s w p) = combine (ty_prom s `unionVarSet` ty_prom w, []) (go p)
    go (Unpack w p pkg body) =
      let body_res
            | p == work_id = (exprFreeVars body `intersectVarSet` prom_tvs, [])
            | otherwise    = go body
      in combines [go pkg, (bndr_prom w `unionVarSet` bndr_prom p, []), body_res]

    go_alt (Alt _ bs rhs)
      | work_id `elem` bs =
          (unionVarSets (map bndr_prom bs)
           `unionVarSet` (exprFreeVars rhs `intersectVarSet` prom_tvs), [])
      | otherwise =
          combine (unionVarSets (map bndr_prom bs), []) (go rhs)

-- | Free value-position 'Id's of an expression, ignoring 'Type' and 'Coercion'
-- annotations.
exprValueFreeIds :: CoreExpr -> VarSet
exprValueFreeIds = go
  where
    go (Var v)                   = if isId v && not (isCoVar v) then unitVarSet v else emptyVarSet
    go (Lit _)                   = emptyVarSet
    go (Type _)                  = emptyVarSet
    go (Coercion _)              = emptyVarSet
    go (App f a)                 = go f `unionVarSet` go a
    go (Lam b e)                 = go e `delVarSet` b
    go (Let (NonRec b r) e)      = go r `unionVarSet` (go e `delVarSet` b)
    go (Let (Rec prs) e)         = (unionVarSets (map (go . snd) prs) `unionVarSet` go e)
                                   `delVarSetList` map fst prs
    go (Case s b _ alts)         = go s `unionVarSet`
                                   (unionVarSets (map go_alt alts) `delVarSet` b)
    go (Cast e _)                = go e
    go (Tick _ e)                = go e
    go (Pack _ _ p)              = go p
    go (Unpack _ b pkg e)        = go pkg `unionVarSet` (go e `delVarSet` b)

    go_alt (Alt _ bs rhs)        = go rhs `delVarSetList` bs

-- | Collect variables referenced in local rules, debugger breakpoints, or
-- 'UnivCo' dependency lists where 'replaceTermVarInExpr' does not rewrite.
-- Track visited variables within the active lexical scope so shared CoVar and
-- kind DAGs stay linear without conflating wildCardKey or shadowed binders.
unsupportedPromoteVars :: CoreExpr -> VarSet
unsupportedPromoteVars expr0 = trd3 (go (emptyVarSet, emptyVarSet, emptyVarSet) expr0)
  where
    trd3 (_, _, bad) = bad

    add_bad (!sm, !unfs, !bad) vs = (sm, unfs, bad `unionVarSet` vs)

    with_scope bs f (sm0, unfs0, bad0) =
      let !sm_in = delVarSetList sm0 bs
          (!sm_out, _, !bad1) = f (sm_in, unfs0, bad0)
          !sm1 = foldl' (\acc b -> if b `elemVarSet` sm0
                                   then extendVarSet acc b
                                   else delVarSet acc b)
                        sm_out bs
      in (sm1, unfs0, bad1)

    go !st (Var _)              = st
    go !st (Lit _)              = st
    go !st (Type ty)            = ty_univ_deps st ty
    go !st (Coercion co)        = co_univ_deps st co
    go !st (App f a)            = go (go st f) a
    go !st (Lam b e)            = with_scope [b] (`go` e) (bndr_bad st b)
    go !st (Let (NonRec b r) e) = with_scope [b] (`go` e) (go (bndr_bad st b) r)
    go !st (Let (Rec prs) e)    =
      with_scope (map fst prs)
        (\s0 -> go (foldl' (\s (b, r) -> go (bndr_bad s b) r) s0 prs) e)
        st
    go !st (Case s b ty alts)   =
      let !st1 = ty_univ_deps (bndr_bad (go st s) b) ty
      in with_scope [b] (\s0 -> foldl' go_alt s0 alts) st1
    go !st (Cast e co)          = co_univ_deps (go st e) co
    go !st (Tick t e)           = go (tick_bad st t) e
    go !st (Pack s w p)         = go (ty_univ_deps (ty_univ_deps st s) w) p
    go !st (Unpack w b pkg e)   =
      let !st1 = go st pkg
      in with_scope [w]
           (\s1 -> with_scope [b] (`go` e) (bndr_bad s1 b))
           (bndr_bad st1 w)

    go_alt !st (Alt _ bs rhs)   = go_alt_bndrs bs st
      where
        go_alt_bndrs []       s = go s rhs
        go_alt_bndrs (b : r)  s = with_scope [b] (go_alt_bndrs r) (bndr_bad s b)

    var_meta !st@(sm, unfs, bad) v
      | v `hasKey` wildCardKey =
          let !st1 = ty_univ_deps st (varType v)
          in if isId v then ty_univ_deps st1 (idMult v) else st1
      | v `elemVarSet` sm = st
      | isId v && isGlobalId v = (extendVarSet sm v, unfs, bad)
      | isId v =
          let !st1 = (extendVarSet sm v, unfs, bad)
              !st2 = ty_univ_deps st1 (varType v)
          in ty_univ_deps st2 (idMult v)
      | otherwise =
          ty_univ_deps (extendVarSet sm v, unfs, bad) (varType v)

    bndr_bad !st@(_, unfs, _) b
      | isId b =
          let !st1 = add_bad st (idRuleVars b)
              !st2 = ty_univ_deps st1 (varType b)
              !st3 = ty_univ_deps st2 (idMult b)
          in if not (b `hasKey` wildCardKey) && b `elemVarSet` unfs
             then st3
             else let (!sm', _, !bad') = unf_bad_in b st3 (realIdUnfolding b)
                  in (sm', unfs, bad')
      | otherwise = ty_univ_deps st (varType b)

    unf_bad_in b (sm, unfs, bad) unf =
      let !unfs' = if b `hasKey` wildCardKey then unfs else extendVarSet unfs b
      in case unf of
           CoreUnfolding { uf_tmpl = tmpl } -> go (sm, unfs', bad) tmpl
           DFunUnfolding { df_bndrs = bs, df_args = args } ->
             with_scope bs (\s0 -> foldl' go s0 args)
               (foldl' bndr_bad (sm, unfs', bad) bs)
           _                                -> (sm, unfs', bad)

    tick_bad !st (Breakpoint _ _ ids) = add_bad st (mkVarSet ids)
    tick_bad !st _                    = st

    ty_univ_deps !st (TermVarTy v)       = var_meta st v
    ty_univ_deps !st (TermAppTy v a)     = ty_univ_deps (var_meta st v) a
    ty_univ_deps !st (ClassAppTy _ is d a k)
      = foldl' ty_univ_deps (ty_univ_deps (ty_univ_deps (ty_univ_deps st d) a) k) is
    ty_univ_deps !st (DepFunTy _ b body)
      = with_scope [b] (`ty_univ_deps` body) (ty_univ_deps (ty_univ_deps st (varType b)) (idMult b))
    ty_univ_deps !st (DepDictTy b body)
      = with_scope [b] (`ty_univ_deps` body) (ty_univ_deps st (varType b))
    ty_univ_deps !st (ExistsTy _ b body)
      = with_scope [b] (`ty_univ_deps` body) (ty_univ_deps st (varType b))
    ty_univ_deps !st (ForAllTy ma (Bndr b _) body)
      = with_scope [b] (`ty_univ_deps` body) (ty_univ_deps (ty_univ_deps st ma) (varType b))
    ty_univ_deps !st (FunTy _ ma w a r)
      = ty_univ_deps (ty_univ_deps (ty_univ_deps (ty_univ_deps st ma) w) a) r
    ty_univ_deps !st (AppTy f a)         = ty_univ_deps (ty_univ_deps st f) a
    ty_univ_deps !st (TyConApp _ ts)     = foldl' ty_univ_deps st ts
    ty_univ_deps !st (CastTy t c)        = co_univ_deps (ty_univ_deps st t) c
    ty_univ_deps !st (CoercionTy c)      = co_univ_deps st c
    ty_univ_deps !st (TyVarTy tv)        = var_meta st tv
    ty_univ_deps !st LitTy{}             = st

    mco_univ_deps !st MRefl   = st
    mco_univ_deps !st (MCo c) = co_univ_deps st c

    co_univ_deps !st (Refl t)              = ty_univ_deps st t
    co_univ_deps !st (GRefl _ t m)         = mco_univ_deps (ty_univ_deps st t) m
    co_univ_deps !st (TyConAppCo _ _ cs)   = foldl' co_univ_deps st cs
    co_univ_deps !st (AppCo c1 c2)         = co_univ_deps (co_univ_deps st c1) c2
    co_univ_deps !st (TermAppCo v c)       = co_univ_deps (var_meta st v) c
    co_univ_deps !st (ForAllCo { fco_tcv = b, fco_ma = ma, fco_kind = kc, fco_body = bc })
      = with_scope [b] (`co_univ_deps` bc)
          (mco_univ_deps (co_univ_deps (ty_univ_deps st (varType b)) ma) kc)
    co_univ_deps !st (DepFunCo _ _ b kc bc)
      = with_scope [b] (`co_univ_deps` bc)
          (mco_univ_deps (ty_univ_deps (ty_univ_deps st (varType b)) (idMult b)) kc)
    co_univ_deps !st (FunCo _ _ _ mc wc c1 c2)
      = co_univ_deps (co_univ_deps (co_univ_deps (co_univ_deps st mc) wc) c1) c2
    co_univ_deps !st (CoVarCo cv)          = var_meta st cv
    co_univ_deps !st (AxiomCo _ cs)        = foldl' co_univ_deps st cs
    co_univ_deps !st (UnivCo { uco_lty = t1, uco_rty = t2, uco_deps = ds })
      = add_bad (ty_univ_deps (ty_univ_deps st t1) t2)
                (tyCoVarsOfCos (univCoDepsCoercions ds))
    co_univ_deps !st (SymCo c)             = co_univ_deps st c
    co_univ_deps !st (TransCo c1 c2)       = co_univ_deps (co_univ_deps st c1) c2
    co_univ_deps !st (SelCo _ c)           = co_univ_deps st c
    co_univ_deps !st (LRCo _ c)            = co_univ_deps st c
    co_univ_deps !st (InstCo c1 c2)        = co_univ_deps (co_univ_deps st c1) c2
    co_univ_deps !st (KindCo c)            = co_univ_deps st c
    co_univ_deps !st (SubCo c)             = co_univ_deps st c
    co_univ_deps !st HoleCo{}              = st

-- | Check that @v@ occurs in value positions only inside promoted argument
-- slots of saturated self-calls to @fn_id@, and that every promoted slot has a
-- valid retained index expression.
onlyInPromotedSelfCalls
  :: Id -> [Var] -> [Bool] -> [Bool] -> CoreExpr -> Var -> Bool
onlyInPromotedSelfCalls fn_id arg_vars prom_mask kept_mask body v = go body
  where
    n_args = length arg_vars

    go e
      | (Var f, call_args) <- collectArgs e
      , f == fn_id
      , length call_args >= n_args
      = let (sat_args, extra_args) = splitAt n_args call_args
            check_arg (b, (True, _, arg_e)) =
              isId b
              && isJust (retainedArgIndex arg_e)
              && not (fn_id `elemVarSet` exprValueFreeIds arg_e)
            check_arg (b, (False, is_kept, arg_e)) =
              go arg_e && (not is_kept || valid_kept_arg b arg_e)
        in all check_arg (zip arg_vars (zip3 prom_mask kept_mask sat_args))
           && all go extra_args

    go (Var x)        = x /= v
    go (Lit _)        = True
    go (Type _)       = True
    go (Coercion _)   = True
    go (App f a)      = go f && go a
    go (Lam b e)
      | b == v        = True
      | b == fn_id    = not (v `elemVarSet` exprValueFreeIds e)
      | otherwise     = go e
    go (Let (NonRec b r) e)
      = go r && if b == v then True
                else if b == fn_id then not (v `elemVarSet` exprValueFreeIds e)
                else go e
    go (Let (Rec prs) e)
      | any ((== v) . fst) prs     = True
      | any ((== fn_id) . fst) prs = all (not . (v `elemVarSet`) . exprValueFreeIds . snd) prs
                                     && not (v `elemVarSet` exprValueFreeIds e)
      | otherwise                  = all (go . snd) prs && go e
    go (Case s b _ alts)
      = go s && all (go_alt b) alts
    go (Cast e _)     = go e
    go (Tick _ e)     = go e
    go (Pack _ _ p)   = go p
    go (Unpack _ b pkg e)
      = go pkg && if b == v then True
                  else if b == fn_id then not (v `elemVarSet` exprValueFreeIds e)
                  else go e

    go_alt cb (Alt _ bs rhs)
      | v == cb || v `elem` bs         = True
      | fn_id == cb || fn_id `elem` bs = not (v `elemVarSet` exprValueFreeIds rhs)
      | otherwise                      = go rhs

    valid_kept_arg b arg_e
      | isTyVar b = isTypeArg arg_e
      | isCoVar b = isCoArg arg_e
      | not (isManyTy (idMult b)) = False
      | fn_id `elemVarSet` exprValueFreeIds arg_e = False
      | isUnliftedType b_ty && not (exprOkForSpeculation arg_e) = False
      | is_dict_bndr
      = case termVar_maybe arg_e of
          Just w  -> isNativeClassDictionaryId w
          Nothing -> False
      | is_fn_bndr
      = isJust (nativeIndexFunctionArgIndex arg_e)
      | otherwise
      = isJust (retainedArgIndex arg_e)
      where
        b_ty = varType b
        is_dict_ty ty = case coreFullView ty of
          TyConApp tc _ -> isJust (tyConClass_maybe tc)
          _             -> False
        is_dict_bndr = isNativeClassDictionaryId b || is_dict_ty b_ty
        is_fn_bndr
          = isNativeIndexFunctionId b || isNativeDepFunctionId b
            || case coreFullView b_ty of
                 FunTy { ft_af = FTF_T_T }  -> True
                 DepFunTy DepFunVisible _ _ -> True
                 _                          -> False

-- | Rewrite saturated self-calls to @fn_id@ in its worker body to bypass the
-- wrapper and pass promoted arguments as types.
rewriteSelfCalls
  :: Id -> [Var] -> [Bool] -> [Bool] -> CoreExpr -> CoreExpr -> UniqSM CoreExpr
rewriteSelfCalls fn_id arg_vars prom_mask kept_mask wrap_rhs = go
  where
    n_args = length arg_vars

    go e
      | (Var f, call_args) <- collectArgs e
      , f == fn_id
      , length call_args >= n_args
      = do { let (sat_args, extra_args) = splitAt n_args call_args
           ; sat_args' <- zipWithM (\is_p a -> if is_p then return a else go a) prom_mask sat_args
           ; extra_args' <- mapM go extra_args
           ; fresh_wrap <- freshenWrapExpr wrap_rhs
           ; let peeled = peel_wrap (zip3 prom_mask kept_mask sat_args') fresh_wrap
           ; return (mkApps peeled extra_args') }

    go e@(Var _)             = return e
    go e@(Lit _)             = return e
    go e@(Type _)            = return e
    go e@(Coercion _)        = return e
    go (App f a)             = App <$> go f <*> go a
    go (Lam b e)
      | b == fn_id           = return (Lam b e)
      | otherwise            = Lam b <$> go e
    go (Let (NonRec b r) e)  = do
      r' <- go r
      e' <- if b == fn_id then return e else go e
      return (Let (NonRec b r') e')
    go (Let (Rec prs) e)
      | any ((== fn_id) . fst) prs = return (Let (Rec prs) e)
      | otherwise = do
          prs' <- mapM (\(b, r) -> (\r' -> (b, r')) <$> go r) prs
          Let (Rec prs') <$> go e
    go (Case s b ty alts) = do
      s' <- go s
      alts' <- if b == fn_id then return alts else mapM go_alt alts
      return (Case s' b ty alts')
    go (Cast e co)           = (`Cast` co) <$> go e
    go (Tick t e)            = Tick t <$> go e
    go (Pack s w p)          = Pack s w <$> go p
    go (Unpack w b pkg e)    = do
      pkg' <- go pkg
      e' <- if b == fn_id then return e else go e
      return (Unpack w b pkg' e')

    go_alt alt@(Alt con bs rhs)
      | fn_id `elem` bs = return alt
      | otherwise       = Alt con bs <$> go rhs

    peel_wrap [] body = body
    peel_wrap ((True, _, arg_e) : rest) (Lam b body)
      | Just idx <- retainedArgIndex arg_e
      = peel_wrap rest (replaceTermVarInExpr b idx body)
    peel_wrap ((False, is_kept, arg_e) : rest) (Lam b body)
      | Type ty <- arg_e, isTyVar b
      = let in_scope = mkInScopeSet (exprFreeVars body `unionVarSet` tyCoVarsOfType ty)
            sub = extendTvSubst (mkEmptySubst in_scope) b ty
        in peel_wrap rest (substExpr sub body)
      | Coercion co <- arg_e, isCoVar b
      = let in_scope = mkInScopeSet (exprFreeVars body `unionVarSet` tyCoVarsOfCo co)
            sub = extendCvSubst (mkEmptySubst in_scope) b co
        in peel_wrap rest (substExpr sub body)
      | Var v <- arg_e, isId b
      = let in_scope = mkInScopeSet (exprFreeVars body `unionVarSet` unitVarSet v
                                     `unionVarSet` tyCoVarsOfType (varType v)
                                     `unionVarSet` tyCoVarsOfType (idMult v))
            sub = extendIdSubst (mkEmptySubst in_scope) b (Var v)
        in peel_wrap rest (substExpr sub body)
      -- Substitute every kept retained argument directly into the peeled
      -- wrapper body instead of introducing a non-recursive let binding.
      -- A kept argument passed to the worker in a foreach slot appears in
      -- exprType body even when it does not appear in exprAnnotationFreeVars
      -- body, so let-binding it fails Core Lint with an escaping runtime index.
      -- Because mkWWstrPromoting routes every kept binder through keep_unsplit,
      -- it occurs at most once in value position and never under a lambda.
      | is_kept, isId b, not (isCoVar b)
      = let in_scope = mkInScopeSet (exprFreeVars body `unionVarSet` exprFreeVars arg_e)
            sub = extendIdSubst (mkEmptySubst in_scope) b arg_e
        in peel_wrap rest (substExpr sub body)
      | isId b
      = let body' = peel_wrap rest body
        in if not (isCoVar b)
              && isManyTy (idMult b)
              && (definitelyLiftedType (idType b) || exprOkForSpeculation arg_e)
              && not (b `elemVarSet` exprFreeVars body')
           then body'
           else bindNonRec b arg_e body'
    peel_wrap _ e
      = pprPanic "rewriteSelfCalls: wrapper lambda mismatch" (ppr e)

freshenWrapExpr :: CoreExpr -> UniqSM CoreExpr
freshenWrapExpr e0 = go (mkEmptySubst (mkInScopeSet (exprFreeVars e0))) e0
  where
    go sub (Var v)           = return (lookupIdSubst sub v)
    go _   e@(Lit _)         = return e
    go sub (Type ty)         = return (Type (substTy sub ty))
    go sub (Coercion co)     = return (Coercion (substCo sub co))
    go sub (App f a)         = App <$> go sub f <*> go sub a
    go sub (Lam b body)      = do (sub', b') <- cloneBndrM sub b
                                  Lam b' <$> go sub' body
    go sub (Let (NonRec b r) body) = do
      r' <- go sub r
      (sub', b') <- cloneBndrM sub b
      Let (NonRec b' r') <$> go sub' body
    go sub (Let (Rec prs) body) = do
      (sub', bs') <- cloneRecIdBndrsM sub (map fst prs)
      rs' <- mapM (go sub' . snd) prs
      Let (Rec (zip bs' rs')) <$> go sub' body
    go sub (Case s b ty alts) = do
      s' <- go sub s
      (sub', b') <- cloneBndrM sub b
      alts' <- mapM (go_alt sub') alts
      return (Case s' b' (substTy sub ty) alts')
    go sub (Cast e co)       = Cast <$> go sub e <*> pure (substCo sub co)
    go sub (Tick t e)        = Tick t <$> go sub e
    go sub (Pack s w p)      = Pack (substTy sub s) (substTy sub w) <$> go sub p
    go sub (Unpack w b p e)  = do
      p' <- go sub p
      (sub1, w') <- cloneBndrM sub w
      (sub2, b') <- cloneBndrM sub1 b
      Unpack w' b' p' <$> go sub2 e

    go_alt sub (Alt con bs rhs) = do
      (sub', bs') <- cloneBndrsM sub bs
      Alt con bs' <$> go sub' rhs

    cloneBndrM sub v = do
      u <- getUniqueM
      return (cloneBndr sub u v)

mkStrWrapperInlinePrag :: InlinePragma (GhcPass p) -> [CoreRule] -> InlinePragma GhcTc
mkStrWrapperInlinePrag (InlinePragma { inl_inline = fn_inl
                                     , inl_act    = fn_act
                                     , inl_rule   = rule_info }) rules
  = InlinePragma { inl_ext    = XInlinePragmaGhc srcTxt AnySaturation

                 , inl_inline = fn_inl
                      -- See Note [Worker/wrapper for INLINABLE functions]

                 , inl_act    = activeAfter wrapper_phase
                      -- See Note [Wrapper activation]

                 , inl_rule   = rule_info }  -- RuleMatchInfo is (and must be) unaffected
  where
    srcTxt = SourceText $ fsLit "{-# INLINE"
    -- See Note [Wrapper activation]
    wrapper_phase = foldr (latestPhase . get_rule_phase) earliest_inline_phase rules
    earliest_inline_phase = beginPhase fn_act `latestPhase` nextPhase InitialPhase
          -- latestPhase (nextPhase InitialPhase) is a temporary hack
          -- to inline no earlier than phase 2.  I got regressions in
          -- 'mate', due to changes in full laziness due to Note [Case
          -- MFEs], when I did earlier inlining.

    get_rule_phase :: CoreRule -> CompilerPhase
    -- The phase /after/ the rule is first active
    get_rule_phase rule = nextPhase (beginPhase (ruleActivation rule))

{- Note [Demand on the worker]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
If the original function is called once, according to its demand info, then
so is the worker. This is important so that the occurrence analyser can
attach OneShot annotations to the worker’s lambda binders.


Example:

  -- Original function
  f [Demand=<L,1*C(1,U)>] :: (a,a) -> a
  f = \p -> ...

  -- Wrapper
  f [Demand=<L,1*C(1,U)>] :: a -> a -> a
  f = \p -> case p of (a,b) -> $wf a b

  -- Worker
  $wf [Demand=<L,1*C(1,C(1,U))>] :: Int -> Int
  $wf = \a b -> ...

We need to check whether the original function is called once, with
sufficiently many arguments. This is done using saturatedByOneShots, which
takes the arity of the original function (resp. the wrapper) and the demand on
the original function.

The demand on the worker is then calculated using mkWorkerDemand, and always of
the form [Demand=<L,1*(C(1,...(C(1,U))))>]

Note [Thunk splitting]
~~~~~~~~~~~~~~~~~~~~~~
The worker/wrapper split mainly affects let-bound /functions/.  But we can also use
demand and CPR information to improve let-bound /thunks/.  Specifically:

* (A) Demand-led thunk splitting:
  If a thunk is demanded strictly, perhaps nestedly, we can turn it into a
  case, perhaps nestedly.  For example
       let x :: (Int, Int)
           {- Dmd = SP(S,L) -}
           x = rhs
       in body
   We would ultimately like to get
        case rhs of x { (a,b) ->
        case a of { I# a# ->
        body

   This is much better: no thunk for `rhs`; and known-data-con unfoldings for `x`
   and `a` inside `body`.

* (B) CPR-led thunk splitting:
  If a thunk has the (possibly-nested) CPR property /and/ is demanded strictly
  at top level, we can again generate a case
       let x :: (Int, Int)
           {- Dmd = S, Cpr = (_, I# _) -}
           x = rhs
       in body
   The CPR info says that if `x` is evaluated (which it is), it'll return a pair,
   whose second component can very cheaply be evaluated to a (I# b#).  We would
   like to end up with
        case rhs of x { (a,b) ->
        case b of { I# b# ->
        body
   which is good for the same reasons as before.  See (TS3) for an example.

Implementation
~~~~~~~~~~~~~~
The worker/wrapper pass does not generate these nested case expressions directly.
Instead it generates a regular let-binding but, since the binder is marked as
strict, any `case` expressions in the RHS will float out.  Specifically:

(TS1) For (A), `splitThunkStr` generates the binding
      let x! = case rhs of { (a,b) ->
               case a of { I# a# ->
               (I# a, b)
  Now when the Simplifier floats the `case` expressions out, we get
      case rhs of { (a,b) ->
      case a of { I# a# ->
      let x = (I# a, b)
      in body
  which is equivalent to the expression in (A) above.

  `splitThunkStr` also works on /absent/ thunks: see (TS6).

  Rather cleverly, `splitThunkStr` uses `mkWWstr_one`, the /existing/ function
  argument w/w splitting function, to do the unpacking.  This automatically
  deals with nested strictness.

(TS2) For (B), `splitThunkCpr` behaves exactly analogously, again
  using `mkWWcpr_one` to do the unpacking. It works only for /demanded/ thunks.

Wrinkles:

(TS3) Here's an example of (B), thunk-splitting based on CPR information.
  Suppose we have
        let x! = case e of { T -> Just e1; F -> Just e2 }
        in body
  If the Simplifier floats the `case` out, we get
      join j2 x = body
      in case e of { T -> j2 (Just e1); F -> j2 (Just e2) }
  which is not good (boxing).

  If we first do the thunk-splitting transformation, we get
        let x! = case (case e of { T -> Just e1; F -> Just e2 }) of
                   Just a -> Just a
        in body

  Now when the Simplifier floats we will get:
      join j a = let x = Just a in body
      in case e of { T -> j e1; F -> j e2 }
  which is much better (no boxing).   But see (TS9).

(TS4) We only do thunk-splitting for thunks that are non-recursive
  For recursive thunks, the Simplifier is unable to float `rhs` out of
  x's RHS, because `x` occurs freely in `rhs`, and will just change it
  back to the original definition.

(TS5) Notice that (B) CPR-led thunk splitting can be useful:
  * when multi-constructor data types are involved, so that the argument-unboxing
    mechanism (A) is impotent.  See the example in (TS3), which uses `Maybe`.
  * when the binder is only demanded head-strictly, but CPR has nested information.

  So (A) and (B) have complementary benefits.  We might do even better by
  /combining/ (A) and (B), but at the moment we try (A) first, and then try (B)
  if (A) is impotent.  Combining them would be more work.

(TS6) We can also exploit /absence/.  Consider
         let x {-# Dmd = A #-} = rhs
         in body
   Generally speaking `x` will be absent becuase it is passed to functions that
   don't use it, in which case worker/wrapper on those calls will make `x` unused.
   But suppose `x` is absent inside a /lazy/ argument:
         let f p = (fst p, 99) in
         let x = rhs in
         f (True, x)
   Here f's argument is lazy, but `x` is definitely absent, and we could replace
   `x` with an absent filler.  Using (TS1) would give us
         let x = absentError "urk" in ...
   which is great.

   So `splitThunkStr` works /regardless/ of the demand on `x`; whether it fires is
   determined only by the  `useful` flag returned by `mkWWstr_one`.

(TS7) Adopting (TS6) leads to one other complication: a top-level binder with
   an External Name (see Note [About the NameSorts]) can be  Absent.  If so,
   it must not be used as a local binder in the `Let` created by `splitThunkStr`.
   T19180 is a test case for this rather obscure situation.

   Solution: use `localiseId` to localise the binder for the `Let`.

(TS8) Consider out poster child test case for `splitThunkCpr`, in (TS3).
         x! = case e of { True -> Just 1; False -> Just 2 }
  But suppose we have `-fworker-wrapper-cbv` enabled (reminder: see
  Note [Worker/wrapper for strict arguments]).  Then alas `splitThunkStr`
  will fire, but it'll be a no-op in this case.  But since it fires, `splitThunkCpr`
  never gets a chance.

  Hacky but effective solution: switch off `wo_unlift_strict` locally in `splitThunkStr`.

(TS9) `splitThunkStr` implicitly relies on floating a case out of a strict binding.
  But if the thunk has a RULE or INLINE/NOINLINE pragma that won't happen; see
  (SB4) in Note [StrictBind] in GHC.Core.Opt.Simplify.Iteration.  So we test
  these things before applying thunk splitting.
-}

-- | splitThunkStr converts the *non-recursive* binding
--      x = e
-- into
--      x = let x = e in
--          case x of I# y -> I# y
-- See Note [Thunk splitting].
splitThunkStr :: WwOpts -> Var -> CoreExpr -> UniqSM (Maybe CoreExpr)
splitThunkStr ww_opts x rhs
  = -- NB: does not depend on x's demand being strict; it might be absent, see (TS6)
    do { let x' = localiseId x -- See (TS7)
             ww_opts' = ww_opts { wo_unlift_strict = False }  -- See (TS8)
       ; (useful, _transit_vars, wrap_fn, fn_arg) <- mkWWstr_one ww_opts' x' NotMarkedStrict
            -- Use mkWWstr_one: see (TS1) in Note [Thunk splitting]

       ; if useful
         then return (Just (Let (NonRec x' rhs) $
                            wrap_fn fn_arg))
         else return Nothing }

splitThunkCpr :: WwOpts -> Var -> CoreExpr -> UniqSM (Maybe CoreExpr)
-- See Note [Thunk splitting]
-- Given x* = rhs, where x* is used outermost-strictly, and x* has a (nested) CPR
-- property, say Just (Just _), return this new RHS:
--     let x' = rhs in
--     case x' of { Just p -> case p of { Just q ->   -- Unpacking code
--       Just (Just q) }}                             -- Repacking code
-- Works for multi-constructor data types, where splitThunkStr will fail
splitThunkCpr ww_opts x rhs
  | isStrUsedDmd (idDemandInfo x) -- See (TS2)
  = assertPpr (cprTypeArity cpr_type == 0) (ppr x) $   -- It's a thunk
    do { (useful, _transit_vars, rebuild_result, unpacker) <- mkWWcpr_one ww_opts x cpr
            -- Use mkWWcpr_one: see (TS2) in Note [Thunk splitting]
       ; if useful
         then return (Just (Let (NonRec x rhs) $
                            unpacker rebuild_result))
         else return Nothing }

  | otherwise
  = return Nothing
  where
    cpr_type :: CprType
    cpr_type = cprSigType (idCprSig x)
    cpr :: Cpr
    cpr = cprTypeCpr cpr_type

