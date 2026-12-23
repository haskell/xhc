{-# LANGUAGE TypeFamilies #-}

--
-- (c) The GRASP/AQUA Project, Glasgow University, 1993-1998
--

--------------------------------------------------------------
-- Converting Core to STG Syntax
--------------------------------------------------------------

-- And, as we have the info in hand, we may convert some lets to
-- let-no-escapes.

module GHC.CoreToStg
  ( CoreToStgOpts (..)
  , coreToStg
  , erasedTotalProofCon_maybe
  , isSaturatedZeroPayloadProofExpr
  , zeroPayloadProofConOfType
  ) where

import GHC.Prelude

import GHC.Core
import GHC.Core.FVs         ( exprFreeVars, exprsFreeVars, exprsFreeVarsList )
import GHC.Core.Termination ( isLogicalProofType )
import GHC.Core.Make        ( mkImpossibleExpr )
import GHC.Core.Utils
import GHC.Core.Opt.Arity   ( manifestArity )
import GHC.Core.Coercion        ( mkUnivCo )
import GHC.Core.Coercion.Axiom  ( Role (Nominal, Representational) )
import GHC.Core.Type
import GHC.Core.TyCo.FVs        ( anyFreeVarsOfType )
import GHC.Core.TyCo.Rep        ( Type (..), UnivCoProvenance (PluginProv), scaledThing )
import GHC.Core.Predicate   ( getEqPredTys_maybe, isCoVarType )
import GHC.Core.TyCon
import GHC.Core.DataCon

import GHC.Stg.Syntax
import GHC.Stg.Debug
import GHC.Stg.Make
import GHC.Stg.Utils (allowTopLevelConApp)

import GHC.Types.RepType
import GHC.Types.Var ( TerminationMode(LogicalMode), VarBndr (..), depFunTermMode, funTyTermMode, isCoVar, isInvisibleFunArg, isTyCoVar, isTyVar )
import GHC.Types.Id
import GHC.Types.Id.Info
import GHC.Types.Totality ( TotalityInfo (..), TotalityVerdict (..) )
import GHC.Types.CostCentre
import GHC.Types.Tickish
import GHC.Types.Var.Env
import GHC.Types.Var.Set ( VarSet, disjointVarSet, elemVarSet, emptyVarSet, extendVarSet, mkVarSet )
import GHC.Types.Name   ( isExternalName, isInternalName )
import GHC.Types.Basic  ( Arity, TypeOrConstraint(..) )
import GHC.Types.Literal
import GHC.Types.ForeignCall
import GHC.Types.IPE
import GHC.Types.Unique.Set ( UniqSet, addOneToUniqSet, elementOfUniqSet, emptyUniqSet )
import GHC.Types.Unique.Supply
import GHC.Types.Unique

import GHC.Unit.Module
import GHC.Platform        ( Platform )
import GHC.Platform.Ways

import GHC.Builtin.KnownKeys ( closeCoPrimIdKey, coerceSizePrimIdKey, delayPrimIdKey, forcePrimIdKey )
import GHC.Builtin.PrimOps
import GHC.Builtin.WiredIn.Ids ( coercionTokenId )
import GHC.Builtin.WiredIn.Size
  ( delayedTyCon
  , isSizeEvidenceId
  , isSizeEvidencePredTy
  , mkDelayedDataCon
  , mkDelayedTy
  , sizeTokenId
  )
import GHC.Builtin.WiredIn.Types ( anyTypeOfKind )
import GHC.Builtin.WiredIn.Prim
  ( charPrimTyCon, intPrimTyCon, int8PrimTyCon, int16PrimTyCon, int32PrimTyCon
  , int64PrimTyCon, wordPrimTyCon, word8PrimTyCon, word16PrimTyCon
  , word32PrimTyCon, word64PrimTyCon, floatPrimTyCon, doublePrimTyCon
  , proxyPrimTyCon )

import GHC.Utils.Outputable
import GHC.Utils.Monad
import GHC.Utils.Misc ( HasDebugCallStack, equalLength, lengthIs )
import GHC.Utils.Panic
import GHC.Data.FastString

import Control.Applicative ( (<|>) )
import Control.Monad (ap)
import Data.Maybe ( isJust, isNothing )

{- Note [Live vs free]
~~~~~~~~~~~~~~~~~~~~~~
The two are not the same. Liveness is an operational property rather
than a semantic one. A variable is live at a particular execution
point if it can be referred to directly again. In particular, a dead
variable's stack slot (if it has one):

          - should be stubbed to avoid space leaks, and
          - may be reused for something else.

There ought to be a better way to say this. Here are some examples:

        let v = [q] \[x] -> e
        in
        ...v...  (but no q's)

Just after the `in', v is live, but q is dead. If the whole of that
let expression was enclosed in a case expression, thus:

        case (let v = [q] \[x] -> e in ...v...) of
                alts[...q...]

(ie `alts' mention `q'), then `q' is live even after the `in'; because
we'll return later to the `alts' and need it.

Let-no-escapes make this a bit more interesting:

        let-no-escape v = [q] \ [x] -> e
        in
        ...v...

Here, `q' is still live at the `in', because `v' is represented not by
a closure but by the current stack state.  In other words, if `v' is
live then so is `q'. Furthermore, if `e' mentions an enclosing
let-no-escaped variable, then its free variables are also live if `v' is.

Note [What are these SRTs all about?]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Consider the Core program,

    fibs = go 1 1
      where go a b = let c = a + c
                     in c : go b c
    add x = map (\y -> x*y) fibs

In this case we have a CAF, 'fibs', which is quite large after evaluation and
has only one possible user, 'add'. Consequently, we want to ensure that when
all references to 'add' die we can garbage collect any bit of 'fibs' that we
have evaluated.

However, how do we know whether there are any references to 'fibs' still
around? Afterall, the only reference to it is buried in the code generated
for 'add'. The answer is that we record the CAFs referred to by a definition
in its info table, namely a part of it known as the Static Reference Table
(SRT).

Since SRTs are so common, we use a special compact encoding for them in: we
produce one table containing a list of CAFs in a module and then include a
bitmap in each info table describing which entries of this table the closure
references.

See also: commentary/rts/storage/gc/CAFs on the GHC Wiki.

Note [What is a non-escaping let]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

NB: Nowadays this is recognized by the occurrence analyser by turning a
"non-escaping let" into a join point. The following is then an operational
account of join points.

Consider:

    let x = fvs \ args -> e
    in
        if ... then x else
           if ... then x else ...

`x' is used twice (so we probably can't unfold it), but when it is
entered, the stack is deeper than it was when the definition of `x'
happened.  Specifically, if instead of allocating a closure for `x',
we saved all `x's fvs on the stack, and remembered the stack depth at
that moment, then whenever we enter `x' we can simply set the stack
pointer(s) to these remembered (compile-time-fixed) values, and jump
to the code for `x'.

All of this is provided x is:
  1. non-updatable;
  2. guaranteed to be entered before the stack retreats -- ie x is not
     buried in a heap-allocated closure, or passed as an argument to
     something;
  3. all the enters have exactly the right number of arguments,
     no more no less;
  4. all the enters are tail calls; that is, they return to the
     caller enclosing the definition of `x'.

Under these circumstances we say that `x' is non-escaping.

An example of when (4) does not hold:

    let x = ...
    in case x of ...alts...

Here, `x' is certainly entered only when the stack is deeper than when
`x' is defined, but here it must return to ...alts... So we can't just
adjust the stack down to `x''s recalled points, because that would lost
alts' context.

Things can get a little more complicated.  Consider:

    let y = ...
    in let x = fvs \ args -> ...y...
    in ...x...

Now, if `x' is used in a non-escaping way in ...x..., and `y' is used in a
non-escaping way in ...y..., then `y' is non-escaping.

`x' can even be recursive!  Eg:

    letrec x = [y] \ [v] -> if v then x True else ...
    in
        ...(x b)...

Note [Cost-centre initialization plan]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Previously `coreToStg` was initializing cost-centre stack fields as `noCCS`,
and the fields were then fixed by a separate pass `stgMassageForProfiling`.
We now initialize these correctly. The initialization works like this:

  - For non-top level bindings always use `currentCCS`.

  - For top-level bindings, check if the binding is a CAF

    - CAF:      If -fprof-cafs is enabled, create a new CAF just for this CAF
                and use it. Note that these new cost centres need to be
                collected to be able to generate cost centre initialization
                code, so `coreToTopStgRhs` now returns `CollectedCCs`.

                If -fprof-cafs is not enabled, use "all CAFs" cost centre.

    - Non-CAF:  Top-level (static) data is not counted in heap profiles; nor
                do we set CCCS from it; so we just slam in
                dontCareCostCentre.

Note [Coercion tokens]
~~~~~~~~~~~~~~~~~~~~~~
In coreToStgArgs, we drop type arguments completely, but we replace
coercions with a special coercionToken# placeholder. Why? Consider:

  f :: forall a. Int ~# Bool -> a
  f = /\a. \(co :: Int ~# Bool) -> error "impossible"

If we erased the coercion argument completely, we’d end up with just
f = error "impossible", but then f `seq` () would be ⊥!

This is an artificial example, but back in the day we *did* treat
coercion lambdas like type lambdas, and we had bug reports as a
result. So now we treat coercion lambdas like value lambdas, but we
treat coercions themselves as zero-width arguments — coercionToken#
has representation VoidRep — which gets the best of both worlds.

(For the gory details, see also the (unpublished) paper, “Practical
aspects of evidence-based compilation in System FC.”)

Note [Saturation of data constructors in STG]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
We guarantee that `StgConApp` is an exactly-saturated application of a data
constructor worker.

* If the data constructor is /under/-saturated we just fall through to build
  a `StgApp`.  Remember, data constructor workers have a regular top-level definition
  (injected by GHC.CoreToStg.AddImplicitBinds) so we can partially apply
  that function.

* If the data constructor is /over/-saturated, which can happen (see #23865) we again
  fall through to `StgApp`.  That will fail horribly at runtime (by applying data
  constructor to an argument) but it should be in dead code, and at least the compiler
  itself won't crash.  (We could inject an error-thunk instead.)

Note [Naked lambdas in coreToStgExpr]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Consider
  f x = case x of
           True  -> \y. y+x
           False -> blah
If `f` is not eta expanded (which would have happened in Prep if it was
going to happen at all, the code for f must allocate a closure for the
(\y. y+x).  So the STG code we want has

     True -> let pap = \y. y+x
             in pap

The Lam case of `coreToStgExpr` deals with adding this `StgLet`. It's the
main reason we need a unique supply in the monad.

Historical note: in the past, Prep guaranteed there would be no such naked
lambdas, so we didn't need a unique supply at all. But that proved too hard
in the end (see Note [Eta expansion and the CorePrep invariants]) so we
just deal with it here; it's very easy.
-}

-- --------------------------------------------------------------
-- Setting variable info: top-level, binds, RHSs
-- --------------------------------------------------------------


coreToStg :: CoreToStgOpts -> Module -> ModLocation
          -> CoreProgram
          -> IO ([StgTopBinding], InfoTableProvMap, CollectedCCs)
coreToStg opts this_mod ml pgm
  = do { us <- mkSplitUniqSupply StgTag
       ; let (_, (local_ccs, local_cc_stacks), pgm')
                = initCts opts us $
                  coreTopBindsToStg opts this_mod emptyCollectedCCs pgm

             -- See Note [Mapping Info Tables to Source Positions]
             (!pgm'', !denv)
               | opt_InfoTableMap
               = collectDebugInformation stgDebugOpts ml pgm'
               | otherwise = (pgm', emptyInfoTableProvMap)

             final_ccs
               | prof && opt_AutoSccsOnIndividualCafs
               = (local_ccs,local_cc_stacks)  -- don't need "all CAFs" CC
               | prof
               = (all_cafs_cc:local_ccs, all_cafs_ccs:local_cc_stacks)
               | otherwise
               = emptyCollectedCCs

      ; return (pgm'', denv, final_ccs) }
  where
    CoreToStgOpts { coreToStg_ways = ways
                  , coreToStg_AutoSccsOnIndividualCafs = opt_AutoSccsOnIndividualCafs
                  , coreToStg_InfoTableMap = opt_InfoTableMap
                  , coreToStg_stgDebugOpts = stgDebugOpts }
       = opts

    prof = hasWay ways WayProf
    (all_cafs_cc, all_cafs_ccs) = getAllCAFsCC this_mod

coreTopBindsToStg
    :: CoreToStgOpts
    -> Module
    -> CollectedCCs
    -> CoreProgram
    -> CtsM (IdEnv HowBound, CollectedCCs, [StgTopBinding])

coreTopBindsToStg _ _ ccs []
  = do { env <- getCtsEnv
       ; return (env, ccs, []) }

coreTopBindsToStg opts this_mod ccs (b:bs)
  | NonRec _ rhs <- b, isTyCoArg rhs
  = coreTopBindsToStg opts this_mod ccs bs
  | NonRec id rhs <- b
  , isSizeEvidencePredTy (idType id)
  , isPureSizeEvidenceExpr rhs
  = do { env <- getCtsEnv
       ; let env' = extendVarEnv env id (PayloadAlias sizeTokenId)
       ; setCtsEnv env' $ coreTopBindsToStg opts this_mod ccs bs }
  | NonRec id rhs <- b
  , isInternalName (idName id)
  , not (isExportedId id)
  , Just p <- unwrapTrivialAliasVar id rhs
  = do { p' <- resolvePayloadAlias p
       ; env <- getCtsEnv
       ; let env' = extendVarEnv env id (PayloadAlias p')
       ; setCtsEnv env' $ coreTopBindsToStg opts this_mod ccs bs }
  | otherwise
  = do { (env1, ccs1, b' ) <- coreTopBindToStg opts this_mod ccs b
       ; (env2, ccs2, bs') <- setCtsEnv env1 $
                              coreTopBindsToStg opts this_mod ccs1 bs
      ; return (env2, ccs2, b':bs') }

coreTopBindToStg
        :: CoreToStgOpts
        -> Module
        -> CollectedCCs
        -> CoreBind
        -> CtsM (IdEnv HowBound, CollectedCCs, StgTopBinding)

coreTopBindToStg _ _ ccs (NonRec id e)
  | Just str <- exprIsTickedString_maybe e
  -- top-level string literal
  -- See Note [Core top-level string literals] in GHC.Core
  = do { env <- getCtsEnv
       ; let env' = extendVarEnv env id how_bound
             how_bound = LetBound TopLet 0
       ; return (env', ccs, StgTopStringLit id str) }

coreTopBindToStg opts this_mod ccs (NonRec id rhs)
  = do { (ccs', (id', stg_rhs)) <- coreToTopStgRhs opts this_mod ccs (id,rhs)

       ; env <- getCtsEnv
       ; let env'      = extendVarEnv env id how_bound
             how_bound = LetBound TopLet $! manifestArity rhs
             bind      = StgTopLifted $ StgNonRec id' stg_rhs
       ; return (env', ccs', bind) }

coreTopBindToStg opts this_mod ccs (Rec pairs)
  = assert (not (null pairs)) $
    do { env <- getCtsEnv
       ; let extra_env' = [ (b, LetBound TopLet $! manifestArity rhs)
                          | (b, rhs) <- pairs ]
             env' = extendVarEnvList env extra_env'

       -- Generate StgTopBindings and CAF cost centres created for CAFs
       ; (ccs', stg_rhss) <- setCtsEnv env' $
                             mapAccumLM (coreToTopStgRhs opts this_mod) ccs pairs
       ; let bind = StgTopLifted $ StgRec stg_rhss

       ; return (env', ccs', bind) }

coreToTopStgRhs
        :: CoreToStgOpts
        -> Module
        -> CollectedCCs
        -> (Id,CoreExpr)
        -> CtsM (CollectedCCs, (Id, StgRhs))

coreToTopStgRhs opts this_mod ccs (bndr, rhs)
  = do { new_rhs <- coreToMkStgRhs bndr rhs

       ; let (stg_rhs, ccs') =
               mkTopStgRhs (allowTopLevelConApp (coreToStg_platform opts) (coreToStg_ExternalDynamicRefs opts))
                           (coreToStg_AutoSccsOnIndividualCafs opts)
                           this_mod ccs bndr new_rhs
             stg_arity =
               stgRhsArity stg_rhs

       ; pure (ccs', (bndr, assertPpr (arity_ok stg_arity) (mk_arity_msg stg_arity) stg_rhs)) }
  where
        -- It's vital that the arity on a top-level Id matches
        -- the arity of the generated STG binding, else an importing
        -- module will use the wrong calling convention
        --      (#2844 was an example where this happened)
        -- NB1: we can't move the assertion further out without
        --      blocking the "knot" tied in coreTopBindsToStg
        -- NB2: the arity check is only needed for Ids with External
        --      Names, because they are externally visible.  The CorePrep
        --      pass introduces "sat" things with Local Names and does
        --      not bother to set their Arity info, so don't fail for those
    arity_ok stg_arity
       | isExternalName (idName bndr) = id_arity == stg_arity
       | otherwise                    = True
    id_arity  = idArity bndr
    mk_arity_msg stg_arity
        = vcat [ppr bndr,
                text "Id arity:" <+> ppr id_arity,
                text "STG arity:" <+> ppr stg_arity]

-- ---------------------------------------------------------------------------
-- Expressions
-- ---------------------------------------------------------------------------

-- coreToStgExpr panics if the input expression is a value lambda. CorePrep
-- ensures that value lambdas only exist as the RHS of bindings, which we
-- handle with the function coreToMkStgRhs.

coreToStgExpr
        :: HasDebugCallStack => CoreExpr
        -> CtsM StgExpr

-- The second and third components can be derived in a simple bottom up pass, not
-- dependent on any decisions about which variables will be let-no-escaped or
-- not.  The first component, that is, the decorated expression, may then depend
-- on these components, but it in turn is not scrutinised as the basis for any
-- decisions.  Hence no black holes.

-- No bignum literal should be left by the time this is called.
-- CorePrep should have converted them all to a real core representation.
coreToStgExpr (Lit (LitNumber LitNumBigNat _))  = panic "coreToStgExpr: LitNumBigNat"
coreToStgExpr (Lit l)                           = return (StgLit l)
coreToStgExpr (Var v) = coreToStgApp v [] [] (idType v)
coreToStgExpr (Coercion _)
  -- See Note [Coercion tokens]
  = coreToStgApp coercionTokenId [] [] (idType coercionTokenId)

coreToStgExpr expr@(App _ _)
  = do { erase_proofs <- getEraseTotalProofs
       ; let res_ty                  = exprType expr
             (app_head, args, ticks) = myCollectArgs erase_proofs expr res_ty
       ; case app_head of
           Var f -> coreToStgApp f args ticks res_ty -- Regular application
           Lit l | isLitRubbish l  -- Discard arguments if head is LitRubbish
                                   -- Recompute representation, because in
                                   -- '(RUBBISH[rep] x) :: (T :: TYPE rep2)'
                                   -- rep might not be equal to rep2
                 -> return (StgLit $ LitRubbish TypeLike $ getRuntimeRep res_ty)

           _     -> pprPanic "coreToStgExpr - Invalid app head:" (ppr expr) }

coreToStgExpr expr@(Lam {})
  | null val_bndrs
  = coreToStgExpr body
  | otherwise
  = -- See Note [Naked lambdas in coreToStgExpr]
    do { body' <- extendVarEnvCts [ (a, LambdaBound) | a <- val_bndrs ] $
                  coreToStgExpr body
       ; uniq <- getCtsUnique
       ; let body_ty = exprType body
             fun_ty  = mkLamTypes val_bndrs body_ty
                       -- This type is a bit ill-formed but it doesn't matter
             rhs = StgRhsClosure noExtFieldSilent currentCCS
                                 ReEntrant val_bndrs body' body_ty
             tmp_fun = mkSysLocal (fsLit "pap") uniq ManyTy fun_ty
       ; return (StgLet noExtFieldSilent (StgNonRec tmp_fun rhs) $
                 StgApp tmp_fun []) }
  where
    (val_bndrs, body) = myCollectBinders NotJoinPoint expr

coreToStgExpr (Tick tick expr)
  = do
       !stg_tick <- coreToStgTickM (exprType expr) tick
       !expr2 <- coreToStgExpr expr
       return (StgTick stg_tick expr2)

coreToStgExpr (Pack _ _ payload) = coreToStgExpr payload

-- See Note [Erasing a lexical existential].
coreToStgExpr (Unpack _ payload package body)
  | isDeadBinder payload
  = coreToStgExpr body
  | Just p <- unwrapPackageVar package
  = do { p' <- resolvePayloadAlias p
       ; extendVarEnvCts [(payload, PayloadAlias p')] (coreToStgExpr body) }
  | isRubbishPackage package
  = do { let err = mkImpossibleExpr (idType payload) "coreToStgExpr: absent existential payload"
       ; rhs <- coreToStgRhs (payload, err)
       ; body' <- extendVarEnvCts [(payload, LetBound NestedLet 0)] (coreToStgExpr body)
       ; return (StgLet noExtFieldSilent (StgNonRec payload rhs) body') }
  | otherwise
  = do { rhs <- coreToStgRhs (payload, package)
       ; body' <- extendVarEnvCts [(payload, LetBound NestedLet 0)] (coreToStgExpr body)
       ; return (StgLet noExtFieldSilent (StgNonRec payload rhs) body') }
  where
    unwrapPackageVar (Var p)      = Just p
    unwrapPackageVar (Cast e _)   = unwrapPackageVar e
    unwrapPackageVar (Pack _ _ e) = unwrapPackageVar e
    unwrapPackageVar _            = Nothing

    isRubbishPackage (Lit l)    = isLitRubbish l
    isRubbishPackage (App f _)  = isRubbishPackage f
    isRubbishPackage (Cast e _) = isRubbishPackage e
    isRubbishPackage (Tick _ e) = isRubbishPackage e
    isRubbishPackage _          = False

coreToStgExpr (Cast expr _)
  = coreToStgExpr expr

-- Cases require a little more real work.
coreToStgExpr (Case scrut bndr _ alts)
  | null alts
  -- See Note [Empty case alternatives] in GHC.Core If the case
  -- alternatives are empty, the scrutinee must diverge or raise an
  -- exception, so we can just dive into it.
  --
  -- Of course this may seg-fault if the scrutinee *does* return.  A
  -- belt-and-braces approach would be to move this case into the
  -- code generator, and put a return point anyway that calls a
  -- runtime system error function.
  = coreToStgExpr scrut

  | Just rhs <- isUnsafeEqualityCase scrut bndr alts
  -- See (U2) in Note [Implementing unsafeCoerce] in base:Unsafe.Coerce
  = coreToStgExpr rhs

  | [Alt DEFAULT [] rhs] <- alts
  , isSizeEvidencePredTy (idType bndr)
  , isPureSizeEvidenceExpr scrut
  = extendVarEnvCts [(bndr, PayloadAlias sizeTokenId)] (coreToStgExpr rhs)

  | [alt@(Alt DEFAULT [cv] rhs)] <- alts
  , isNativeIndexAliasAlt alt
  , isCoVar cv
  , isSaturatedLiftedDataConApp bndr scrut
  -- A saturated algebraic DataConWorkId application is already WHNF; lower
  -- the erased index-alias case as a StgRhsCon let binding instead of StgCase
  -- so heap checks coalesce and StgCse can reuse an identical scrutinee.
  = coreToStgLet (NonRec bndr scrut) rhs

  | otherwise
  = do { erase_proofs <- getEraseTotalProofs
       ; case (if erase_proofs then isErasedTotalProofCase scrut bndr alts else Nothing) of
           Just rhs ->
             -- See Note [Erasing proven-total zero-payload proofs]
             coreToStgExpr rhs
           Nothing -> do
             { scrut2 <- coreToStgExpr scrut
             ; alts1 <- pruneKnownIndexAlts scrut bndr alts
             ; alts2 <- extendVarEnvCts [(bndr, LambdaBound)] (mapM vars_alt alts1)
             ; return (StgCase scrut2 bndr (mkStgAltType bndr alts) alts2) } }
  where
    vars_alt :: CoreAlt -> CtsM StgAlt
    vars_alt alt@(Alt con binders rhs)
      = let -- Core Lint checks the final virtual proof. Keep real fields.
            -- Keep ordinary coercion argument slots; see Note [Coercion tokens].
            binders'
              | isNativeIndexAliasAlt alt
              , [cv] <- binders
              , isCoVar cv
              -- See Note [Native index alias evidence] in GHC.Core.Lint.
              -- Mandatory native Core Lint checks this exact proof binder.
              = []
              | DataAlt dc <- con
              , Just (ordinary, cv) <- splitNativeIndexedDataAlt dc binders
              , isCoVar cv
              = filterStgBinders ordinary
              | DataAlt dc <- con
              , isNativeIndexDataAlt dc binders || isStrictRetainedRecordDataAlt dc binders
              , (fields, cvs) <- splitAt (dataConRepArity dc) binders
              , not (null cvs)
              , all isCoVar cvs
              = filterStgBinders fields
              | otherwise
              = filterStgBinders binders
        in
        extendVarEnvCts [(b, LambdaBound) | b <- binders'] $
        extendKnownConsCts binders $ do
        rhs2 <- coreToStgExpr rhs
        return $! GenStgAlt{ alt_con   = con
                           , alt_bndrs = binders'
                           , alt_rhs   = rhs2
                           }

coreToStgExpr (Let bind body) = coreToStgLet bind body
coreToStgExpr e               = pprPanic "coreToStgExpr" (ppr e)

mkStgAltType :: Id -> [CoreAlt] -> AltType
mkStgAltType bndr alts
  | isUnboxedTupleType bndr_ty || isUnboxedSumType bndr_ty
  = MultiValAlt (length prim_reps)  -- always use MultiValAlt for unboxed tuples

  | otherwise
  = case prim_reps of
      [rep] | isGcPtrRep rep ->
        case tyConAppTyCon_maybe (unwrapType bndr_ty) of
          Just tc
            | isAbstractTyCon tc -> look_for_better_tycon
            | isAlgTyCon tc      -> AlgAlt tc
            | otherwise          -> assertPpr (_is_poly_alt_tycon tc) (ppr tc) PolyAlt
          Nothing                -> PolyAlt
      [non_gcd] -> PrimAlt non_gcd
      not_unary -> MultiValAlt (length not_unary)
  where
   bndr_ty   = idType bndr
   prim_reps = typePrimRep bndr_ty

   _is_poly_alt_tycon tc
        =  isPrimTyCon tc   -- "Any" is lifted but primitive
        || isFamilyTyCon tc -- Type family; e.g. Any, or arising from strict
                            -- function application where argument has a
                            -- type-family type

   -- Sometimes, the TyCon is a AbstractTyCon which may not have any
   -- constructors inside it.  Then we may get a better TyCon by
   -- grabbing the one from a constructor alternative
   -- if one exists.
   look_for_better_tycon
        | ((Alt (DataAlt con) _ _) : _) <- data_alts =
                AlgAlt (dataConTyCon con)
        | otherwise =
                assert (null data_alts)
                PolyAlt
        where
                (data_alts, _deflt) = findDefault alts

-- ---------------------------------------------------------------------------
-- Applications
-- ---------------------------------------------------------------------------

coreToStgApp :: Id            -- Function
             -> [CoreArg]     -- Arguments
             -> [StgTickish]  -- From the application nodes
             -> Type          -- Type of the whole application
             -> CtsM StgExpr
coreToStgApp fun core_args app_ticks res_ty
  = do { f <- resolvePayloadAlias fun
       ; if isSizeEvidenceId f
         then return (foldr add_tick (StgApp sizeTokenId []) app_ticks)
         else case () of
           _ | f `hasKey` coerceSizePrimIdKey
             , Type _r : Type _a : Type _b : _ev : x : rest <- core_args
             -> if null rest
                  then do { stg_x <- coreToStgExpr x
                          ; return (foldr add_tick stg_x app_ticks) }
                  else do { (stg_xs, x_ticks, x_binds) <- coreToStgArgs [x]
                          ; (stg_rest, rest_ticks, rest_binds) <- coreToStgArgs rest
                          ; let app_expr = case stg_xs of
                                  [StgVarArg x'] -> StgApp x' stg_rest
                                  _              -> pprPanic "coreToStgApp: over-saturated coerceSize#" (ppr x)
                                all_ticks = app_ticks ++ x_ticks ++ rest_ticks
                          ; return (foldr (StgLet noExtFieldSilent)
                                          (foldr add_tick app_expr all_ticks)
                                          (x_binds ++ rest_binds)) }

             | f `hasKey` closeCoPrimIdKey
             , Type _c : x : rest <- core_args
             -> if null rest
                  then do { stg_x <- coreToStgExpr x
                          ; return (foldr add_tick stg_x app_ticks) }
                  else do { (stg_xs, x_ticks, x_binds) <- coreToStgArgs [x]
                          ; (stg_rest, rest_ticks, rest_binds) <- coreToStgArgs rest
                          ; let app_expr = case stg_xs of
                                  [StgVarArg x'] -> StgApp x' stg_rest
                                  _              -> pprPanic "coreToStgApp: over-saturated closeCo#" (ppr x)
                                all_ticks = app_ticks ++ x_ticks ++ rest_ticks
                          ; return (foldr (StgLet noExtFieldSilent)
                                          (foldr add_tick app_expr all_ticks)
                                          (x_binds ++ rest_binds)) }

             | f `hasKey` delayPrimIdKey
             , [Type _k, Type _i, Type _f, g] <- core_args
             -> do { (stg_gs, g_ticks, g_binds) <- coreToStgArgs [g]
                   ; uniq <- getCtsUnique
                   ; let thunk_ty   = anyTypeOfKind liftedTypeKind
                         thunk      = mkSysLocal (fsLit "delayed") uniq ManyTy thunk_ty
                         thunk_body = case stg_gs of
                           [StgVarArg g'] -> StgApp g' [StgVarArg sizeTokenId]
                           _              -> pprPanic "coreToStgApp: delay#" (ppr g)
                         thunk_rhs  = StgRhsClosure noExtFieldSilent currentCCS Updatable [] thunk_body thunk_ty
                         con_app    = StgConApp mkDelayedDataCon NoNumber [StgVarArg thunk] []
                         all_ticks  = app_ticks ++ g_ticks
                         body_expr  = StgLet noExtFieldSilent (StgNonRec thunk thunk_rhs)
                                        (foldr add_tick con_app all_ticks)
                   ; return (foldr (StgLet noExtFieldSilent) body_expr g_binds) }

             | f `hasKey` forcePrimIdKey
             , Type k_ty : Type i_ty : Type j_ty : Type f_ty : _ev : d : rest <- core_args
             -> do { stg_d <- coreToStgExpr d
                   ; (stg_rest, rest_ticks, rest_binds) <- coreToStgArgs rest
                   ; u1 <- getCtsUnique
                   ; u2 <- getCtsUnique
                   ; let del_ty    = mkDelayedTy k_ty i_ty f_ty
                         thunk_ty  = mkAppTy f_ty j_ty
                         case_bndr = mkSysLocal (fsLit "delayed_val") u1 ManyTy del_ty
                         thunk     = mkSysLocal (fsLit "delayed_thunk") u2 ManyTy thunk_ty
                         alt       = GenStgAlt { alt_con   = DataAlt mkDelayedDataCon
                                               , alt_bndrs = [thunk]
                                               , alt_rhs   = StgApp thunk stg_rest }
                         case_expr = StgCase stg_d case_bndr (AlgAlt delayedTyCon) [alt]
                         all_ticks = app_ticks ++ rest_ticks
                   ; return (foldr (StgLet noExtFieldSilent)
                                   (foldr add_tick case_expr all_ticks)
                                   rest_binds) }

             | otherwise -> do { erase_proofs <- getEraseTotalProofs
                               ; case (if erase_proofs then erasedTotalProofCon_maybe (const False) f core_args res_ty else Nothing) of
                                   Just dc ->
                                     -- See Note [Erasing proven-total zero-payload proofs]
                                     let con_args = replicate (dataConRepArity dc) (StgVarArg coercionTokenId)
                                         app      = StgConApp dc NoNumber con_args []
                                     in app `seq` return (foldr add_tick app app_ticks)
                                   Nothing -> do
                                     { how_bound <- lookupVarCts f
                                     ; (stg_args, arg_ticks, arg_binds) <- coreToStgArgs core_args
                                     ; let app = mkStgApp f how_bound core_args stg_args res_ty
                                           all_ticks = app_ticks ++ arg_ticks

                                     -- Forcing these fixes a leak in the code generator,
                                     -- noticed while profiling for #4367
                                     ; app `seq` return (foldr (StgLet noExtFieldSilent) (foldr add_tick app all_ticks) arg_binds) } } }
  where
    add_tick !t !e = StgTick t e

mkStgApp :: Id -> HowBound -> [CoreArg] -> [StgArg] -> Type -> StgExpr
mkStgApp f how_bound core_args stg_args res_ty
  = case idDetails f of
      DataConWorkId dc
        | exactly_saturated  -- See Note [Saturation of data constructors in STG]
        -> if isUnboxedSumDataCon dc then
              StgConApp dc NoNumber stg_args (sumPrimReps core_args)
           else
              StgConApp dc NoNumber stg_args []

      -- Some primitive operator that might be implemented as a library call.
      -- As noted by Note [Eta expanding primops] in GHC.Builtin.PrimOps
      -- we require that primop applications be saturated.
      PrimOpId op _    -> -- assertPpr saturated (ppr f <+> ppr stg_args) $
                          StgOpApp (StgPrimOp op) stg_args res_ty

      -- A call to some primitive Cmm function.
      FCallId (CCall (CCallSpec
                            (StaticTarget ext lbl ForeignFunction) PrimCallConv _))
                            | TargetIsInThat unit <- staticTargetUnit ext
                       -> assert exactly_saturated $
                          StgOpApp (StgPrimCallOp (PrimCall lbl unit)) stg_args res_ty

      -- A regular foreign call.
      FCallId call     -> assert exactly_saturated $
                          StgOpApp (StgFCallOp call (idType f)) stg_args res_ty

      _other           -> StgApp f stg_args
  where
    -- Mostly, the arity info of a function is in the fn's IdInfo
    -- But new bindings introduced by CoreSat may not have no
    -- arity info; it would do us no good anyway.  For example:
    --      let f = \ab -> e in f
    -- No point in having correct arity info for f!
    -- Hence the hasArity stuff below.
    -- NB: f_arity is only consulted for LetBound things
    f_arity    = stgArity f how_bound
    n_val_args = length stg_args  -- StgArgs are all value arguments
    exactly_saturated  = f_arity == n_val_args


-- Given Core arguments to an unboxed sum datacon, return the 'PrimRep's
-- of every alternative. For example, in (#_|#) @LiftedRep @IntRep @Int @Int# 0
-- the arguments are [Type LiftedRep, Type IntRep, Type Int, Type Int#, 0]
-- and we return the list [[LiftedRep], [IntRep]].
-- See Note [Representations in StgConApp] in GHC.Stg.Unarise.
sumPrimReps :: [CoreArg] -> [[PrimRep]]
sumPrimReps (Type ty : args) | isRuntimeRepKindedTy ty
  = runtimeRepPrimRep (text "sumPrimReps") ty : sumPrimReps args
sumPrimReps _ = []
-- ---------------------------------------------------------------------------
-- Argument lists
-- This is the guy that turns applications into A-normal form
-- ---------------------------------------------------------------------------

getStgArgFromTrivialArg :: HasDebugCallStack => CoreArg -> StgArg
-- A (non-erased) trivial CoreArg corresponds to an atomic StgArg.
-- CoreArgs may not immediately look trivial, e.g., `case e of {}` or
-- `case unsafeequalityProof of UnsafeRefl -> e` might intervene.
-- Good thing we can just call `trivial_expr_fold` here.
getStgArgFromTrivialArg e = go e
  where
    go (Pack _ _ p)                       = go p
    go (Cast p _)                         = go p
    go (Tick t p) | not (tickishIsCode t) = go p
    go p                                  = trivial_expr_fold StgVarArg StgLitArg panic panic p
    panic = pprPanic "getStgArgFromTrivialArg" (ppr e)

coreToStgArgs :: [CoreArg] -> CtsM ([StgArg], [StgTickish], [StgBinding])
coreToStgArgs []
  = return ([], [], [])

coreToStgArgs (Pack _ _ payload : args) = coreToStgArgs (payload : args)

coreToStgArgs (Type _ : args) = coreToStgArgs args

coreToStgArgs (Coercion _ : args) -- Coercion argument; See Note [Coercion tokens]
  = do { (args', ts, binds) <- coreToStgArgs args
       ; return (StgVarArg coercionTokenId : args', ts, binds) }

coreToStgArgs (arg : args)
  | is_size_ev_arg arg
  = do { (args', ts, binds) <- coreToStgArgs args
       ; return (StgVarArg sizeTokenId : args', ts, binds) }
  where
    is_size_ev_arg (Lit {}) = False
    is_size_ev_arg (Var v)  = isSizeEvidencePredTy (idType v)
    is_size_ev_arg e        = isSizeEvidencePredTy (exprType e) && isPureSizeEvidenceExpr e

-- See Note [Naming computed retained arguments at erasure] in GHC.CoreToStg.Prep.
coreToStgArgs (call : args)
  | Just {} <- if exprIsTrivial call
               then nativeComputedIndex (stripTicksTopE (not . tickishIsCode) call)
               else nativeDeferredArgIndex call
  = do { uniq <- getCtsUnique
       ; let thunk = mkSysLocal (fsLit "retained_arg") uniq ManyTy (exprType call)
       ; call' <- nameComputedOperands call
       ; rhs <- coreToStgRhs (thunk, call')
       ; (args', ts, binds) <- coreToStgArgs args
       ; return (StgVarArg thunk : args', ts, StgNonRec thunk rhs : binds) }

coreToStgArgs (arg : args) = do         -- Non-type argument
    (stg_args, ticks, binds) <- coreToStgArgs args
    -- We know that `arg` must be trivial, but it may contain Ticks.
    -- Example from test case `decodeMyStack`:
    --   $ @... ((src<decodeMyStack.hs:18:26-28> Data.Tuple.snd) @Int @[..])
    -- Note that unfortunately the Tick is not at the top.
    -- So we'll traverse the expression twice:
    --   * Once with `stripTicksT` (which collects *all* ticks from the expression)
    --   * and another time with `getStgArgFromTrivialArg`.
    -- Since the argument is trivial, the only place the Tick can occur is
    -- somehow wrapping a variable (give or take type args, as above).
    platform <- getPlatform
    arg' <- case getStgArgFromTrivialArg arg of
              StgVarArg var -> StgVarArg <$> resolvePayloadAlias var
              literal -> pure literal
    let arg_ty = exprType arg
        ticks' = map (coreToStgTick arg_ty) (stripTicksT (not . tickishIsCode) arg)
        arg_rep = typePrimRep arg_ty
        stg_arg_rep = stgArgRep arg'
        bad_args = not (primRepsCompatible platform arg_rep stg_arg_rep)

    -- Yikes!  This assert FAILS in tests T13658, T14779b
    -- It has been so for ages, but without the "() <-" it was lazily dropped
    -- Hence commenting it out: see #27132
    --    massertPpr (length ticks' <= 1) (text "More than one Tick in trivial arg:" <+> ppr arg)

    () <- warnPprTraceM bad_args
            "Dangerous-looking argument. Probable cause: bad unsafeCoerce#" (ppr arg)

    return (arg' : stg_args, ticks' ++ ticks, binds)

-- | Name each non-atomic operand inside its enclosing computation thunk.
-- See Note [Naming computed retained arguments at erasure] in GHC.CoreToStg.Prep.
nameComputedOperands :: CoreExpr -> CtsM CoreExpr
nameComputedOperands (Tick tick body) = Tick tick <$> nameComputedOperands body
nameComputedOperands (Cast body co) = (`Cast` co) <$> nameComputedOperands body
nameComputedOperands call = do
    let (fun, args) = collectArgs call
    (rev_binds, atoms) <- mapAccumLM name_operand [] args
    if null rev_binds
      then return call
      else do
        let app     = mkApps fun atoms
            app_ty  = exprType app
            call_ty = exprType call
            bndrs   = bindersOfBinds rev_binds
            -- A DepFunTy call can mention a newly named operand in app_ty.
            -- CoreToStg erases Cast, so cast back to call_ty to keep exprType
            -- closed over the outer Let binders.
            body | any (\b -> anyFreeVarsOfType (== b) app_ty) bndrs
                 = Cast app (mkUnivCo (PluginProv "CoreToStg") [] Representational app_ty call_ty)
                 | otherwise = app
        return (mkLets (reverse rev_binds) body)
  where
    name_operand binds arg
      | exprIsTrivial arg = return (binds, arg)
      | otherwise = do
          rhs <- nameComputedOperands arg
          uniq <- getCtsUnique
          let cell = mkSysLocal (fsLit "retained_operand") uniq ManyTy (exprType arg)
          return (NonRec cell rhs : binds, Var cell)

coreToStgTick :: Type -- type of the ticked expression
              -> CoreTickish
              -> StgTickish
coreToStgTick _ty (HpcTick m i)           = HpcTick m i
coreToStgTick _ty (SourceNote span nm)    = SourceNote span nm
coreToStgTick _ty (ProfNote cc cnt scope) = ProfNote cc cnt scope
coreToStgTick !ty (Breakpoint _ bid fvs)  = Breakpoint ty bid fvs

coreToStgTickM :: Type -> CoreTickish -> CtsM StgTickish
coreToStgTickM !ty (Breakpoint _ bid fvs) = Breakpoint ty bid <$> mapM resolvePayloadAlias fvs
coreToStgTickM !ty tick                   = pure (coreToStgTick ty tick)

-- ---------------------------------------------------------------------------
-- The magic for lets:
-- ---------------------------------------------------------------------------

coreToStgLet
         :: CoreBind     -- bindings
         -> CoreExpr     -- body
         -> CtsM StgExpr -- new let

coreToStgLet bind body
  | NonRec _ rhs <- bind, isTyCoArg rhs
  = coreToStgExpr body

  | NonRec bndr rhs <- bind
  , not (isJoinId bndr)
  , isSizeEvidencePredTy (idType bndr)
  , isPureSizeEvidenceExpr rhs
  = extendVarEnvCts [(bndr, PayloadAlias sizeTokenId)] (coreToStgExpr body)

  | NonRec bndr rhs <- bind
  , not (isJoinId bndr)
  , Just p <- unwrapTrivialAliasVar bndr rhs
  = do { p' <- resolvePayloadAlias p
       ; extendVarEnvCts [(bndr, PayloadAlias p')] (coreToStgExpr body) }

  | NonRec f rhs <- bind
  , not (isJoinId f)
  , isInternalName (idName f)
  , not (isExportedId f)
  , Just lowered <- tryBetaReduceStgLet f rhs body
  = lowered

  | otherwise
  = do { (bind2, env_ext) <- vars_bind bind

          -- Do the body
         ; body2 <- extendVarEnvCts env_ext $
                    coreToStgExpr body

        -- Compute the new let-expression
        ; let new_let | isJoinBind bind
                      = StgLetNoEscape noExtFieldSilent bind2 body2
                      | otherwise
                      = StgLet noExtFieldSilent bind2 body2

        ; return new_let }
  where
    mk_binding binder rhs
        = (binder, LetBound NestedLet (manifestArity rhs))

    vars_bind :: CoreBind
              -> CtsM (StgBinding,
                       [(Id, HowBound)])  -- extension to environment

    vars_bind (NonRec binder rhs) = do
        rhs2 <- coreToStgRhs (binder,rhs)
        let
            env_ext_item = mk_binding binder rhs

        return (StgNonRec binder rhs2, [env_ext_item])

    vars_bind (Rec pairs)
      =    let
                binders = map fst pairs
                env_ext = [ mk_binding b rhs
                          | (b,rhs) <- pairs ]
           in
           extendVarEnvCts env_ext $ do
              rhss2 <- mapM coreToStgRhs pairs
              return (StgRec (binders `zip` rhss2), env_ext)

coreToStgRhs :: (Id,CoreExpr)
             -> CtsM StgRhs

coreToStgRhs (bndr, rhs) = do
    new_rhs <- coreToMkStgRhs bndr rhs
    return (mkStgRhs bndr new_rhs)

-- Convert the RHS of a binding from Core to STG. This is a wrapper around
-- coreToStgExpr that can handle value lambdas.
coreToMkStgRhs :: HasDebugCallStack => Id -> CoreExpr -> CtsM MkStgRhs
coreToMkStgRhs bndr expr = do
  let (bndrs, body) = myCollectBinders (idJoinPointHood bndr) expr
  extendVarEnvCts [ (a, LambdaBound) | a <- bndrs ] $ do
    body' <- coreToStgExpr body
    let mk_rhs = MkStgRhs
          { rhs_args = bndrs
          , rhs_expr = body'
          , rhs_type = exprType body
          , rhs_is_join = isJoinId bndr
          }
    pure mk_rhs

-- ---------------------------------------------------------------------------
-- A monad for the core-to-STG pass
-- ---------------------------------------------------------------------------

-- There's a lot of stuff to pass around, so we use this CtsM
-- ("core-to-STG monad") monad to help.  All the stuff here is only passed
-- *down*.

newtype CtsM a = CtsM
    { unCtsM :: CoreToStgOpts
             -> IdEnv HowBound
             -> IdEnv DataCon
             -> UniqSM a
    }
    deriving (Functor)

data HowBound
  = ImportBound         -- Used only as a response to lookupBinding; never
                        -- exists in the range of the (IdEnv HowBound)

  | LetBound            -- A let(rec) in this module
        LetInfo         -- Whether top level or nested
        Arity           -- Its arity (local Ids don't have arity info at this point)

  | PayloadAlias Id     -- The lifted package Id that owns an unpacked value.

  | LambdaBound         -- Used for both lambda and case
  deriving (Eq)

data LetInfo
  = TopLet              -- top level things
  | NestedLet
  deriving (Eq)

-- For a let(rec)-bound variable, x, we record LiveInfo, the set of
-- variables that are live if x is live.  This LiveInfo comprises
--         (a) dynamic live variables (ones with a non-top-level binding)
--         (b) static live variables (CAFs or things that refer to CAFs)
--
-- For "normal" variables (a) is just x alone.  If x is a let-no-escaped
-- variable then x is represented by a code pointer and a stack pointer
-- (well, one for each stack).  So all of the variables needed in the
-- execution of x are live if x is, and are therefore recorded in the
-- LetBound constructor; x itself *is* included.
--
-- The set of dynamic live variables is guaranteed ot have no further
-- let-no-escaped variables in it.

-- The std monad functions:

initCts :: CoreToStgOpts -> UniqSupply -> CtsM a -> a
initCts opts us cts_m
  = initUs_ us $
    unCtsM cts_m opts emptyVarEnv emptyVarEnv


{-# INLINE thenCts #-}
{-# INLINE returnCts #-}

returnCts :: a -> CtsM a
returnCts e = CtsM $ \_ _ _ -> return e

thenCts :: CtsM a -> (a -> CtsM b) -> CtsM b
thenCts m k = CtsM $ \opts env kc ->
              do { v <- unCtsM m opts env kc
                 ; unCtsM (k v) opts env kc }

instance Applicative CtsM where
    pure = returnCts
    (<*>) = ap

instance Monad CtsM where
    (>>=)  = thenCts

getPlatform :: CtsM Platform
getPlatform = CtsM $ \opts _ _ -> return (coreToStg_platform opts)

getEraseTotalProofs :: CtsM Bool
getEraseTotalProofs = CtsM $ \opts _ _ -> return (coreToStg_eraseTotalProofs opts)

-- Functions specific to this monad:

setCtsEnv :: IdEnv HowBound -> CtsM a -> CtsM a
setCtsEnv env thing = CtsM $ \opts _ kc -> unCtsM thing opts env kc

getCtsEnv :: CtsM (IdEnv HowBound)
getCtsEnv = CtsM $ \_ env _ -> return env

getCtsUnique :: CtsM Unique
getCtsUnique = CtsM $ \_ _ _ -> getUniqueM

extendVarEnvCts :: [(Id, HowBound)] -> CtsM a -> CtsM a
extendVarEnvCts ids_w_howbound expr
   = CtsM $ \opts env kc
   -> unCtsM expr opts (extendVarEnvList env ids_w_howbound)
                       (delVarEnvList kc (map fst ids_w_howbound))

lookupKnownConCts :: Id -> CtsM (Maybe DataCon)
lookupKnownConCts v = CtsM $ \_ _ kc -> return (lookupVarEnv kc v)

-- | Record dynamic nominal constructor equalities @v ~# 'C ...@ from case
-- alternative CoVars before STG strips coercion binders.
-- See Note [Pruning impossible alternatives from index equalities].
extendKnownConsCts :: [Var] -> CtsM a -> CtsM a
extendKnownConsCts bndrs action = do
  let raw = [ pair
            | cv <- bndrs
            , isCoVar cv
            , Just (Nominal, lhs, rhs) <- [getEqPredTys_maybe (varType cv)]
            , Just pair <- [extract lhs rhs <|> extract rhs lhs] ]
  if null raw
    then action
    else do
      resolved <- concat <$> mapM resolve_pair raw
      CtsM $ \opts env kc ->
        unCtsM action opts env (extendVarEnvList kc resolved)
  where
    extract var_side con_side
      | TermVarTy v <- coreFullView var_side
      , isLocalId v
      , Just (ptc, _) <- splitTyConApp_maybe (coreFullView con_side)
      , Just dc <- isPromotedDataCon_maybe ptc
      , not (isNewDataCon dc)
      , not (isUnboxedTupleDataCon dc)
      , not (isUnboxedSumDataCon dc)
      = Just (v, dc)
      | otherwise = Nothing

    resolve_pair (v, dc) = do
      v' <- resolvePayloadAlias v
      return $ if v' == v then [(v, dc)] else [(v, dc), (v', dc)]

-- | Prune unreachable alternatives of a case expression on a variable whose
-- constructor is already fixed by an enclosing nominal equality CoVar.
-- See Note [Pruning impossible alternatives from index equalities].
pruneKnownIndexAlts :: CoreExpr -> Id -> [CoreAlt] -> CtsM [CoreAlt]
pruneKnownIndexAlts scrut bndr alts
  | length alts > 1
  , Var v <- strip_erased scrut
  , Just (scrut_tc, _) <- splitTyConApp_maybe (unwrapType (idType bndr))
  , isAlgTyCon scrut_tc
  , not (isNewTyCon scrut_tc)
  = do { mb_dc <- lookupKnownConCts v
       ; mb_dc' <- case mb_dc of
           Just _  -> return mb_dc
           Nothing -> do
             v' <- resolvePayloadAlias v
             if v' == v then return Nothing else lookupKnownConCts v'
       ; case mb_dc' of
           Just dc
             | dataConTyCon dc == scrut_tc
             , Just alt <- findAlt (DataAlt dc) alts
             -> case alt of
                  Alt (DataAlt alt_dc) _ _ | alt_dc == dc -> return [alt]
                  Alt DEFAULT [] _                        -> return [alt]
                  _                                       -> return alts
           _ -> return alts }
  | otherwise
  = return alts
  where
    strip_erased (Cast e _)   = strip_erased e
    strip_erased (Pack _ _ e) = strip_erased e
    strip_erased (Tick t e)
      | not (tickishIsCode t) = strip_erased e
    strip_erased e            = e

{- Note [Pruning impossible alternatives from index equalities]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A GADT or retained case alternative can bind a nominal CoVar of the form
@v ~# 'C args@ (or @'C args ~# v@) for a local runtime variable @v@ and a
non-newtype algebraic constructor @C@. Inside that branch, @v@ can only
evaluate to @C@ (or diverge).

Pruning unreachable branches of @case v of ...@ must happen after Core
optimizations, Core Tidy, and CorePrep:

* In Core, pruning @Z@ from @case v of { Z -> ...; S k -> ... }@ drops the
  evidence dependency and lets FloatOut hoist the single-branch @S@ case above
  the enclosing GADT match, which would read past a nullary constructor closure
  when the other GADT branch is taken.
* Core Tidy exports unfoldings to interface files, which must preserve all
  branches required by Core Lint in importing modules.

CoreToStg runs strictly after FloatOut, Core Lint, Core Tidy, and CorePrep,
while DataAlt coercion binders are still present before STG strips them.
'extendKnownConsCts' records @v |-> C@ in the lexical 'CtsM' environment
(clearing shadowed Ids in 'extendVarEnvCts'), and 'pruneKnownIndexAlts' narrows
multi-branch cases on @v@ to the matching constructor or DEFAULT alternative so
StgToCmm emits no redundant tag switch.
-}

{- Note [Erasing a lexical existential]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Pack has the payload's lifted representation. Unpack of an already named
package aliases that same runtime variable. Use the payload type for the
STG occurrence's calling/representation information. The package Id keeps
its identity and binder. Typed Core never substitutes a package for a
payload variable at an incompatible type.

An arbitrary package expression is a normal lazy RHS. Use a single STG
binding and do not introduce a data constructor or a strict case. An
ordinary case inside the body can still demand the payload.
-}

-- | Unwrap a trivial lifted variable alias (through erased Cast, Pack, and
-- type/coercion applications) that CorePrep retained for native Core Lint.
unwrapTrivialAliasVar :: Id -> CoreExpr -> Maybe Id
unwrapTrivialAliasVar bndr rhs
  | definitelyLiftedType (idType bndr)
  , Just p <- go rhs
  , not (isPrimOpId p)
  , not (isFCallId p)
  , not (isDataConWorkId p)
  , not (isCoVar p)
  , definitelyLiftedType (idType p)
  = Just p
  | otherwise = Nothing
  where
    go (Var p)        = Just p
    go (Cast e _)     = go e
    go (Pack _ _ e)   = go e
    go (App f arg)
      | isTyCoArg arg = go f
    go _              = Nothing

-- | Recognize a saturated lifted algebraic DataConWorkId application whose
-- value arguments are already trivial (post-CorePrep).
isSaturatedLiftedDataConApp :: Id -> CoreExpr -> Bool
isSaturatedLiftedDataConApp bndr scrut
  | not (isDeadEndId bndr)
  , definitelyLiftedType (idType bndr)
  , (Var f, args) <- collectArgs (strip_casts scrut)
  , Just dc <- isDataConWorkId_maybe f
  , not (isUnboxedTupleDataCon dc)
  , not (isUnboxedSumDataCon dc)
  , not (isNewDataCon dc)
  , let val_args = filter (not . isTypeArg) args
  , val_args `lengthIs` dataConRepArity dc
  , all exprIsTrivial val_args
  = True
  | otherwise = False
  where
    strip_casts (Cast e _)   = strip_casts e
    strip_casts (Pack _ _ e) = strip_casts e
    strip_casts e            = e

-- | Beta-reduce a single-use internal local lambda immediately applied to
-- saturated arguments in STG (after type and coercion erasure), avoiding heap
-- closure allocation for unreduced retained beta-redexes and let-with-proofs.
tryBetaReduceStgLet :: Id -> CoreExpr -> CoreExpr -> Maybe (CtsM StgExpr)
tryBetaReduceStgLet f rhs body
  | not (null lam_bndrs)
  , any isId lam_bndrs
  , (Var call_f, call_args) <- collectArgs (strip_casts call_expr)
  , call_f == f
  , lam_bndrs `equalLength` call_args
  , not (any peeled_mentions_f peeled_lets)
  , not (f `elemVarSet` exprsFreeVars call_args)
  , disjointVarSet peeled_bndr_set (exprFreeVars rhs)
  , disjointVarSet lam_bndr_set peeled_bndr_set
  , disjointVarSet lam_bndr_set (exprsFreeVars call_args)
  , Just arg_actions <- mapM match_arg (zip lam_bndrs call_args)
  = Just (wrap_peeled peeled_lets (apply_args arg_actions (coreToStgExpr lam_body)))
  | otherwise = Nothing
  where
    (lam_bndrs, lam_body) = collectBinders (strip_casts rhs)
    lam_bndr_set = mkVarSet lam_bndrs
    (peeled_lets, call_expr) = peel_lets (8 :: Int) body
    peeled_bndr_set = mkVarSet [a | NonRec a _ <- peeled_lets]

    strip_casts (Cast e _)   = strip_casts e
    strip_casts (Pack _ _ e) = strip_casts e
    strip_casts e            = e

    peeled_mentions_f (NonRec _ a_rhs) = f `elemVarSet` exprFreeVars a_rhs
    peeled_mentions_f _                = True

    peel_lets !n (Cast e _) = peel_lets n e
    peel_lets !n (Let b@(NonRec a _) e)
      | n > 0
      , not (isJoinId a)
      , a /= f
      = let (bs, inner) = peel_lets (n - 1) e in (b : bs, inner)
    peel_lets !n (Case scrut cb _ [alt@(Alt DEFAULT [cv] e)])
      | n > 0
      , isNativeIndexAliasAlt alt
      , isCoVar cv
      , cb /= f
      , isSaturatedLiftedDataConApp cb scrut
      = let (bs, inner) = peel_lets (n - 1) e in (NonRec cb scrut : bs, inner)
    peel_lets _ e = ([], e)

    match_arg (b, arg)
      | isTyVar b = if isTypeArg arg then Just Nothing else Nothing
      | isCoVar b = if isCoArg arg then Just Nothing else Nothing
      | isId b, not (isTyCoArg arg) = case unwrapTrivialAliasVar b arg of
          Just p -> Just (Just (Left (b, p)))
          Nothing
            | definitelyLiftedType (idType b)
            , definitelyLiftedType (exprType arg)
            , isSaturatedLiftedDataConApp b arg || isJust (nativeDeferredArgIndex arg)
            -> Just (Just (Right (NonRec b arg)))
            | otherwise -> Nothing
      | otherwise = Nothing

    wrap_peeled [] action = action
    wrap_peeled (b : bs) action = case b of
      NonRec bndr a_rhs
        | isTyCoArg a_rhs
        -> wrap_peeled bs action
        | Just p <- unwrapTrivialAliasVar bndr a_rhs
        -> do { p' <- resolvePayloadAlias p
              ; extendVarEnvCts [(bndr, PayloadAlias p')] (wrap_peeled bs action) }
        | otherwise
        -> do { rhs2 <- coreToStgRhs (bndr, a_rhs)
              ; body2 <- extendVarEnvCts [(bndr, LetBound NestedLet (manifestArity a_rhs))]
                                         (wrap_peeled bs action)
              ; return (StgLet noExtFieldSilent (StgNonRec bndr rhs2) body2) }
      _ -> pprPanic "tryBetaReduceStgLet: unexpected Rec" (ppr b)

    apply_args [] action = action
    apply_args (Nothing : rest) action = apply_args rest action
    apply_args (Just (Left (b, p)) : rest) action = do
      p' <- resolvePayloadAlias p
      extendVarEnvCts [(b, PayloadAlias p')] (apply_args rest action)
    apply_args (Just (Right (NonRec b arg)) : rest) action = do
      arg' <- if exprIsTrivial arg then return arg else nameComputedOperands arg
      -- See Note [Fresh bindings for STG beta reduction].
      uniq <- getCtsUnique
      let cell = setIdUnique b uniq
      rhs2 <- coreToStgRhs (cell, arg')
      body2 <- extendVarEnvCts [(b, PayloadAlias cell), (cell, LetBound NestedLet (manifestArity arg'))]
                               (apply_args rest action)
      return (StgLet noExtFieldSilent (StgNonRec cell rhs2) body2)
    apply_args (Just (Right b) : _) _ = pprPanic "tryBetaReduceStgLet: unexpected Rec" (ppr b)

{- Note [Fresh bindings for STG beta reduction]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
CorePrep can eta-expand after cloning. The new lambda parameters only have
lexically fresh uniques. STG beta reduction can turn them into lazy let
binders whose info tables need distinct labels throughout the module. Use a
fresh code generation unique for each let binder and redirect the original
occurrences to it. Keep the let arity on the fresh binder. Source notes on
the argument can survive in the closure and belong to that info table.
-}

-- | Return 'True' when @expr@ is a pure zero-bit size evidence expression
-- composed only of size evidence binders and wired-in @size*#@ combinators.
-- Bottoms such as @error@ or arbitrary function calls return 'False'.
isPureSizeEvidenceExpr :: CoreExpr -> Bool
isPureSizeEvidenceExpr = go
  where
    go (Var v)              = isSizeEvidenceId v || isSizeEvidencePredTy (idType v)
    go (App f (Type _))     = go f
    go (App f (Coercion _)) = go f
    go (App f a)            = go f && go a
    go (Lam b body)         = (isTyCoVar b || isSizeEvidencePredTy (idType b)) && go body
    go (Cast e _)           = go e
    go (Tick _ e)           = go e
    go (Let (NonRec b r) body)
      = isId b && isSizeEvidencePredTy (idType b) && go r && go body
    go _                    = False

resolvePayloadAlias :: Id -> CtsM Id
resolvePayloadAlias var = do
    env <- getCtsEnv
    case lookupVarEnv env var of
      Just (PayloadAlias owner) -> return (setIdType owner (idType var))
      _ -> return var

lookupVarCts :: Id -> CtsM HowBound
lookupVarCts v = CtsM $ \_ env _ -> return (lookupBinding env v)

lookupBinding :: IdEnv HowBound -> Id -> HowBound
lookupBinding env v = case lookupVarEnv env v of
                        Just xx -> xx
                        Nothing -> assertPpr (isGlobalId v) (ppr v) ImportBound

-- Misc.

filterStgBinders :: [Var] -> [Var]
filterStgBinders bndrs = filter isId bndrs

myCollectBinders :: JoinPointHood -> Expr Var -> ([Var], Expr Var)
-- Collect the binders from a lambda:
--   * Dropping type lambdas
--   * Stopping at join-point arity
myCollectBinders NotJoinPoint expr
  = go [] expr
  where
    go bs (Lam b e) | isRuntimeVar b = go (b:bs) e
                    | otherwise      = go bs     e
    go bs (Cast e _)                 = go bs e
    go bs e                          = (reverse bs, e)

myCollectBinders (JoinPoint n) expr
  = go n [] expr
  where
    go n bs e | n==0                   = (reverse bs, e)
    go n bs (Lam b e) | isRuntimeVar b = go (n-1) (b:bs) e
                      | otherwise      = go (n-1) bs     e
    go n bs (Cast e _)                 = go n bs e
    go _ bs e                          = (reverse bs, e)

-- | If the argument expression is (potential chain of) 'App', return the head
-- of the app chain, and collect ticks/args along the chain.
-- INVARIANT: If the app head is trivial, return the atomic Var/Lit that was
-- wrapped in casts, empty case, ticks, etc.
-- So keep in sync with 'exprIsTrivial'.
myCollectArgs :: HasDebugCallStack
              => Bool -> CoreExpr -> Type -> (CoreExpr, [CoreArg], [StgTickish])
myCollectArgs erase_proofs expr res_ty
  = go expr [] []
  where
    go h@(Var f) as ts
      | isUnaryClassId f, (the_arg:as') <- dropWhile isTypeArg as
      = go the_arg as' ts
        -- See (UCM1) in Note [Unary class magic] in GHC.Core.TyCon
        -- isUnaryClassId includes both the class op and the data-con

      | otherwise
      = (h, as, ts)

    go (App f a)    as ts = go f (a:as) ts
    go (Cast e _)   as ts = go e as ts
    go (Pack _ _ e) as ts = go e as ts
    go (Tick t e) as ts = assertPpr (not (tickishIsCode t) || all isTypeArg as)
                                    (ppr e $$ ppr as $$ ppr ts) $
                          -- See Note [Ticks in applications]
                          -- ticks can appear in type apps
                          go e as (coreToStgTick res_ty t : ts)

    go (Case e b _ alts) as ts  -- Just like in exprIsTrivial!
                                -- Otherwise we fall over in case we encounter
                                -- `(case f a of {}) b` in the future.
       | null alts
       = assertPpr (null as) (ppr e $$ ppr as $$ ppr expr) $
                   go e [] ts -- NB: Empty case discards arguments
       | Just rhs <- isUnsafeEqualityCase e b alts
       = go rhs as ts         -- Discards unsafeCoerce in App heads
       | erase_proofs
       , Just rhs <- isErasedTotalProofCase e b alts
       , exprIsTrivial rhs
       = go rhs as ts         -- Discards proven-total zero-payload proof cases

    go (Lam b e) as ts
       | isTyVar b
       = go e (drop 1 as) ts -- Note [Collect args]

    go e as ts = (e, as, ts)

{- Note [Erasing proven-total zero-payload proofs]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Under -ferase-total-proofs (implied by -O1 and -O2; disable with
-fno-erase-total-proofs; stored in 'coreToStg_eraseTotalProofs'), CoreToStg
erases saturated calls to functions that the totality checker proved total and
that return a single-constructor coercion-carrying zero-payload proof type
(such as ':~:', ':~~:', or 'Eq#'). Like -fignore-asserts, this optimisation
is justified by fast-and-loose reasoning on finite total inputs (Danielsson,
Hughes, Jansson, and Gibbons, "Fast and Loose Reasoning is Morally Correct",
POPL 2006) and assumes that arguments of erased proof calls are bottom-free
finite values: a partial spine such as @S (throw e)@ is already in WHNF, so
erasing a recursive proof call on it skips forcing the tail exception. Pass
-fno-erase-total-proofs when exact partial-spine strictness must match -O0.

Why erasure runs in both Core and CoreToStg:
Under -ferase-total-proofs, 'CoreDoEraseTotalProofs' in GHC.Core.Opt.Pipeline
erases non-self proven-total zero-payload proof calls early in Core (using
'UnivCo (PluginProv "erase-total-proof")' witnesses that preserve Core Lint
and allow the Simplifier, Demand Analysis, and Worker/Wrapper to drop dead
proof scaffolding and dead index computations). Self-recursive calls inside a
proof function's own 'Rec' SCC stay intact in Core so '-fno-erase-total-proofs'
importers still observe exact partial-spine strictness. CoreToStg keeps the
same erasure logic as a late backstop for proof calls exposed after Core
optimisation and for self-calls inside proof definitions.

Soundness invariants:
1. Machine-verified or plugin-certified totality only:
   The callee @f@ must carry @TotalityFun (VerdictTotal _)@ (either
   @CoreTotalityProv@ or @PluginTotalityProv _@, matching the trust model of
   @UnivCo (PluginProv _)@). Never erase @TotalityUnchecked@,
   @VerdictNotTotal@, or @VerdictTotalAssuming@ (from @TERMINATING@ pragmas).
   Do not attach verdicts for warning or dump flags such as
   @-Wnon-total-bindings@, @-Wterminating-pragmas@, or @-ddump-totality@, so
   warning and dump flags never change code generation.
2. Non-bottoming callee:
   Require @not (isDeadEndId f)@. This rejects vacuous eliminators such as
   @absurd :: Void -> Int :~: Bool@, which are total yet never return @Refl@.
3. Single-constructor coercion-carrying zero-payload result:
   The result type must be an algebraic non-newtype, non-family 'TyCon' with a
   single data constructor @dc@ whose representation fields are non-empty and
   all coercion variables ('isZeroPayloadProofDataCon'). Requiring non-empty
   coercion fields excludes @()@ and @Proxy@, so strictness helpers such as
   @rnf :: [Int] -> ()@ are never erased.
4. Hereditarily inhabited argument types:
   In lazy Haskell, a total function is only guaranteed to return @dc@ on
   bottom-free inputs. If an argument type can hold a partial value that
   cannot be completed to a total value, erasing the call could forge a false
   coercion from bottom:
   - @sym :: a :~: b -> b :~: a@ applied to @undefined :: Int :~: Bool@
   - @unwrap :: Wrapper a b -> a :~: b@ where @Wrapper !(a :~: b)@ auto-unpacks
     to a coercion rep field
   - @unbox :: Box a b -> a :~: b@ where @EqDict :: (a ~ b) => EqDict a b@
     wraps a unary class newtype
   - @tricky :: foreach (b :: Bool) -> (b :~: False -> Void) -> Choose b :~: Int@
   - @listVoid :: foreach (xs :: List Void) -> ListRes xs :~: Int@ applied to
     @[undefined]@, where @[]@ exists yet @(:)@ has an uninhabited field @Void@.
   Therefore 'splitTotalFunSig' rejects any invisible constraint, dictionary,
   or coercion argument, and every value argument type of @f@ must satisfy
   'isHereditarilyInhabitedArgTy': it has a finite bottom-free value, never
   unwraps a class newtype ('not (isClassTyCon tc)'), never treats a coercion
   type as inhabited, and every constructor has no GADT equalities, no
   existentials, no constraints, no dependent field binders, no coercion
   representation fields, and only hereditarily inhabited original fields
   ('dataConInstOrigArgTys_maybe'). Universally quantified lifted type
   variables of @f@ itself are treated as inhabited because parametricity
   requires @f@ to hold when they are instantiated to @()@.
5. Non-bottom arguments and tick preservation:
   Reject erasure when any argument is a known bottom ('isDeadEndId'), is a
   complex non-spine expression, or contains a code tick ('tickishIsCode').
   In 'Case' position, also require a dead case binder and no non-coercion
   pattern binders.
-}

-- | Match a single-alternative 'Case' whose scrutinee is an erasable
-- proven-total zero-payload proof call.
-- See Note [Erasing proven-total zero-payload proofs].
isErasedTotalProofCase :: CoreExpr -> Id -> [CoreAlt] -> Maybe CoreExpr
isErasedTotalProofCase scrut bndr [Alt con bndrs rhs]
  | isDeadBinder bndr
  , alt_ok
  , Just (f, args) <- peelScrut scrut
  , Just dc <- erasedTotalProofCon_maybe (const False) f args (idType bndr)
  , case con of
      DataAlt alt_dc -> dc == alt_dc
      DEFAULT        -> True
      LitAlt _       -> False
  = Just rhs
  where
    alt_ok = case con of
      DataAlt _ -> all (\v -> not (isId v) || isCoVar v) bndrs
      DEFAULT   -> null bndrs
      LitAlt _  -> False

    peelScrut = go []
      where
        go as (App fun a)  = go (a : as) fun
        go as (Cast e _)   = go as e
        go as (Pack _ _ e) = go as e
        go as (Tick t e)
          | not (tickishIsCode t) = go as e
          | otherwise             = Nothing
        go as (Var f)      = Just (f, as)
        go _  _            = Nothing
isErasedTotalProofCase _ _ _ = Nothing

-- | Return the unique zero-payload constructor @dc@ when @f core_args@ is a
-- saturated, erasable call to a proven-total proof function.
-- @known_proofs@ lists local binders already bound to saturated zero-payload
-- proof constructors.
-- See Note [Erasing proven-total zero-payload proofs].
erasedTotalProofCon_maybe :: (Id -> Bool) -> Id -> [CoreArg] -> Type -> Maybe DataCon
erasedTotalProofCon_maybe is_known_proof f core_args res_ty
  -- A logical declaration. See Note [Erasing calls of logical declarations].
  | hasDeclaredLogicalResult (idInfo f)
  , not (isDeadEndId f)
  , Just dc <- zeroPayloadProofConOfType res_ty
  , premisesKnown (idType f) core_args
  = Just dc
  | TotalityFun (VerdictTotal _) <- totalityInfo (idInfo f)
  , not (isDeadEndId f)
  , Just (poly_tvs, arg_tys, fun_res_ty) <- splitTotalFunSig (idType f)
  , let val_args = filter (not . isTypeArg) core_args
  , val_args `equalLength` arg_tys
  , Just dc <- zeroPayloadProofConOfType fun_res_ty
  , zeroPayloadProofConOfType res_ty == Just dc
  , and (zipWith (erasableTotalArg poly_tvs) arg_tys val_args)
  , not (any argIsBottom val_args)
  = Just dc
  | otherwise
  = Nothing
  where
    -- Is the call complete, and does each proof among its premises show its conditions?
    premisesKnown ty args = case (coreFullView ty, args) of
      (ForAllTy _ (Bndr b _) res, Type _ : rest) | isTyVar b -> premisesKnown res rest
      (FunTy { ft_af = af, ft_arg = arg_ty, ft_res = res }, arg : rest)
        | not (isInvisibleFunArg af) -> premise (funTyTermMode af) arg_ty arg && premisesKnown res rest
      (DepFunTy vis b res, arg : rest) -> premise (depFunTermMode vis) (varType b) arg && premisesKnown res rest
      (_, []) -> isJust (zeroPayloadProofConOfType ty)
      _ -> False
    premise mode arg_ty arg
      | mode == LogicalMode, isLogicalProofType arg_ty = all shown (exprsFreeVarsList [arg])
      | otherwise = True
    -- A proof has only proofs as fields. So another variable stands only in a type.
    shown v = isTyVar v || isCoVar v || is_known_proof v || not (isLogicalProofType (idType v))

    -- An argument is erasable if its type is hereditarily inhabited, or if it
    -- is a zero-payload proof type whose actual call-site argument is already
    -- a saturated WHNF constructor application carrying real coercion witnesses
    -- (for example @Refl \@... \@co@), or a local binder that satisfies @is_known_proof@
    -- bound to such a constructor. This lets total proof combinators such as
    -- @sym@, @trans@, @cong@, and @compareNatTrans@ erase once their proof
    -- inputs are concrete witnesses, while still rejecting @undefined@ or
    -- arbitrary proof variables.
    erasableTotalArg poly_tvs arg_ty val_arg
      = isHereditarilyInhabitedArgTy poly_tvs arg_ty
        || isSaturatedZeroPayloadProofArg arg_ty val_arg

    isSaturatedZeroPayloadProofArg arg_ty val_arg
      | Just arg_dc <- zeroPayloadProofConOfType arg_ty
      , Just (Var v, con_args) <- peelNonCodeProof val_arg
      = (null con_args && is_known_proof v)
        || isSaturatedProofWorkApp arg_dc v con_args
      | otherwise = False

{- Note [Erasing calls of logical declarations]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
GHC checks each logical declaration, and its certificate is in the interface:

  reuse :: foreach (a %L :: Bool) -> (a :~: True) %L -> a :~: True

A call of such a function gives a proof if its logical arguments are finite. GHC has checked that
for each call, see Note [Judging logical evidence one time] in GHC.Core.Lint. An argument that is
not logical has no influence on this. So GHC can erase the call, without a TOTAL pragma and without
-fwrite-totality.

The result depends on the conditions of the premises. See Note [Conditions of an erased proof] in
GHC.Core.Opt.Pipeline. If a premise uses a local value whose definition GHC does not see here, then
its conditions are not known, and the call stays.
-}

-- | Return True if @expr@ is a saturated WHNF constructor application of a
-- non-family zero-payload proof constructor carrying coercion witnesses and no
-- code ticks.
isSaturatedZeroPayloadProofExpr :: CoreExpr -> Bool
isSaturatedZeroPayloadProofExpr expr
  | Just (Var con_id, con_args) <- peelNonCodeProof expr
  , Just arg_dc <- isDataConWorkId_maybe con_id
  , not (isFamilyTyCon (dataConTyCon arg_dc))
  , isZeroPayloadProofDataCon arg_dc
  = isSaturatedProofWorkApp arg_dc con_id con_args
  | otherwise = False

isSaturatedProofWorkApp :: DataCon -> Id -> [CoreArg] -> Bool
isSaturatedProofWorkApp arg_dc con_id con_args
  = isDataConWorkId_maybe con_id == Just arg_dc
    && null (dataConExTyCoVars arg_dc)
    && filter isTypeArg con_args `equalLength` dataConUnivTyVars arg_dc
    && let rep_args = filter (not . isTypeArg) con_args
       in rep_args `equalLength` dataConRepArgTys arg_dc
          && all isCoercionArg rep_args
  where
    isCoercionArg (Coercion _) = True
    isCoercionArg _            = False

peelNonCodeProof :: CoreExpr -> Maybe (CoreExpr, [CoreArg])
peelNonCodeProof (Tick t e)
  | not (tickishIsCode t) = peelNonCodeProof e
  | otherwise             = Nothing
peelNonCodeProof (Pack _ _ e) = peelNonCodeProof e
peelNonCodeProof e            = Just (collectArgs e)

-- | Split a function type into its universally quantified lifted type
-- variables, its visible value argument types, and its result type.
-- Reject any invisible constraint, dictionary, or coercion argument.
splitTotalFunSig :: Type -> Maybe (VarSet, [Type], Type)
splitTotalFunSig = go emptyVarSet []
  where
    go tvs arg_tys ty = case coreFullView ty of
      ForAllTy _ (Bndr b _) res
        | isCoVar b -> Nothing
        | otherwise ->
            let tvs' | isLiftedTypeKind (tyVarKind b) = extendVarSet tvs b
                     | otherwise                      = tvs
            in go tvs' arg_tys res
      FunTy { ft_af = af, ft_arg = arg, ft_res = res }
        | isInvisibleFunArg af || isCoVarType arg -> Nothing
        | otherwise -> go tvs (arg : arg_tys) res
      DepFunTy _ bndr res
        | isCoVar bndr || isCoVarType (varType bndr) -> Nothing
        | otherwise -> go tvs (varType bndr : arg_tys) res
      DepDictTy {} -> Nothing
      res_ty -> Just (tvs, reverse arg_tys, res_ty)

-- | Return the single constructor of a zero-payload non-family algebraic proof
-- type. Family TyCons stay excluded here because Core-to-STG proof erasure
-- requires a generative algebraic representation.
zeroPayloadProofConOfType :: Type -> Maybe DataCon
zeroPayloadProofConOfType ty = case zeroPayloadProofDataCon_maybe ty of
  Just dc
    | not (isFamilyTyCon (dataConTyCon dc))
    , not (isCoinductiveTyCon (dataConTyCon dc))
    -> Just dc
  _ -> Nothing

-- | Return True if @ty@ is hereditarily inhabited, treating @poly_tvs@ as
-- inhabited. See Note [Erasing proven-total zero-payload proofs].
isHereditarilyInhabitedArgTy :: VarSet -> Type -> Bool
isHereditarilyInhabitedArgTy poly_tvs = completable emptyUniqSet maxDepth
  where
    maxDepth :: Int
    maxDepth = 8

    isInhabitedPrimTyCon :: TyCon -> Bool
    isInhabitedPrimTyCon tc =
      tc == charPrimTyCon
      || tc == intPrimTyCon
      || tc == int8PrimTyCon
      || tc == int16PrimTyCon
      || tc == int32PrimTyCon
      || tc == int64PrimTyCon
      || tc == wordPrimTyCon
      || tc == word8PrimTyCon
      || tc == word16PrimTyCon
      || tc == word32PrimTyCon
      || tc == word64PrimTyCon
      || tc == floatPrimTyCon
      || tc == doublePrimTyCon
      || tc == proxyPrimTyCon

    inhabited :: UniqSet TyCon -> Int -> Type -> Bool
    inhabited _ fuel _ | fuel <= 0 = False
    inhabited no_reenter fuel ty = case coreFullView ty of
      TyVarTy tv -> tv `elemVarSet` poly_tvs
      FunTy { ft_af = af, ft_res = res }
        | isInvisibleFunArg af -> False
        | otherwise            -> inhabited no_reenter (fuel - 1) res
      DepFunTy _ _ res -> inhabited no_reenter (fuel - 1) res
      TyConApp tc args
        | isInhabitedPrimTyCon tc -> True
        | isNewTyCon tc
        , not (isClassTyCon tc) ->
            not (tc `elementOfUniqSet` no_reenter)
            && tyConArity tc == length args
            && inhabited (addOneToUniqSet no_reenter tc) (fuel - 1)
                         (newTyConInstRhs tc args)
        | isAlgTyCon tc
        , not (isFamilyTyCon tc)
        , not (isClassTyCon tc)
        , not (isAbstractTyCon tc)
        , Just dcs <- tyConDataCons_maybe tc
        , not (tc `elementOfUniqSet` no_reenter) ->
            let no_reenter' = addOneToUniqSet no_reenter tc
            in any (con_inhabited no_reenter' (fuel - 1) args) dcs
      _ -> False

    con_inhabited :: UniqSet TyCon -> Int -> [Type] -> DataCon -> Bool
    con_inhabited no_reenter fuel ty_args dc =
      let (_, _, eq_spec, _, _, _) = dataConFullSig dc
      in null eq_spec
      && null (dataConExTyCoVars dc)
      && null (dataConTheta dc)
      && all isNothing (dataConRepArgBinders dc)
      && not (any (isCoVarType . scaledThing) (dataConRepArgTys dc))
      && dataConUnivTyVars dc `equalLength` ty_args
      && case dataConInstOrigArgTys_maybe dc ty_args of
           Just field_tys ->
             all (inhabited no_reenter fuel . scaledThing) field_tys
           Nothing -> False

    completable :: UniqSet TyCon -> Int -> Type -> Bool
    completable _ fuel _ | fuel <= 0 = False
    completable assumed fuel ty = case coreFullView ty of
      TyVarTy tv -> tv `elemVarSet` poly_tvs
      FunTy { ft_af = af, ft_res = res }
        | isInvisibleFunArg af -> False
        | otherwise            -> completable assumed (fuel - 1) res
      DepFunTy _ _ res -> completable assumed (fuel - 1) res
      TyConApp tc args
        | isInhabitedPrimTyCon tc -> True
        | isNewTyCon tc
        , not (isClassTyCon tc) ->
            not (tc `elementOfUniqSet` assumed)
            && tyConArity tc == length args
            && completable (addOneToUniqSet assumed tc) (fuel - 1)
                           (newTyConInstRhs tc args)
        | isAlgTyCon tc
        , not (isFamilyTyCon tc)
        , not (isClassTyCon tc)
        , not (isAbstractTyCon tc)
        , Just dcs <- tyConDataCons_maybe tc
        , not (null dcs) ->
            if tc `elementOfUniqSet` assumed
              then all (completable assumed (fuel - 1)) args
              else inhabited emptyUniqSet fuel ty
                   && let assumed' = addOneToUniqSet assumed tc
                      in all (con_completable assumed' (fuel - 1) args) dcs
      _ -> False

    con_completable :: UniqSet TyCon -> Int -> [Type] -> DataCon -> Bool
    con_completable assumed fuel ty_args dc =
      let (_, _, eq_spec, _, _, _) = dataConFullSig dc
      in null eq_spec
      && null (dataConExTyCoVars dc)
      && null (dataConTheta dc)
      && all isNothing (dataConRepArgBinders dc)
      && not (any (isCoVarType . scaledThing) (dataConRepArgTys dc))
      && dataConUnivTyVars dc `equalLength` ty_args
      && case dataConInstOrigArgTys_maybe dc ty_args of
           Just field_tys ->
             all (completable assumed fuel . scaledThing) field_tys
           Nothing -> False

-- | Return True if an argument is a known bottom, contains a code tick, or is
-- a complex non-spine expression that erasure must not discard.
argIsBottom :: CoreArg -> Bool
argIsBottom (Coercion _) = False
argIsBottom (Type _)     = False
argIsBottom (Lit _)      = False
argIsBottom (Var v)      = isDeadEndId v
argIsBottom (Cast e _)   = argIsBottom e
argIsBottom (Pack _ _ e) = argIsBottom e
argIsBottom (Tick t e)   = tickishIsCode t || argIsBottom e
argIsBottom (App f a)    = argIsBottom f || argIsBottom a
argIsBottom _            = True

{- Note [Collect args]
~~~~~~~~~~~~~~~~~~~~~~
This big-lambda case occurred following a rather obscure eta expansion.
It all seems a bit yukky to me.

Note [Ticks in applications]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~
We can get an application like
   (tick t f) True False
via inlining in the CorePrep pass; see Note [Inlining in CorePrep]
in GHC.CoreToStg.Prep.  The tick does not satisfy tickishIsCode;
the inlining-in-CorePrep happens for cpExprIsTrivial which tests
tickishIsCode.

So we test the same thing here, pushing any non-code ticks to
the top (they don't generate any code, after all).  This showed
up in the fallout from fixing #19360.
-}

stgArity :: Id -> HowBound -> Arity
stgArity _ (LetBound _ arity) = arity
stgArity f ImportBound        = idArity f
stgArity _ LambdaBound        = 0
stgArity _ (PayloadAlias _)   = 0

data CoreToStgOpts = CoreToStgOpts
  { coreToStg_platform :: Platform
  , coreToStg_ways :: Ways
  , coreToStg_AutoSccsOnIndividualCafs :: Bool
  , coreToStg_InfoTableMap :: Bool
  , coreToStg_ExternalDynamicRefs :: Bool
  , coreToStg_stgDebugOpts :: StgDebugOpts
  , coreToStg_eraseTotalProofs :: !Bool
  }
