{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE RecursiveDo #-}

module GHC.Tc.Solver.Irred(
     solveIrred, isOpaqueTermIndex, findRetainedIndexProof
  ) where

import GHC.Prelude

import GHC.Builtin.WiredIn.Size
  ( isSizePredTy
  , splitSizeOrdPred_maybe
  , splitSizeSubPred_maybe
  )
import GHC.Core ( Expr(Var) )
import GHC.Core.Coercion
import GHC.Core.Map.Type ( emptyTypeMap, extendTypeMap, lookupTypeMap )
import GHC.Core.Predicate
import GHC.Core.Size
  ( SizeOrdGiven
  , SizeSubGiven
  , mkSizeGraph
  , sizeGraphHasContradiction
  , solveSizeOrd
  , solveSizeSub
  )
import GHC.Core.TyCon ( TyCon, isGenerativeTyCon, isPromotedDataCon, tyConArity, tyConMustBeSaturated )
import GHC.Core.Type
import GHC.Core.TyCo.Compare ( tcEqType )
import GHC.Core.TyCo.FVs ( mkUnivCoDeps, univCoDepsHoles )
import GHC.Core.TyCo.Rep ( Type(..) )
import GHC.Tc.Types.Constraint
import GHC.Tc.Solver.InertSet
import GHC.Tc.Solver.Dict( matchLocalInst, chooseInstance )
import GHC.Tc.Solver.Monad
import GHC.Tc.Types.Evidence
import GHC.Tc.Utils.TcType ( isMetaTyVar, tcSplitAppTy_maybe, tcSplitTyConApp_maybe )

import GHC.Types.Basic( SwapFlag(..) )
import GHC.Types.Var ( Id, binderVar, varType )
import GHC.Types.Var.Set ( elemVarSet, isEmptyVarSet )

import GHC.Utils.Misc ( equalLength, lengthLessThan )
import GHC.Utils.Outputable
import GHC.Utils.Panic

import GHC.Data.Bag
import GHC.Data.TrieMap ( alterTM )

import Control.Applicative ( (<|>) )
import Control.Monad ( unless, when, zipWithM )
import Data.Maybe ( fromMaybe, isJust, listToMaybe, mapMaybe )
import Data.Void( Void )


{- *********************************************************************
*                                                                      *
*                      Irreducibles
*                                                                      *
********************************************************************* -}

solveIrred :: IrredCt -> SolverStage Void
solveIrred irred
  = do { simpleStage $ traceTcS "solveIrred:" (ppr irred)
       ; tryInertIrreds irred
       ; trySizeSolver irred
       ; tryQCsIrredCt irred
       ; simpleStage (kickOutForIndexGiven irred)
       ; simpleStage $ when (isWanted (ir_ev irred) && isInsolubleReason (ir_reason irred))
                            tryEarlyAbortTcS
       ; simpleStage (updInertIrreds irred)
       ; stopWithStage (irredCtEvidence irred) "Kept inert IrredCt" }

-- | Discharge @(<#)@, @(<=#)@, and @SizeSub#@ constraints via the local
-- difference-constraint solver, and mark contradictory Given size constraints
-- insoluble for pattern-match coverage checking.
-- See Note [Difference-constraint solver for SizedTypes] in GHC.Core.Size.
trySizeSolver :: IrredCt -> SolverStage ()
trySizeSolver irred@(IrredCt { ir_ev = ev })
  | CtGiven {} <- ev
  , Just (rel, lhs, rhs) <- splitSizeOrdPred_maybe (ctEvPred ev)
  = Stage $ do
      ics <- getInertCans
      let cur_fact   = (rel, lhs, rhs, Var (ctEvEvId ev))
          ord_givens = cur_fact : collectGivenSizeOrds (inert_irreds ics)
          graph      = mkSizeGraph ord_givens
      if sizeGraphHasContradiction graph
        then do
          updInertIrreds (irred { ir_reason = SizeContradictionReason })
          tryEarlyAbortTcS
          stopWith ev "Contradictory Given size constraint"
        else continueWith ()

  | CtWanted (WantedCt { ctev_dest = dest@(EvVarDest {}) }) <- ev
  , let pred_ty = ctEvPred ev
  , isSizePredTy pred_ty
  = Stage $ do
      ics <- getInertCans
      let ord_givens = collectGivenSizeOrds (inert_irreds ics)
      case splitSizeOrdPred_maybe pred_ty of
        Just (rel, lhs, rhs) ->
          case solveSizeOrd (mkSizeGraph ord_givens) rel lhs rhs of
            Just ev_expr -> do
              setWantedDict dest EvCanonical (EvExpr ev_expr)
              stopWith ev "Solved size ordering constraint"
            Nothing -> continueWith ()
        Nothing -> case splitSizeSubPred_maybe pred_ty of
          Just (rep, lhs, rhs) -> do
            fam_envs <- getFamInstEnvs
            let sub_givens = collectGivenSizeSubs (inert_irreds ics)
            case solveSizeSub fam_envs ord_givens sub_givens rep lhs rhs of
              Just ev_expr -> do
                setWantedDict dest EvCanonical (EvExpr ev_expr)
                stopWith ev "Solved size subtyping constraint"
              Nothing -> continueWith ()
          Nothing -> continueWith ()

  | otherwise
  = nopStage ()

collectGivenSizeOrds :: InertIrreds -> [SizeOrdGiven]
collectGivenSizeOrds irreds =
  [ (rel, lhs, rhs, Var (ctEvEvId ev))
  | IrredCt { ir_ev = ev@CtGiven {} } <- bagToList irreds
  , Just (rel, lhs, rhs) <- [splitSizeOrdPred_maybe (ctEvPred ev)]
  ]

collectGivenSizeSubs :: InertIrreds -> [SizeSubGiven]
collectGivenSizeSubs irreds =
  [ (rep, lhs, rhs, Var (ctEvEvId ev))
  | IrredCt { ir_ev = ev@CtGiven {} } <- bagToList irreds
  , Just (rep, lhs, rhs) <- [splitSizeSubPred_maybe (ctEvPred ev)]
  ]

-- | Before a Given on a retained index becomes inert, kick out the inert
-- constraints that mention the index, so that the Given rewrites them.
-- See Note [Rewriting with a Given on a retained index] in GHC.Tc.Solver.Rewrite.
kickOutForIndexGiven :: IrredCt -> TcS ()
kickOutForIndexGiven irred
  | ev@CtGiven {} <- irredCtEvidence irred
  , Just (index, _, _) <- orientGivenTermIndex ev
  = do { binders <- getNativeBinderScope
       ; unless (index `elemVarSet` binders) $
         kickOutRewritable (KOAfterAddingIndex index) (Given, NomEq) }
  | otherwise
  = return ()


{- *********************************************************************
*                                                                      *
*                      Inert Irreducibles
*                                                                      *
********************************************************************* -}

-- Two pieces of irreducible evidence: if their types are *exactly identical*
-- we can rewrite them. We can never improve using this:
-- if we want ty1 :: Constraint and have ty2 :: Constraint it clearly does not
-- mean that (ty1 ~ ty2)
tryInertIrreds :: IrredCt -> SolverStage ()
tryInertIrreds irred
  = Stage $ do { ics <- getInertCans
               ; try_inert_irreds ics irred }

try_inert_irreds :: InertCans -> IrredCt -> TcS (StopOrContinue ())

try_inert_irreds inerts irred_w@(IrredCt { ir_ev = ev_w, ir_reason = reason })
  | let (matching_irreds, others) = findMatchingIrreds (inert_irreds inerts) ev_w
  , ((irred_i, swap) : _rest) <- bagToList matching_irreds
        -- See Note [Multiple matching irreds]
  , let ev_i = irredCtEvidence irred_i
        ct_i = CIrredCan irred_i
  , not (isInsolubleReason reason) || isGiven ev_i || isGiven ev_w
        -- See Note [Insoluble irreds]
  = do { traceTcS "iteractIrred" $
         vcat [ text "wanted:" <+> (ppr ct_w $$ ppr (ctOrigin ct_w))
              , text "inert: " <+> (ppr ct_i $$ ppr (ctOrigin ct_i)) ]
       ; case solveOneFromTheOther ct_i ct_w of
            KeepInert -> do { setIrredIfWanted ev_w swap ev_i
                            ; return (Stop ev_w (text "Irred equal:KeepInert" <+> ppr ct_w)) }
            KeepWork ->  do { setIrredIfWanted ev_i swap ev_w
                            ; updInertCans (updIrreds (\_ -> others))
                            ; continueWith () } }

  | CtGiven {} <- ev_w
  , Just (v, rhs_w, co_w) <- orientGivenTermIndex ev_w
  , Just (_rhs_i, co_i, keep_inert, remaining) <- findInertGivenTermIndex (inert_irreds inerts) v rhs_w
  = do { let derived_co = mkSymCo co_i `mkTransCo` co_w
       ; emitNewGivens (ctEvLoc ev_w) [(Nominal, derived_co)]
       ; if keep_inert
         then stopWith ev_w "Interacted Given runtime-index equality"
         else do { updInertCans (updIrreds (\_ -> remaining))
                 ; continueWith () } }

  -- See Note [Interacting Given opaque-application equalities].
  | CtGiven {} <- ev_w
  , not (isInsolubleReason reason)
  , not (isEmptyBag (inert_irreds inerts))
  , Just (lhs_w, rhs_w, co_w) <- orientGivenOpaqueApp ev_w
  , Just (_rhs_i, co_i, keep_inert, remaining) <- findInertGivenOpaqueApp (inert_irreds inerts) lhs_w rhs_w
  = do { let derived_co = mkSymCo co_i `mkTransCo` co_w
       ; emitNewGivens (ctEvLoc ev_w) [(Nominal, derived_co)]
       ; if keep_inert
         then stopWith ev_w "Interacted Given opaque-application equality"
         else do { updInertCans (updIrreds (\_ -> remaining))
                 ; continueWith () } }

  | CtWanted (WantedCt { ctev_dest = dest }) <- ev_w
  , EqPred NomEq lhs rhs <- classifyCtEvidence ev_w
  , isOpaqueTermIndex lhs || isOpaqueTermIndex rhs
  , Just co <- findRetainedIndexProof (inert_irreds inerts) lhs rhs
  = do { let holes = foldr (flip addRewriter) emptyCoHoleSet
                          (univCoDepsHoles (mkUnivCoDeps [co]))
       ; setWantedEq dest (CPH co holes)
       ; stopWith ev_w "Solved by transported index Given" }

  -- See Note [Using a promoted head from a retained index Given].
  | CtWanted (WantedCt { ctev_dest = dest }) <- ev_w
  , EqPred NomEq lhs rhs <- classifyCtEvidence ev_w
  , Just (swap, index, tc, expected) <-
      promoted_wanted NotSwapped lhs rhs <|> promoted_wanted IsSwapped rhs lhs
  = do { binders <- getNativeBinderScope
       ; case if not (index `elemVarSet` binders)
              then findPromotedIndexGiven (inert_irreds inerts) index tc
              else Nothing of
           Just (known, known_co)
             | not (known `tcEqType` expected) ->
             do { loc <- bumpReductionDepth (ctEvLoc ev_w) (ctEvPred ev_w)
                ; (child, hole) <- newWantedEqEvidence loc (ctEvRewriters ev_w)
                                                       Nominal known expected
                ; emitChildEqs ev_w (unitBag (mkNonCanonical child))
                ; let co = maybeSymCo swap (known_co `mkTransCo` mkHoleCo hole)
                ; setWantedEq dest (CPH co (unitCoHoleSet hole))
                ; stopWith ev_w "Used promoted head from retained index Given" }
           _ -> continueWith () }

  | otherwise
  = continueWith ()

  where
    ct_w = CIrredCan irred_w
    promoted_wanted swap (TermVarTy index) ty@(TyConApp tc args)
      | isNativeOpaqueValueId index || isNativeNamedOpaqueValueId index
      , isPromotedDataCon tc || isGenerativeTyCon tc Nominal
      , length args == tyConArity tc
      , not (anyFreeVarsOfType (== index) ty)
      = Just (swap, index, tc, ty)
    promoted_wanted _ _ _ = Nothing

findInertGivenTermIndex :: InertIrreds -> Id -> Type -> Maybe (Type, Coercion, Bool, InertIrreds)
findInertGivenTermIndex irreds target rhs_w = go [] (bagToList irreds)
  where
    prefer_rhs r
      | Just (tc, _) <- splitTyConApp_maybe r = isPromotedDataCon tc
      | otherwise = False
    go _ [] = Nothing
    go acc (irred : rest)
      | ev_i@CtGiven {} <- irredCtEvidence irred
      , Just (v, rhs_i, co_i) <- orientGivenTermIndex ev_i
      , v == target
      , not (rhs_i `tcEqType` rhs_w)
      = let keep_inert = prefer_rhs rhs_i || not (prefer_rhs rhs_w)
            others = listToBag (reverse acc ++ rest)
        in Just (rhs_i, co_i, keep_inert, others)
      | otherwise = go (irred : acc) rest

{- Note [Interacting Given opaque-application equalities]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
An unmatchable application such as @eq x x@ (with @eq :: a %U -> a %U -> Bool@),
a retained call ('TermAppTy'), a class call ('ClassAppTy'), or a partial
saturated-only type constructor cannot be a 'CanEqLHS'. A nominal Given such as
@eq x x ~# True@ therefore stays in @inert_irreds@ with 'IrredShapeReason'.

If a second nominal Given equates the exact same opaque application to a
different type, such as @eq x x ~# False@, transitivity yields @True ~# False@
directly via @mkSymCo co_i `mkTransCo` co_w@. Interacting the two Givens exposes
that contradiction to both the typechecker and the pattern-match checker, so an
empty case after nested equality matches does not require explicit @sym@/@trans@.

Three guards preserve termination and disjointness:
1. Exclude equalities owned by 'orientGivenTermIndex' so a bare 'TermVarTy'
   cannot bounce between the two orientation rules.
2. Require the right-hand side to contain no opaque application
   ('hasOpaqueAppType'). The derived Given @rhs_i ~# rhs_w@ then contains no
   opaque applications and cannot feed back into this rule.
3. Never drop an already-insoluble 'IrredCt', and keep only one inert entry per
   opaque left-hand side (preferring a promoted data constructor).

This rule never fires on a single Given, so reachable @Refl@ controls for
unmatchable functions, retained callbacks, class methods, and kind casts remain
intact.
-}

-- | Orient a homogeneous nominal Given between an opaque application and an
-- opaque-application-free right-hand side as @lhs ~# rhs@.
-- See Note [Interacting Given opaque-application equalities].
orientGivenOpaqueApp :: CtEvidence -> Maybe (Type, Type, Coercion)
orientGivenOpaqueApp ev
  | Nothing <- orientGivenTermIndex ev
  , EqPred NomEq lhs rhs <- classifyCtEvidence ev
  , typeKind lhs `tcEqType` typeKind rhs
  = let co = ctEvCoercion ev
    in if isOpaqueAppType lhs && not (hasOpaqueAppType rhs)
       then Just (lhs, rhs, co)
       else if isOpaqueAppType rhs && not (hasOpaqueAppType lhs)
       then Just (rhs, lhs, mkSymCo co)
       else Nothing
  | otherwise = Nothing

-- | Test whether the outer form of a type is an opaque application that stays
-- irreducible in nominal equalities.
isOpaqueAppType :: Type -> Bool
isOpaqueAppType ty = case coreFullView ty of
  TermAppTy {}  -> True
  ClassAppTy {} -> True
  ty'
    | Just (tc, args) <- tcSplitTyConApp_maybe ty'
    , tyConMustBeSaturated tc
    , args `lengthLessThan` tyConArity tc
    -> True
    | Just (hd, _) <- tcSplitAppTy_maybe ty'
    -> not (isMatchableFunTy (typeKind hd))
    | otherwise
    -> False

-- | Test whether any subterm of a type satisfies 'isOpaqueAppType'.
hasOpaqueAppType :: Type -> Bool
hasOpaqueAppType ty
  | isOpaqueAppType ty = True
  | otherwise = case coreFullView ty of
      TyVarTy _               -> False
      TermAppTy {}            -> True
      TermVarTy _             -> False
      DepFunTy _ v b          -> hasOpaqueAppType (varType v) || hasOpaqueAppType b
      AppTy f a               -> hasOpaqueAppType f || hasOpaqueAppType a
      TyConApp _ args         -> any hasOpaqueAppType args
      ForAllTy ma bndr b      -> hasOpaqueAppType ma
                                 || hasOpaqueAppType (varType (binderVar bndr))
                                 || hasOpaqueAppType b
      FunTy _ ma m a r        -> hasOpaqueAppType ma || hasOpaqueAppType m
                                 || hasOpaqueAppType a || hasOpaqueAppType r
      LitTy _                 -> False
      CastTy inner _          -> hasOpaqueAppType inner
      CoercionTy _            -> False
      ExistsTy _ tv b         -> hasOpaqueAppType (varType tv) || hasOpaqueAppType b
      DepDictTy d b           -> hasOpaqueAppType (varType d) || hasOpaqueAppType b
      ClassAppTy {}           -> True

-- | Find an inert non-insoluble Given matching the same opaque application.
-- See Note [Interacting Given opaque-application equalities].
findInertGivenOpaqueApp :: InertIrreds -> Type -> Type -> Maybe (Type, Coercion, Bool, InertIrreds)
findInertGivenOpaqueApp irreds target rhs_w = go [] (bagToList irreds)
  where
    target_kind = typeKind target
    prefer_rhs r
      | Just (tc, _) <- splitTyConApp_maybe r = isPromotedDataCon tc
      | otherwise = False
    go _ [] = Nothing
    go acc (irred : rest)
      | not (isInsolubleReason (ir_reason irred))
      , ev_i@CtGiven {} <- irredCtEvidence irred
      , Just (lhs_i, rhs_i, co_i) <- orientGivenOpaqueApp ev_i
      , lhs_i `tcEqType` target
      , typeKind lhs_i `tcEqType` target_kind
      , not (rhs_i `tcEqType` rhs_w)
      = let keep_inert = prefer_rhs rhs_i || not (prefer_rhs rhs_w)
            others = listToBag (reverse acc ++ rest)
        in Just (rhs_i, co_i, keep_inert, others)
      | otherwise = go (irred : acc) rest

-- | Find the nominal Given that fixes an argument of this promoted head.
-- See Note [Using a promoted head from a retained index Given].
findPromotedIndexGiven :: InertIrreds -> Id -> TyCon -> Maybe (Type, Coercion)
findPromotedIndexGiven irreds index head_tc =
    foldIrreds (\irred rest -> match irred <|> rest) irreds Nothing
  where
    match irred
      | ev@CtGiven {} <- irredCtEvidence irred
      , EqPred NomEq lhs rhs <- classifyCtEvidence ev
      = let co = ctEvCoercion ev
        in orient lhs rhs co <|> orient rhs lhs (mkSymCo co)
      | otherwise = Nothing

    orient (TermVarTy witness) ty@(TyConApp tc args) co
      | witness == index, tc == head_tc
      , length args == tyConArity tc
      = Just (ty, co)
    orient _ _ _ = Nothing

{- Note [Using a promoted head from a retained index Given]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Matching a Volume at a known successor can put S layers ~# field in
scope. Passing its stack to firstLayer asks for field ~# S alpha.
Exact irred matching works if the call supplies @layers. For a fresh
erased alpha, compose the nominal Given with a Wanted S layers ~# S
alpha. Ordinary decomposition and unification check the predecessor.

Look for the same retained Id and a saturated promoted head. The
arguments from the Given can contain retained syntax. For example, a
match on the view

  ViewKB :: foreach (b :: B) -> k :~: KB b -> ViewKB k

puts KB b ~# k in scope, where b is a retained field. A Wanted
k ~# KB alpha then gets the child KB b ~# KB alpha. The ordinary solver
decomposes the child to b ~# alpha. The unifier assigns alpha := b only
when b is in scope where alpha was born. See Note [Level-checked
unification of runtime indices] in GHC.Tc.Utils.Unify. Thus b cannot
escape its case alternative.

After decomposition, a child can again have a retained Id opposite a
promoted head, and this rule can apply to it again. Cyclic Givens, such
as c ~# S (S e), d ~# S (S c) and e ~# S (S d), can repeat the rule
without end. Thus each use of the rule increases the depth of its child
with bumpReductionDepth. The usual reduction-depth limit then stops a
cycle with a reduction stack overflow. Such Givens are contradictory.

The proof uses the in-scope Given and the child hole. A private
runtime-binder comparison keeps its existing read-only scope.
-}

-- | Is this the type of an occurrence of a rigid runtime index, or of a call
-- that GHC cannot reduce? See Note [Opaque call indices].
isOpaqueTermIndex :: Type -> Bool
isOpaqueTermIndex (TermVarTy v) = isNativeOpaqueValueId v || isNativeNamedOpaqueValueId v
isOpaqueTermIndex ty@AppTy{} = isJust (nativeCallSpine_maybe ty)
isOpaqueTermIndex ty@TermAppTy{} = isJust (nativeCallSpine_maybe ty)
isOpaqueTermIndex _ = False

{- Note [Opaque call indices]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
GHC cannot reduce a call of a retained function variable. An example is the
call cmp x x for a retained cmp :: a -> a -> Ordering. GHC Proposal #378,
section "Term variables in types", says that such types are "equal only to
themselves". Thus a call is an opaque index, as a retained variable is. A
call is a spine that nativeCallSpine_maybe accepts.

A Given about a call is then an edge for findRetainedIndexProof. Also,
tryRetainedFamilyEquality can refine a call argument of a closed family
application with that Given. For example:

  step :: (a -> a -> Ordering) -> Ordering -> Bool
  step _ EQ = True
  ...

  p :: forall a. foreach (cmp :: a -> a -> Ordering) -> foreach (x :: a)
    -> cmp x x :~: EQ -> step cmp (cmp x x) :~: True
  p cmp x prf = case prf of Refl -> Refl

The match on Refl gives the Given EQ ~ cmp x x. The Wanted
step cmp (cmp x x) ~ True then becomes step cmp EQ ~ True, and the family
reduces it to True ~ True.

The rules compare the whole call with tcEqType. Thus the Given about
cmp x x does not prove an equality about cmp x y. A call is not a CanEqLHS,
so the Given stays an irreducible constraint. It does not rewrite other
constraints.

A call has structure and a retained variable does not. When findPath finds
no Given edge from a call argument, proveSub still compares the two calls
by structure with finishEndpoint. Thus the Givens y ~ z and
r ~ Just (cmp x y) prove r ~ Just (cmp x z). For a retained variable,
finishEndpoint gives Nothing, so nothing changes.
-}

{- Note [Paths through a constructor]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The Givens n ~ 'Z and m ~ 'Z prove n ~ m. The interaction of Givens on one
retained index can also replace a Given n ~ m by 'Z ~ m, when n ~ 'Z is
already inert. So findPath goes through a promoted constructor application
as well as through a retained index: the path n -> 'Z -> m composes two
Givens. Each step is a Given, so the path is a proof by transitivity. The
seen set and the finite edges stop the search. A branch of a dependent case
uses this. See Note [Kind-dependent variables of a dependent case] in
GHC.Tc.Gen.Match.
-}

-- | Recover a nominal index equality from scoped homogeneous Givens.
-- See Note [Using casted index Givens] and Note [Paths through a constructor].
findRetainedIndexProof :: InertIrreds -> Type -> Type -> Maybe Coercion
findRetainedIndexProof irreds lhs rhs = direct <|> chained
  where
    direct
      | typeKind lhs `tcEqType` typeKind rhs = Nothing
      | otherwise = listToMaybe
          [ co
          | (left, right, co) <- edges
          , left `sameEndpoint` lhs
          , right `sameEndpoint` rhs ]

    chained
      | isOpaqueTermIndex lhs = findPath (8 :: Int) lhs rhs
      | otherwise = mkSymCo <$> findPath (8 :: Int) rhs lhs

    findPath :: Int -> Type -> Type -> Maybe Coercion
    findPath fuel start target = go emptyTypeMap [(start, [])]
      where
        go _ [] = Nothing
        go seen ((current, path) : pending)
          | Just tail_co <- finishEndpoint fuel current target
          , co:rest <- path
          = let path_co = foldl' (flip mkTransCo) co rest
            in Just (if isReflCo tail_co then path_co else path_co `mkTransCo` tail_co)
          | not (isPathNode current) || isJust (lookupTypeMap seen current)
          = go seen pending
          | otherwise
          = go (extendTypeMap seen current ()) (foldr push pending next)
          where
            next = fromMaybe [] (lookupTypeMap graph current)
            push (endpoint, co) todo = (endpoint, co:path) : todo

    finishEndpoint :: Int -> Type -> Type -> Maybe Coercion
    finishEndpoint _ cur tgt
      | sameEndpoint cur tgt = Just (mkNomReflCo cur)
    finishEndpoint fuel cur tgt
      | fuel > 0
      , typeKind cur `tcEqType` typeKind tgt
      = case (splitTyConApp_maybe cur, splitTyConApp_maybe tgt) of
          (Just (tc1, args1), Just (tc2, args2))
            | tc1 == tc2
            , isGenerativeTyCon tc1 Nominal
            , equalLength args1 args2 ->
                mkTyConAppCo Nominal tc1 <$> zipWithM (proveSub (fuel - 1)) args1 args2
          _ -> case (splitAppTy_maybe cur, splitAppTy_maybe tgt) of
            (Just (f1, a1), Just (f2, a2))
              | typeKind a1 `tcEqType` typeKind a2 ->
                  mkAppCo <$> proveSub (fuel - 1) f1 f2 <*> proveSub (fuel - 1) a1 a2
            _ -> Nothing
      | otherwise = Nothing

    proveSub :: Int -> Type -> Type -> Maybe Coercion
    proveSub fuel a b
      | sameEndpoint a b = Just (mkNomReflCo a)
      | fuel <= 0 = Nothing
      -- A call can also match by structure.
      -- See Note [Opaque call indices].
      | isOpaqueTermIndex a = findPath fuel a b <|> finishEndpoint fuel a b
      | isOpaqueTermIndex b = (mkSymCo <$> findPath fuel b a) <|> finishEndpoint fuel a b
      | otherwise = finishEndpoint fuel a b

    graph = foldl' addArc emptyTypeMap edges

    addArc arcs (from, to, co)
      | isPathNode from = alterTM from (Just . ((to, co):) . fromMaybe []) arcs
      | otherwise = arcs

    -- A path goes through retained indices and through promoted constructor
    -- applications. See Note [Paths through a constructor].
    isPathNode ty = isOpaqueTermIndex ty || is_promoted_con ty
    is_promoted_con ty
      | Just (tc, _) <- splitTyConApp_maybe ty = isPromotedDataCon tc
      | otherwise = False

    sameEndpoint left right = left `tcEqType` right && typeKind left `tcEqType` typeKind right

    edges = foldIrreds addEdges irreds []

    addEdges irred rest
      | ev@CtGiven {} <- irredCtEvidence irred
      , EqPred NomEq left right <- classifyCtEvidence ev
      = givenEdges left right (ctEvCoercion ev) rest
      | otherwise = rest

    givenEdges left@(CastTy {}) right co rest =
      uncastEdge left right co (uncastEdge right left (mkSymCo co) rest)
    givenEdges left right@(CastTy {}) co rest =
      uncastEdge right left (mkSymCo co) rest
    givenEdges left right co rest
      | isOpaqueTermIndex left || isOpaqueTermIndex right
      , typeKind left `tcEqType` typeKind right
      = bothDirections left right co rest
      | otherwise = rest

    uncastEdge (CastTy ty kind_co) other co rest =
      bothDirections ty other (mkGReflRightCo Nominal ty kind_co `mkTransCo` co) rest
    uncastEdge _ _ _ rest = rest

    bothDirections left right co rest =
      (left, right, co) : (right, left, mkSymCo co) : rest

{- Note [Using casted index Givens]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
An HRefl match on xs :~~: 'VNil binds a kind equality and a nominal
Given ('VNil |> ck) ~# xs. Keeping the cast keeps both kinds equal.
Reconstructing HRefl can still ask for the original heterogeneous
index equality. First try the ordinary matching rule. If it fails,
use the scoped Given with one endpoint cast and compare the endpoints
before transport, including their kinds. Apply the kind coercion in
the Wanted proof.

A retained package can carry xs :~~: 'VNil and ys :~~: xs. Matching both
proofs supplies two Givens. The Wanted ys :~~: 'VNil can use their
composition. Undo a kind cast if the Given has one. Follow the available
nominal proofs through opaque retained indices and compose the path to
the Wanted endpoint. The Givens stay homogeneous in their original scopes.

Canonical type-variable rewriting uses the terminating substitution in
the inert equalities. An opaque retained index cannot be a substitution
key. Here the direct lookup remains the fast path. If it fails, index
the scoped nominal Givens by their retained endpoints. Use TypeMap for
both adjacency and visited endpoints. The keys include the retained Id
and its kind. A path can follow each endpoint at most once. Each visit
adds its outgoing proofs to the work list once. A proof with a
non-retained endpoint can finish the path. It cannot extend the search.
Compose only the successful path. This creates no new constraints.

See Note [Opaque runtime index equalities] in GHC.Tc.Solver.Equality.
-}

setIrredIfWanted :: CtEvidence -> SwapFlag -> CtEvidence -> TcS ()
-- Irreds can be equalities or dictionaries
setIrredIfWanted ev_dest swap ev_source
  | CtWanted (WantedCt { ctev_dest = dest }) <- ev_dest
  = case dest of
      HoleDest {} -> setWantedEq dest $
                     CPH { cph_co    = maybeSymCo swap (ctEvCoercion ev_source)
                         , cph_holes = ctEvCoHoleSet ev_source }
                     -- See Note [Holes in evidence for equal irreducibles].

      EvVarDest {} -> assertPpr (swap==NotSwapped) (ppr ev_dest $$ ppr ev_source) $
                         -- findMatchingIrreds only returns IsSwapped for equalities
                      setWantedDict dest EvCanonical (ctEvTerm ev_source)
  | otherwise
  = return ()

{- Note [Holes in evidence for equal irreducibles]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
When a matching irreducible solves a Wanted equality, its coercion
comes from the source constraint. A Given contributes no hole. A Wanted
contributes its source hole, also when the coercion is symmetric.
Recording the destination hole here makes zonkCoHoleSet follow that
hole back to itself when another Wanted asks for its rewriters.
See Note [Coercion holes] in GHC.Core.TyCo.Rep.
-}

{- Note [Multiple matching irreds]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
You might think that it's impossible to have multiple irreds all match the
work item; after all, interactIrred looks for matches and solves one from the
other. However, note that interacting insoluble, non-droppable irreds does not
do this matching. We thus might end up with several insoluble, non-droppable,
matching irreds in the inert set. When another irred comes along that we have
not yet labeled insoluble, we can find multiple matches. These multiple matches
cause no harm, but it would be wrong to ASSERT that they aren't there (as we
once had done). This problem can be tickled by typecheck/should_compile/holes.

Note [Insoluble irreds]
~~~~~~~~~~~~~~~~~~~~~~~
We don't allow an /insoluble/ Wanted to be solved from another identical
Wanted.  We want to keep all the insoluble Wanteds distinct, so that we get
distinct error messages with -fdefer-type-errors

However we /do/ allow an insoluble constraint (Given or Wanted) to be solved
from an identical insoluble Given.  This might seem a little odd, but there is
lots of discussion in #23413 and #17543.  We currently implement the PermissivePlan
of #23413.  An alternative would be the LibertarianPlan, but that is harder to
implemnent.

By "identical" we include swapping.  See Note [Solving irreducible equalities]
in GHC.Tc.Solver.InertSet.

Test cases that are involved bkpfail24.run, T15450, GivenForallLoop, T20189, T8392a.
-}

{- *********************************************************************
*                                                                      *
*                      Quantified constraints
*                                                                      *
********************************************************************* -}

tryQCsIrredCt :: IrredCt -> SolverStage ()
-- Try local quantified constraints for
-- and CIrredCan e.g.  (c a)
tryQCsIrredCt (IrredCt { ir_ev = ev })
  = Stage $ case ev of
      CtGiven {}
        -> continueWith ()
      CtWanted (WantedCt { ctev_dest = HoleDest {} })
        -> continueWith ()
           -- Wanted equalities carry a CoercionHole, not a dictionary EvVar.
           -- Equalities consult quantified constraints through lookup_eq_in_qcis.
      CtWanted wev@(WantedCt { ctev_loc = loc })
        -> do { res <- matchLocalInst (wantedCtPredType wev) loc
              ; case res of
                  OneInst {} -> do { chooseInstance wev res
                                   ; stopWith ev "Irred (solved wanted)" }
                  _          -> continueWith () }
