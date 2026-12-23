-- | Difference-constraint solver, directional size subtyping, polarized size
-- variance inference, and static datatype well-formedness checks for
-- @-XSizedTypes@.
-- See Note [Difference-constraint solver for SizedTypes] and
-- Note [Polarized size variance].
module GHC.Core.Size
  ( -- * Difference-constraint graph and ordering solver
    SizeOrdGiven
  , SizeSubGiven
  , SizeGraph
  , mkSizeGraph
  , mkSizeGraphPure
  , sizeGraphHasContradiction
  , solveSizeOrd
  , entailsSizeOrd
  , entailsSizeStrictDecrease
  , entailsSizeWeakDecrease
  , splitSizeUp
  , mkSizeUps

    -- * Directional size subtyping solver
  , solveSizeSub

    -- * Polarized size variance and datatype checks
  , joinSizeVariance
  , flipSizeVariance
  , composeSizeVariance
  , inferSizeVariances
  , freshSizeTyVar
  , freshExtSizeTyVar
  , expandDelayedBody
  , expandClosedPure
  , checkSizedDatatypeRecDecrease
  , SizeInspectionFailure(..)
  , findSizeInspection
  , CloseCoFailure(..)
  , checkCloseCoTarget
  ) where

import GHC.Prelude

import GHC.Builtin.KnownKeys
  ( finTyConKey, inftyTyConKey, size0TyConKey, sizeMaxTyConKey, sizeUpTyConKey, hasKey )
import GHC.Builtin.Uniques (mkBuiltinUnique)
import GHC.Builtin.WiredIn.Size
import GHC.Builtin.WiredIn.Types (liftedRepTy, manyDataConTy, unmatchableDataConTy)

import GHC.Core (CoreExpr, Expr(..), mkTyApps)
import GHC.Core.Coercion (mkNomReflCo, mkSymCo, mkTyConAppCo)
import GHC.Core.Coercion.Axiom (CoAxBranch(..), coAxiomBranches, fromBranches)
import GHC.Core.DataCon (DataCon, dataConFullSig, dataConImplBangs, eqSpecPair, isBanged)
import GHC.Core.FamInstEnv (FamInstEnvs, normaliseTypeWithFuel)
import GHC.Core.Map.Type (TypeMap, emptyTypeMap, extendTypeMap, lookupTypeMap)
import GHC.Core.Multiplicity (scaledMult, scaledThing)
import GHC.Core.Reduction (Reduction(..), reductionReducedType)
import GHC.Core.TyCo.Compare (eqType, tcEqType)
import GHC.Core.TyCo.FVs (tyCoVarsOfCo, tyCoVarsOfType)
import GHC.Core.TyCo.Rep (Type(..))
import GHC.Core.TyCon
  ( Role(..)
  , SizeVariance(..)
  , TyCon
  , closedFamilyTyConCoAxiom_maybe
  , isAbstractTyCon
  , isAlgTyCon
  , isAssumedTrustedTyCon
  , isClassTyCon
  , isCoinductiveTyCon
  , isFamilyTyCon
  , isTypeSynonymTyCon
  , tyConArity
  , tyConDataCons
  , tyConName
  , tyConSizeVariance
  , tyConSizeVariances
  , tyConTyVars
  )
import GHC.Core.Type
  ( coreFullView
  , expandTypeSynonyms
  , getRuntimeRep
  , getTyVar_maybe
  , isLiftedTypeKind
  , mkAppTy
  , mkTyConApp
  , mkTyVarTy
  , mkTyVarTys
  , splitAppTys
  , splitFunTy_maybe
  , splitTyConApp_maybe
  , substTy
  , substTyWithUnchecked
  , typeKind
  )
import GHC.Core.Unify (tcMatchTys)
import GHC.Core.Utils (mkCast)
import GHC.Types.Id (mkLocalId)
import GHC.Types.Name (Name, mkSystemName)
import GHC.Types.Name.Env (NameEnv, lookupNameEnv, mkNameEnv)
import GHC.Types.Name.Occurrence (mkTyVarOcc, mkVarOcc)
import GHC.Types.Name.Set (NameSet, elemNameSet, emptyNameSet, extendNameSet)
import GHC.Types.Var (TyVar, binderType, binderVar, isInvisibleFunArg, isVisibleFunArg, mkTyVar, tyVarKind, varType)
import GHC.Types.Var.Set
  ( VarSet
  , delVarSet
  , elemVarSet
  , emptyVarSet
  , extendVarSet
  , intersectsVarSet
  , mkVarSet
  , unionVarSet
  )
import GHC.Utils.Misc (count, equalLength)

import Control.Applicative ((<|>))
import Control.Monad (foldM)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.Maybe (fromMaybe, isJust, isNothing, mapMaybe)

{- Note [Difference-constraint solver for SizedTypes]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Every atomic @Size@ term normalizes to @u + c@, where @u@ is a non-@SizeUp@
base type (a @Size@ 'TyVar', @Size0@, or @SizeMax a b@) and @c >= 0@ counts
nested @SizeUp@ applications. Every atomic constraint normalizes to a
difference bound @u - v <= w@:

  * @(u + c1) <=# (v + c2)@ becomes @u --(w = c2 - c1)--> v@.
  * @(u + c1) <#  (v + c2)@ becomes @u --(w = c2 - c1 - 1)--> v@.

Each directed edge @u --(w, p)--> v@ carries an explicit zero-bit Core
evidence term @p@ with the invariant:

  * if @w >= 0@: @p :: u <=# SizeUp^w v@
  * if @w <  0@: @p :: SizeUp^(-w) u <=# v@

Axiom edges @Size0 --(0)--> v@ (via @sizeZeroLe#@) and @a --(0)--> SizeMax a b@
/ @b --(0)--> SizeMax a b@ (via @sizeMaxL#@ / @sizeMaxR#@) are added for every
node in the graph. A negative cycle (such as @j <# Size0@, which forms the
cycle @j --(-1)--> Size0 --(0)--> j@) proves inconsistency and is reported to
GHC.Tc.Solver and GHC.HsToCore.Pmc.

Shortest-path relaxation (Bellman-Ford, O(|V| * |E|)) finds the tightest bound
@dist(u, v) = w@. When @w <= req_w@, the solver reconstructs a Core-Lint-valid
evidence expression from the simple shortest path using only the 16 wired-in
@size*#@ ordering combinators.

See Note [Solver architecture and Agda WarshallSolver reference].
-}

{- Note [Solver architecture and Agda WarshallSolver reference]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Phase 1 solves size constraints over rigid, explicit sizes only. Bellman-Ford
gives exact shortest paths and lets the solver reconstruct minimal zero-bit
Core @size*#@ evidence expressions directly from each witness path.

When Phase 2 introduces flexible size meta-variables during implicit
@SizeSub#@ elaboration, the solver can keep Bellman-Ford as a rigid fast path
and fall back to Agda's @Agda.TypeChecking.SizedTypes.WarshallSolver@
all-pairs dioid closure when flexible size meta-variables are present.
-}

-- | A Given size ordering constraint together with its Core evidence term.
type SizeOrdGiven = (SizeOrdRel, Type, Type, CoreExpr)

-- | A Given directional size subtyping constraint @(rep, a, b, ev)@.
type SizeSubGiven = (Type, Type, Type, CoreExpr)

-- | Peel all outer @SizeUp@ constructors from a @Size@ type.
splitSizeUp :: Type -> (Type, Int)
splitSizeUp = go 0
  where
    go !n ty = case splitTyConApp_maybe (coreFullView ty) of
      Just (tc, [inner]) | tc `hasKey` sizeUpTyConKey -> go (n + 1) inner
      _ -> (coreFullView ty, n)

-- | Wrap a base @Size@ type in @n >= 0@ @SizeUp@ constructors.
mkSizeUps :: Type -> Int -> Type
mkSizeUps base n
  | n <= 0    = base
  | otherwise = mkSizeUpTy (mkSizeUps base (n - 1))

-- ---------------------------------------------------------------------------
-- Core evidence combinator builders
-- ---------------------------------------------------------------------------

evReflLe :: Type -> Type -> CoreExpr
evReflLe k i = Var sizeReflLeId `mkTyApps` [k, i]

evZeroLe :: Type -> CoreExpr
evZeroLe i = Var sizeZeroLeId `mkTyApps` [i]

evUpLt :: Type -> CoreExpr
evUpLt i = Var sizeUpLtId `mkTyApps` [i]

evTransLe :: Type -> Type -> Type -> Type -> CoreExpr -> CoreExpr -> CoreExpr
evTransLe k i j m p1 p2 =
  Var sizeTransLeId `mkTyApps` [k, i, j, m] `App` p1 `App` p2

evTransLtLe :: Type -> Type -> Type -> Type -> CoreExpr -> CoreExpr -> CoreExpr
evTransLtLe k i j m p1 p2 =
  Var sizeTransLtLeId `mkTyApps` [k, i, j, m] `App` p1 `App` p2

evTransLeLt :: Type -> Type -> Type -> Type -> CoreExpr -> CoreExpr -> CoreExpr
evTransLeLt k i j m p1 p2 =
  Var sizeTransLeLtId `mkTyApps` [k, i, j, m] `App` p1 `App` p2

evLtToLe :: Type -> Type -> CoreExpr -> CoreExpr
evLtToLe i j p = Var sizeLtToLeId `mkTyApps` [i, j] `App` p

evUpMonoLe :: Type -> Type -> CoreExpr -> CoreExpr
evUpMonoLe i j p = Var sizeUpMonoLeId `mkTyApps` [i, j] `App` p

evUpMonoLt :: Type -> Type -> CoreExpr -> CoreExpr
evUpMonoLt i j p = Var sizeUpMonoLtId `mkTyApps` [i, j] `App` p

evLtUp :: Type -> Type -> CoreExpr -> CoreExpr
evLtUp i j p = Var sizeLtUpId `mkTyApps` [i, j] `App` p

evUpLe :: Type -> Type -> CoreExpr -> CoreExpr
evUpLe i j p = Var sizeUpLeId `mkTyApps` [i, j] `App` p

evMaxL :: Type -> Type -> CoreExpr
evMaxL a b = Var sizeMaxLId `mkTyApps` [a, b]

evMaxR :: Type -> Type -> CoreExpr
evMaxR a b = Var sizeMaxRId `mkTyApps` [a, b]

evMaxLubLe :: Type -> Type -> Type -> CoreExpr -> CoreExpr -> CoreExpr
evMaxLubLe a b k p1 p2 =
  Var sizeMaxLubLeId `mkTyApps` [a, b, k] `App` p1 `App` p2

evMaxLubLt :: Type -> Type -> Type -> Type -> CoreExpr -> CoreExpr -> CoreExpr
evMaxLubLt kd a b m p1 p2 =
  Var sizeMaxLubLtId `mkTyApps` [kd, a, b, m] `App` p1 `App` p2

evFinInf :: Type -> CoreExpr
evFinInf i = Var sizeFinInfId `mkTyApps` [i]

evLeInf :: Type -> CoreExpr
evLeInf s = Var sizeLeInfId `mkTyApps` [s]

evExtZeroLe :: Type -> CoreExpr
evExtZeroLe s = Var sizeExtZeroLeId `mkTyApps` [s]

evFinMonoLe :: Type -> Type -> CoreExpr -> CoreExpr
evFinMonoLe i j p = Var sizeFinMonoLeId `mkTyApps` [i, j] `App` p

evFinUnpackLe :: Type -> Type -> CoreExpr -> CoreExpr
evFinUnpackLe i j p = Var sizeFinUnpackLeId `mkTyApps` [i, j] `App` p

evFinLt :: Type -> Type -> CoreExpr -> CoreExpr
evFinLt i j p = Var sizeFinLtId `mkTyApps` [i, j] `App` p

evFinUnpackLt :: Type -> Type -> CoreExpr -> CoreExpr
evFinUnpackLt i j p = Var sizeFinUnpackLtId `mkTyApps` [i, j] `App` p

evExtUpLe :: Type -> Type -> CoreExpr -> CoreExpr
evExtUpLe i s p = Var sizeExtUpLeId `mkTyApps` [i, s] `App` p

evExtLtToUpLe :: Type -> Type -> CoreExpr -> CoreExpr
evExtLtToUpLe i s p = Var sizeExtLtToUpLeId `mkTyApps` [i, s] `App` p

evExtMaxLubLe :: Type -> Type -> Type -> CoreExpr -> CoreExpr -> CoreExpr
evExtMaxLubLe a b s p1 p2 =
  Var sizeExtMaxLubLeId `mkTyApps` [a, b, s] `App` p1 `App` p2

-- | Convert @p :: a <# b@ (bounded @Size@) into @SizeUp a <=# b@.
ltToUpLe :: Type -> Type -> CoreExpr -> CoreExpr
ltToUpLe a b p = evLtUp (mkSizeUpTy a) b (evUpMonoLt a b p)

-- | Apply @sizeUpMonoLe#@ @k >= 0@ times to @p :: a <=# b@.
liftUpLe :: Int -> Type -> Type -> CoreExpr -> CoreExpr
liftUpLe k a b p
  | k <= 0    = p
  | otherwise =
      let p' = liftUpLe (k - 1) a b p
      in evUpMonoLe (mkSizeUps a (k - 1)) (mkSizeUps b (k - 1)) p'

-- | Apply @sizeUpMonoLt#@ @k >= 0@ times to @p :: a <# b@.
liftUpLt :: Int -> Type -> Type -> CoreExpr -> CoreExpr
liftUpLt k a b p
  | k <= 0    = p
  | otherwise =
      let p' = liftUpLt (k - 1) a b p
      in evUpMonoLt (mkSizeUps a (k - 1)) (mkSizeUps b (k - 1)) p'

-- | Strip @k >= 0@ matching @SizeUp@ constructors from both sides of
-- @p :: (a + k) <=# (b + k)@, returning @a <=# b@.
peelUpLe :: Int -> Type -> Type -> CoreExpr -> CoreExpr
peelUpLe k a b p
  | k <= 0    = p
  | otherwise =
      let a' = mkSizeUps a (k - 1)
          b' = mkSizeUps b (k - 1)
          p1 = evLtUp a' b' (evUpLe a' (mkSizeUpTy b') p)
      in peelUpLe (k - 1) a b p1

-- | Weaken a bounded @Size@ edge proof @EdgeProof u v w1@ to @EdgeProof u v w2@
-- where @w1 <= w2@.
weakenEdgeProof :: Type -> Type -> Int -> Int -> CoreExpr -> CoreExpr
weakenEdgeProof u v w1 w2 p
  | w1 >= w2  = p
  | w1 >= 0   =
      -- p :: u <=# v + w1; step up RHS by (w2 - w1).
      let step_proof cur_w cur_p
            | cur_w >= w2 = cur_p
            | otherwise   =
                let rhs_cur  = mkSizeUps v cur_w
                    rhs_next = mkSizeUpTy rhs_cur
                    step     = evLtToLe rhs_cur rhs_next (evUpLt rhs_cur)
                in step_proof (cur_w + 1) (evTransLe sizeTy u rhs_cur rhs_next cur_p step)
      in step_proof w1 p
  | otherwise =
      -- p :: u + (-w1) <=# v; strip one SizeUp on LHS (via u + (k-1) <=# u + k <=# v)
      -- until w1 reaches w2 or 0, then step RHS if w2 > 0.
      let k        = -w1
          lhs_prev = mkSizeUps u (k - 1)
          lhs_cur  = mkSizeUpTy lhs_prev
          step     = evLtToLe lhs_prev lhs_cur (evUpLt lhs_prev)
          p_next   = evTransLe sizeTy lhs_prev lhs_cur v step p
      in weakenEdgeProof u v (w1 + 1) w2 p_next

-- | Lift a bounded @Size@ edge proof @EdgeProof a b w_cur@ to a proof of
-- @(a + c_a) <=# (b + c_b)@, given @w_cur <= c_b - c_a@ and @c_a, c_b >= 0@.
liftEdgeToOffsets :: Type -> Type -> Int -> Int -> Int -> CoreExpr -> CoreExpr
liftEdgeToOffsets a b w_cur c_a c_b p =
  let w_target = c_b - c_a
      p_req    = weakenEdgeProof a b w_cur w_target p
  in if w_target >= 0
       then liftUpLe c_a a (mkSizeUps b w_target) p_req
       else liftUpLe c_b (mkSizeUps a (-w_target)) b p_req

-- | Compose bounded @Size@ @EdgeProof u m w1@ and @EdgeProof m v w2@ into
-- @EdgeProof u v (w1 + w2)@.
composeEdgeProof :: Type -> Type -> Type -> Int -> Int -> CoreExpr -> CoreExpr -> CoreExpr
composeEdgeProof u m v w1 w2 p1 p2
  | w1 >= 0 && w2 >= 0 =
      let p2' = liftUpLe w1 m (mkSizeUps v w2) p2
      in evTransLe sizeTy u (mkSizeUps m w1) (mkSizeUps v (w1 + w2)) p1 p2'
  | w1 < 0 && w2 < 0 =
      let p1' = liftUpLe (-w2) (mkSizeUps u (-w1)) m p1
      in evTransLe sizeTy (mkSizeUps u (-(w1 + w2))) (mkSizeUps m (-w2)) v p1' p2
  | w1 >= 0 && w2 < 0 =
      let w = w1 + w2
      in if w >= 0
           then let p2' = liftUpLe w (mkSizeUps m (-w2)) v p2
                in evTransLe sizeTy u (mkSizeUps m w1) (mkSizeUps v w) p1 p2'
           else let d   = -w
                    p1' = liftUpLe d u (mkSizeUps m w1) p1
                in evTransLe sizeTy (mkSizeUps u d) (mkSizeUps m (-w2)) v p1' p2
  | otherwise =
      -- w1 < 0 && w2 >= 0
      let p12 = evTransLe sizeTy (mkSizeUps u (-w1)) m (mkSizeUps v w2) p1 p2
          k   = min (-w1) w2
      in if w1 + w2 >= 0
           then peelUpLe k u (mkSizeUps v (w1 + w2)) p12
           else peelUpLe k (mkSizeUps u (-(w1 + w2))) v p12

-- ---------------------------------------------------------------------------
-- Difference-constraint graph (unified Size + ExtSize)
-- ---------------------------------------------------------------------------

data SizeEdge = SizeEdge
  { se_from   :: !Int
  , se_to     :: !Int
  , se_weight :: !Int
  , se_proof  :: CoreExpr
  }

-- | Local weighted directed graph of normalized @Size@ and @ExtSize@
-- difference constraints.
--
-- Every node has kind @Size@ or @ExtSize@ (never @Fin _@; @Fin (u + c)@ is
-- represented by the @Size@ node @u@ with offset @c@). Edge proofs satisfy the
-- four-quadrant invariant:
--   * @Size -> Size@: @w >= 0@ means @u <=# v + w@; @w < 0@ means @u + (-w) <=# v@.
--   * @Size -> ExtSize@: @w <= 0@ and @Fin (u + (-w)) <=# v@.
--   * @ExtSize -> Size@: @w >= 0@ and @u <=# Fin (v + w)@.
--   * @ExtSize -> ExtSize@: @w == 0@ and @u <=# v@.
data SizeGraph = SizeGraph
  { sg_count   :: !Int
  , sg_nodes   :: !(IM.IntMap Type)
  , sg_index   :: !(TypeMap Int)
  , sg_edges   :: ![SizeEdge]
  , sg_maxs    :: ![(Int, Int, Int)] -- ^ (node_id, left_id, right_id) for SizeMax nodes
  , sg_unsat   :: !Bool
  }

data GraphBuilder = GraphBuilder
  { gb_count :: !Int
  , gb_nodes :: !(IM.IntMap Type)
  , gb_index :: !(TypeMap Int)
  , gb_edges :: ![SizeEdge]
  , gb_maxs  :: ![(Int, Int, Int)]
  }

emptyBuilder :: GraphBuilder
emptyBuilder = GraphBuilder 0 IM.empty emptyTypeMap [] []

internNode :: Type -> GraphBuilder -> (Int, GraphBuilder)
internNode raw_ty gb =
  let ty = coreFullView raw_ty
  in case lookupTypeMap (gb_index gb) ty of
       Just idx -> (idx, gb)
       Nothing  ->
         let idx = gb_count gb
             gb1 = gb { gb_count = idx + 1
                      , gb_nodes = IM.insert idx ty (gb_nodes gb)
                      , gb_index = extendTypeMap (gb_index gb) ty idx
                      }
         in case splitTyConApp_maybe ty of
              Just (tc, [a, b])
                | tc `hasKey` sizeMaxTyConKey ->
                    let (a_base, a_c) = splitSizeUp a
                        (b_base, b_c) = splitSizeUp b
                        (ia, gb2) = internNode a_base gb1
                        (ib, gb3) = internNode b_base gb2
                        gb4 = addRawEdge ia idx (-a_c) (evMaxL a b)
                            $ addRawEdge ib idx (-b_c) (evMaxR a b) gb3
                        gb5 | a_c == 0 && b_c == 0
                            = gb4 { gb_maxs = (idx, ia, ib) : gb_maxs gb4 }
                            | otherwise = gb4
                    in (idx, gb5)
              _ -> (idx, gb1)

addRawEdge :: Int -> Int -> Int -> CoreExpr -> GraphBuilder -> GraphBuilder
addRawEdge u v w p gb =
  gb { gb_edges = SizeEdge u v w p : gb_edges gb }

-- | Add a Given constraint @(rel, lhs, rhs, ev)@ to the builder, decomposing
-- outer @SizeMax@ on the left conjunctively and unpacking @Fin@ wrappers.
addGivenFact :: SizeOrdGiven -> GraphBuilder -> GraphBuilder
addGivenFact (rel, lhs0, rhs0, ev0) gb
  | not (isAnySizeKind k_l && isAnySizeKind k_r) = gb
  -- Both Size
  | isSizeKind k_l && isSizeKind k_r =
      let (u, c1) = splitSizeUp lhs
          (v, c2) = splitSizeUp rhs
      in case splitTyConApp_maybe u of
           Just (tc, [a, b])
             | tc `hasKey` sizeMaxTyConKey ->
                 let lhs_a = mkSizeUps a c1
                     lhs_b = mkSizeUps b c1
                     le_a  = liftUpLe c1 a u (evMaxL a b)
                     le_b  = liftUpLe c1 b u (evMaxR a b)
                     ev_a  = case rel of
                               SizeLe -> evTransLe   sizeTy lhs_a lhs rhs le_a ev0
                               SizeLt -> evTransLeLt sizeTy lhs_a lhs rhs le_a ev0
                     ev_b  = case rel of
                               SizeLe -> evTransLe   sizeTy lhs_b lhs rhs le_b ev0
                               SizeLt -> evTransLeLt sizeTy lhs_b lhs rhs le_b ev0
                 in addGivenFact (rel, lhs_b, rhs, ev_b)
                  $ addGivenFact (rel, lhs_a, rhs, ev_a) gb
           _ ->
             let (c1', le_ev) = case rel of
                   SizeLe -> (c1, ev0)
                   SizeLt -> (c1 + 1, ltToUpLe lhs rhs ev0)
                 k  = min c1' c2
                 w  = c2 - c1'
                 ep = if w >= 0
                        then peelUpLe k u (mkSizeUps v w) le_ev
                        else peelUpLe k (mkSizeUps u (-w)) v le_ev
                 (iu, gb1) = internNode u gb
                 (iv, gb2) = internNode v gb1
             in addRawEdge iu iv w ep gb2

  -- Size <# ExtSize
  | SizeLt <- rel
  , isSizeKind k_l && isExtSizeKind k_r =
      case splitFinTy_maybe rhs of
        Just r_fin ->
          addGivenFact (SizeLt, lhs, r_fin, evFinUnpackLt lhs r_fin ev0) gb
        Nothing
          | isInftyTy rhs ->
              let (u, _) = splitSizeUp lhs
                  (_, gb1) = internNode u gb
                  (_, gb2) = internNode inftyTy gb1
              in gb2
          | otherwise ->
              let (u, c1) = splitSizeUp lhs
              in case splitTyConApp_maybe u of
                   Just (tc, [a, b])
                     | tc `hasKey` sizeMaxTyConKey ->
                         let lhs_a = mkSizeUps a c1
                             lhs_b = mkSizeUps b c1
                             le_a  = liftUpLe c1 a u (evMaxL a b)
                             le_b  = liftUpLe c1 b u (evMaxR a b)
                             ev_a  = evTransLeLt extSizeTy lhs_a lhs rhs le_a ev0
                             ev_b  = evTransLeLt extSizeTy lhs_b lhs rhs le_b ev0
                         in addGivenFact (SizeLt, lhs_b, rhs, ev_b)
                          $ addGivenFact (SizeLt, lhs_a, rhs, ev_a) gb
                   _ ->
                     let ev_up     = evExtLtToUpLe lhs rhs ev0
                         (iu, gb1) = internNode u gb
                         (is, gb2) = internNode rhs gb1
                     in addRawEdge iu is (-(c1 + 1)) ev_up gb2

  -- ExtSize <=# ExtSize
  | SizeLe <- rel
  , isExtSizeKind k_l && isExtSizeKind k_r =
      case (splitFinTy_maybe lhs, splitFinTy_maybe rhs) of
        (Just l_fin, Just r_fin) ->
          addGivenFact (SizeLe, l_fin, r_fin, evFinUnpackLe l_fin r_fin ev0) gb
        (Just l_fin, Nothing)
          | isInftyTy rhs ->
              let (u, _) = splitSizeUp l_fin
                  (_, gb1) = internNode u gb
                  (_, gb2) = internNode inftyTy gb1
              in gb2
          | otherwise ->
              let (u, c1) = splitSizeUp l_fin
              in case splitTyConApp_maybe u of
                   Just (tc, [a, b])
                     | tc `hasKey` sizeMaxTyConKey ->
                         let l_a  = mkSizeUps a c1
                             l_b  = mkSizeUps b c1
                             le_a = evFinMonoLe l_a l_fin (liftUpLe c1 a u (evMaxL a b))
                             le_b = evFinMonoLe l_b l_fin (liftUpLe c1 b u (evMaxR a b))
                             ev_a = evTransLe extSizeTy (mkFinTy l_a) lhs rhs le_a ev0
                             ev_b = evTransLe extSizeTy (mkFinTy l_b) lhs rhs le_b ev0
                         in addGivenFact (SizeLe, mkFinTy l_b, rhs, ev_b)
                          $ addGivenFact (SizeLe, mkFinTy l_a, rhs, ev_a) gb
                   _ ->
                     let (iu, gb1) = internNode u gb
                         (is, gb2) = internNode rhs gb1
                     in addRawEdge iu is (-c1) ev0 gb2
        (Nothing, Just r_fin) ->
          let (v, c2)   = splitSizeUp r_fin
              (is, gb1) = internNode lhs gb
              (iv, gb2) = internNode v gb1
          in addRawEdge is iv c2 ev0 gb2
        (Nothing, Nothing)
          | lhs `tcEqType` rhs || isInftyTy rhs ->
              let (_, gb1) = internNode lhs gb
                  (_, gb2) = internNode rhs gb1
              in gb2
          | otherwise ->
              let (is1, gb1) = internNode lhs gb
                  (is2, gb2) = internNode rhs gb1
              in addRawEdge is1 is2 0 ev0 gb2

  | otherwise = gb
  where
    lhs = coreFullView lhs0
    rhs = coreFullView rhs0
    k_l = typeKind lhs
    k_r = typeKind rhs

-- | Build a difference-constraint graph from Given size ordering constraints.
mkSizeGraph :: [SizeOrdGiven] -> SizeGraph
mkSizeGraph givens =
  let gb0 = foldl' (flip addGivenFact) emptyBuilder givens
      (zero_idx, gb1) = internNode size0Ty gb0
      -- Add Size0 <=# v for Size nodes and Fin Size0 <=# s for ExtSize nodes.
      gb2 = IM.foldlWithKey'
              (\acc idx ty ->
                 if idx == zero_idx
                   then acc
                   else if isSizeKind (typeKind ty)
                     then addRawEdge zero_idx idx 0 (evZeroLe ty) acc
                     else if isExtSizeKind (typeKind ty)
                       then addRawEdge zero_idx idx 0 (evExtZeroLe ty) acc
                       else acc)
              gb1 (gb_nodes gb1)
      -- When Infty is present in the graph, add s <=# Infty for every ExtSize node s /= Infty.
      gb3 = case lookupTypeMap (gb_index gb2) inftyTy of
              Nothing -> gb2
              Just inf_idx ->
                IM.foldlWithKey'
                  (\acc idx ty ->
                     if idx /= inf_idx && isExtSizeKind (typeKind ty)
                       then addRawEdge idx inf_idx 0 (evLeInf ty) acc
                       else acc)
                  gb2 (gb_nodes gb2)
      unsat = hasNegativeCycle (gb_count gb3) (gb_edges gb3)
                || inftyReachesSizeNode (gb_nodes gb3) (gb_index gb3) (gb_edges gb3)
      base_g = SizeGraph
        { sg_count = gb_count gb3
        , sg_nodes = gb_nodes gb3
        , sg_index = gb_index gb3
        , sg_edges = gb_edges gb3
        , sg_maxs  = gb_maxs gb3
        , sg_unsat = unsat
        }
  in closeSizeMaxUpperBounds base_g

-- | Return 'True' when @Infty@ has a directed path to any bounded @Size@ node
-- (proving @Infty <=# Fin (u + c)@, which is contradictory for every @c@).
inftyReachesSizeNode :: IM.IntMap Type -> TypeMap Int -> [SizeEdge] -> Bool
inftyReachesSizeNode nodes idx_map edges = case lookupTypeMap idx_map inftyTy of
  Nothing      -> False
  Just inf_idx -> bfs (IS.singleton inf_idx) [inf_idx]
  where
    adj = foldl' (\m (SizeEdge u v _ _) -> IM.insertWith (++) u [v] m) IM.empty edges
    bfs _ [] = False
    bfs seen (cur : queue) =
      let nexts = filter (`IS.notMember` seen) (IM.findWithDefault [] cur adj)
      in any (\nxt -> isSizeKind (typeKind (nodes IM.! nxt))) nexts
           || bfs (foldl' (flip IS.insert) seen nexts) (queue ++ nexts)

-- | Build a difference-constraint graph without synthesizing real Core terms
-- (for boolean entailment queries in datatype checking and SizeChange).
mkSizeGraphPure :: [(SizeOrdRel, Type, Type)] -> SizeGraph
mkSizeGraphPure facts =
  mkSizeGraph [ (rel, l, r, Var sizeTokenId) | (rel, l, r) <- facts ]

-- | Return 'True' when the Given size constraints have a contradiction
-- (either a negative cycle or @Infty@ reaching a bounded @Size@ node).
sizeGraphHasContradiction :: SizeGraph -> Bool
sizeGraphHasContradiction = sg_unsat

-- | Bellman-Ford negative-cycle check over all nodes in O(|V| * |E|).
hasNegativeCycle :: Int -> [SizeEdge] -> Bool
hasNegativeCycle n edges
  | n <= 0 || null edges = False
  | otherwise =
      let init_dist = IM.fromList [ (i, 0 :: Int) | i <- [0 .. n - 1] ]
          relax_once dist =
            foldl' (\m (SizeEdge u v w _) ->
                      let du = IM.findWithDefault 0 u m
                          dv = IM.findWithDefault 0 v m
                      in if du + w < dv then IM.insert v (du + w) m else m)
                   dist edges
          iterate_n 0 d = d
          iterate_n k d =
            let d' = relax_once d
            in if d' == d then d else iterate_n (k - 1) d'
          final_dist = iterate_n (n - 1) init_dist
      in any (\(SizeEdge u v w _) ->
                IM.findWithDefault 0 u final_dist + w < IM.findWithDefault 0 v final_dist)
             edges

-- | Derive upper bounds @SizeMax a b <=# t + w@ (and @Fin (SizeMax a b) <=# s@)
-- when both branches @a@ and @b@ already have paths to @t@.
closeSizeMaxUpperBounds :: SizeGraph -> SizeGraph
closeSizeMaxUpperBounds g0
  | sg_unsat g0 || null (sg_maxs g0) = g0
  | otherwise = go (min 4 (length (sg_maxs g0))) g0
  where
    go 0 g = g
    go k g =
      let nodes = sg_nodes g
          new_edges =
            [ SizeEdge m_id t_id w_lub lub_p
            | (m_id, a_id, b_id) <- sg_maxs g
            , t_id <- [0 .. sg_count g - 1]
            , t_id /= m_id
            , let t_ty = nodes IM.! t_id
                  t_is_ext = isExtSizeKind (typeKind t_ty)
            , Just (wa, ca) <- [shortestPathChain g a_id t_id]
            , Just (wb, cb) <- [shortestPathChain g b_id t_id]
            , let w_raw = max wa wb
                  w_lub = max (-1) w_raw
            , not t_is_ext || w_lub <= 0
            , Just pa' <- [composePathToReq nodes a_id t_id w_lub ca]
            , Just pb' <- [composePathToReq nodes b_id t_id w_lub cb]
            , let a_ty  = nodes IM.! a_id
                  b_ty  = nodes IM.! b_id
                  m_ty  = nodes IM.! m_id
                  lub_p
                    | t_is_ext =
                        if w_lub == 0
                          then evExtMaxLubLe a_ty b_ty t_ty pa' pb'
                          else let lt_a = evExtUpLe a_ty t_ty pa'
                                   lt_b = evExtUpLe b_ty t_ty pb'
                                   lt_m = evMaxLubLt extSizeTy a_ty b_ty t_ty lt_a lt_b
                               in evExtLtToUpLe m_ty t_ty lt_m
                    | w_lub >= 0 =
                        evMaxLubLe a_ty b_ty (mkSizeUps t_ty w_lub) pa' pb'
                    | otherwise =
                        -- w_lub == -1: pa' :: SizeUp a <=# t, pb' :: SizeUp b <=# t
                        let lt_a = evUpLe a_ty t_ty pa'
                            lt_b = evUpLe b_ty t_ty pb'
                            lt_m = evMaxLubLt sizeTy a_ty b_ty t_ty lt_a lt_b
                        in ltToUpLe m_ty t_ty lt_m
            , not (hasBetterOrEqEdge g m_id t_id w_lub)
            ]
      in if null new_edges
           then g
           else let edges' = new_edges ++ sg_edges g
                    unsat' = hasNegativeCycle (sg_count g) edges'
                               || inftyReachesSizeNode (sg_nodes g) (sg_index g) edges'
                    g'     = g { sg_edges = edges', sg_unsat = unsat' }
                in if unsat' then g' else go (k - 1) g'

    hasBetterOrEqEdge g u v w =
      case shortestPathChain g u v of
        Just (w0, _) -> w0 <= w
        Nothing      -> False

-- | Single-source Bellman-Ford shortest path from @src@ to @dst@, returning
-- the total weight and edge list without synthesizing proofs yet.
shortestPathChain :: SizeGraph -> Int -> Int -> Maybe (Int, [SizeEdge])
shortestPathChain g src dst
  | src == dst = Just (0, [])
  | otherwise =
      let n = sg_count g
          edges = sg_edges g
          init_d = IM.singleton src (0 :: Int)
          relax (d_map, p_map) =
            foldl' (\(dm, pm) e@(SizeEdge u v w _) ->
                      case IM.lookup u dm of
                        Nothing -> (dm, pm)
                        Just du ->
                          let cand = du + w
                          in case IM.lookup v dm of
                               Just dv | dv <= cand -> (dm, pm)
                               _ -> (IM.insert v cand dm, IM.insert v e pm))
                   (d_map, p_map) edges
          loop 0 st = st
          loop k st@(dm, _) =
            let st'@(dm', _) = relax st
            in if dm' == dm then st else loop (k - 1) st'
          (final_d, final_p) = loop (n - 1) (init_d, IM.empty)
      in do
        total_w <- IM.lookup dst final_d
        chain <- collectChain IS.empty final_p src dst []
        pure (total_w, chain)
  where
    collectChain :: IS.IntSet -> IM.IntMap SizeEdge -> Int -> Int -> [SizeEdge] -> Maybe [SizeEdge]
    collectChain visited pred_map s cur acc
      | cur == s                = Just acc
      | cur `IS.member` visited = Nothing
      | otherwise = do
          e <- IM.lookup cur pred_map
          collectChain (IS.insert cur visited) pred_map s (se_from e) (e : acc)

-- | Collapse a simple path in the unified @Size + ExtSize@ graph and synthesize
-- a Core-Lint-valid edge proof for target weight @req_w@:
--   * @Size -> Size@: @EdgeProof src dst req_w@
--   * @Size -> ExtSize@ (@req_w <= 0@): @Fin (src + (-req_w)) <=# dst@
--   * @ExtSize -> Size@ (@req_w >= 0@): @src <=# Fin (dst + req_w)@
--   * @ExtSize -> ExtSize@ (@req_w == 0@): @src <=# dst@
composePathToReq :: IM.IntMap Type -> Int -> Int -> Int -> [SizeEdge] -> Maybe CoreExpr
composePathToReq nodes src dst req_w raw_chain
  | null raw_chain =
      let src_ty = nodes IM.! src
      in if src /= dst
           then Nothing
           else if isSizeKind (typeKind src_ty)
             then if req_w >= 0
                    then Just (weakenEdgeProof src_ty src_ty 0 req_w (evReflLe sizeTy src_ty))
                    else Nothing
             else if req_w == 0
               then Just (evReflLe extSizeTy src_ty)
               else Nothing
  | otherwise = do
      reduced <- reduceChain raw_chain
      finalize reduced
  where
    isExtIdx i = isExtSizeKind (typeKind (nodes IM.! i))

    -- Step 1: merge adjacent ExtSize->ExtSize edges, collapse interior
    -- Size->ExtSize->Size bridges into Size->Size edges, and merge adjacent
    -- Size->Size edges.
    reduceChain :: [SizeEdge] -> Maybe [SizeEdge]
    reduceChain = mergeSizeRuns . collapseBridges . mergeExtRuns

    mergeExtRuns :: [SizeEdge] -> [SizeEdge]
    mergeExtRuns [] = []
    mergeExtRuns (e1 : e2 : rest)
      | isExtIdx (se_from e1) && isExtIdx (se_to e1) && isExtIdx (se_to e2)
      , se_weight e1 == 0 && se_weight e2 == 0 =
          let u = nodes IM.! se_from e1
              m = nodes IM.! se_to e1
              v = nodes IM.! se_to e2
              e12 = SizeEdge (se_from e1) (se_to e2) 0 (evTransLe extSizeTy u m v (se_proof e1) (se_proof e2))
          in mergeExtRuns (e12 : rest)
    mergeExtRuns (e : rest) = e : mergeExtRuns rest

    collapseBridges :: [SizeEdge] -> [SizeEdge]
    collapseBridges [] = []
    collapseBridges (e1 : e2 : rest)
      | isExtIdx (se_from e1) && isExtIdx (se_to e1) && not (isExtIdx (se_to e2))
      , se_weight e1 == 0 && se_weight e2 >= 0 =
          let s1 = nodes IM.! se_from e1
              s2 = nodes IM.! se_to e1
              v  = nodes IM.! se_to e2
              rhs_fin = mkFinTy (mkSizeUps v (se_weight e2))
              e12 = SizeEdge (se_from e1) (se_to e2) (se_weight e2)
                      (evTransLe extSizeTy s1 s2 rhs_fin (se_proof e1) (se_proof e2))
          in collapseBridges (e12 : rest)
      | not (isExtIdx (se_from e1)) && isExtIdx (se_to e1) && isExtIdx (se_to e2)
      , se_weight e1 <= 0 && se_weight e2 == 0 =
          let u = nodes IM.! se_from e1
              m = nodes IM.! se_to e1
              v = nodes IM.! se_to e2
              lhs_fin = mkFinTy (mkSizeUps u (-(se_weight e1)))
              e12 = SizeEdge (se_from e1) (se_to e2) (se_weight e1)
                      (evTransLe extSizeTy lhs_fin m v (se_proof e1) (se_proof e2))
          in collapseBridges (e12 : rest)
      | not (isExtIdx (se_from e1)) && isExtIdx (se_to e1) && not (isExtIdx (se_to e2))
      , se_weight e1 <= 0 && se_weight e2 >= 0 =
          let u   = nodes IM.! se_from e1
              s   = nodes IM.! se_to e1
              v   = nodes IM.! se_to e2
              c1  = -(se_weight e1)
              c2  = se_weight e2
              u'  = mkSizeUps u c1
              v'  = mkSizeUps v c2
              p_fin = evTransLe extSizeTy (mkFinTy u') s (mkFinTy v') (se_proof e1) (se_proof e2)
              p_sz  = evFinUnpackLe u' v' p_fin
              k     = min c1 c2
              w     = c2 - c1
              p_ep  = if w >= 0
                        then peelUpLe k u (mkSizeUps v w) p_sz
                        else peelUpLe k (mkSizeUps u (-w)) v p_sz
              e12   = SizeEdge (se_from e1) (se_to e2) w p_ep
          in collapseBridges (e12 : rest)
    collapseBridges (e : rest) = e : collapseBridges rest

    mergeSizeRuns :: [SizeEdge] -> Maybe [SizeEdge]
    mergeSizeRuns [] = Just []
    mergeSizeRuns (e1 : e2 : rest)
      | not (isExtIdx (se_from e1)) && not (isExtIdx (se_to e1)) && not (isExtIdx (se_to e2)) =
          let u   = nodes IM.! se_from e1
              m   = nodes IM.! se_to e1
              v   = nodes IM.! se_to e2
              p12 = composeEdgeProof u m v (se_weight e1) (se_weight e2) (se_proof e1) (se_proof e2)
              e12 = SizeEdge (se_from e1) (se_to e2) (se_weight e1 + se_weight e2) p12
          in mergeSizeRuns (e12 : rest)
    mergeSizeRuns (e : rest) = (e :) <$> mergeSizeRuns rest

    finalize :: [SizeEdge] -> Maybe CoreExpr
    -- Form 1: Size -> Size
    finalize [SizeEdge u_id v_id w p]
      | not (isExtIdx u_id) && not (isExtIdx v_id)
      , w <= req_w =
          Just (weakenEdgeProof (nodes IM.! u_id) (nodes IM.! v_id) w req_w p)

    -- Form 2: ExtSize -> ExtSize (pure ExtSize path)
    finalize [SizeEdge s1_id s2_id 0 p]
      | isExtIdx s1_id && isExtIdx s2_id
      , req_w == 0 =
          Just p

    -- Form 3a: Size -> ExtSize (direct)
    finalize [SizeEdge u_id s_id w_end p_end]
      | not (isExtIdx u_id) && isExtIdx s_id
      , w_end <= req_w && req_w <= 0 =
          let u = nodes IM.! u_id
              s = nodes IM.! s_id
              c = -req_w
              k = -w_end
              p_sz = liftEdgeToOffsets u u 0 c k (evReflLe sizeTy u)
              u_c  = mkSizeUps u c
              u_k  = mkSizeUps u k
          in Just (evTransLe extSizeTy (mkFinTy u_c) (mkFinTy u_k) s (evFinMonoLe u_c u_k p_sz) p_end)

    -- Form 3b: Size -> Size -> ExtSize
    finalize [SizeEdge u_id b_id w_mid p_mid, SizeEdge _ s_id w_end p_end]
      | not (isExtIdx u_id) && not (isExtIdx b_id) && isExtIdx s_id
      , w_mid + w_end <= req_w && req_w <= 0 && w_end <= 0 =
          let u = nodes IM.! u_id
              b = nodes IM.! b_id
              s = nodes IM.! s_id
              c = -req_w
              k = -w_end
              p_sz = liftEdgeToOffsets u b w_mid c k p_mid
              u_c  = mkSizeUps u c
              b_k  = mkSizeUps b k
          in Just (evTransLe extSizeTy (mkFinTy u_c) (mkFinTy b_k) s (evFinMonoLe u_c b_k p_sz) p_end)

    -- Form 4a: ExtSize -> Size (direct)
    finalize [SizeEdge s_id v_id w_0 p_0]
      | isExtIdx s_id && not (isExtIdx v_id)
      , w_0 >= 0 && w_0 <= req_w =
          let s = nodes IM.! s_id
              v = nodes IM.! v_id
              p_sz = liftEdgeToOffsets v v 0 w_0 req_w (evReflLe sizeTy v)
              v_0  = mkSizeUps v w_0
              v_r  = mkSizeUps v req_w
          in Just (evTransLe extSizeTy s (mkFinTy v_0) (mkFinTy v_r) p_0 (evFinMonoLe v_0 v_r p_sz))

    -- Form 4b: ExtSize -> Size -> Size
    finalize [SizeEdge s_id a_id w_0 p_0, SizeEdge _ v_id w_mid p_mid]
      | isExtIdx s_id && not (isExtIdx a_id) && not (isExtIdx v_id)
      , w_0 >= 0 && req_w >= 0 && w_0 + w_mid <= req_w =
          let s = nodes IM.! s_id
              a = nodes IM.! a_id
              v = nodes IM.! v_id
              p_sz = liftEdgeToOffsets a v w_mid w_0 req_w p_mid
              a_0  = mkSizeUps a w_0
              v_r  = mkSizeUps v req_w
          in Just (evTransLe extSizeTy s (mkFinTy a_0) (mkFinTy v_r) p_0 (evFinMonoLe a_0 v_r p_sz))

    -- Form 5a: ExtSize -> Size -> ExtSize
    finalize [SizeEdge s1_id a_id w_0 p_0, SizeEdge _ s2_id w_end p_end]
      | isExtIdx s1_id && not (isExtIdx a_id) && isExtIdx s2_id
      , req_w == 0 && w_0 >= 0 && w_end <= 0 && w_0 + w_end <= 0 =
          let s1 = nodes IM.! s1_id
              a  = nodes IM.! a_id
              s2 = nodes IM.! s2_id
              k  = -w_end
              p_sz = liftEdgeToOffsets a a 0 w_0 k (evReflLe sizeTy a)
              a_0  = mkSizeUps a w_0
              a_k  = mkSizeUps a k
              p1   = evTransLe extSizeTy s1 (mkFinTy a_0) (mkFinTy a_k) p_0 (evFinMonoLe a_0 a_k p_sz)
          in Just (evTransLe extSizeTy s1 (mkFinTy a_k) s2 p1 p_end)

    -- Form 5b: ExtSize -> Size -> Size -> ExtSize
    finalize [SizeEdge s1_id a_id w_0 p_0, SizeEdge _ b_id w_mid p_mid, SizeEdge _ s2_id w_end p_end]
      | isExtIdx s1_id && not (isExtIdx a_id) && not (isExtIdx b_id) && isExtIdx s2_id
      , req_w == 0 && w_0 >= 0 && w_end <= 0 && w_0 + w_mid + w_end <= 0 =
          let s1 = nodes IM.! s1_id
              a  = nodes IM.! a_id
              b  = nodes IM.! b_id
              s2 = nodes IM.! s2_id
              k  = -w_end
              p_sz = liftEdgeToOffsets a b w_mid w_0 k p_mid
              a_0  = mkSizeUps a w_0
              b_k  = mkSizeUps b k
              p1   = evTransLe extSizeTy s1 (mkFinTy a_0) (mkFinTy b_k) p_0 (evFinMonoLe a_0 b_k p_sz)
          in Just (evTransLe extSizeTy s1 (mkFinTy b_k) s2 p1 p_end)

    finalize _ = Nothing

-- | Prove @lhs <# rhs@ or @lhs <=# rhs@ (for @Size@ or @ExtSize@) from the
-- difference-constraint graph and synthesize a Core-Lint-valid zero-bit
-- evidence term.
solveSizeOrd :: SizeGraph -> SizeOrdRel -> Type -> Type -> Maybe CoreExpr
solveSizeOrd g rel lhs0 rhs0 = go (16 :: Int) rel (coreFullView lhs0) (coreFullView rhs0)
  where
    nodes = sg_nodes g

    proveInftyLe :: Type -> Maybe CoreExpr
    proveInftyLe s = do
      inf_idx <- lookupTypeMap (sg_index g) inftyTy
      s_idx   <- lookupTypeMap (sg_index g) s
      (w, chain) <- shortestPathChain g inf_idx s_idx
      if w <= 0 then composePathToReq nodes inf_idx s_idx 0 chain else Nothing

    go :: Int -> SizeOrdRel -> Type -> Type -> Maybe CoreExpr
    go fuel _ _ _ | fuel <= 0 = Nothing
    go fuel r_rel l r
      | not (isAnySizeKind k_l && isAnySizeKind k_r) = Nothing
      | SizeLe <- r_rel, not (k_l `eqType` k_r)      = Nothing
      | SizeLt <- r_rel, not (isSizeKind k_l)        = Nothing

      -- Reflexivity (Size or ExtSize)
      | SizeLe <- r_rel, l `tcEqType` r = Just (evReflLe k_r l)

      -- Top ordinal Infty axioms (S-LeInf, S-FinInf)
      | SizeLe <- r_rel, isInftyTy r = Just (evLeInf l)
      | SizeLt <- r_rel, isInftyTy r = Just (evFinInf l)

      -- Bottom ordinal Size0 / Fin Size0 axioms
      | SizeLe <- r_rel, isSizeKind k_r
      , Just (tc, []) <- splitTyConApp_maybe l
      , tc `hasKey` size0TyConKey = Just (evZeroLe r)

      | SizeLe <- r_rel, isExtSizeKind k_r
      , Just l_in <- splitFinTy_maybe l
      , Just (tc, []) <- splitTyConApp_maybe (coreFullView l_in)
      , tc `hasKey` size0TyConKey = Just (evExtZeroLe r)

      -- ExtSize: Fin l_in <=# Fin r_in
      | SizeLe <- r_rel, isExtSizeKind k_r
      , Just l_in <- splitFinTy_maybe l
      , Just r_in <- splitFinTy_maybe r =
          evFinMonoLe l_in r_in <$> go (fuel - 1) SizeLe (coreFullView l_in) (coreFullView r_in)

      -- ExtSize: l <# Fin r_in
      | SizeLt <- r_rel, isExtSizeKind k_r
      , Just r_in <- splitFinTy_maybe r =
          evFinLt l r_in <$> go (fuel - 1) SizeLt l (coreFullView r_in)

      -- ExtSize: l <=# s (where s is not Fin and not Infty)
      | SizeLe <- r_rel, isExtSizeKind k_r
      , isNothing (splitFinTy_maybe r) =
          (evTransLe extSizeTy l inftyTy r (evLeInf l) <$> proveInftyLe r)
            <|> solveExtLeVar fuel l r

      -- ExtSize: s <=# Fin r_in (where s is not Fin)
      | SizeLe <- r_rel, isExtSizeKind k_r
      , isNothing (splitFinTy_maybe l)
      , Just r_in <- splitFinTy_maybe r =
          solveExtVarLeFin fuel l (coreFullView r_in)

      -- ExtSize: l <# s (where s is not Fin and not Infty)
      | SizeLt <- r_rel, isExtSizeKind k_r
      , isNothing (splitFinTy_maybe r) =
          (evTransLtLe extSizeTy l inftyTy r (evFinInf l) <$> proveInftyLe r)
            <|> solveExtLtVar fuel l r

      -- Bounded Size: existing Phase 1 rules
      | otherwise = solveBounded fuel r_rel l r
      where
        k_l = typeKind l
        k_r = typeKind r

    solveExtLeVar :: Int -> Type -> Type -> Maybe CoreExpr
    solveExtLeVar fuel l s = case splitFinTy_maybe l of
      Just l_in ->
        let (u, c1) = splitSizeUp (coreFullView l_in)
        in case splitTyConApp_maybe u of
             Just (tc, [a, b])
               | tc `hasKey` sizeMaxTyConKey && c1 == 0 ->
                   evExtMaxLubLe a b s
                     <$> go (fuel - 1) SizeLe (mkFinTy a) s
                     <*> go (fuel - 1) SizeLe (mkFinTy b) s
             _ -> do
               iu <- lookupTypeMap (sg_index g) u
               is <- lookupTypeMap (sg_index g) s
               (w, chain) <- shortestPathChain g iu is
               if w <= (-c1)
                 then composePathToReq nodes iu is (-c1) chain
                 else Nothing
      Nothing -> do
        il <- lookupTypeMap (sg_index g) l
        is <- lookupTypeMap (sg_index g) s
        (w, chain) <- shortestPathChain g il is
        if w <= 0 then composePathToReq nodes il is 0 chain else Nothing

    solveExtVarLeFin :: Int -> Type -> Type -> Maybe CoreExpr
    solveExtVarLeFin fuel s r_in =
      let (v, c2) = splitSizeUp r_in
          direct = do
            is <- lookupTypeMap (sg_index g) s
            iv <- lookupTypeMap (sg_index g) v
            (w, chain) <- shortestPathChain g is iv
            if w <= c2 then composePathToReq nodes is iv c2 chain else Nothing
          via_max = case splitTyConApp_maybe v of
            Just (tc, [a, b])
              | tc `hasKey` sizeMaxTyConKey ->
                  let r_a  = mkSizeUps a c2
                      r_b  = mkSizeUps b c2
                      le_a = evFinMonoLe r_a r_in (liftUpLe c2 a v (evMaxL a b))
                      le_b = evFinMonoLe r_b r_in (liftUpLe c2 b v (evMaxR a b))
                  in ((\p -> evTransLe extSizeTy s (mkFinTy r_a) (mkFinTy r_in) p le_a)
                        <$> go (fuel - 1) SizeLe s (mkFinTy r_a))
                     <|> ((\p -> evTransLe extSizeTy s (mkFinTy r_b) (mkFinTy r_in) p le_b)
                            <$> go (fuel - 1) SizeLe s (mkFinTy r_b))
            _ -> Nothing
      in direct <|> via_max

    solveExtLtVar :: Int -> Type -> Type -> Maybe CoreExpr
    solveExtLtVar fuel l s =
      let (u, c1) = splitSizeUp l
      in case splitTyConApp_maybe u of
           Just (tc, [a, b])
             | tc `hasKey` sizeMaxTyConKey && c1 == 0 ->
                 evMaxLubLt extSizeTy a b s
                   <$> go (fuel - 1) SizeLt a s
                   <*> go (fuel - 1) SizeLt b s
           _ -> do
             iu <- lookupTypeMap (sg_index g) u
             is <- lookupTypeMap (sg_index g) s
             (w, chain) <- shortestPathChain g iu is
             let req_w = -(c1 + 1)
             if w <= req_w
               then evExtUpLe l s <$> composePathToReq nodes iu is req_w chain
               else Nothing

    solveBounded :: Int -> SizeOrdRel -> Type -> Type -> Maybe CoreExpr
    solveBounded fuel r_rel l r =
      let (u, c1) = splitSizeUp l
          (v, c2) = splitSizeUp r
      in if c1 > 0 && c2 > 0
           then let k = min c1 c2
                    l' = mkSizeUps u (c1 - k)
                    r' = mkSizeUps v (c2 - k)
                in case r_rel of
                     SizeLe -> liftUpLe k l' r' <$> go (fuel - 1) SizeLe l' r'
                     SizeLt -> liftUpLt k l' r' <$> go (fuel - 1) SizeLt l' r'
         else case splitTyConApp_maybe u of
           Just (tc, [a, b])
             | tc `hasKey` sizeMaxTyConKey ->
                 if c1 == 0
                   then case r_rel of
                     SizeLe -> evMaxLubLe a b r <$> go (fuel - 1) SizeLe a r
                                                <*> go (fuel - 1) SizeLe b r
                     SizeLt -> evMaxLubLt sizeTy a b r <$> go (fuel - 1) SizeLt a r
                                                       <*> go (fuel - 1) SizeLt b r
                   else if c1 == 1 && r_rel == SizeLe
                          then (\pa pb -> ltToUpLe u r (evMaxLubLt sizeTy a b r pa pb))
                                 <$> go (fuel - 1) SizeLt a r
                                 <*> go (fuel - 1) SizeLt b r
                          else tryGraphOrMaxR fuel r_rel l r u c1 v c2
           _ -> tryGraphOrMaxR fuel r_rel l r u c1 v c2

    tryGraphOrMaxR fuel r_rel l _r u c1 v c2 =
      solveAtomic r_rel u c1 v c2 <|> tryMaxRight fuel r_rel l v c2

    tryMaxRight fuel r_rel l v c2 = case splitTyConApp_maybe v of
      Just (tc, [a, b])
        | tc `hasKey` sizeMaxTyConKey ->
            let rhs_a = mkSizeUps a c2
                rhs_b = mkSizeUps b c2
                rhs   = mkSizeUps v c2
                le_a  = liftUpLe c2 a v (evMaxL a b)
                le_b  = liftUpLe c2 b v (evMaxR a b)
                wrap sub_rhs le_sub p = case r_rel of
                  SizeLe -> evTransLe   sizeTy l sub_rhs rhs p le_sub
                  SizeLt -> evTransLtLe sizeTy l sub_rhs rhs p le_sub
            in (wrap rhs_a le_a <$> go (fuel - 1) r_rel l rhs_a)
               <|> (wrap rhs_b le_b <$> go (fuel - 1) r_rel l rhs_b)
      _ -> Nothing

    solveAtomic :: SizeOrdRel -> Type -> Int -> Type -> Int -> Maybe CoreExpr
    solveAtomic r_rel u c1 v c2 =
      let req_w = case r_rel of
            SizeLe -> c2 - c1
            SizeLt -> c2 - c1 - 1
          mb_req_proof
            | u `tcEqType` v && req_w >= 0 =
                Just (weakenEdgeProof u v 0 req_w (evReflLe sizeTy u))
            | Just (tc, []) <- splitTyConApp_maybe u
            , tc `hasKey` size0TyConKey
            , req_w >= 0 =
                Just (weakenEdgeProof u v 0 req_w (evZeroLe v))
            | otherwise = do
                iu <- lookupTypeMap (sg_index g) u
                iv <- lookupTypeMap (sg_index g) v
                (w, chain) <- shortestPathChain g iu iv
                if w <= req_w then composePathToReq nodes iu iv req_w chain else Nothing
      in do
        p_req <- mb_req_proof
        pure $ if req_w >= 0
          then case r_rel of
                 SizeLe -> liftUpLe c1 u (mkSizeUps v req_w) p_req
                 SizeLt ->
                   let p1  = liftUpLe c1 u (mkSizeUps v req_w) p_req
                       mid = mkSizeUps v (c2 - 1)
                   in evTransLeLt sizeTy (mkSizeUps u c1) mid (mkSizeUps v c2) p1 (evUpLt mid)
          else case r_rel of
                 SizeLe -> liftUpLe c2 (mkSizeUps u (-req_w)) v p_req
                 SizeLt ->
                   let p1 = liftUpLe c2 (mkSizeUps u (-req_w)) v p_req
                   in evUpLe (mkSizeUps u c1) (mkSizeUps v c2) p1

-- | Boolean entailment test using 'solveSizeOrd'.
entailsSizeOrd :: SizeGraph -> SizeOrdRel -> Type -> Type -> Bool
entailsSizeOrd g rel lhs rhs = isJust (solveSizeOrd g rel lhs rhs)

-- | Return 'True' when @arg_ty@ is strictly smaller than @param_ty@ under @g@
-- (supporting both @Size@ and @ExtSize@ parameters). Returns 'False' if @g@
-- has a contradiction.
entailsSizeStrictDecrease :: SizeGraph -> Type -> Type -> Bool
entailsSizeStrictDecrease g arg0 param0
  | sizeGraphHasContradiction g = False
  | isSizeKind k_arg && isAnySizeKind k_param =
      entailsSizeOrd g SizeLt arg param
  | isExtSizeKind k_arg && isAnySizeKind k_param =
      case splitFinTy_maybe arg of
        Just j  -> entailsSizeOrd g SizeLt (coreFullView j) param
        Nothing
          | isInftyTy arg -> False
          | otherwise ->
              case (lookupTypeMap (sg_index g) arg, paramNode) of
                (Just i_arg, Just (i_param, c_param)) ->
                  case shortestPathChain g i_arg i_param of
                    Just (w, _) -> w < c_param
                    Nothing     -> False
                _ -> False
  | otherwise = False
  where
    arg     = coreFullView arg0
    param   = coreFullView param0
    k_arg   = typeKind arg
    k_param = typeKind param
    paramNode
      | isSizeKind k_param =
          let (v, c) = splitSizeUp param
          in (, c) <$> lookupTypeMap (sg_index g) v
      | Just p_in <- splitFinTy_maybe param =
          let (v, c) = splitSizeUp (coreFullView p_in)
          in (, c) <$> lookupTypeMap (sg_index g) v
      | otherwise = (, 0) <$> lookupTypeMap (sg_index g) param

-- | Return 'True' when @arg_ty <=# param_ty@ under @g@ (supporting @Size@ and
-- @ExtSize@ parameters). Returns 'False' if @g@ has a contradiction.
entailsSizeWeakDecrease :: SizeGraph -> Type -> Type -> Bool
entailsSizeWeakDecrease g arg0 param0
  | sizeGraphHasContradiction g = False
  | isSizeKind k_arg && isSizeKind k_param =
      entailsSizeOrd g SizeLe arg param
  | isExtSizeKind k_arg && isExtSizeKind k_param =
      entailsSizeOrd g SizeLe arg param
  | isSizeKind k_arg && isExtSizeKind k_param =
      entailsSizeOrd g SizeLe (mkFinTy arg) param
  | otherwise = False
  where
    arg     = coreFullView arg0
    param   = coreFullView param0
    k_arg   = typeKind arg
    k_param = typeKind param

-- ---------------------------------------------------------------------------
-- Directional size subtyping (SizeSub#) solver
-- ---------------------------------------------------------------------------

-- | Solve a directional @SizeSub# @r lhs rhs@ goal from Given ordering and
-- subtyping constraints. There is intentionally no symmetry rule.
solveSizeSub
  :: FamInstEnvs
  -> [SizeOrdGiven]
  -> [SizeSubGiven]
  -> Type -- ^ @r :: RuntimeRep@
  -> Type -- ^ @lhs :: TYPE r@
  -> Type -- ^ @rhs :: TYPE r@
  -> Maybe CoreExpr
solveSizeSub fam_envs ord_givens0 sub_givens rep0 lhs0 rhs0 =
  go (16 :: Int) ord_givens0 (mkSizeGraph ord_givens0) rep0 lhs0 rhs0
  where
    go :: Int -> [SizeOrdGiven] -> SizeGraph -> Type -> Type -> Type -> Maybe CoreExpr
    go fuel _ _ _ _ _ | fuel <= 0 = Nothing
    go fuel ord_givens graph rep t1_raw t2_raw
      | t1 `tcEqType` t2 =
          Just (Var sizeSubReflId `mkTyApps` [rep, t1])
      | Just ev <- findSubChain rep t1 t2 =
          Just ev
      | Just (af1, ma1, m1, a1, b1) <- splitFunTy_maybe t1
      , Just (af2, ma2, m2, a2, b2) <- splitFunTy_maybe t2
      , isVisibleFunArg af1, isVisibleFunArg af2
      , ma1 `tcEqType` ma2, ma1 `tcEqType` unmatchableDataConTy
      , m1 `tcEqType` m2
      , typeKind a1 `tcEqType` typeKind a2
      , typeKind b1 `tcEqType` typeKind b2 = do
          let r1 = getRuntimeRep a1
              r2 = getRuntimeRep b1
          ev_a <- go (fuel - 1) ord_givens graph r1 a2 a1
          ev_b <- go (fuel - 1) ord_givens graph r2 b1 b2
          pure (Var sizeSubFunId `mkTyApps` [r1, r2, m1, a1, a2, b1, b2] `App` ev_a `App` ev_b)
      | Just (tc1, [k1, i, f]) <- splitTyConApp_maybe t1
      , Just (tc2, [k2, j, g]) <- splitTyConApp_maybe t2
      , isDelayedTyCon tc1, isDelayedTyCon tc2
      , k1 `tcEqType` k2
      , isAnySizeKind k1 = do
          ev_le <- solveSizeOrd graph SizeLe j i
          let ord_fvs = foldl' (\s (_, l, r, _) -> s `unionVars` tyCoVarsOfType l `unionVars` tyCoVarsOfType r)
                               emptyVarSet ord_givens
              avoid   = ord_fvs `unionVars` tyCoVarsOfType i `unionVars` tyCoVarsOfType j
                          `unionVars` tyCoVarsOfType f `unionVars` tyCoVarsOfType g
              k_tv    = freshSizeTyVar avoid
              k_ty    = mkTyVarTy k_tv
              lt_ty   = mkSizeLtPred k1 k_ty j
              ev_lt   = mkLocalId (mkSystemName (mkBuiltinUnique (9500 + fuel)) (mkVarOcc "$size_lt"))
                                  manyDataConTy lt_ty
              fk      = mkAppTy f k_ty
              gk      = mkAppTy g k_ty
          ev_body <- if f `tcEqType` g
            then pure (Var sizeSubReflId `mkTyApps` [liftedRepTy, fk])
            else do
              let Reduction co_f fk' = normaliseTypeWithFuel 16 fam_envs Nominal fk
                  Reduction co_g gk' = normaliseTypeWithFuel 16 fam_envs Nominal gk
                  ord_givens' = (SizeLt, k_ty, j, Var ev_lt) : ord_givens
                  graph'      = mkSizeGraph ord_givens'
              ev_inner <- go (fuel - 1) ord_givens' graph' liftedRepTy fk' gk'
              let cast_co = mkTyConAppCo Representational sizeSubTyCon
                              [mkNomReflCo liftedRepTy, mkSymCo co_f, mkSymCo co_g]
              pure (mkCast ev_inner cast_co)
          pure (Var sizeSubDelayId `mkTyApps` [k1, i, j, f, g] `App` ev_le
                  `App` Lam k_tv (Lam ev_lt ev_body))
      | Just (tc1, args1) <- splitTyConApp_maybe t1
      , Just (tc2, args2) <- splitTyConApp_maybe t2
      , tc1 == tc2
      , isAlgTyCon tc1
      , not (null (tyConSizeVariances tc1))
      , equalLength args1 args2 =
          solveSizedTyConSub graph rep tc1 args1 args2
      | otherwise = Nothing
      where
        t1 = coreFullView t1_raw
        t2 = coreFullView t2_raw
        unionVars = unionVarSet

    -- BFS over Given SizeSub# constraints to chain transitivity without cycles.
    findSubChain :: Type -> Type -> Type -> Maybe CoreExpr
    findSubChain rep start target = bfs emptyTypeMap [(start, Nothing)]
      where
        bfs _ [] = Nothing
        bfs seen ((cur, mb_ev) : queue)
          | cur `tcEqType` target = mb_ev
          | isJust (lookupTypeMap seen cur) = bfs seen queue
          | otherwise =
              let seen' = extendTypeMap seen cur ()
                  nexts =
                    [ (b, Just $ case mb_ev of
                            Nothing -> ev
                            Just p  -> Var sizeSubTransId `mkTyApps` [rep, start, cur, b] `App` p `App` ev)
                    | (r_g, a, b, ev) <- sub_givens
                    , r_g `tcEqType` rep
                    , a `tcEqType` cur
                    , isNothing (lookupTypeMap seen' b)
                    ]
              in bfs seen' (queue ++ nexts)

    solveSizedTyConSub :: SizeGraph -> Type -> TyCon -> [Type] -> [Type] -> Maybe CoreExpr
    solveSizedTyConSub graph rep tc args1 args2 = do
      let tc_tvs = tyConTyVars tc
          coind  = isCoinductiveTyCon tc
          step :: ([Type], Maybe CoreExpr) -> (Int, TyVar, Type, Type) -> Maybe ([Type], Maybe CoreExpr)
          step (cur_args, acc_ev) (idx, tv, a1, a2)
            | a1 `tcEqType` a2 = Just (cur_args, acc_ev)
            | not (isAnySizeKind (tyVarKind tv)) = Nothing
            | otherwise =
                let sk    = tyVarKind tv
                    var_v = tyConSizeVariance tc idx
                    next_args = take idx cur_args ++ [a2] ++ drop (idx + 1) cur_args
                    prev_ty = mkTyConApp tc cur_args
                    next_ty = mkTyConApp tc next_args
                    combine ev_step = case acc_ev of
                      Nothing -> ev_step
                      Just p  -> Var sizeSubTransId `mkTyApps` [rep, mkTyConApp tc args1, prev_ty, next_ty]
                                   `App` p `App` ev_step
                in case (coind, var_v) of
                     (False, SizeCovariant) -> do
                       ev_le <- solveSizeOrd graph SizeLe a1 a2
                       let ev_step = Var sizeSubCovId `mkTyApps` [rep, sk, prev_ty, next_ty, a1, a2] `App` ev_le
                       pure (next_args, Just (combine ev_step))
                     (False, SizeIrrelevant) -> do
                       ev_le <- solveSizeOrd graph SizeLe a1 a2
                       let ev_step = Var sizeSubCovId `mkTyApps` [rep, sk, prev_ty, next_ty, a1, a2] `App` ev_le
                       pure (next_args, Just (combine ev_step))
                     (True, SizeContravariant) -> do
                       ev_le <- solveSizeOrd graph SizeLe a2 a1
                       let ev_step = Var sizeSubContraId `mkTyApps` [rep, sk, prev_ty, next_ty, a1, a2] `App` ev_le
                       pure (next_args, Just (combine ev_step))
                     (True, SizeIrrelevant) -> do
                       ev_le <- solveSizeOrd graph SizeLe a2 a1
                       let ev_step = Var sizeSubContraId `mkTyApps` [rep, sk, prev_ty, next_ty, a1, a2] `App` ev_le
                       pure (next_args, Just (combine ev_step))
                     _ -> Nothing
      (_, mb_ev) <- foldM step (args1, Nothing) (zip4 [0 ..] tc_tvs args1 args2)
      mb_ev <|> Just (Var sizeSubReflId `mkTyApps` [rep, mkTyConApp tc args1])

    zip4 (a:as) (b:bs) (c:cs) (d:ds) = (a, b, c, d) : zip4 as bs cs ds
    zip4 _ _ _ _ = []

-- ---------------------------------------------------------------------------
-- Polarized size variance inference and datatype checks
-- ---------------------------------------------------------------------------

{- Note [Polarized size variance]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Polarities form a four-point lattice:

      SizeInvariant (inv)
       /              \
  SizeCovariant (+)  SizeContravariant (-)
       \              /
     SizeIrrelevant (irr)

Every datatype with one or more @Size@ parameters computes a fixed-point
variance vector (1-to-1 with 'tyConTyVars') inside the same knot as role
inference in GHC.Tc.TyCl. Non-sized datatypes receive @[]@ (zero extra bytes
in IfaceData).

  * Inductive datatypes require every @Size@ parameter to have variance @+@
    or @irr@.
  * Coinductive datatypes (@{-# COINDUCTIVE T #-}@) require every @Size@
    parameter to have variance @-@ or @irr@.
-}

joinSizeVariance :: SizeVariance -> SizeVariance -> SizeVariance
joinSizeVariance SizeIrrelevant    v                 = v
joinSizeVariance v                 SizeIrrelevant    = v
joinSizeVariance SizeCovariant     SizeCovariant     = SizeCovariant
joinSizeVariance SizeContravariant SizeContravariant = SizeContravariant
joinSizeVariance _                 _                 = SizeInvariant

flipSizeVariance :: SizeVariance -> SizeVariance
flipSizeVariance SizeCovariant     = SizeContravariant
flipSizeVariance SizeContravariant = SizeCovariant
flipSizeVariance SizeInvariant     = SizeInvariant
flipSizeVariance SizeIrrelevant    = SizeIrrelevant

composeSizeVariance :: SizeVariance -> SizeVariance -> SizeVariance
composeSizeVariance SizeIrrelevant    _ = SizeIrrelevant
composeSizeVariance _ SizeIrrelevant    = SizeIrrelevant
composeSizeVariance SizeCovariant     v = v
composeSizeVariance SizeContravariant v = flipSizeVariance v
composeSizeVariance SizeInvariant     _ = SizeInvariant

-- | Create a fresh @Size@ 'TyVar' not colliding with @avoid@.
freshSizeTyVar :: VarSet -> TyVar
freshSizeTyVar avoid = go 1
  where
    go !n =
      let nm = mkSystemName (mkBuiltinUnique (9000 + n)) (mkTyVarOcc "$size_arg")
          tv = mkTyVar nm sizeTy
      in if tv `elemVarSet` avoid then go (n + 1) else tv

-- | Create a fresh @ExtSize@ 'TyVar' not colliding with @avoid@.
freshExtSizeTyVar :: VarSet -> TyVar
freshExtSizeTyVar avoid = go 1
  where
    go !n =
      let nm = mkSystemName (mkBuiltinUnique (9200 + n)) (mkTyVarOcc "$extsize_arg")
          tv = mkTyVar nm extSizeTy
      in if tv `elemVarSet` avoid then go (n + 1) else tv

-- | Apply the function argument @f@ of @Delayed i f@ to a fresh @Size@ 'TyVar'
-- @j@ and expand closed type-family lambdas / type synonyms.
expandDelayedBody :: Maybe FamInstEnvs -> VarSet -> Type -> (TyVar, Type)
expandDelayedBody mb_fam_envs avoid f_arg =
  let j_tv = freshSizeTyVar (avoid `unionVarSet` tyCoVarsOfType f_arg)
      app  = mkAppTy f_arg (mkTyVarTy j_tv)
      body = case mb_fam_envs of
        Just fam_envs -> reductionReducedType (normaliseTypeWithFuel 16 fam_envs Nominal app)
        Nothing       -> expandClosedPure 16 app
  in (j_tv, body)

-- | Pure closed type-family and synonym normalizer used inside the 'TyCl' knot
-- (where 'FamInstEnvs' is not yet needed for local type lambdas).
expandClosedPure :: Int -> Type -> Type
expandClosedPure 0 ty = ty
expandClosedPure fuel ty =
  let ty1 = expandTypeSynonyms (coreFullView ty)
  in case splitAppTys ty1 of
       (hd, args)
         | Just (tc, tc_args) <- splitTyConApp_maybe (coreFullView hd)
         , Just ax <- closedFamilyTyConCoAxiom_maybe tc
         , let all_args = tc_args ++ args
               arity    = tyConArity tc
         , length all_args >= arity
         , let (sat_args, rest_args) = splitAt arity all_args
         , Just reduced <- matchFirstBranch (fromBranches (coAxiomBranches ax)) sat_args
         -> expandClosedPure (fuel - 1) (foldl' mkAppTy reduced rest_args)
       _ -> ty1
  where
    matchFirstBranch [] _ = Nothing
    matchFirstBranch (CoAxBranch { cab_lhs = lhs, cab_rhs = rhs } : bs) args =
      case tcMatchTys lhs args of
        Just subst -> Just (substTy subst rhs)
        Nothing    -> matchFirstBranch bs args

-- | Infer polarized size variances for a mutually recursive group of 'TyCon's.
-- Returns @[]@ for every non-sized 'TyCon'.
--
-- Fail-closed invariant: if the fixed-point iteration exhausts its fuel, every
-- @Size@ parameter in the group receives 'SizeInvariant'.
inferSizeVariances :: [TyCon] -> Name -> [SizeVariance]
inferSizeVariances group_tcs
  | total_size_vars == 0 = const []
  | otherwise =
      let init_env = mkNameEnv [ (tyConName tc, initOne tc) | tc <- group_tcs, isAlgTyCon tc ]
          -- Each Size/ExtSize parameter climbs a lattice of height 2 (Irr -> Cov/Contra -> Inv),
          -- so 2 * total_size_vars + 1 iterations suffice to reach the fixed point.
          fuel = max 2 (3 * total_size_vars + 2)
          final_env = fixpoint fuel init_env
      in \nm -> fromMaybe [] (lookupNameEnv final_env nm)
  where
    total_size_vars = sum
      [ count (isAnySizeKind . tyVarKind) (tyConTyVars tc)
      | tc <- group_tcs
      , isAlgTyCon tc
      ]
    initOne tc
      | not (any (isAnySizeKind . tyVarKind) (tyConTyVars tc)) = []
      | isAbstractTyCon tc =
          [ if isAnySizeKind (tyVarKind tv)
              then if isCoinductiveTyCon tc then SizeContravariant else SizeCovariant
              else SizeIrrelevant
          | tv <- tyConTyVars tc ]
      | otherwise = replicate (length (tyConTyVars tc)) SizeIrrelevant

    failClosedOne tc
      | not (any (isAnySizeKind . tyVarKind) (tyConTyVars tc)) = []
      | otherwise =
          [ if isAnySizeKind (tyVarKind tv) then SizeInvariant else SizeIrrelevant
          | tv <- tyConTyVars tc ]

    fixpoint 0 _ =
      mkNameEnv [ (tyConName tc, failClosedOne tc) | tc <- group_tcs, isAlgTyCon tc ]
    fixpoint !k env =
      let env' = mkNameEnv
            [ (tyConName tc, stepOne env tc)
            | tc <- group_tcs
            , isAlgTyCon tc
            ]
      in if sameEnv env env' then env else fixpoint (k - 1) env'

    sameEnv e1 e2 =
      all (\tc -> lookupNameEnv e1 (tyConName tc) == lookupNameEnv e2 (tyConName tc))
          [ tc | tc <- group_tcs, isAlgTyCon tc ]

    stepOne :: NameEnv [SizeVariance] -> TyCon -> [SizeVariance]
    stepOne env tc
      | not (any (isAnySizeKind . tyVarKind) (tyConTyVars tc)) = []
      | isAbstractTyCon tc = initOne tc
      | otherwise =
          let tc_tvs     = tyConTyVars tc
              size_tvs   = mkVarSet [ tv | tv <- tc_tvs, isAnySizeKind (tyVarKind tv) ]
              idx_of tv  = lookup tv (zip tc_tvs [0 :: Int ..])
              start_vec0 = IM.fromList [ (i, SizeIrrelevant) | i <- [0 .. length tc_tvs - 1] ]
              -- Any Size parameter occurring in another parameter's kind is invariant.
              start_vec  = foldl' (\acc tv -> walkTy env tc_tvs idx_of emptyNameSet size_tvs SizeInvariant (tyVarKind tv) acc)
                                  start_vec0 tc_tvs
              end_vec    = foldl' (walkDataCon env tc_tvs size_tvs idx_of) start_vec (tyConDataCons tc)
          in [ IM.findWithDefault SizeIrrelevant i end_vec | i <- [0 .. length tc_tvs - 1] ]

    walkDataCon env tc_tvs size_tvs idx_of acc0 dc =
      let (univ_tvs, ex_tvs, eq_spec, theta, orig_args, _) = dataConFullSig dc
          inst     = substTyWithUnchecked univ_tvs (mkTyVarTys tc_tvs)
          -- Shadow existential vars just in case.
          active0  = foldl' delVarSet size_tvs ex_tvs
          -- Any Size param occurring in an existential binder's kind is invariant.
          acc1a    = foldl' (\acc ev ->
                               walkTy env tc_tvs idx_of emptyNameSet active0 SizeInvariant (inst (tyVarKind ev)) acc)
                            acc0 ex_tvs
          -- Any Size param constrained by a GADT eqSpec is invariant (and rejected by uniformity check).
          acc1     = foldl' (\acc spec ->
                               let (lhs, rhs) = eqSpecPair spec
                               in walkTy env tc_tvs idx_of emptyNameSet active0 SizeInvariant (inst (mkTyVarTy lhs))
                                $ walkTy env tc_tvs idx_of emptyNameSet active0 SizeInvariant (inst rhs) acc)
                            acc1a eq_spec
          -- Existential constructor context theta is in positive/existential polarity.
          acc2     = foldl' (\acc p -> walkPred env tc_tvs idx_of emptyNameSet active0 SizeCovariant (inst p) acc)
                            acc1 theta
          -- Multiplicity annotations mentioning Size parameters are invariant.
          acc3     = foldl' (\acc arg ->
                               walkTy env tc_tvs idx_of emptyNameSet active0 SizeInvariant (inst (scaledMult arg)) acc)
                            acc2 orig_args
          -- Constructor value fields are in covariant (+) polarity.
      in foldl' (\acc arg -> walkTy env tc_tvs idx_of emptyNameSet active0 SizeCovariant (inst (scaledThing arg)) acc)
                acc3 orig_args

    markActiveInvariant :: [TyVar] -> VarSet -> VarSet -> IM.IntMap SizeVariance -> IM.IntMap SizeVariance
    markActiveInvariant tc_tvs active fvs acc =
      foldl' (\m (i, tv) ->
                if tv `elemVarSet` active && tv `elemVarSet` fvs
                  then IM.insertWith joinSizeVariance i SizeInvariant m
                  else m)
             acc (zip [0 ..] tc_tvs)

    walkPred env tc_tvs idx_of seen active amb pred_ty acc
      | not (tyCoVarsOfType pred_ty `intersectsVarSet` active) = acc
      | Just (_, lhs, rhs) <- splitSizeOrdPred_maybe pred_ty =
          walkTy env tc_tvs idx_of seen active (flipSizeVariance amb) lhs
        $ walkTy env tc_tvs idx_of seen active amb rhs acc
      | Just (_, lhs, rhs) <- splitSizeSubPred_maybe pred_ty =
          walkTy env tc_tvs idx_of seen active (flipSizeVariance amb) lhs
        $ walkTy env tc_tvs idx_of seen active amb rhs acc
      | otherwise =
          walkTy env tc_tvs idx_of seen active SizeInvariant pred_ty acc

    walkTy :: NameEnv [SizeVariance]
           -> [TyVar]
           -> (TyVar -> Maybe Int)
           -> NameSet
           -> VarSet
           -> SizeVariance
           -> Type
           -> IM.IntMap SizeVariance
           -> IM.IntMap SizeVariance
    walkTy env tc_tvs idx_of seen active amb ty0 acc
      | amb == SizeIrrelevant = acc
      | not (tyCoVarsOfType ty0 `intersectsVarSet` active) = acc
      | otherwise = case coreFullView ty0 of
          TyVarTy tv
            | tv `elemVarSet` active
            , Just i <- idx_of tv ->
                IM.insertWith joinSizeVariance i amb acc
            | otherwise ->
                markActiveInvariant tc_tvs active (tyCoVarsOfType (tyVarKind tv)) acc

          FunTy af ma mult a b ->
            let acc1 = markActiveInvariant tc_tvs active
                         (tyCoVarsOfType ma `unionVarSet` tyCoVarsOfType mult) acc
            in if isInvisibleFunArg af
                 then walkPred env tc_tvs idx_of seen active (flipSizeVariance amb) a
                    $ walkTy env tc_tvs idx_of seen active amb b acc1
                 else walkTy env tc_tvs idx_of seen active (flipSizeVariance amb) a
                    $ walkTy env tc_tvs idx_of seen active amb b acc1

          DepFunTy _ bndr b ->
            walkTy env tc_tvs idx_of seen active (flipSizeVariance amb) (varType bndr)
              $ walkTy env tc_tvs idx_of seen active amb b acc

          DepDictTy d b ->
            walkPred env tc_tvs idx_of seen active (flipSizeVariance amb) (varType d)
              $ walkTy env tc_tvs idx_of seen active amb b acc

          ForAllTy _ bndr b ->
            let tv = binderVar bndr
            in walkTy env tc_tvs idx_of seen active SizeInvariant (binderType bndr)
             $ walkTy env tc_tvs idx_of seen (delVarSet active tv) amb b acc

          ExistsTy _ tv b ->
            walkTy env tc_tvs idx_of seen active SizeInvariant (varType tv)
              $ walkTy env tc_tvs idx_of seen (delVarSet active tv) amb b acc

          CastTy inner co ->
            let acc1 = markActiveInvariant tc_tvs active (tyCoVarsOfCo co) acc
            in walkTy env tc_tvs idx_of seen active amb inner acc1

          TyConApp tc args
            | isDelayedTyCon tc
            , [_, s_arg, f_arg] <- args ->
                let (j_tv, body) = expandDelayedBody Nothing active f_arg
                    acc1 = walkTy env tc_tvs idx_of seen active (flipSizeVariance amb) s_arg acc
                in walkTy env tc_tvs idx_of seen (delVarSet active j_tv) amb body acc1

            | Just _ <- splitSizeOrdPred_maybe ty0 ->
                walkPred env tc_tvs idx_of seen active amb ty0 acc

            | Just _ <- splitSizeSubPred_maybe ty0 ->
                walkPred env tc_tvs idx_of seen active amb ty0 acc

            | tc `hasKey` sizeUpTyConKey || tc `hasKey` sizeMaxTyConKey || tc `hasKey` finTyConKey ->
                foldl' (\m a -> walkTy env tc_tvs idx_of seen active amb a m) acc args

            | tc `hasKey` inftyTyConKey -> acc

            | isTypeSynonymTyCon tc
            , not (tyConName tc `elemNameSet` seen) ->
                let expanded = expandTypeSynonyms ty0
                in if expanded `eqType` ty0
                     then foldl' (\m a -> walkTy env tc_tvs idx_of seen active SizeInvariant a m) acc args
                     else walkTy env tc_tvs idx_of (extendNameSet seen (tyConName tc)) active amb expanded acc

            | isFamilyTyCon tc ->
                let expanded = expandClosedPure 8 ty0
                in if expanded `eqType` ty0
                     then foldl' (\m a -> walkTy env tc_tvs idx_of seen active SizeInvariant a m) acc args
                     else walkTy env tc_tvs idx_of seen active amb expanded acc

            | isAlgTyCon tc && not (isClassTyCon tc) ->
                let tc_tvs' = tyConTyVars tc
                    svs     = fromMaybe (tyConSizeVariances tc) (lookupNameEnv env (tyConName tc))
                    arg_var i tv =
                      if isAnySizeKind (tyVarKind tv)
                        then case drop i svs of
                               v : _ -> v
                               []    -> SizeInvariant
                        else typeParamPolarity emptyNameSet tc i
                    acc1 = foldl' (\m (i, tv, a) ->
                                     if tyCoVarsOfType a `intersectsVarSet` active
                                       then walkTy env tc_tvs idx_of seen active (composeSizeVariance amb (arg_var i tv)) a m
                                       else m)
                                  acc (zip3 [0 ..] tc_tvs' args)
                    extra_args = drop (length tc_tvs') args
                in foldl' (\m a -> walkTy env tc_tvs idx_of seen active SizeInvariant a m) acc1 extra_args

            | otherwise ->
                foldl' (\m a -> walkTy env tc_tvs idx_of seen active SizeInvariant a m) acc args

          AppTy f a ->
            let expanded = expandClosedPure 8 ty0
            in if not (expanded `eqType` ty0)
                 then walkTy env tc_tvs idx_of seen active amb expanded acc
                 else walkTy env tc_tvs idx_of seen active SizeInvariant f
                    $ walkTy env tc_tvs idx_of seen active SizeInvariant a acc

          _ -> markActiveInvariant tc_tvs active (tyCoVarsOfType ty0) acc

-- | Polarity of a non-@Size@ type parameter @param_idx@ of an algebraic 'TyCon'
-- (for propagating size variance through containers such as @[]@ or @Maybe@).
--
-- Fail-closed invariant: any cycle other than regular covariant self-recursion
-- on the exact current 'TyCon' at @param_idx@ with bare variable @tv@, as well
-- as any kind dependency, GADT equality, constraint, coercion, higher-order
-- application, type family, or non-algebraic constructor mentioning @tv@,
-- returns 'SizeInvariant'.
typeParamPolarity :: NameSet -> TyCon -> Int -> SizeVariance
typeParamPolarity seen tc param_idx
  | not (isAlgTyCon tc) || isClassTyCon tc || isAbstractTyCon tc = SizeInvariant
  | tyConName tc `elemNameSet` seen = SizeInvariant
  | Just target_tv <- listToMaybe (drop param_idx (tyConTyVars tc)) =
      let seen'  = extendNameSet seen (tyConName tc)
          tc_tvs = tyConTyVars tc
          univ_kind_hit =
            any (\tv' -> tv' /= target_tv
                      && target_tv `elemVarSet` tyCoVarsOfType (tyVarKind tv'))
                tc_tvs
          go_dc dc =
            let (univ_tvs, ex_tvs, eq_spec, theta, orig_args, _) = dataConFullSig dc
                inst   = substTyWithUnchecked univ_tvs (mkTyVarTys tc_tvs)
                active = not (target_tv `elem` ex_tvs)
            in if not active
                 then SizeIrrelevant
                 else
                   let ex_kind_hit = any (\ev -> target_tv `elemVarSet` tyCoVarsOfType (inst (tyVarKind ev))) ex_tvs
                       eq_hit = any (\s ->
                                  let (l, r) = eqSpecPair s
                                  in target_tv `elemVarSet` tyCoVarsOfType (inst (mkTyVarTy l))
                                     || target_tv `elemVarSet` tyCoVarsOfType (inst r)) eq_spec
                       th_hit = any (\p -> target_tv `elemVarSet` tyCoVarsOfType (inst p)) theta
                       mult_hit = any (\arg -> target_tv `elemVarSet` tyCoVarsOfType (inst (scaledMult arg))) orig_args
                   in if ex_kind_hit || eq_hit || th_hit || mult_hit
                        then SizeInvariant
                        else foldl' joinSizeVariance SizeIrrelevant
                               (map (go_ty seen' target_tv SizeCovariant . inst . scaledThing) orig_args)
      in if univ_kind_hit
           then SizeInvariant
           else foldl' joinSizeVariance SizeIrrelevant (map go_dc (tyConDataCons tc))
  | otherwise = SizeInvariant
  where
    go_ty seen' tv amb ty
      | amb == SizeIrrelevant = SizeIrrelevant
      | not (tv `elemVarSet` tyCoVarsOfType ty) = SizeIrrelevant
      | otherwise = case coreFullView ty of
          TyVarTy v
            | v == tv   -> amb
            | otherwise -> SizeInvariant
          FunTy af ma mult a b
            | tv `elemVarSet` tyCoVarsOfType ma
              || tv `elemVarSet` tyCoVarsOfType mult -> SizeInvariant
            | isInvisibleFunArg af ->
                joinSizeVariance
                  (if tv `elemVarSet` tyCoVarsOfType a then SizeInvariant else SizeIrrelevant)
                  (go_ty seen' tv amb b)
            | otherwise ->
                joinSizeVariance (go_ty seen' tv (flipSizeVariance amb) a)
                                 (go_ty seen' tv amb b)
          DepFunTy _ bndr b ->
            joinSizeVariance (go_ty seen' tv (flipSizeVariance amb) (varType bndr))
                             (go_ty seen' tv amb b)
          DepDictTy d b ->
            joinSizeVariance
              (if tv `elemVarSet` tyCoVarsOfType (varType d) then SizeInvariant else SizeIrrelevant)
              (go_ty seen' tv amb b)
          ForAllTy _ bndr b ->
            let k_pol = if tv `elemVarSet` tyCoVarsOfType (binderType bndr)
                          then SizeInvariant else SizeIrrelevant
                b_pol = if binderVar bndr == tv
                          then SizeIrrelevant else go_ty seen' tv amb b
            in joinSizeVariance k_pol b_pol
          ExistsTy _ ev b ->
            let k_pol = if tv `elemVarSet` tyCoVarsOfType (varType ev)
                          then SizeInvariant else SizeIrrelevant
                b_pol = if ev == tv
                          then SizeIrrelevant else go_ty seen' tv amb b
            in joinSizeVariance k_pol b_pol
          CastTy inner co ->
            joinSizeVariance (if tv `elemVarSet` tyCoVarsOfCo co
                                then SizeInvariant else SizeIrrelevant)
                             (go_ty seen' tv amb inner)
          TyConApp tc' args
            | isDelayedTyCon tc', [_, s_arg, f_arg] <- args ->
                let s_pol = if tv `elemVarSet` tyCoVarsOfType s_arg
                              then SizeInvariant else SizeIrrelevant
                    (_, body) = expandDelayedBody Nothing (extendVarSet (tyCoVarsOfType f_arg) tv) f_arg
                in joinSizeVariance s_pol (go_ty seen' tv amb body)
            | tyConName tc' `elemNameSet` seen' ->
                let hits = [ (i, a)
                           | (i, a) <- zip [0 ..] args
                           , tv `elemVarSet` tyCoVarsOfType a ]
                    regular_self =
                      tc' == tc
                        && amb == SizeCovariant
                        && all (\(i, a) -> i == param_idx && coreFullView a `eqType` mkTyVarTy tv) hits
                in if regular_self then SizeIrrelevant else SizeInvariant
            | isAlgTyCon tc' && not (isClassTyCon tc') && not (isAbstractTyCon tc') ->
                foldl' joinSizeVariance SizeIrrelevant
                  [ let pol = typeParamPolarity seen' tc' i
                    in if pol == SizeIrrelevant
                         then SizeIrrelevant
                         else go_ty seen' tv (composeSizeVariance amb pol) a
                  | (i, a) <- zip [0 ..] args
                  , tv `elemVarSet` tyCoVarsOfType a ]
            | otherwise -> SizeInvariant
          _ -> SizeInvariant

    listToMaybe []    = Nothing
    listToMaybe (x:_) = Just x

-- | Check that every recursive occurrence of the datatype SCC in constructors
-- of a sized datatype @tc@ strictly decreases the size parameter(s) (and for
-- coinductive datatypes, occurs under 'Delayed' or a lazy universal @(j <# i) =>@).
-- Returns any offending @(DataCon, recursive_occurrence_type)@ pairs.
checkSizedDatatypeRecDecrease
  :: FamInstEnvs
  -> NameSet   -- ^ Names in the recursive datatype SCC of @tc@
  -> TyCon
  -> [(DataCon, Type)]
checkSizedDatatypeRecDecrease fam_envs scc_names tc
  | not (isAlgTyCon tc) || isAbstractTyCon tc = []
  | null tc_size_tvs = []
  | otherwise = concatMap checkCon (tyConDataCons tc)
  where
    tc_tvs      = tyConTyVars tc
    tc_size_tvs = [ tv | tv <- tc_tvs, isAnySizeKind (tyVarKind tv) ]
    coind       = isCoinductiveTyCon tc

    checkCon dc =
      let (univ_tvs, _, _, theta, orig_args, _) = dataConFullSig dc
          inst        = substTyWithUnchecked univ_tvs (mkTyVarTys tc_tvs)
          base_givens = mapMaybe (splitSizeOrdPred_maybe . inst) theta
          fields      = zip (map (inst . scaledThing) orig_args) (dataConImplBangs dc)
      in concatMap (\(fld_ty, bang) ->
                      let field_lazy = not (isBanged bang) && isLiftedTypeKind (typeKind fld_ty)
                      in walkField dc field_lazy False base_givens (tyCoVarsOfType fld_ty) fld_ty)
                   fields

    walkField :: DataCon -> Bool -> Bool -> [(SizeOrdRel, Type, Type)] -> VarSet -> Type -> [(DataCon, Type)]
    walkField dc field_lazy under_guard givens avoid ty0 =
      case coreFullView ty0 of
        TyConApp hd args
          | isDelayedTyCon hd
          , [_, s_arg, f_arg] <- args ->
              let (j_tv, body) = expandDelayedBody (Just fam_envs) (avoid `unionVarSet` tyCoVarsOfType ty0) f_arg
                  givens'      = (SizeLt, mkTyVarTy j_tv, s_arg) : givens
                  g            = mkSizeGraphPure givens
                  guard_ok     = any (\i_tv -> entailsSizeWeakDecrease g s_arg (mkTyVarTy i_tv)) tc_size_tvs
              in walkField dc True (under_guard || guard_ok) givens' (extendVarSet avoid j_tv) body

          | tyConName hd `elemNameSet` scc_names ->
              let hd_tvs = tyConTyVars hd
                  rec_size_args =
                    [ arg
                    | (tv, arg) <- zip hd_tvs args
                    , isAnySizeKind (tyVarKind tv)
                    ]
                  g = mkSizeGraphPure givens
                  decreases =
                    not (null rec_size_args)
                    && all (\s_arg -> any (\i_tv -> entailsSizeStrictDecrease g s_arg (mkTyVarTy i_tv)) tc_size_tvs)
                           rec_size_args
                  ok = decreases && (not coind || under_guard)
                  nested = concatMap (walkField dc field_lazy under_guard givens avoid)
                                     [ arg | (tv, arg) <- zip hd_tvs args, not (isAnySizeKind (tyVarKind tv)) ]
              in ([ (dc, ty0) | not ok ] ++ nested)

          | isFamilyTyCon hd ->
              let ty1 = reductionReducedType (normaliseTypeWithFuel 16 fam_envs Nominal ty0)
              in if ty1 `eqType` ty0
                   then concatMap (walkField dc field_lazy under_guard givens avoid) args
                   else walkField dc field_lazy under_guard givens avoid ty1

          | otherwise ->
              concatMap (walkField dc field_lazy under_guard givens avoid) args

        FunTy af _ _ a b
          | isInvisibleFunArg af
          , Just ord <- splitSizeOrdPred_maybe a ->
              let guard' = under_guard || (coind && field_lazy)
              in walkField dc field_lazy guard' (ord : givens) avoid b
          | otherwise ->
              walkField dc field_lazy under_guard givens avoid a
              ++ walkField dc field_lazy under_guard givens avoid b

        ForAllTy _ bndr b ->
          walkField dc field_lazy under_guard givens (extendVarSet avoid (binderVar bndr)) b

        ExistsTy _ tv b ->
          walkField dc field_lazy under_guard givens (extendVarSet avoid tv) b

        DepFunTy _ bndr b ->
          walkField dc field_lazy under_guard givens avoid (varType bndr)
          ++ walkField dc field_lazy under_guard givens avoid b

        DepDictTy d b ->
          walkField dc field_lazy under_guard givens avoid (varType d)
          ++ walkField dc field_lazy under_guard givens avoid b

        CastTy inner _ ->
          walkField dc field_lazy under_guard givens avoid inner

        AppTy f a ->
          let ty1 = reductionReducedType (normaliseTypeWithFuel 16 fam_envs Nominal ty0)
          in if ty1 `eqType` ty0
               then walkField dc field_lazy under_guard givens avoid f
                    ++ walkField dc field_lazy under_guard givens avoid a
               else walkField dc field_lazy under_guard givens avoid ty1

        _ -> []

-- ---------------------------------------------------------------------------
-- Parametric non-inspection of Size in type/data family and instance patterns
-- ---------------------------------------------------------------------------

-- | Why a type pattern violates parametric non-inspection of @Size@.
data SizeInspectionFailure
  = SizeNonVarPattern !Type  -- ^ Pattern matches @Size0@, @SizeUp@, or @SizeMax@
  | SizeNonLinearVar  !TyVar -- ^ Same @Size@ variable occurs more than once in LHS

-- | Check whether any @Size@ or @ExtSize@ subterm in a list of LHS patterns
-- matches a concrete size constructor or repeats a size variable non-linearly.
findSizeInspection :: [Type] -> Maybe SizeInspectionFailure
findSizeInspection pats = case foldM checkTy emptyVarSet pats of
  Left err -> Just err
  Right _  -> Nothing
  where
    checkTy :: VarSet -> Type -> Either SizeInspectionFailure VarSet
    checkTy seen ty0 =
      let ty = coreFullView ty0
      in if isAnySizeKind (typeKind ty)
           then case getTyVar_maybe ty of
                  Just tv
                    | tv `elemVarSet` seen -> Left (SizeNonLinearVar tv)
                    | otherwise            -> Right (extendVarSet seen tv)
                  Nothing -> Left (SizeNonVarPattern ty)
           else case ty of
                  TyConApp _ args    -> foldM checkTy seen args
                  AppTy f a          -> checkTy seen f >>= (`checkTy` a)
                  FunTy _ _ _ a b    -> checkTy seen a >>= (`checkTy` b)
                  ForAllTy _ bndr b  -> checkTy seen (binderType bndr) >>= (`checkTy` b)
                  ExistsTy _ tv b    -> checkTy seen (varType tv) >>= (`checkTy` b)
                  DepFunTy _ bndr b  -> checkTy seen (varType bndr) >>= (`checkTy` b)
                  DepDictTy d b      -> checkTy seen (varType d) >>= (`checkTy` b)
                  CastTy inner _     -> checkTy seen inner
                  _                  -> Right seen

-- ---------------------------------------------------------------------------
-- Coinductive limit introduction (closeCo) target validation
-- ---------------------------------------------------------------------------

-- | Why the target family @c :: ExtSize %U -> Type@ of @closeCo@ is rejected.
data CloseCoFailure
  = CloseCoNotCoinductiveApp !Type
    -- ^ @c s@ does not reduce to an application of a concrete @CoinductiveData@ 'TyCon'
  | CloseCoNonContravariantParam !TyCon !Int !SizeVariance
    -- ^ @s@ appears in an @ExtSize@ parameter slot whose variance is not @-@ or @irr@
  | CloseCoInvalidParamUse !TyCon !Type
    -- ^ @s@ appears in a payload argument or nested inside a compound argument

-- | Verify that @c :: ExtSize %U -> Type@ reduces (at a fresh @s :: ExtSize@)
-- to a concrete, non-trusted @CoinductiveData@ 'TyCon' application where @s@
-- occurs only directly in contravariant (@-@) or irrelevant (@irr@) @ExtSize@
-- parameter slots.
checkCloseCoTarget :: Maybe FamInstEnvs -> Type -> Either CloseCoFailure ()
checkCloseCoTarget mb_fam_envs c_ty =
  let s_tv  = freshExtSizeTyVar (tyCoVarsOfType c_ty)
      s_ty  = mkTyVarTy s_tv
      app   = mkAppTy c_ty s_ty
      body0 = case mb_fam_envs of
                Just fam_envs -> reductionReducedType (normaliseTypeWithFuel 16 fam_envs Nominal app)
                Nothing       -> expandClosedPure 16 app
      body  = expandTypeSynonyms (coreFullView body0)
  in case splitTyConApp_maybe body of
       Just (tc, args)
         | isAlgTyCon tc
         , not (isClassTyCon tc)
         , not (isAbstractTyCon tc)
         , not (isAssumedTrustedTyCon tc)
         , isCoinductiveTyCon tc
         , length args >= length (tyConTyVars tc) ->
             let tc_tvs     = tyConTyVars tc
                 extra_args = drop (length tc_tvs) args
                 check_arg (idx, tv, arg)
                   | not (s_tv `elemVarSet` tyCoVarsOfType arg) = Right ()
                   | not (isExtSizeKind (typeKind arg) && (isExtSizeKind (tyVarKind tv) || isDelayedTyCon tc))
                     || not (coreFullView arg `eqType` s_ty) =
                       Left (CloseCoInvalidParamUse tc arg)
                   | otherwise =
                       let sv = tyConSizeVariance tc idx
                       in if sv == SizeContravariant || sv == SizeIrrelevant
                            then Right ()
                            else Left (CloseCoNonContravariantParam tc idx sv)
                 check_extra arg
                   | s_tv `elemVarSet` tyCoVarsOfType arg = Left (CloseCoInvalidParamUse tc arg)
                   | otherwise                            = Right ()
             in mapM_ check_arg (zip3 [0 :: Int ..] tc_tvs args)
                >> mapM_ check_extra extra_args
       _ -> Left (CloseCoNotCoinductiveApp body)
