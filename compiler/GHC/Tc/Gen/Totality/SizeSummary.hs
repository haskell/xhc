{-# LANGUAGE LambdaCase #-}

-- | Internal value-size difference graph and two-phase per-SCC 'SizeSummary'
-- inference for totality checking.
-- See Note [Internal size summaries].
module GHC.Tc.Gen.Totality.SizeSummary
  ( -- * Inductive datatype predicates
    isInductiveAlgTyCon
  , isInductiveType
  , isSingleConProductTyCon
  , dataAltRepValFields
    -- * Value-size difference graph
  , ValSizeGraph
  , ExprSizeInfo (..)
  , emptyValSizeGraph
  , initValSizeGraph
  , addValGraphParams
  , forgetValGraph
  , bindVarSizeInfo
  , extendValGraphDataAlt
  , valSizeRel
  , evalExprSize
  , infoRelToVar
  , applySizeBoundRel
  , combineSizeRel
    -- * Per-SCC Phase-2 summary inference
  , inferSccSizeSummaries
  ) where

import GHC.Prelude

import GHC.Builtin.KnownKeys (patErrorIdKey, unsatisfiableIdKey, wildCardKey)
import GHC.Core
  ( Alt (..), AltCon (..), Bind (..), CoreExpr, Expr (..), collectArgs
  , isCoArg, isNativeIndexDataAlt, isValArg, mkApps, splitNativeIndexedDataAlt )
import GHC.Core.Coercion (coercionKind)
import GHC.Core.DataCon
  ( DataCon, HsImplBang (HsUnpack), dataConExTyCoVars, dataConHasLateEvidence
  , dataConImplBangs, dataConRepArgTys, dataConRepArity, dataConTyCon )
import GHC.Core.FamInstEnv (FamInstEnvs)
import GHC.Core.FVs (exprSomeFreeVars)
import GHC.Core.Multiplicity (scaledThing)
import GHC.Core.Positivity (isAlgDataTyCon)
import GHC.Core.Predicate (isCoVarType, isDictTy)
import GHC.Core.TyCo.Rep (Coercion, Type (..))
import GHC.Core.TyCon (TyCon, isCoinductiveTyCon, isNewTyCon, tyConSingleDataCon_maybe)
import GHC.Core.Type (coreFullView)
import GHC.Core.Utils (exprType)
import GHC.Data.Pair (Pair (..))
import GHC.Tc.Gen.Totality.Subterm (isFunLikeType)
import GHC.Tc.Gen.Totality.Types
  ( BindingCore (..), ClassifyCtx (..), TopBinding (..), dataConOf
  , isEqualityEvidence, isLargeElim, stripTicksOnly )
import GHC.Types.Id
  ( Id, idName, idType, isDFunId, isDataConWorkId_maybe
  , isDataConWrapId_maybe, isJoinId )
import GHC.Types.Name (Name, getOccName, isDefaultMethodOcc, isExternalName, nameModule_maybe)
import GHC.Types.Name.Env (NameEnv, lookupNameEnv)
import GHC.Types.Name.Set (elemNameSet, emptyNameSet, extendNameSet)
import GHC.Types.Totality
  ( CallbackArgBound (..), ProjBound (..), SizeBoundRel (..), SizeSummary (..)
  , TotalityInfo (..), TotalityProvenance (..), TotalityVerdict (..)
  , maxSizeSummaryEntries, totalitySizeSummary, validSizeSummary )
import GHC.Types.Unique (hasKey)
import GHC.Types.Unique.FM (nonDetEltsUFM)
import GHC.Types.Unique.Set (nonDetEltsUniqSet)
import GHC.Types.Var (Var, isCoVar, isId, isNonCoVarId, isTyVar, varType)
import GHC.Types.Var.Env
  ( VarEnv, delVarEnv, delVarEnvList, elemVarEnv, emptyVarEnv, extendVarEnv
  , lookupVarEnv, mapVarEnv, mkVarEnv, unitVarEnv )
import GHC.Types.Var.Set
  ( VarSet, delVarSetList, elemVarSet, emptyVarSet, extendVarSet
  , extendVarSetList, isEmptyVarSet, mkVarSet )
import GHC.Utils.Misc (equalLength)

import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import Data.List (sort, sortBy)
import qualified Data.List as List
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Ord (comparing)
import qualified Data.Set as Set

{- Note [Internal size summaries]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Ordinary unsized recursion often routes recursive arguments through total helper
functions (such as @filter@, @take@, @drop@, @minus@, @split@, @fst@, or
@snd@) or through total higher-order combinators (such as @map@, @foldr@,
@zipWith@, @bimap@, or indexed GADT traversals). Syntactic subpattern matching
in 'GHC.Tc.Gen.SizeChange' cannot see through these calls.

We assign one well-founded denotational size measure @|v| in N@ to every total
value:

  * For every constructor @C@ of a strictly positive, non-coinductive,
    non-newtype algebraic @data@ type ('isInductiveAlgTyCon'):
      @|C x_1 ... x_k| = 1 + sum_j |x_j|@.
    In particular, every value of a concrete inductive algebraic datatype
    satisfies @|v| >= 1@, every projected field satisfies @|x_j| < |C x_1 ... x_k|@
    (even when @x_j@ has polymorphic type @a@), and every nullary inductive
    constructor @C0@ satisfies @|C0| = 1 <= |v|@ when @v@ has a concrete
    inductive algebraic datatype (never for a type variable, function,
    primitive, newtype, or coinductive type).
  * For every @newtype@ constructor @N@:
      @|N x| = |x|@.
    Newtype projection and safe nominal or representational coercions emit
    @SizeLe@ (@<=@) only and never @SizeLt@ (@<@).
  * For all other values (primitives, functions, opaque type variables):
      @|v| = 0@.
  * Coinductive datatypes ('isCoinductiveTyCon') and non-positive datatypes
    never emit inductive size edges.

Constructor monotonicity follows directly from this measure: when an
expression builds @C a_1 ... a_k@ for an inductive constructor @C@ and a
matched node @u = C b_1 ... b_k@ is in scope with @|a_j| <= |b_j|@ for all
@j@, then @|C a_1 ... a_k| <= |u|@, and @|C a_1 ... a_k| < |u|@ if at least
one @|a_j| < |b_j|@. Fresh constructor wrappers never relate upward to their
fields (@x < C x@, never @C x <= x@).

Per-SCC inference is strictly two-phase and non-circular:

  1. Phase 1 (size-change termination in 'GHC.Tc.Gen.Totality.Walk') runs on
     SCC @S@ using 'SizeSummary' entries ONLY from strictly earlier verified
     SCCs and verified, rule-free, non-boot imports. It never consults a
     summary for @S@ itself. Any visible untrusted rewrite rule on a callee
     invalidates its summary at the call site.
  2. Phase 2 ('inferSccSizeSummaries') runs ONLY if every member of @S@
     achieved @Total CoreTotalityProv@ (never for partial, bottoming,
     @TERMINATING@, @TRUSTED@, plugin-certified, pending-boot, or ruled
     bindings). Because @S@ is already proven terminating, well-founded
     induction justifies:
       - greatest-fixpoint pruning for 'ssResult' and 'ssProjs' across all
         reachable branches (requiring at least one reachable branch so empty
         matches such as @absurd :: Void -> a@ publish no vacuous bounds);
       - least-fixpoint collection for 'ssCallbacks' across direct calls,
         verified helper forwarding, and recursive forwarding within @S@ and
         local @letrec@ loops (disqualifying any callback that escapes or
         receives an unbounded argument).
-}

--------------------------------------------------------------------------------
-- Inductive datatype predicates and constructor field alignment
--------------------------------------------------------------------------------

-- | Return 'True' when @tc@ is a strictly positive, non-coinductive,
-- non-newtype algebraic @data@ type.
isInductiveAlgTyCon :: (TyCon -> Bool) -> TyCon -> Bool
isInductiveAlgTyCon non_pos tc =
  isAlgDataTyCon tc
    && not (isNewTyCon tc)
    && not (isCoinductiveTyCon tc)
    && not (non_pos tc)

-- | Return 'True' when @ty@ has a concrete strictly positive inductive
-- algebraic datatype head (guaranteeing @|v| >= 1@).
isInductiveType :: (TyCon -> Bool) -> Type -> Bool
isInductiveType non_pos ty = case coreFullView ty of
  TyConApp tc _ -> isInductiveAlgTyCon non_pos tc
  _             -> False

-- | Return 'True' when @tc@ is an inductive single-constructor product type
-- without existential binders or late evidence.
isSingleConProductTyCon :: (TyCon -> Bool) -> TyCon -> Bool
isSingleConProductTyCon non_pos tc =
  isInductiveAlgTyCon non_pos tc && case tyConSingleDataCon_maybe tc of
    Just dc -> null (dataConExTyCoVars dc) && not (dataConHasLateEvidence dc)
    Nothing -> False

-- | Return the number of non-coercion representation fields of @ty@ when @ty@
-- is a single-constructor inductive product type with at most 8 fields.
singleConProductArity :: (TyCon -> Bool) -> Type -> Maybe Int
singleConProductArity non_pos ty = case coreFullView ty of
  TyConApp tc _
    | isSingleConProductTyCon non_pos tc
    , Just dc <- tyConSingleDataCon_maybe tc
    , let n = dataConNonCoRepArity dc
    , n >= 1 && n <= 8 -> Just n
  _ -> Nothing

-- | Number of non-coercion representation fields of a 'DataCon'.
dataConNonCoRepArity :: DataCon -> Int
dataConNonCoRepArity dc =
  length [ t | t <- dataConRepArgTys dc, not (isCoVarType (scaledThing t)) ]

-- | Extract the non-coercion representation value binders of a 'DataAlt',
-- stripping any trailing native-index coercion binder and leading existential
-- binders. For constructors with late evidence ('dataConHasLateEvidence'),
-- keep non-coercion value binders directly and check 'dataConNonCoRepArity'.
dataAltRepValFields :: DataCon -> [Var] -> Maybe [Id]
dataAltRepValFields dc fields
  | dataConHasLateEvidence dc =
      let non_co_vals = [ v | v <- ordinary_fields, isNonCoVarId v ]
      in if length non_co_vals == dataConNonCoRepArity dc
           then Just non_co_vals
           else Nothing
  | let rep_fields = drop (length (dataConExTyCoVars dc)) ordinary_fields
  , rep_fields `equalLength` dataConRepArgTys dc
  , all isId rep_fields
  = Just [ v | v <- rep_fields, not (isCoVar v) ]
  | otherwise = Nothing
  where
    ordinary_fields
      | Just (ordinary, cv) <- splitNativeIndexedDataAlt dc fields
      , isCoVar cv = ordinary
      | isNativeIndexDataAlt dc fields
      , (ordinary, [cv]) <- splitAt (dataConRepArity dc) fields
      , isCoVar cv = ordinary
      | otherwise = fields

-- | Align saturated constructor application arguments with 'dataAltRepValFields'.
matchDataConRepArgs :: Id -> DataCon -> [CoreExpr] -> Maybe [CoreExpr]
matchDataConRepArgs con_id dc args
  | dataConHasLateEvidence dc = Nothing
  | isDataConWorkId_maybe con_id == Just dc
  , length non_co_vals == expected
  = Just non_co_vals
  | isDataConWrapId_maybe con_id == Just dc
  , all (not . isUnpackedBang) (dataConImplBangs dc)
  , length non_co_vals == expected
  = Just non_co_vals
  | otherwise = Nothing
  where
    non_co_vals = [ a | a <- args, isValArg a, not (isCoArg a) ]
    expected    = dataConNonCoRepArity dc

    isUnpackedBang (HsUnpack {}) = True
    isUnpackedBang _             = False

--------------------------------------------------------------------------------
-- Value-size difference graph
--------------------------------------------------------------------------------

-- | Compose two size relations: strict dominates weak.
combineSizeRel :: SizeBoundRel -> SizeBoundRel -> SizeBoundRel
combineSizeRel SizeLe SizeLe = SizeLe
combineSizeRel _      _      = SizeLt

-- | Directed value-size difference graph in scope during expression traversal.
data ValSizeGraph = ValSizeGraph
  { vsg_edges    :: !(VarEnv [(Var, SizeBoundRel)])
    -- ^ Edges @(u, (v, rel))@ mean @|u| rel |v|@.
  , vsg_units    :: !VarSet
    -- ^ Variables @u@ known to satisfy @|u| <= 1@.
  , vsg_ind_vars :: !VarSet
    -- ^ Variables in scope with a concrete inductive algebraic datatype.
  , vsg_cons     :: ![(Var, SizeBoundRel, DataCon, [Id])]
    -- ^ Matched inductive constructor decompositions @(u, rel, dc, size_fields)@
    -- meaning @|dc size_fields| rel |u|@.
  , vsg_projs    :: !(VarEnv (IntMap.IntMap ExprSizeInfo))
    -- ^ Known per-field size bounds for single-constructor product variables.
  }

-- | Value-size information computed for one Core expression.
data ExprSizeInfo = ExprSizeInfo
  { esiBounds    :: !(VarEnv (Var, SizeBoundRel))
    -- ^ Upper-bound variables @v@ such that @|e| rel |v|@.
  , esiIsUnit    :: !Bool
    -- ^ 'True' when @|e| <= 1@ (for example a nullary inductive constructor).
  , esiProjs     :: !(IntMap.IntMap ExprSizeInfo)
    -- ^ Per-field size bounds for single-constructor inductive product values.
  , esiReachable :: !Bool
    -- ^ 'False' only for unreachable branches (@case x of {}@ or covered @patError@).
  }

topReachable :: ExprSizeInfo
topReachable = ExprSizeInfo emptyVarEnv False IntMap.empty True

unreachableInfo :: ExprSizeInfo
unreachableInfo = ExprSizeInfo emptyVarEnv False IntMap.empty False

unitSizeInfo :: ExprSizeInfo
unitSizeInfo = ExprSizeInfo emptyVarEnv True IntMap.empty True

emptyValSizeGraph :: ValSizeGraph
emptyValSizeGraph = ValSizeGraph emptyVarEnv emptyVarSet emptyVarSet [] emptyVarEnv

-- | Build an initial 'ValSizeGraph' for a node's value parameters.
initValSizeGraph :: (TyCon -> Bool) -> [Id] -> ValSizeGraph
initValSizeGraph non_pos params = addValGraphParams non_pos params emptyValSizeGraph

-- | Return 'True' for GHC's shared dead case-binder wildcard 'wildCardKey'.
-- Wildcard binders share one 'Unique' across nested @Case@ expressions and must
-- never be stored in or forgotten from a 'ValSizeGraph'.
isWildBndr :: Var -> Bool
isWildBndr v = v `hasKey` wildCardKey

-- | Record concrete inductive-typed parameters in 'vsg_ind_vars'.
addValGraphParams :: (TyCon -> Bool) -> [Id] -> ValSizeGraph -> ValSizeGraph
addValGraphParams non_pos params g =
  g { vsg_ind_vars = extendVarSetList (vsg_ind_vars g)
                       [ p | p <- params
                           , not (isWildBndr p)
                           , isInductiveType non_pos (varType p) ] }

-- | Remove shadowed binders from a 'ValSizeGraph'.
forgetValGraph :: [Var] -> ValSizeGraph -> ValSizeGraph
forgetValGraph vs0 g
  | null vs || not (any isMentioned vs) = g
  | otherwise = ValSizeGraph
      { vsg_edges    = mapVarEnv (filter (\(t, _) -> not (t `elemVarSet` vs_set)))
                                 (delVarEnvList (vsg_edges g) vs)
      , vsg_units    = delVarSetList (vsg_units g) vs
      , vsg_ind_vars = delVarSetList (vsg_ind_vars g) vs
      , vsg_cons     = [ entry | entry@(u, _, _, fs) <- vsg_cons g
                               , not (u `elemVarSet` vs_set)
                               , not (any (`elemVarSet` vs_set) fs) ]
      , vsg_projs    = mapVarEnv (IntMap.map (dropVarsFromInfo vs_set))
                                 (delVarEnvList (vsg_projs g) vs)
      }
  where
    vs     = filter (not . isWildBndr) vs0
    vs_set = mkVarSet vs
    isMentioned v =
      v `elemVarEnv` vsg_edges g
      || v `elemVarSet` vsg_units g
      || v `elemVarSet` vsg_ind_vars g
      || v `elemVarEnv` vsg_projs g
      || any (\(u, _, _, fs) -> u == v || v `elem` fs) (vsg_cons g)

dropVarsFromInfo :: VarSet -> ExprSizeInfo -> ExprSizeInfo
dropVarsFromInfo vs_set info = info
  { esiBounds = delVarEnvList (esiBounds info) (nonDetEltsUniqSet vs_set)
  , esiProjs  = IntMap.map (dropVarsFromInfo vs_set) (esiProjs info)
  }

addGraphEdge :: Var -> Var -> SizeBoundRel -> ValSizeGraph -> ValSizeGraph
addGraphEdge src dst rel g
  | src == dst || isWildBndr src || isWildBndr dst = g
  | otherwise = g { vsg_edges = extendVarEnv (vsg_edges g) src edges' }
  where
    old = fromMaybe [] (lookupVarEnv (vsg_edges g) src)
    edges' = insertEdge dst rel old
    insertEdge d r [] = [(d, r)]
    insertEdge d r ((d', r') : rest)
      | d == d'   = (d, max r r') : rest
      | otherwise = (d', r') : insertEdge d r rest

-- | Record the inferred 'ExprSizeInfo' of a newly bound variable in @g@.
bindVarSizeInfo :: (TyCon -> Bool) -> Id -> ExprSizeInfo -> ValSizeGraph -> ValSizeGraph
bindVarSizeInfo non_pos b info g0
  | isWildBndr b = g0
  | otherwise =
      let g1 = foldl' (\acc (u, rel) -> addGraphEdge b u rel acc) g0 (nonDetEltsUFM (esiBounds info))
          g2 = if esiIsUnit info
                 then g1 { vsg_units = extendVarSet (vsg_units g1) b }
                 else g1
          g3 = if isInductiveType non_pos (varType b)
                 then g2 { vsg_ind_vars = extendVarSet (vsg_ind_vars g2) b }
                 else g2
          g4 = if IntMap.null (esiProjs info)
                 then g3
                 else g3 { vsg_projs = extendVarEnv (vsg_projs g3) b (esiProjs info) }
      in g4

-- | Extend @g@ upon entering a 'DataAlt' branch, adding inductive field edges
-- (@<@), newtype field edges (@<=@), product projection bounds, and matched
-- constructor decompositions. Never emits size edges through coinductive or
-- non-positive datatypes, and routes edges directly to @scrut_info@ upper
-- bounds as well as @b@ so dead 'wildCardKey' case binders do not break paths.
extendValGraphDataAlt
  :: (TyCon -> Bool)
  -> Id
  -> ExprSizeInfo
  -> DataCon
  -> [Var]
  -> ValSizeGraph
  -> ValSizeGraph
extendValGraphDataAlt non_pos b scrut_info dc fields g0 =
  let g1 = bindVarSizeInfo non_pos b scrut_info g0
      tc = dataConTyCon dc
      scrut_targets =
        [ (b, SizeLe) | not (isWildBndr b) ]
        ++ [ (u, r) | (u, r) <- nonDetEltsUFM (esiBounds scrut_info)
                    , not (isWildBndr u)
                    , u /= b ]
  in case dataAltRepValFields dc fields of
       Nothing -> g1
       Just rep_vals
         | isInductiveAlgTyCon non_pos tc ->
             let addField acc (k, f)
                   | isWildBndr f = acc
                   | otherwise =
                       let acc1 = foldl' (\a (u, r) -> addGraphEdge f u (combineSizeRel SizeLt r) a)
                                         acc scrut_targets
                           acc2 = if isInductiveType non_pos (varType f)
                                    then acc1 { vsg_ind_vars = extendVarSet (vsg_ind_vars acc1) f }
                                    else acc1
                       in case IntMap.lookup k (esiProjs scrut_info) of
                            Just fld_info | isSingleConProductTyCon non_pos tc ->
                              bindVarSizeInfo non_pos f fld_info acc2
                            _ -> acc2
                 g2 = foldl' addField g1 (zip [0 :: Int ..] rep_vals)
                 size_vals = [ f | f <- rep_vals, not (isEqualityEvidence (idType f)) ]
                 new_cons
                   | dataConHasLateEvidence dc = []
                   | otherwise = [ (u, r, dc, size_vals) | (u, r) <- scrut_targets ]
             in g2 { vsg_cons = new_cons ++ vsg_cons g2 }
         | isNewTyCon tc ->
             let addNewField acc f
                   | isWildBndr f = acc
                   | otherwise =
                       let acc1 = foldl' (\a (u, r) -> addGraphEdge f u (combineSizeRel SizeLe r) a)
                                         acc scrut_targets
                       in if isInductiveType non_pos (varType f)
                            then acc1 { vsg_ind_vars = extendVarSet (vsg_ind_vars acc1) f }
                            else acc1
             in foldl' addNewField g1 rep_vals
         | otherwise -> g1

-- | Query the strongest proven relation @|src| rel |dst|@ in @g@.
-- Returns @Just SizeLt@ if any directed path from @src@ to @dst@ contains a
-- strict edge, @Just SizeLe@ if only weak paths exist, and @Nothing@ otherwise.
valSizeRel :: ValSizeGraph -> Var -> Var -> Maybe SizeBoundRel
valSizeRel g src dst
  | src == dst = Just SizeLe
  | otherwise  = go (unitVarEnv src SizeLe) [(src, SizeLe)]
  where
    go !vis [] = lookupVarEnv vis dst
    go !vis ((v, r) : rest)
      | v == dst && r == SizeLt = Just SizeLt
      | otherwise =
          let edges = fromMaybe [] (lookupVarEnv (vsg_edges g) v)
              (vis', wl') = foldl' (step r) (vis, rest) edges
          in go vis' wl'

    step r acc@(vis, wl) (nxt, er) =
      let r' = combineSizeRel r er
      in case lookupVarEnv vis nxt of
           Just prev | prev >= r' -> acc
           _                      -> (extendVarEnv vis nxt r', (nxt, r') : wl)

-- | Compute the complete map of upper-bound variables reachable in @g@ from
-- @info@. The fixed point over the two-point lattice @{SizeLe < SizeLt}@ is
-- unique and independent of traversal order.
reachableUpperBounds :: ValSizeGraph -> ExprSizeInfo -> VarEnv (Var, SizeBoundRel)
reachableUpperBounds g info = go init_vis init_wl
  where
    seed_units =
      if esiIsUnit info
        then [ (w, SizeLe) | w <- nonDetEltsUniqSet (vsg_ind_vars g) ]
        else []
    seeds = nonDetEltsUFM (esiBounds info) ++ seed_units
    (init_vis, init_wl) = foldl' addSeed (emptyVarEnv, []) seeds

    addSeed acc@(vis, wl) (v, r) = case lookupVarEnv vis v of
      Just (_, prev) | prev >= r -> acc
      _                          -> (extendVarEnv vis v (v, r), (v, r) : wl)

    go !vis [] = vis
    go !vis ((v, r) : rest) =
      let edges = fromMaybe [] (lookupVarEnv (vsg_edges g) v)
          (vis', wl') = foldl' (step r) (vis, rest) edges
      in go vis' wl'

    step r acc@(vis, wl) (nxt, er) =
      let r' = combineSizeRel r er
      in case lookupVarEnv vis nxt of
           Just (_, prev) | prev >= r' -> acc
           _                           -> (extendVarEnv vis nxt (nxt, r'), (nxt, r') : wl)

-- | Query the strongest proven relation @|e| rel |target|@ for an expression
-- described by @info@ in @g@.
infoRelToVar :: (TyCon -> Bool) -> ValSizeGraph -> ExprSizeInfo -> Var -> Maybe SizeBoundRel
infoRelToVar non_pos g info target
  | not (esiReachable info) = Nothing
  | otherwise =
      let from_graph = snd <$> lookupVarEnv (reachableUpperBounds g info) target
          from_unit
            | esiIsUnit info && isInductiveType non_pos (varType target) = Just SizeLe
            | otherwise = Nothing
      in case (from_graph, from_unit) of
           (Just r1, Just r2) -> Just (max r1 r2)
           (Just r1, Nothing) -> Just r1
           (Nothing, Just r2) -> Just r2
           (Nothing, Nothing) -> Nothing

-- | Tighten an expression's bounds by a proven relation @rel@ (such as from
-- 'ssResult', 'ssProjs', or 'ssCallbacks').
applySizeBoundRel :: SizeBoundRel -> ExprSizeInfo -> ExprSizeInfo
applySizeBoundRel rel info
  | not (esiReachable info) = info
  | otherwise = ExprSizeInfo
      { esiBounds    = mapVarEnv (\(v, r) -> (v, combineSizeRel rel r)) (esiBounds info)
      , esiIsUnit    = case rel of
          SizeLe -> esiIsUnit info
          SizeLt -> False
      , esiProjs     = IntMap.empty
      , esiReachable = True
      }

unionBounds :: VarEnv (Var, SizeBoundRel) -> VarEnv (Var, SizeBoundRel) -> VarEnv (Var, SizeBoundRel)
unionBounds a b = foldl' addOne a (nonDetEltsUFM b)
  where
    addOne acc (v, r) = case lookupVarEnv acc v of
      Just (_, prev) | prev >= r -> acc
      _                          -> extendVarEnv acc v (v, r)

unionExprSizeInfo :: ExprSizeInfo -> ExprSizeInfo -> ExprSizeInfo
unionExprSizeInfo i1 i2
  | not (esiReachable i1) = i2
  | not (esiReachable i2) = i1
  | otherwise = ExprSizeInfo
      { esiBounds    = unionBounds (esiBounds i1) (esiBounds i2)
      , esiIsUnit    = esiIsUnit i1 || esiIsUnit i2
      , esiProjs     = IntMap.unionWith unionExprSizeInfo (esiProjs i1) (esiProjs i2)
      , esiReachable = True
      }

intersectBounds :: VarEnv (Var, SizeBoundRel) -> VarEnv (Var, SizeBoundRel) -> VarEnv (Var, SizeBoundRel)
intersectBounds a b = foldl' keep emptyVarEnv (nonDetEltsUFM a)
  where
    keep acc (v, r1) = case lookupVarEnv b v of
      Just (_, r2) -> extendVarEnv acc v (v, min r1 r2)
      Nothing      -> acc

joinTwoExprSizeInfo :: ValSizeGraph -> ExprSizeInfo -> ExprSizeInfo -> ExprSizeInfo
joinTwoExprSizeInfo g i1 i2
  | not (esiReachable i1) = i2
  | not (esiReachable i2) = i1
  | otherwise = ExprSizeInfo
      { esiBounds    = intersectBounds (reachableUpperBounds g i1)
                                       (reachableUpperBounds g i2)
      , esiIsUnit    = esiIsUnit i1 && esiIsUnit i2
      , esiProjs     = IntMap.intersectionWith (joinTwoExprSizeInfo g)
                                               (esiProjs i1) (esiProjs i2)
      , esiReachable = True
      }

projectExprSizeInfo :: ValSizeGraph -> [Var] -> ExprSizeInfo -> ExprSizeInfo
projectExprSizeInfo g_alt local_bs info
  | not (esiReachable info) = info
  | otherwise = ExprSizeInfo
      { esiBounds    = delVarEnvList (reachableUpperBounds g_alt info) local_bs
      , esiIsUnit    = esiIsUnit info
      , esiProjs     = IntMap.map (projectExprSizeInfo g_alt local_bs) (esiProjs info)
      , esiReachable = True
      }

--------------------------------------------------------------------------------
-- Expression evaluation into ExprSizeInfo
--------------------------------------------------------------------------------

-- | Non-recursive local function or join point environment used during
-- 'evalExprSize'.
data LocalFun = LocalFun
  { lf_val_params :: ![Id]
  , lf_body       :: !CoreExpr
  , lf_env        :: !LocalFunEnv
  }

type LocalFunEnv = VarEnv LocalFun

type GoEvalAliases = VarEnv (Id, [Id])

-- | Evaluate the value-size bounds of one Core expression relative to @g@.
-- @is_safe_co@ guards whether casts may transport size bounds; @lookup_sum@
-- supplies verified (or Phase-2 candidate) 'SizeSummary' records.
evalExprSize
  :: (TyCon -> Bool)
  -> (Coercion -> Bool)
  -> (Id -> Maybe SizeSummary)
  -> ValSizeGraph
  -> CoreExpr
  -> ExprSizeInfo
evalExprSize non_pos is_safe_co lookup_sum =
  evalExprSizeWithAliases non_pos is_safe_co lookup_sum emptyVarEnv

evalExprSizeWithAliases
  :: (TyCon -> Bool)
  -> (Coercion -> Bool)
  -> (Id -> Maybe SizeSummary)
  -> GoEvalAliases
  -> ValSizeGraph
  -> CoreExpr
  -> ExprSizeInfo
evalExprSizeWithAliases non_pos is_safe_co lookup_sum go_aliases g expr =
  snd (evalExprBudget non_pos is_safe_co lookup_sum go_aliases emptyVarEnv 1024 g expr)

evalExprBudget
  :: (TyCon -> Bool)
  -> (Coercion -> Bool)
  -> (Id -> Maybe SizeSummary)
  -> GoEvalAliases
  -> LocalFunEnv
  -> Int
  -> ValSizeGraph
  -> CoreExpr
  -> (Int, ExprSizeInfo)
evalExprBudget non_pos is_safe_co lookup_sum = go
  where
    go _ _ !budget _ _
      | budget <= 0 = (0, topReachable)
    go go_aliases lfuns !budget g expr = case expr of
      Tick _ inner -> go go_aliases lfuns budget g inner
      Cast inner co
        | is_safe_co co -> go go_aliases lfuns budget g inner
        | otherwise     -> (budget - 1, topReachable)
      Lit _      -> (budget - 1, topReachable)
      Type _     -> (budget - 1, topReachable)
      Coercion _ -> (budget - 1, topReachable)
      Lam {}     -> (budget - 1, topReachable)
      Pack {}    -> (budget - 1, topReachable)
      Unpack _ x _ body ->
        go (delVarEnv go_aliases x) (delVarEnv lfuns x) (budget - 1) (forgetValGraph [x] g) body
      Var v
        | v `hasKey` patErrorIdKey || v `hasKey` unsatisfiableIdKey ->
            (budget - 1, unreachableInfo)
        | Just dc <- dataConOf v
        , isInductiveAlgTyCon non_pos (dataConTyCon dc)
        , dataConNonCoRepArity dc == 0 ->
            (budget - 1, unitSizeInfo)
        | otherwise ->
            (budget - 1, varSizeInfo non_pos g v)
      App {} -> case collectArgs expr of
        (fun, args)
          | Just (head_cos, Var v) <- peelSafeHead is_safe_co fun ->
              evalAppHead go_aliases lfuns (budget - 1) g (null head_cos) v args
          | Just (_, Lam b inner) <- peelSafeHead is_safe_co fun
          , a : rest <- args ->
              if isId b && isValArg a
                then
                  let (b1, arg_info) = go go_aliases lfuns (budget - 1) g a
                      g1 = bindVarSizeInfo non_pos b arg_info (forgetValGraph [b] g)
                  in go (delVarEnv go_aliases b) (delVarEnv lfuns b) b1 g1 (mkApps inner rest)
                else
                  go (delVarEnv go_aliases b) (delVarEnv lfuns b) (budget - 1) (forgetValGraph [b] g) (mkApps inner rest)
          | not (any isValArg args) -> go go_aliases lfuns (budget - 1) g fun
          | otherwise -> (budget - 1, topReachable)
      Let (NonRec b rhs) body
        | isJoinId b || not (null (fst (peelValLambdas is_safe_co rhs))) ->
            let (val_ps, j_body) = peelValLambdas is_safe_co rhs
                lfuns' = extendVarEnv lfuns b (LocalFun val_ps j_body lfuns)
            in go (delVarEnv go_aliases b) lfuns' (budget - 1) (forgetValGraph [b] g) body
        | otherwise ->
            let (b1, rhs_info) = go go_aliases lfuns (budget - 1) g rhs
                g1 = bindVarSizeInfo non_pos b rhs_info (forgetValGraph [b] g)
            in go (delVarEnv go_aliases b) (delVarEnv lfuns b) b1 g1 body
      Let (Rec pairs) body ->
        let pair_bs     = map fst pairs
            go_aliases' = delVarEnvList go_aliases pair_bs
            local_sums  = inferLocalRecResultProjs non_pos is_safe_co lookup_sum go_aliases' g pairs
            lookup_sum' v = case lookupVarEnv local_sums v of
              Just ss -> Just ss
              Nothing -> lookup_sum v
            lfuns' = delVarEnvList lfuns pair_bs
            g'     = forgetValGraph pair_bs g
        in evalExprBudget non_pos is_safe_co lookup_sum' go_aliases' lfuns' (budget - 1) g' body
      Case scrut b _ alts
        | null alts -> (budget - 1, unreachableInfo)
        | otherwise ->
            let (b1, scrut_info) = go go_aliases lfuns (budget - 1) g scrut
                evalAlt (!bud, acc) (Alt con fields rhs) =
                  let local_bs = [ v | v <- b : fields, not (isWildBndr v) ]
                      g_clean  = forgetValGraph local_bs g
                      g_alt    = case con of
                        DataAlt dc -> extendValGraphDataAlt non_pos b scrut_info dc fields g_clean
                        _          -> bindVarSizeInfo non_pos b scrut_info g_clean
                      go_al'   = delVarEnvList go_aliases local_bs
                      lfuns'   = delVarEnvList lfuns local_bs
                      (bud', raw_info) = go go_al' lfuns' bud g_alt rhs
                      proj_info = projectExprSizeInfo g_alt local_bs raw_info
                  in (bud', joinTwoExprSizeInfo g acc proj_info)
            in foldl' evalAlt (b1, unreachableInfo) alts

    evalAppHead go_aliases lfuns !budget g no_head_cast v args
      | v `hasKey` patErrorIdKey || v `hasKey` unsatisfiableIdKey =
          (budget, unreachableInfo)
      | no_head_cast
      , Just dc <- dataConOf v =
          evalDataConApp go_aliases lfuns budget g v dc args
      | no_head_cast
      , Just lf <- lookupVarEnv lfuns v
      , let val_args = filter isValArg args
      , equalLength val_args (lf_val_params lf) =
          let (b1, arg_infos) = evalList go_aliases lfuns budget g val_args
              g1 = foldl' (\acc (p, ai) -> bindVarSizeInfo non_pos p ai (forgetValGraph [p] acc))
                          g (zip (lf_val_params lf) arg_infos)
          in go (delVarEnvList go_aliases (lf_val_params lf)) (lf_env lf) b1 g1 (lf_body lf)
      | no_head_cast
      , Just (owner_id, outer_ps) <- lookupVarEnv go_aliases v
      , Just ss <- lookup_sum owner_id
      , let val_args = filter isValArg args
      , length val_args == ssArity ss - length outer_ps
      , not (null (ssResult ss) && null (ssProjs ss)) =
          evalSummaryApp go_aliases lfuns budget g ss (map Var outer_ps ++ val_args)
      | no_head_cast
      , Just ss <- lookup_sum v
      , let val_args = filter isValArg args
      , length val_args == ssArity ss
      , not (null (ssResult ss) && null (ssProjs ss)) =
          evalSummaryApp go_aliases lfuns budget g ss val_args
      | not (any isValArg args) =
          (budget, varSizeInfo non_pos g v)
      | otherwise = (budget, topReachable)

    evalDataConApp go_aliases lfuns !budget g con_id dc args
      | isNewTyCon tc
      , [val_arg] <- [ a | a <- args, isValArg a, not (isCoArg a) ] =
          go go_aliases lfuns budget g val_arg
      | isInductiveAlgTyCon non_pos tc
      , Just field_args <- matchDataConRepArgs con_id dc args =
          if null field_args
            then (budget, unitSizeInfo)
            else
              let (b1, arg_infos) = evalList go_aliases lfuns budget g field_args
                  size_arg_infos =
                    [ ai | (a, ai) <- zip field_args arg_infos
                         , not (isEqualityEvidence (exprType a)) ]
                  mono_bounds = foldl' addMono emptyVarEnv (vsg_cons g)
                  addMono acc (u, u_rel, dc', pat_fields)
                    | dc == dc'
                    , equalLength size_arg_infos pat_fields
                    , Just rels <- sequence (zipWith (infoRelToVar non_pos g) size_arg_infos pat_fields) =
                        let con_rel = if SizeLt `elem` rels then SizeLt else SizeLe
                            rel     = combineSizeRel con_rel u_rel
                        in unionBounds acc (unitVarEnv u (u, rel))
                    | otherwise = acc
                  projs
                    | isSingleConProductTyCon non_pos tc =
                        IntMap.fromList (zip [0 :: Int ..] arg_infos)
                    | otherwise = IntMap.empty
              in (b1, ExprSizeInfo mono_bounds False projs True)
      | otherwise = (budget, topReachable)
      where
        tc = dataConTyCon dc

    evalSummaryApp go_aliases lfuns !budget g ss val_args =
      let needed_slots = IntSet.fromList $
            map fst (ssResult ss) ++ map pbArgSlot (ssProjs ss)
          evalSlot (!bud, acc) (slot, arg)
            | slot `IntSet.member` needed_slots =
                let (bud', info) = go go_aliases lfuns bud g arg
                in (bud', IntMap.insert slot info acc)
            | otherwise = (bud, acc)
          (b1, slot_infos) = foldl' evalSlot (budget, IntMap.empty) (zip [0 :: Int ..] val_args)
          lookupSlot s = IntMap.findWithDefault topReachable s slot_infos
          res_info = foldl' (\acc (slot, rel) ->
                               unionExprSizeInfo acc (applySizeBoundRel rel (lookupSlot slot)))
                            unreachableInfo (ssResult ss)
          (res_bounds, res_unit) =
            if esiReachable res_info
              then (esiBounds res_info, esiIsUnit res_info)
              else (emptyVarEnv, False)
          proj_map = foldl' (\acc (ProjBound k slot rel) ->
                               IntMap.insertWith unionExprSizeInfo k
                                 (applySizeBoundRel rel (lookupSlot slot)) acc)
                            IntMap.empty (ssProjs ss)
      in (b1, ExprSizeInfo res_bounds res_unit proj_map True)

    evalList _ _ !budget _ [] = (budget, [])
    evalList go_aliases lfuns !budget g (e : es) =
      let (b1, i)  = go go_aliases lfuns budget g e
          (b2, is) = evalList go_aliases lfuns b1 g es
      in (b2, i : is)

varSizeInfo :: (TyCon -> Bool) -> ValSizeGraph -> Id -> ExprSizeInfo
varSizeInfo non_pos g v =
  let explicit_projs = fromMaybe IntMap.empty (lookupVarEnv (vsg_projs g) v)
      implicit_projs = case singleConProductArity non_pos (varType v) of
        Just n -> IntMap.fromList
          [ (k, ExprSizeInfo (unitVarEnv v (v, SizeLt)) False IntMap.empty True)
          | k <- [0 .. n - 1] ]
        Nothing -> IntMap.empty
      projs = IntMap.unionWith unionExprSizeInfo explicit_projs implicit_projs
  in ExprSizeInfo
       { esiBounds    = unitVarEnv v (v, SizeLe)
       , esiIsUnit    = v `elemVarSet` vsg_units g
       , esiProjs     = projs
       , esiReachable = True
       }

peelSafeHead :: (Coercion -> Bool) -> CoreExpr -> Maybe ([Coercion], CoreExpr)
peelSafeHead is_safe_co = go []
  where
    go cos (Tick _ inner) = go cos inner
    go cos (Cast inner co)
      | is_safe_co co = go (co : cos) inner
      | otherwise     = Nothing
    go cos other = Just (reverse cos, other)

-- | Peel value lambdas of a local non-recursive function or join point.
peelValLambdas :: (Coercion -> Bool) -> CoreExpr -> ([Id], CoreExpr)
peelValLambdas is_safe_co = go []
  where
    go acc (Tick _ inner) = go acc inner
    go acc (Cast inner co)
      | is_safe_co co && sameValArityCast co = go acc inner
    go acc (Lam b inner)
      | isId b    = go (b : acc) inner
      | otherwise = go acc inner
    go acc other = (reverse acc, other)

typeValArity :: Type -> Int
typeValArity = go 0
  where
    go !n ty = case coreFullView ty of
      ForAllTy _ _ res -> go n res
      FunTy { ft_res = res } -> go (n + 1) res
      DepFunTy _ _ res -> go (n + 1) res
      DepDictTy _ res  -> go (n + 1) res
      _                -> n

sameValArityCast :: Coercion -> Bool
sameValArityCast co =
  let Pair l r = coercionKind co
  in typeValArity l == typeValArity r

--------------------------------------------------------------------------------
-- Parameter extraction for top-level and local recursive bindings
--------------------------------------------------------------------------------

-- | Normalized representation of one member of a recursive or non-recursive SCC.
data MemberFn = MemberFn
  { mf_id       :: !Id
  , mf_params   :: ![Id]
    -- ^ Effective Core value parameters (0-based slots).
  , mf_body     :: !CoreExpr
    -- ^ Function body in scope of 'mf_params'.
  , mf_self_go  :: !(Maybe (Id, [Id]))
    -- ^ For an eta-contracted @letrec go = \qs -> ... in go@ wrapper, records
    -- @(go, outer_captured_params)@ so calls to @go@ normalize to self-calls.
  }

-- | Extract effective value parameters and body from a top-level binding.
-- Handles outer safe arrow-preserving casts, dictionary/equality wrappers, and
-- eta-contracted @letrec go = \qs -> body in go@ loops (such as @foldr@,
-- @zipWith@, and @AbsBinds@ monomorphic workers).
extractMemberFn :: Id -> CoreExpr -> MemberFn
extractMemberFn fn_id rhs0 =
  let max_arity = typeValArity (idType fn_id)
      (outer_ps, inner0) = peelOuterParams max_arity rhs0
  in case peelEtaLetRec (max_arity - length outer_ps) inner0 of
       Just (go_id, go_ps, go_body) ->
         MemberFn
           { mf_id      = fn_id
           , mf_params  = outer_ps ++ go_ps
           , mf_body    = go_body
           , mf_self_go = Just (go_id, outer_ps)
           }
       Nothing ->
         MemberFn
           { mf_id      = fn_id
           , mf_params  = outer_ps
           , mf_body    = inner0
           , mf_self_go = Nothing
           }
  where
    peelOuterParams :: Int -> CoreExpr -> ([Id], CoreExpr)
    peelOuterParams max_n = go emptyVarSet 0 []
      where
        go !wb !n acc e = case e of
          Tick _ inner -> go wb n acc inner
          Cast inner co
            | sameValArityCast co -> go wb n acc inner
          Lam b inner
            | not (b `elemVarSet` wb) ->
                if isId b
                  then if n < max_n
                         then go wb (n + 1) (b : acc) inner
                         else (reverse acc, e)
                  else go wb n acc inner
          Let (NonRec d rhs_d) inner
            | isEqualityEvidence (idType d) || isDictTy (idType d)
            , let (more_ps, inner') = go (extendVarSet wb d) n [] inner
            , not (null more_ps) ->
                (reverse acc ++ more_ps, Let (NonRec d rhs_d) inner')
          Case scrut b ty [Alt con alt_bs inner]
            | isEqualityEvidence (exprType scrut)
            , isEqAlt con
            , let wb' = extendVarSetList wb (b : alt_bs)
            , let (more_ps, inner') = go wb' n [] inner
            , not (null more_ps) ->
                (reverse acc ++ more_ps, Case scrut b ty [Alt con alt_bs inner'])
          _ -> (reverse acc, e)

        isEqAlt DEFAULT     = True
        isEqAlt (DataAlt _) = True
        isEqAlt (LitAlt _)  = False

    peelEtaLetRec :: Int -> CoreExpr -> Maybe (Id, [Id], CoreExpr)
    peelEtaLetRec rem_arity e0
      | rem_arity <= 0 = Nothing
      | otherwise = goDicts [] e0
      where
        goDicts lets (Tick _ inner) = goDicts lets inner
        goDicts lets (Cast inner co)
          | sameValArityCast co = goDicts lets inner
        goDicts lets (Let (NonRec d r) inner)
          | isEqualityEvidence (idType d) || isDictTy (idType d) =
              goDicts ((d, r) : lets) inner
        goDicts lets (Let (Rec [(go_id, go_rhs)]) let_body)
          | isBareVar go_id let_body
          , let (go_ps, go_inner) = peelValLambdas (const True) go_rhs
          , not (null go_ps)
          , length go_ps <= rem_arity
          , not (any (\(d, _) -> d `elem` go_ps) lets) =
              let wrapped = foldl' (\acc (d, r) -> Let (NonRec d r) acc) go_inner lets
              in Just (go_id, go_ps, wrapped)
        goDicts _ _ = Nothing

    isBareVar target e = case collectArgs (stripTicksOnly e) of
      (fun, args) | Var v <- stripTicksOnly fun ->
        v == target && not (any isValArg args)
      _ -> False

--------------------------------------------------------------------------------
-- Phase 2a: Greatest-fixpoint inference for ssResult and ssProjs
--------------------------------------------------------------------------------

maxCandidateSlots :: Int
maxCandidateSlots = 32

-- | Infer 'ssResult' and 'ssProjs' for a local @Let (Rec pairs)@ SCC inside
-- an already-verified total binding.
inferLocalRecResultProjs
  :: (TyCon -> Bool)
  -> (Coercion -> Bool)
  -> (Id -> Maybe SizeSummary)
  -> GoEvalAliases
  -> ValSizeGraph
  -> [(Id, CoreExpr)]
  -> VarEnv SizeSummary
inferLocalRecResultProjs non_pos is_safe_co lookup_ext outer_go_aliases outer_g pairs =
  let mfs = [ MemberFn b ps body Nothing
            | (b, rhs) <- pairs
            , let (ps, body) = peelValLambdas is_safe_co rhs
            , not (null ps)
            , length ps <= maxCandidateSlots ]
      solved = solveResultProjs non_pos is_safe_co lookup_ext outer_go_aliases outer_g mfs
  in mkVarEnv
       [ (mf_id mf, ss)
       | mf <- mfs
       , let (res, projs) = fromMaybe ([], []) (lookupVarEnv solved (mf_id mf))
             ss = SizeSummary (length (mf_params mf)) res projs []
       , not (null res && null projs)
       ]

-- | Greatest-fixpoint pruning for 'ssResult' and 'ssProjs' over an SCC.
solveResultProjs
  :: (TyCon -> Bool)
  -> (Coercion -> Bool)
  -> (Id -> Maybe SizeSummary)
  -> GoEvalAliases
  -> ValSizeGraph
  -> [MemberFn]
  -> VarEnv ([(Int, SizeBoundRel)], [ProjBound])
solveResultProjs non_pos is_safe_co lookup_ext outer_go_aliases base_g mfs
  | null mfs  = emptyVarEnv
  | otherwise = prune init_cands
  where
    init_cands :: VarEnv ([(Int, SizeBoundRel)], [ProjBound])
    init_cands = mkVarEnv
      [ (mf_id mf, (init_res mf, init_projs mf))
      | mf <- mfs ]

    eligibleSlots mf =
      [ i
      | (i, p) <- zip [0 :: Int ..] (mf_params mf)
      , isNonCoVarId p
      , not (isEqualityEvidence (idType p))
      , not (isDictTy (idType p))
      ]

    init_res mf = [ (i, SizeLt) | i <- eligibleSlots mf ]

    init_projs mf = case singleConProductArity non_pos (exprType (mf_body mf)) of
      Just n_fields ->
        [ ProjBound k i SizeLt
        | k <- [0 .. n_fields - 1]
        , i <- eligibleSlots mf
        ]
      Nothing -> []

    mf_arities :: VarEnv Int
    mf_arities = mkVarEnv [ (mf_id mf, length (mf_params mf)) | mf <- mfs ]

    prune cur =
      let lookup_cur v = case lookupVarEnv cur v of
            Just (res, projs)
              | Just ar <- lookupVarEnv mf_arities v
              , not (null res && null projs)
              -> Just (SizeSummary ar res projs [])
            Just _  -> Nothing
            Nothing -> lookup_ext v
          next_pairs = [ (mf_id mf, stepOne lookup_cur mf (fromMaybe ([], []) (lookupVarEnv cur (mf_id mf))))
                       | mf <- mfs ]
          next = mkVarEnv next_pairs
      in if sameCands cur next
           then mkVarEnv [ (mf_id mf, pruneSubsumedProjs (fromMaybe ([], []) (lookupVarEnv next (mf_id mf))))
                         | mf <- mfs ]
           else prune next

    sameCands a b = all (\mf -> lookupVarEnv a (mf_id mf) == lookupVarEnv b (mf_id mf)) mfs

    stepOne lookup_cur mf (cur_res, cur_projs)
      | null cur_res && null cur_projs = ([], [])
      | otherwise =
          let params = mf_params mf
              go_al0 = delVarEnvList outer_go_aliases params
              go_al  = case mf_self_go mf of
                Just (go_id, outer_ps) -> extendVarEnv go_al0 go_id (mf_id mf, outer_ps)
                Nothing                -> go_al0
              g0     = addValGraphParams non_pos params (forgetValGraph params base_g)
              info   = evalExprSizeWithAliases non_pos is_safe_co lookup_cur go_al g0 (mf_body mf)
          in if not (esiReachable info)
               then ([], [])
               else
                 let res' =
                       [ (i, min r_cur r_act)
                       | (i, r_cur) <- cur_res
                       , Just r_act <- [infoRelToVar non_pos g0 info (params !! i)]
                       ]
                     projs' =
                       [ ProjBound k i (min r_cur r_act)
                       | ProjBound k i r_cur <- cur_projs
                       , Just fld_info <- [IntMap.lookup k (esiProjs info)]
                       , Just r_act <- [infoRelToVar non_pos g0 fld_info (params !! i)]
                       ]
                 in (res', projs')

    -- Drop ProjBound k i _ when ssResult already bounds slot i: |res| <= |arg_i|
    -- implies |proj_k(res)| < |arg_i| automatically on inductive DataAlt matches.
    pruneSubsumedProjs (res, projs) =
      let res_slots = IntSet.fromList (map fst res)
      in (res, [ pb | pb <- projs, not (pbArgSlot pb `IntSet.member` res_slots) ])

--------------------------------------------------------------------------------
-- Phase 2b: Least-fixpoint inference for ssCallbacks
--------------------------------------------------------------------------------

type CbKey = (Int, Int) -- (member_idx, cb_slot)

-- | One call-site conjunction of root-parameter upper bounds for a callback arg.
type RootConj = IntMap.IntMap SizeBoundRel

-- | A forwarding edge @(from_member, from_cb) -> (to_member, to_cb)@ annotated
-- with how @to_member@'s value arguments are bounded by @from_member@'s slots.
data FwdEdge = FwdEdge !CbKey !CbKey !(IntMap.IntMap RootConj)

feFrom, feTo :: FwdEdge -> CbKey
feFrom (FwdEdge f _ _) = f
feTo   (FwdEdge _ t _) = t

data CbAccum = CbAccum
  { ca_dead      :: !(Set.Set CbKey)
  , ca_sites     :: !(Map.Map (CbKey, Int) (Set.Set RootConj))
  , ca_unbounded :: !(Set.Set (CbKey, Int))
  , ca_fwds      :: ![FwdEdge]
  }

emptyCbAccum :: CbAccum
emptyCbAccum = CbAccum Set.empty Map.empty Set.empty []

addDead :: CbKey -> CbAccum -> CbAccum
addDead k acc = acc { ca_dead = Set.insert k (ca_dead acc) }

addUnbounded :: CbKey -> Int -> CbAccum -> CbAccum
addUnbounded ck param_k acc = acc { ca_unbounded = Set.insert (ck, param_k) (ca_unbounded acc) }

addCallSite :: CbKey -> Int -> RootConj -> CbAccum -> CbAccum
addCallSite ck param_k conj acc
  | IntMap.null conj = addUnbounded ck param_k acc
  | otherwise =
      let cur = Map.findWithDefault Set.empty (ck, param_k) (ca_sites acc)
          cur' = Set.insert conj cur
      in if Set.size cur' > maxCallSitesPerParam
           then addUnbounded ck param_k acc
           else acc { ca_sites = Map.insert (ck, param_k) cur' (ca_sites acc) }

maxCallSitesPerParam :: Int
maxCallSitesPerParam = 16

maxDisjunctsPerParam :: Int
maxDisjunctsPerParam = 4

-- | Infer 'ssCallbacks' for all members of an SCC (after Phase 2a has already
-- populated 'ssResult' and 'ssProjs' for the SCC in @lookup_all@).
solveCallbacks
  :: FamInstEnvs
  -> (TyCon -> Bool)
  -> (Id -> Maybe SizeSummary)
  -> [MemberFn]
  -> VarEnv [CallbackArgBound]
solveCallbacks fam_envs non_pos lookup_all mfs
  | null mfs  = emptyVarEnv
  | otherwise =
      let scc_idx_map :: VarEnv (Int, MemberFn)
          scc_idx_map = mkVarEnv [ (mf_id mf, (mi, mf)) | (mi, mf) <- zip [0 :: Int ..] mfs ]
          cb_slots_of mf =
            IntSet.fromList
              [ i
              | (i, p) <- zip [0 :: Int ..] (mf_params mf)
              , isNonCoVarId p
              , not (isDictTy (idType p))
              , not (isEqualityEvidence (idType p))
              , isFunLikeType fam_envs (idType p)
              ]
          scc_cb_slots :: IntMap.IntMap IntSet.IntSet
          scc_cb_slots = IntMap.fromList [ (mi, cb_slots_of mf) | (mi, mf) <- zip [0 :: Int ..] mfs ]

          raw_accum = foldl' (collectMember scc_idx_map scc_cb_slots) emptyCbAccum (zip [0 :: Int ..] mfs)
          (dead_final, sites_final, unb_final) = propagateCbFixpoint raw_accum
      in mkVarEnv
           [ (mf_id mf, buildMemberCbs mi mf dead_final sites_final unb_final)
           | (mi, mf) <- zip [0 :: Int ..] mfs ]
  where
    collectMember scc_idx_map scc_cb_slots acc0 (mi, mf) =
      let params   = mf_params mf
          cb_slots = IntMap.findWithDefault IntSet.empty mi scc_cb_slots
      in if IntSet.null cb_slots
           then acc0
           else
             let cb_env = mkVarEnv [ (p, i) | (i, p) <- zip [0 :: Int ..] params, i `IntSet.member` cb_slots ]
                 g0     = initValSizeGraph non_pos params
                 go_cb_al = case mf_self_go mf of
                   Just (go_id, outer_ps) -> unitVarEnv go_id (mi, mf, outer_ps)
                   Nothing                -> emptyVarEnv
                 go_ev_al = case mf_self_go mf of
                   Just (go_id, outer_ps) -> unitVarEnv go_id (mf_id mf, outer_ps)
                   Nothing                -> emptyVarEnv
             in walkCbExpr lookup_all go_ev_al go_cb_al emptyVarEnv mi params scc_idx_map scc_cb_slots emptyVarEnv cb_env g0 (mf_body mf) acc0

    paramConjs :: [Id] -> ValSizeGraph -> ExprSizeInfo -> RootConj
    paramConjs params g info = IntMap.fromList
      [ (r, rel)
      | (r, p_r) <- zip [0 :: Int ..] params
      , Just rel <- [infoRelToVar non_pos g info p_r]
      ]

    -- Recognize direct callback variables as well as higher-rank type-lambda
    -- eta wrappers such as @(\@x -> f \@x)@ preserved when eta-reduction is off.
    trackedCb :: VarEnv Int -> CoreExpr -> Maybe Int
    trackedCb cb_env = go
      where
        go expr = case stripTicksOnly expr of
          Lam b body | isTyVar b -> go body
          e -> case collectArgs e of
            (fun, args)
              | Var v <- stripTicksOnly fun
              , not (any isValArg args) -> lookupVarEnv cb_env v
            _ -> Nothing

    disqualifyVars :: Int -> VarEnv Int -> [Id] -> CbAccum -> CbAccum
    disqualifyVars mi cb_env vs acc =
      foldl' (\a v -> maybe a (\slot -> addDead (mi, slot) a) (lookupVarEnv cb_env v)) acc vs

    disqualifyFreeIn :: Int -> VarEnv Int -> VarEnv (Int, MemberFn, [Id]) -> CoreExpr -> CbAccum -> CbAccum
    disqualifyFreeIn mi cb_env go_cb_al expr acc =
      let fvs = exprSomeFreeVars (\v -> v `elemVarEnv` cb_env || v `elemVarEnv` go_cb_al) expr
          step a v =
            let a1 = maybe a (\slot -> addDead (mi, slot) a) (lookupVarEnv cb_env v)
            in case lookupVarEnv go_cb_al v of
                 Just (_, _, outer_ps) -> disqualifyVars mi cb_env outer_ps a1
                 Nothing               -> a1
      in foldl' step acc (nonDetEltsUniqSet fvs)

    walkCbExpr
      :: (Id -> Maybe SizeSummary)
      -> GoEvalAliases
      -> VarEnv (Int, MemberFn, [Id])
      -> VarEnv (Int, Map.Map (Int, Int) [RootConj], Set.Set (Int, Int))
      -> Int
      -> [Id]
      -> VarEnv (Int, MemberFn)
      -> IntMap.IntMap IntSet.IntSet
      -> LocalFunEnv
      -> VarEnv Int
      -> ValSizeGraph
      -> CoreExpr
      -> CbAccum
      -> CbAccum
    walkCbExpr lookup_fn go_ev_al go_cb_al local_cb_map mi params scc_idx_map scc_cb_slots lfuns cb_env g expr acc = case expr of
      Tick _ inner -> walkCbExpr lookup_fn go_ev_al go_cb_al local_cb_map mi params scc_idx_map scc_cb_slots lfuns cb_env g inner acc
      Cast inner _ -> walkCbExpr lookup_fn go_ev_al go_cb_al local_cb_map mi params scc_idx_map scc_cb_slots lfuns cb_env g inner acc
      Lit _        -> acc
      Type _       -> acc
      Coercion _   -> acc
      Var v ->
        let acc1 = case lookupVarEnv cb_env v of
              Just slot -> addDead (mi, slot) acc
              Nothing   -> acc
        in case lookupVarEnv go_cb_al v of
             Just (_, _, outer_ps) -> disqualifyVars mi cb_env outer_ps acc1
             Nothing               -> acc1
      Lam {} -> disqualifyFreeIn mi cb_env go_cb_al expr acc
      Pack _ _ inner -> walkCbExpr lookup_fn go_ev_al go_cb_al local_cb_map mi params scc_idx_map scc_cb_slots lfuns cb_env g inner acc
      Unpack _ x pkg body ->
        let acc1 = walkCbExpr lookup_fn go_ev_al go_cb_al local_cb_map mi params scc_idx_map scc_cb_slots lfuns cb_env g pkg acc
            cb_env' = delVarEnv cb_env x
            lfuns'  = delVarEnv lfuns x
            lcb'    = delVarEnv local_cb_map x
            gev'    = delVarEnv go_ev_al x
            gcb'    = delVarEnv go_cb_al x
            g'      = forgetValGraph [x] g
        in walkCbExpr lookup_fn gev' gcb' lcb' mi params scc_idx_map scc_cb_slots lfuns' cb_env' g' body acc1
      App {} -> case collectArgs expr of
        (fun, args)
          | Var v <- stripTicksOnly fun
          , Just cb_slot <- lookupVarEnv cb_env v ->
              let val_args = filter isValArg args
              in if null val_args
                   then addDead (mi, cb_slot) acc
                   else
                     let acc1 = foldl' (\a arg -> walkCbExpr lookup_fn go_ev_al go_cb_al local_cb_map mi params scc_idx_map scc_cb_slots lfuns cb_env g arg a)
                                       acc val_args
                         recordArg a (k, arg) =
                           let arg_info = evalExprSizeWithAliases non_pos (const True) lookup_fn go_ev_al g arg
                               conj     = paramConjs params g arg_info
                           in addCallSite (mi, cb_slot) k conj a
                     in foldl' recordArg acc1 (zip [0 :: Int ..] val_args)
          | Var v <- stripTicksOnly fun
          , Just (own_n, site_map, unb_set) <- lookupVarEnv local_cb_map v
          , let val_args = filter isValArg args
          , length val_args == own_n ->
              let a1 = foldl' (\a arg -> walkCbExpr lookup_fn go_ev_al go_cb_al local_cb_map mi params scc_idx_map scc_cb_slots lfuns cb_env g arg a)
                              acc val_args
                  arg_conjs = IntMap.fromList $
                    [ (j, paramConjs params g (evalExprSizeWithAliases non_pos (const True) lookup_fn go_ev_al g a))
                    | (j, a) <- zip [0 :: Int ..] val_args ]
                    ++ [ (own_n + oi, IntMap.singleton oi SizeLe)
                       | oi <- [0 .. length params - 1] ]
                  a2 = foldl' (\a (cb_slot, k) ->
                                 if k < 0
                                   then addDead (mi, cb_slot) a
                                   else addUnbounded (mi, cb_slot) k a)
                              a1 (Set.toList unb_set)
                  addSite a ((cb_slot, k), conjs) =
                    foldl' (\a' c -> addCallSite (mi, cb_slot) k (composeConj c arg_conjs) a') a conjs
              in foldl' addSite a2 (Map.toList site_map)
          | Var v <- stripTicksOnly fun
          , Just (dst_mi, dst_mf, outer_ps) <- lookupVarEnv go_cb_al v
          , let val_args = filter isValArg args
          , length val_args == length (mf_params dst_mf) - length outer_ps ->
              walkSccFwd lookup_fn go_ev_al go_cb_al local_cb_map mi params scc_idx_map scc_cb_slots
                         lfuns cb_env g dst_mi (map Var outer_ps ++ val_args) acc
          | Var v <- stripTicksOnly fun
          , Just (dst_mi, dst_mf) <- lookupVarEnv scc_idx_map v
          , let val_args = filter isValArg args
          , length val_args == length (mf_params dst_mf) ->
              walkSccFwd lookup_fn go_ev_al go_cb_al local_cb_map mi params scc_idx_map scc_cb_slots
                         lfuns cb_env g dst_mi val_args acc
          | Var v <- stripTicksOnly fun
          , Just lf <- lookupVarEnv lfuns v
          , let val_args = filter isValArg args
          , equalLength val_args (lf_val_params lf) ->
              let acc1 = foldl' (\a arg -> walkCbExpr lookup_fn go_ev_al go_cb_al local_cb_map mi params scc_idx_map scc_cb_slots lfuns cb_env g arg a)
                                acc val_args
                  g1 = foldl' (\acc_g (p, arg) ->
                                 let ai = evalExprSizeWithAliases non_pos (const True) lookup_fn go_ev_al g arg
                                 in bindVarSizeInfo non_pos p ai (forgetValGraph [p] acc_g))
                              g (zip (lf_val_params lf) val_args)
                  cb_env1 = delVarEnvList cb_env (lf_val_params lf)
                  lcb1    = delVarEnvList local_cb_map (lf_val_params lf)
                  gev1    = delVarEnvList go_ev_al (lf_val_params lf)
                  gcb1    = delVarEnvList go_cb_al (lf_val_params lf)
              in walkCbExpr lookup_fn gev1 gcb1 lcb1 mi params scc_idx_map scc_cb_slots (lf_env lf) cb_env1 g1 (lf_body lf) acc1
          | Var v <- stripTicksOnly fun
          , Just h_ss <- lookup_fn v
          , let val_args = filter isValArg args
          , length val_args == ssArity h_ss
          , not (null (ssCallbacks h_ss)) ->
              walkHelperCall lookup_fn go_ev_al go_cb_al local_cb_map mi params scc_idx_map scc_cb_slots lfuns cb_env g h_ss val_args acc
          | Lam b inner <- stripTicksOnly fun
          , a : rest <- args ->
              walkNonRecBind lookup_fn go_ev_al go_cb_al local_cb_map mi params scc_idx_map scc_cb_slots lfuns cb_env g b a (mkApps inner rest) acc
          | otherwise ->
              let acc1 = walkCbExpr lookup_fn go_ev_al go_cb_al local_cb_map mi params scc_idx_map scc_cb_slots lfuns cb_env g fun acc
              in foldl' (\a arg -> walkCbExpr lookup_fn go_ev_al go_cb_al local_cb_map mi params scc_idx_map scc_cb_slots lfuns cb_env g arg a) acc1 args
      Let (NonRec b rhs) body ->
        walkNonRecBind lookup_fn go_ev_al go_cb_al local_cb_map mi params scc_idx_map scc_cb_slots lfuns cb_env g b rhs body acc
      Let (Rec pairs) body ->
        walkLocalRec lookup_fn go_ev_al go_cb_al local_cb_map mi params scc_idx_map scc_cb_slots lfuns cb_env g pairs body acc
      Case scrut b _ alts ->
        let acc1 = walkCbExpr lookup_fn go_ev_al go_cb_al local_cb_map mi params scc_idx_map scc_cb_slots lfuns cb_env g scrut acc
            scrut_info = evalExprSizeWithAliases non_pos (const True) lookup_fn go_ev_al g scrut
            stepAlt a (Alt con fields rhs) =
              let local_bs = [ v | v <- b : fields, not (isWildBndr v) ]
                  g_clean  = forgetValGraph local_bs g
                  g_alt    = case con of
                    DataAlt dc -> extendValGraphDataAlt non_pos b scrut_info dc fields g_clean
                    _          -> bindVarSizeInfo non_pos b scrut_info g_clean
                  cb_env'  = delVarEnvList cb_env local_bs
                  lfuns'   = delVarEnvList lfuns local_bs
                  lcb'     = delVarEnvList local_cb_map local_bs
                  gev'     = delVarEnvList go_ev_al local_bs
                  gcb'     = delVarEnvList go_cb_al local_bs
              in walkCbExpr lookup_fn gev' gcb' lcb' mi params scc_idx_map scc_cb_slots lfuns' cb_env' g_alt rhs a
        in foldl' stepAlt acc1 alts

    walkSccFwd lookup_fn go_ev_al go_cb_al local_cb_map mi params scc_idx_map scc_cb_slots lfuns cb_env g dst_mi eff_args acc =
      let dst_cbs = IntMap.findWithDefault IntSet.empty dst_mi scc_cb_slots
          arg_map = IntMap.fromList
            [ (j, paramConjs params g (evalExprSizeWithAliases non_pos (const True) lookup_fn go_ev_al g a))
            | (j, a) <- zip [0 :: Int ..] eff_args ]
          stepArg a (j, arg) = case trackedCb cb_env arg of
            Just src_slot
              | j `IntSet.member` dst_cbs ->
                  a { ca_fwds = FwdEdge (mi, src_slot) (dst_mi, j) arg_map : ca_fwds a }
              | otherwise -> addDead (mi, src_slot) a
            Nothing -> walkCbExpr lookup_fn go_ev_al go_cb_al local_cb_map mi params scc_idx_map scc_cb_slots lfuns cb_env g arg a
      in foldl' stepArg acc (zip [0 :: Int ..] eff_args)

    walkNonRecBind lookup_fn go_ev_al go_cb_al local_cb_map mi params scc_idx_map scc_cb_slots lfuns cb_env g b rhs body acc
      | isId b
      , Just cb_slot <- trackedCb cb_env rhs =
          let cb_env' = extendVarEnv cb_env b cb_slot
          in walkCbExpr lookup_fn (delVarEnv go_ev_al b) (delVarEnv go_cb_al b) (delVarEnv local_cb_map b) mi params scc_idx_map scc_cb_slots
                        (delVarEnv lfuns b) cb_env' (forgetValGraph [b] g) body acc
      | isId b
      , isJoinId b || not (null (fst (peelValLambdas (const True) rhs))) =
          let (val_ps, j_body) = peelValLambdas (const True) rhs
          in if allCallsSaturated b (length val_ps) body
               then
                 let lfuns' = extendVarEnv lfuns b (LocalFun val_ps j_body lfuns)
                     cb_env' = delVarEnv cb_env b
                 in walkCbExpr lookup_fn (delVarEnv go_ev_al b) (delVarEnv go_cb_al b) (delVarEnv local_cb_map b) mi params scc_idx_map scc_cb_slots
                               lfuns' cb_env' (forgetValGraph [b] g) body acc
               else
                 let acc1 = disqualifyFreeIn mi cb_env go_cb_al rhs acc
                 in walkCbExpr lookup_fn (delVarEnv go_ev_al b) (delVarEnv go_cb_al b) (delVarEnv local_cb_map b) mi params scc_idx_map scc_cb_slots
                               (delVarEnv lfuns b) (delVarEnv cb_env b) (forgetValGraph [b] g) body acc1
      | otherwise =
          let acc1 = walkCbExpr lookup_fn go_ev_al go_cb_al local_cb_map mi params scc_idx_map scc_cb_slots lfuns cb_env g rhs acc
              rhs_info = evalExprSizeWithAliases non_pos (const True) lookup_fn go_ev_al g rhs
              g1 = if isId b
                     then bindVarSizeInfo non_pos b rhs_info (forgetValGraph [b] g)
                     else forgetValGraph [b] g
          in walkCbExpr lookup_fn (delVarEnv go_ev_al b) (delVarEnv go_cb_al b) (delVarEnv local_cb_map b) mi params scc_idx_map scc_cb_slots
                        (delVarEnv lfuns b) (delVarEnv cb_env b) g1 body acc1

    walkHelperCall lookup_fn go_ev_al go_cb_al local_cb_map mi params scc_idx_map scc_cb_slots lfuns cb_env g h_ss val_args acc =
      foldl' stepArg acc (zip [0 :: Int ..] val_args)
      where
        stepArg a (j, arg) = case trackedCb cb_env arg of
          Just src_slot ->
            let h_cabs = [ cab | cab <- ssCallbacks h_ss, cabCallbackSlot cab == j ]
            in if null h_cabs
                 then addDead (mi, src_slot) a
                 else
                   let grouped = Map.fromListWith (++)
                         [ (cabParamIdx cab, [(cabRootSlot cab, cabRel cab)]) | cab <- h_cabs ]
                       cb_arity = max (foldl' max 0 (Map.keys grouped) + 1)
                                      (typeValArity (idType (params !! src_slot)))
                       -- Mark any callback param index omitted by h_ss as unbounded.
                       a1 = foldl' (\acc' k ->
                                      if k `Map.member` grouped
                                        then acc'
                                        else addUnbounded (mi, src_slot) k acc')
                                   a [0 .. cb_arity - 1]
                       addGroup acc' (k, root_rels) =
                         foldl' (\acc'' (h_root, h_rel) ->
                                   let r_info = evalExprSizeWithAliases non_pos (const True) lookup_fn go_ev_al g (val_args !! h_root)
                                       composed = applySizeBoundRel h_rel r_info
                                       conj = paramConjs params g composed
                                   in addCallSite (mi, src_slot) k conj acc'')
                                acc' root_rels
                   in foldl' addGroup a1 (Map.toList grouped)
          Nothing -> walkCbExpr lookup_fn go_ev_al go_cb_al local_cb_map mi params scc_idx_map scc_cb_slots lfuns cb_env g arg a

    -- Handle local @letrec@ loops (such as @where go ...@) that capture an
    -- outer callback without letting the local loop escape.
    walkLocalRec lookup_fn go_ev_al go_cb_al local_cb_map mi params scc_idx_map scc_cb_slots lfuns cb_env g pairs body acc =
      let pair_bs  = map fst pairs
          cb_env'  = delVarEnvList cb_env pair_bs
          lfuns'   = delVarEnvList lfuns pair_bs
          lcb_base = delVarEnvList local_cb_map pair_bs
          gev'     = delVarEnvList go_ev_al pair_bs
          gcb'     = delVarEnvList go_cb_al pair_bs
          local_sums = inferLocalRecResultProjs non_pos (const True) lookup_fn gev' g pairs
          lookup_with_local v = case lookupVarEnv local_sums v of
            Just ss -> Just ss
            Nothing -> lookup_fn v
          g'       = forgetValGraph pair_bs g
          any_mentions_cb = any (\(_, r) -> not (isEmptyVarSet (exprSomeFreeVars (`elemVarEnv` cb_env') r))) pairs
          any_mentions_go = any (\(_, r) -> not (isEmptyVarSet (exprSomeFreeVars (`elemVarEnv` gcb') r))) pairs
      in if not any_mentions_cb && not any_mentions_go
           then
             walkCbExpr lookup_with_local gev' gcb' lcb_base mi params scc_idx_map scc_cb_slots
                        lfuns' cb_env' g' body acc
           else if any_mentions_go
             then
               let acc1 = foldl' (\a (_, r) -> disqualifyFreeIn mi cb_env' gcb' r a) acc pairs
               in walkCbExpr lookup_with_local gev' gcb' lcb_base mi params scc_idx_map scc_cb_slots
                             lfuns' cb_env' g' body acc1
             else
               case analyseLocalRecCbs lookup_with_local gev' params cb_env' g' pairs body of
                 Just extra_lcb ->
                   let lcb' = foldl' (\m (b, entry) -> extendVarEnv m b entry) lcb_base extra_lcb
                   in walkCbExpr lookup_with_local gev' gcb' lcb' mi params scc_idx_map scc_cb_slots
                                 lfuns' cb_env' g' body acc
                 Nothing ->
                   let acc1 = foldl' (\a (_, r) -> disqualifyFreeIn mi cb_env' gcb' r a) acc pairs
                   in walkCbExpr lookup_with_local gev' gcb' lcb_base mi params scc_idx_map scc_cb_slots
                                 lfuns' cb_env' g' body acc1

    -- Analyse a non-escaping local @letrec@ whose bodies capture outer callbacks
    -- from @cb_env@. Returns per-local-fn inferred callback call sites keyed by
    -- @(outer_cb_slot, param_k)@ over the extended parameter vector
    -- @own_params ++ outer_params@.
    analyseLocalRecCbs
      :: (Id -> Maybe SizeSummary)
      -> GoEvalAliases
      -> [Id]
      -> VarEnv Int
      -> ValSizeGraph
      -> [(Id, CoreExpr)]
      -> CoreExpr
      -> Maybe [(Id, (Int, Map.Map (Int, Int) [RootConj], Set.Set (Int, Int)))]
    analyseLocalRecCbs lookup_fn go_ev_al outer_params cb_env g_outer pairs body = do
      let parsed = [ (b, ps, bdy)
                   | (b, r) <- pairs
                   , let (ps, bdy) = peelValLambdas (const True) r ]
      if any (\(_, ps, _) -> null ps) parsed
        then Nothing
        else do
          let all_sat =
                all (\(b, ar) -> allCallsSaturated b ar body
                                 && all (\(_, _, r) -> allCallsSaturated b ar r) parsed)
                    [ (b, length ps) | (b, ps, _) <- parsed ]
          if not all_sat
            then Nothing
            else do
              let local_idx = mkVarEnv [ (b, (li, length ps))
                                       | (li, (b, ps, _)) <- zip [0 :: Int ..] parsed ]
                  outer_cb_slots = IntSet.fromList (nonDetEltsUFM cb_env)
                  collectOne acc0 (li, (_, ps, bdy)) =
                    let ext_params = ps ++ outer_params
                        g_loc = addValGraphParams non_pos ps (forgetValGraph ps g_outer)
                        cb_loc = delVarEnvList cb_env ps
                        gev_loc = delVarEnvList go_ev_al ps
                    in walkLocalBody li (length ps) ext_params local_idx outer_cb_slots
                                     lookup_fn gev_loc cb_loc g_loc bdy acc0
                  raw = foldl' collectOne emptyCbAccum (zip [0 :: Int ..] parsed)
                  (dead_f, sites_f, unb_f) = propagateCbFixpoint raw
                  buildFor (li, (b, ps, _)) =
                    let own_n = length ps
                        ok_slots = [ s | s <- IntSet.toList outer_cb_slots
                                       , not ((li, s) `Set.member` dead_f) ]
                        dead_here = any (\s -> (li, s) `Set.member` dead_f) (IntSet.toList outer_cb_slots)
                        site_map = Map.fromList
                          [ ((s, k), Set.toList cs)
                          | s <- ok_slots
                          , (((li', s'), k), cs) <- Map.toList sites_f
                          , li' == li, s' == s
                          , not (((li, s), k) `Set.member` unb_f) ]
                        unb_set = Set.fromList
                          [ (s', k)
                          | ((li', s'), k) <- Set.toList unb_f
                          , li' == li
                          , s' `IntSet.member` outer_cb_slots ]
                    in if dead_here
                         then Nothing
                         else Just (b, (own_n, site_map, unb_set))
              traverse buildFor (zip [0 :: Int ..] parsed)

    walkLocalBody li own_n ext_params local_idx outer_cb_slots lookup_fn go_ev_al cb_env g expr acc = case expr of
      Tick _ inner -> walkLocalBody li own_n ext_params local_idx outer_cb_slots lookup_fn go_ev_al cb_env g inner acc
      Cast inner _ -> walkLocalBody li own_n ext_params local_idx outer_cb_slots lookup_fn go_ev_al cb_env g inner acc
      Lit _        -> acc
      Type _       -> acc
      Coercion _   -> acc
      Var v -> case lookupVarEnv cb_env v of
        Just slot -> addDead (li, slot) acc
        Nothing   -> acc
      Lam {} -> disqualifyFreeIn li cb_env emptyVarEnv expr acc
      Pack _ _ inner -> walkLocalBody li own_n ext_params local_idx outer_cb_slots lookup_fn go_ev_al cb_env g inner acc
      Unpack _ x pkg bdy ->
        let a1 = walkLocalBody li own_n ext_params local_idx outer_cb_slots lookup_fn go_ev_al cb_env g pkg acc
        in walkLocalBody li own_n ext_params local_idx outer_cb_slots lookup_fn
                         (delVarEnv go_ev_al x) (delVarEnv cb_env x) (forgetValGraph [x] g) bdy a1
      App {} -> case collectArgs expr of
        (fun, args)
          | Var v <- stripTicksOnly fun
          , Just cb_slot <- lookupVarEnv cb_env v ->
              let val_args = filter isValArg args
              in if null val_args
                   then addDead (li, cb_slot) acc
                   else
                     let a1 = foldl' (\a arg -> walkLocalBody li own_n ext_params local_idx outer_cb_slots
                                                              lookup_fn go_ev_al cb_env g arg a) acc val_args
                         recArg a (k, arg) =
                           let info = evalExprSizeWithAliases non_pos (const True) lookup_fn go_ev_al g arg
                               conj = paramConjs ext_params g info
                           in addCallSite (li, cb_slot) k conj a
                     in foldl' recArg a1 (zip [0 :: Int ..] val_args)
          | Var v <- stripTicksOnly fun
          , Just (dst_li, dst_own_n) <- lookupVarEnv local_idx v
          , let val_args = filter isValArg args
          , length val_args == dst_own_n ->
              let a1 = foldl' (\a arg -> walkLocalBody li own_n ext_params local_idx outer_cb_slots
                                                       lookup_fn go_ev_al cb_env g arg a) acc val_args
                  own_map = IntMap.fromList
                    [ (j, paramConjs ext_params g (evalExprSizeWithAliases non_pos (const True) lookup_fn go_ev_al g a))
                    | (j, a) <- zip [0 :: Int ..] val_args ]
                  -- Outer parameters pass through unchanged at indices [dst_own_n ..].
                  outer_map = IntMap.fromList
                    [ (dst_own_n + oi, IntMap.singleton (own_n + oi) SizeLe)
                    | oi <- [0 .. length ext_params - own_n - 1] ]
                  full_map = IntMap.union own_map outer_map
              in foldl' (\a slot -> a { ca_fwds = FwdEdge (li, slot) (dst_li, slot) full_map : ca_fwds a })
                        a1 (IntSet.toList outer_cb_slots)
          | Var v <- stripTicksOnly fun
          , Just h_ss <- lookup_fn v
          , let val_args = filter isValArg args
          , length val_args == ssArity h_ss
          , not (null (ssCallbacks h_ss)) ->
              foldl' (\a (j, arg) -> case trackedCb cb_env arg of
                        Just src_slot ->
                          let h_cabs = [ cab | cab <- ssCallbacks h_ss, cabCallbackSlot cab == j ]
                          in if null h_cabs
                               then addDead (li, src_slot) a
                               else
                                 let grouped = Map.fromListWith (++)
                                       [ (cabParamIdx cab, [(cabRootSlot cab, cabRel cab)]) | cab <- h_cabs ]
                                     cb_arity = max (foldl' max 0 (Map.keys grouped) + 1)
                                                    (typeValArity (idType (ext_params !! (own_n + src_slot))))
                                     a1 = foldl' (\acc' k -> if k `Map.member` grouped then acc' else addUnbounded (li, src_slot) k acc')
                                                 a [0 .. cb_arity - 1]
                                 in foldl' (\acc' (k, rrs) ->
                                              foldl' (\acc'' (hr, hrel) ->
                                                        let ri = evalExprSizeWithAliases non_pos (const True) lookup_fn go_ev_al g (val_args !! hr)
                                                            conj = paramConjs ext_params g (applySizeBoundRel hrel ri)
                                                        in addCallSite (li, src_slot) k conj acc'')
                                                     acc' rrs)
                                           a1 (Map.toList grouped)
                        Nothing -> walkLocalBody li own_n ext_params local_idx outer_cb_slots
                                                 lookup_fn go_ev_al cb_env g arg a)
                     acc (zip [0 :: Int ..] val_args)
          | otherwise ->
              let a1 = walkLocalBody li own_n ext_params local_idx outer_cb_slots lookup_fn go_ev_al cb_env g fun acc
              in foldl' (\a arg -> walkLocalBody li own_n ext_params local_idx outer_cb_slots
                                                 lookup_fn go_ev_al cb_env g arg a) a1 args
      Let (NonRec b r) bdy ->
        let a1 = walkLocalBody li own_n ext_params local_idx outer_cb_slots lookup_fn go_ev_al cb_env g r acc
            r_info = evalExprSizeWithAliases non_pos (const True) lookup_fn go_ev_al g r
            g1 = if isId b then bindVarSizeInfo non_pos b r_info (forgetValGraph [b] g) else forgetValGraph [b] g
        in walkLocalBody li own_n ext_params local_idx outer_cb_slots lookup_fn
                         (delVarEnv go_ev_al b) (delVarEnv cb_env b) g1 bdy a1
      Let (Rec prs) bdy ->
        let a1 = foldl' (\a (_, r) -> disqualifyFreeIn li cb_env emptyVarEnv r a) acc prs
            bs = map fst prs
        in walkLocalBody li own_n ext_params local_idx outer_cb_slots lookup_fn
                         (delVarEnvList go_ev_al bs) (delVarEnvList cb_env bs) (forgetValGraph bs g) bdy a1
      Case scrut b _ alts ->
        let a1 = walkLocalBody li own_n ext_params local_idx outer_cb_slots lookup_fn go_ev_al cb_env g scrut acc
            scrut_info = evalExprSizeWithAliases non_pos (const True) lookup_fn go_ev_al g scrut
            stepAlt a (Alt con fields rhs) =
              let lbs = [ v | v <- b : fields, not (isWildBndr v) ]
                  g_c = forgetValGraph lbs g
                  g_a = case con of
                    DataAlt dc -> extendValGraphDataAlt non_pos b scrut_info dc fields g_c
                    _          -> bindVarSizeInfo non_pos b scrut_info g_c
              in walkLocalBody li own_n ext_params local_idx outer_cb_slots lookup_fn
                               (delVarEnvList go_ev_al lbs) (delVarEnvList cb_env lbs) g_a rhs a
        in foldl' stepAlt a1 alts

-- | Check that every free occurrence of @target@ inside @expr@ is a saturated
-- application with @arity@ value arguments and never captured by a lambda or
-- @letrec@.
allCallsSaturated :: Id -> Int -> CoreExpr -> Bool
allCallsSaturated target arity = go
  where
    go expr = case expr of
      Var v        -> v /= target
      Lit _        -> True
      Type _       -> True
      Coercion _   -> True
      Tick _ e     -> go e
      Cast e _     -> go e
      Pack _ _ e   -> go e
      Unpack _ x p b -> go p && (x == target || go b)
      Lam {}       -> not (target `elemVarSet` exprSomeFreeVars (== target) expr)
      Let (NonRec b r) bdy -> go r && (b == target || go bdy)
      Let (Rec prs) bdy
        | any ((== target) . fst) prs -> True
        | otherwise ->
            not (any (\(_, r) -> target `elemVarSet` exprSomeFreeVars (== target) r) prs)
              && go bdy
      Case s b _ alts ->
        go s && (b == target || all (\(Alt _ bs r) -> target `elem` bs || go r) alts)
      App {} -> case collectArgs expr of
        (fun, args)
          | Var v <- stripTicksOnly fun
          , v == target ->
              let val_args = filter isValArg args
              in length val_args == arity && all go val_args
          | otherwise -> go fun && all go args

composeConj :: RootConj -> IntMap.IntMap RootConj -> RootConj
composeConj conj arg_map = IntMap.fromListWith max
  [ (src_slot, combineSizeRel r_dst r_arg)
  | (dst_slot, r_dst) <- IntMap.toList conj
  , Just dst_bounds <- [IntMap.lookup dst_slot arg_map]
  , (src_slot, r_arg) <- IntMap.toList dst_bounds
  ]

-- | Least-fixpoint propagation of callback disqualification and call-site
-- conjunctions backwards along SCC forwarding edges.
propagateCbFixpoint
  :: CbAccum
  -> (Set.Set CbKey, Map.Map (CbKey, Int) (Set.Set RootConj), Set.Set (CbKey, Int))
propagateCbFixpoint acc0 =
  let dead_final = propDead (ca_dead acc0)
      (sites_final, unb_final) = propSites dead_final (ca_sites acc0) (ca_unbounded acc0)
  in (dead_final, sites_final, unb_final)
  where
    fwds = ca_fwds acc0

    propDead dead =
      let dead' = foldl' (\d fe -> if feTo fe `Set.member` d then Set.insert (feFrom fe) d else d)
                         dead fwds
      in if dead' == dead then dead else propDead dead'

    propSites dead sites unb =
      let step (s_acc, u_acc) (FwdEdge from_k to_k arg_map)
            | from_k `Set.member` dead || to_k `Set.member` dead = (s_acc, u_acc)
            | otherwise =
                let u_ks = [ k | (ck, k) <- Set.toList u_acc, ck == to_k ]
                    u1   = foldl' (\u k -> Set.insert (from_k, k) u) u_acc u_ks
                    to_entries = [ (k, cs) | ((ck, k), cs) <- Map.toList s_acc, ck == to_k ]
                    stepK (sa, ua) (k, cs)
                      | (from_k, k) `Set.member` ua = (sa, ua)
                      | otherwise = foldl' (addComposed from_k k arg_map) (sa, ua) (Set.toList cs)
                in foldl' stepK (s_acc, u1) to_entries
          addComposed from_k k arg_map (sa, ua) conj
            | (from_k, k) `Set.member` ua = (sa, ua)
            | IntMap.null composed = (sa, Set.insert (from_k, k) ua)
            | otherwise =
                let cur  = Map.findWithDefault Set.empty (from_k, k) sa
                    cur' = Set.insert composed cur
                in if Set.size cur' > maxCallSitesPerParam
                     then (sa, Set.insert (from_k, k) ua)
                     else (Map.insert (from_k, k) cur' sa, ua)
            where
              composed = composeConj conj arg_map
          (sites', unb') = foldl' step (sites, unb) fwds
      in if sites' == sites && unb' == unb
           then (sites, unb)
           else propSites dead sites' unb'

-- | Convert collected call-site conjunctions into minimal, deterministic
-- 'CallbackArgBound' entries: prefer a single common root covering all call
-- sites; otherwise use greedy set cover (capped at 'maxDisjunctsPerParam').
buildMemberCbs
  :: Int
  -> MemberFn
  -> Set.Set CbKey
  -> Map.Map (CbKey, Int) (Set.Set RootConj)
  -> Set.Set (CbKey, Int)
  -> [CallbackArgBound]
buildMemberCbs mi _mf dead sites unb =
  sort $ concat
    [ [ CallbackArgBound cb_slot param_k root_slot rel
      | (root_slot, rel) <- coverCallSites cb_slot (Set.toList conjs) ]
    | (((mi', cb_slot), param_k), conjs) <- Map.toList sites
    , mi' == mi
    , not ((mi, cb_slot) `Set.member` dead)
    , not (((mi, cb_slot), param_k) `Set.member` unb)
    , not (Set.null conjs)
    ]

coverCallSites :: Int -> [RootConj] -> [(Int, SizeBoundRel)]
coverCallSites cb_slot conjs0
  | null conjs = []
  | any IntMap.null conjs = []
  | not (IntMap.null common) =
      -- Pick one best common root (preferring SizeLt, then smallest slot).
      let best = List.minimumBy (comparing (\(r, rel) -> (rel /= SizeLt, r))) (IntMap.toList common)
      in [best]
  | otherwise = greedy [] conjs
  where
    -- Exclude self-slot (validSizeSummary requires cabCallbackSlot /= cabRootSlot).
    conjs = map (IntMap.delete cb_slot) conjs0
    common = case conjs of
      c0 : cs -> foldl' (IntMap.intersectionWith min) c0 cs
      []      -> IntMap.empty

    greedy chosen [] = chosen
    greedy chosen remaining
      | length chosen >= maxDisjunctsPerParam = []
      | otherwise =
          let all_roots = IntSet.toList $ IntSet.unions (map IntMap.keysSet remaining)
              scoreRoot r =
                let covered = [ rel | c <- remaining, Just rel <- [IntMap.lookup r c] ]
                    best_rel = foldl' min SizeLt covered
                in (best_rel /= SizeLt, negate (length covered), r, (r, best_rel))
          in case all_roots of
               [] -> []
               _  ->
                 let (_, _, _, pick@(r_pick, _)) = List.minimumBy (comparing (\(a, b, c, _) -> (a, b, c)))
                                                             (map scoreRoot all_roots)
                     rem' = filter (not . IntMap.member r_pick) remaining
                 in greedy (pick : chosen) rem'

--------------------------------------------------------------------------------
-- Top-level Phase-2 SCC entry point
--------------------------------------------------------------------------------

-- | Infer 'SizeSummary' entries for every eligible member of an SCC whose
-- members have all been proven @Total CoreTotalityProv@ by Phase 1.
-- Never consults summaries for the current SCC during Phase 1.
-- See Note [Internal size summaries].
inferSccSizeSummaries
  :: ClassifyCtx
  -> NameEnv SizeSummary
  -> [(TopBinding, BindingCore)]
  -> [(Name, SizeSummary)]
inferSccSizeSummaries ctx earlier_summaries members =
  [ (idName b, ss)
  | (b, ss) <- alias_summaries ++ inferred_summaries
  , validSizeSummary (VerdictTotal CoreTotalityProv) ss
  ]
  where
    this_mod = cc_this_mod ctx
    non_pos  = cc_non_pos ctx
    fam_envs = cc_fam_envs ctx

    is_rule_head v = idName v `elemNameSet` cc_rule_heads ctx || cc_rewritten ctx v

    eligible_pairs :: [(Id, CoreExpr)]
    eligible_pairs = go emptyNameSet
      [ (b, rhs)
      | (_, bc) <- members
      , (b, rhs) <- bc_pairs bc
      , not (isDFunId b)
      , not (isDefaultMethodOcc (getOccName (idName b)))
      , not (isLargeElim (idType b))
      , not (is_rule_head b)
      ]
      where
        go _ [] = []
        go seen (p@(b, _) : ps)
          | idName b `elemNameSet` seen = go seen ps
          | otherwise = p : go (extendNameSet seen (idName b)) ps

    lookupEarlier :: Id -> Maybe SizeSummary
    lookupEarlier v
      | is_rule_head v = Nothing
      | Just ss <- lookupNameEnv earlier_summaries (idName v) = Just ss
      | isExternalName (idName v)
      , nameModule_maybe (idName v) /= Just this_mod
      , not (cc_source_import ctx (idName v))
      , let info = cc_imported_totality ctx v
      , TotalityFun (VerdictTotal CoreTotalityProv) <- info =
          totalitySizeSummary info
      | otherwise = Nothing

    -- Direct zero-argument alias wrappers (such as @foldrList = foldr@) inherit
    -- the verified summary of their target directly when arities match.
    alias_summaries :: [(Id, SizeSummary)]
    alias_summaries =
      [ (b, ss)
      | (b, rhs) <- eligible_pairs
      , Just g <- [bareAliasTarget rhs]
      , Just ss <- [lookupEarlier g]
      , typeValArity (idType b) == ssArity ss
      ]

    alias_ids = mkVarSet (map fst alias_summaries)

    bareAliasTarget e = case collectArgs (stripTicksOnly e) of
      (fun, args)
        | Var g <- stripTicksOnly fun
        , not (any isValArg args) -> Just g
      _ -> Nothing

    mfs :: [MemberFn]
    mfs =
      [ mf
      | (b, rhs) <- eligible_pairs
      , not (b `elemVarSet` alias_ids)
      , let mf = extractMemberFn b rhs
      , not (null (mf_params mf))
      , length (mf_params mf) <= maxCandidateSlots
      ]

    -- Phase 2a: infer ssResult and ssProjs.
    res_projs_map = solveResultProjs non_pos (const True) lookupEarlier emptyVarEnv emptyValSizeGraph mfs

    -- Lookup combining earlier verified summaries with Phase-2a results for
    -- this SCC (used by Phase 2b so callbacks benefit from helper results).
    lookupForCbs v = case lookupVarEnv res_projs_map v of
      Just (res, projs)
        | Just mf <- listToMaybe [ m | m <- mfs, mf_id m == v ]
        , not (null res && null projs)
        -> Just (SizeSummary (length (mf_params mf)) res projs [])
      _ -> lookupEarlier v

    -- Phase 2b: infer ssCallbacks.
    cbs_map = solveCallbacks fam_envs non_pos lookupForCbs mfs

    inferred_summaries :: [(Id, SizeSummary)]
    inferred_summaries = mapMaybe mkFinal mfs

    mkFinal mf =
      let b     = mf_id mf
          arity = length (mf_params mf)
          (res, projs) = fromMaybe ([], []) (lookupVarEnv res_projs_map b)
          cbs   = fromMaybe [] (lookupVarEnv cbs_map b)
          res'  = sortBy (comparing fst) res
          projs' = sort projs
          cbs'  = sort cbs
          ss    = SizeSummary arity res' projs' cbs'
      in if null res' && null projs' && null cbs'
           then Nothing
           else if length res' + length projs' + length cbs' > maxSizeSummaryEntries
             then Nothing
             else Just (b, ss)
