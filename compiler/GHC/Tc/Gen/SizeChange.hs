-- | Size-change termination for call graphs.
-- See Note [Size-change termination].
module GHC.Tc.Gen.SizeChange
  ( SctGraph
  , SctRel (..)
  , SizePat (..)
  , SizeArg (..)
  , basicSct
  , extendedNoContextSct
  , extendedSct
  , maxSctGraphs
  , callGraph
  , callGraphWithSizeEdges
  , SctVerdict (..)
  , sizeChange
  , checkSctGraphs
  ) where

import GHC.Prelude

import GHC.Core.DataCon (DataCon, dataConTyCon)
import GHC.Core.TyCo.Compare (eqTypes)
import GHC.Core.TyCo.Rep (Type)
import GHC.Core.TyCon (isCoinductiveTyCon)
import GHC.Data.Graph.Directed (Node (..), SCC (..), stronglyConnCompFromEdgedVerticesOrd)
import GHC.Types.Id (Id)
import GHC.Types.Name (getName, stableNameCmp)
import GHC.Utils.Misc (equalLength)

import Data.List (partition, sortBy)
import qualified Data.Map.Strict as Map
import Data.Ord (comparing)
import qualified Data.Set as Set

{- Note [Size-change termination]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Certify termination of self-recursive and mutually recursive nominal
`SourceTable` equations using the Size-Change Termination (SCT) criterion of
Lee, Jones, and Ben-Amram (POPL 2001, Theorem 4):
  1. For each call from function `f` (with pattern row `pats`) to `g` (with
     argument list `args`) in the SCC, build a `SctGraph f g` (`callGraph`)
     containing:
       * `i ->_strict j` when `args !! j` syntactically equals a strict
         constructor subpattern of `pats !! i`;
       * `i ->_eq j` when `args !! j` syntactically equals `pats !! i`.
     `sizeRel` compares one argument with one pattern.
     Nested recursive calls (such as `ack m (ack (S m) n)`) emit separate
     call graphs for both the inner and outer calls.
  2. Before running the matrix closure, run a Stage-0 structural and
     lexicographic measure check ('structuralMeasureTerminates'). It
     repeatedly finds a per-function parameter index @p(f)@ that is
     non-increasing (@SctEq@ or @SctStrict@) on every call edge in the
     current cyclic SCC and strictly decreasing (@SctStrict@) on at least one
     edge, removes the strictly decreasing edges, and restricts the remaining
     edges to their cyclic SCCs ('cyclicSccEdgeGroups'). Any infinite call
     chain can decrease @p(f)@ only finitely many times, so its tail must stay
     inside one cyclic SCC of the remaining non-strict edges. Eliminating
     acyclic @SctEq@ chains handles desugared @fail_@ continuation join points
     and wrapper-to-worker edges such as @check -> synth@ without hitting the
     closure cap.
  3. If Stage-0 does not conclude, compute the transitive closure of the call
     graphs under edge composition (retaining the stronger `SctStrict` bound
     when two paths connect `(i, k)`), bounded at `maxSctGraphs` graphs.
  4. Accept iff every idempotent self-loop graph `G` (`G ; G == G`) in the
     closure contains at least one strict diagonal edge `(i, i) -> SctStrict`.
  5. If the closure exceeds the bound, try the thread preserver test on the
     original graphs. See Note [Thread preservers after closure overflow].

The closure uses a worklist: it composes each new graph only with the
generators, that is the graphs of step 1. Composition is associative, so
every composite is a composite of generators, and this gives the same closure
as composing all pairs. The closure fails at the same size as before. For a
failure, `sizeChange` returns the idempotent graph and the generators that
compose it, so that a message can name the calls.

The front list holds graphs in visit order. Add each new graph to the front
of the rear list. Reverse the rear when the front becomes empty. This keeps
the order of visits and the first witness for each graph. Store witnesses in
reverse order and restore the call order when returning `SctNoDecrease`.

Two options make the test stronger (`extendedSct`). The source tables use
`basicSct`, so the set of tables that GHC certifies does not depend on them.

* The extended order. An argument `c ts` is smaller than the pattern `c ps`
  when each `t` is smaller than or equal to its `p` and one is smaller. This
  takes the size of a value, not its height (Agda, `compareConArgs` in
  Agda.Termination.TermCheck). An application `f a` of a variable `f` has
  the relation of `f` itself (Abel and Altenkirch, JFP 2002, axiom (2) and
  rule (Rapp)). Value-size bounds inferred by `GHC.Tc.Gen.Totality.SizeSummary`
  enter `callGraphWithSizeEdges` as non-negative `(i, j)` edges alongside
  `sizeRel`.

* Call contexts. A graph also records the constructor shape of each
  parameter in the calling row, and the shape of each argument when it is
  known. `composeSct` composes two graphs only when the argument shapes of
  the first unify with the parameter shapes of the second. Otherwise no run
  can make the second call right after the first. This is the calling-context
  refinement of Manolios and Vroon (CAV 2006), with constructor patterns as
  the contexts. Omitted compositions describe no run, so the test stays
  sound. A graph is part of the key of the closure with its shapes. So when
  a run repeats a composite graph, its shapes are compatible with
  themselves, and the idempotence test still finds it.

With both options, the test accepts every function that item 7 of
Note [Indexed GADT decision-tree and continuation compilation] in
GHC.Tc.Gen.SourceClosure accepts. There, every scrutinised parameter is
equal to or smaller than its pattern at every call, and one parameter is
smaller. The parameter at the root of the decision tree has a constructor
pattern in every row, so it has a `SctEq` or `SctStrict` diagonal edge in
every graph. A feasible chain in which it stays equal stays in one root
branch, so the argument repeats for the next parameter of that branch. At a
leaf every scrutinised parameter is equal, which contradicts the strict
decrease of that row's call.
-}

-- | The size relation of one edge: the argument is equal to, or strictly
-- smaller than, the parameter.
data SctRel = SctEq | SctStrict
  deriving (Eq, Ord)

-- | The constructor shape of a value, as far as it is known.
data Shape = ShapeAny | ShapeCon !DataCon ![Shape]

instance Eq Shape where
  a == b = compare a b == EQ

-- | A deterministic order, so that the closure and its witness do not
-- depend on uniques.
instance Ord Shape where
  compare ShapeAny ShapeAny = EQ
  compare ShapeAny ShapeCon{} = LT
  compare ShapeCon{} ShapeAny = GT
  compare (ShapeCon c1 s1) (ShapeCon c2 s2) =
    case stableNameCmp (getName c1) (getName c2) of
      EQ  -> compare s1 s2
      ord -> ord

-- | Can two shapes describe the same value?
unifyShape :: Shape -> Shape -> Bool
unifyShape ShapeAny _ = True
unifyShape _ ShapeAny = True
unifyShape (ShapeCon c1 s1) (ShapeCon c2 s2) =
  c1 == c2 && equalLength s1 s2 && and (zipWith unifyShape s1 s2)

-- | A size-change graph from the parameters of one function to the
-- arguments of a call to another. The two shape lists are the call context;
-- they are empty when the context is not tracked.
-- See Note [Size-change termination].
data SctGraph = SctGraph !Int !Int ![Shape] ![Shape] ![((Int, Int), SctRel)]
  deriving (Eq, Ord)

-- | Build a graph, keeping the stronger relation for each pair of positions.
mkSctGraph :: Int -> [Shape] -> Int -> [Shape] -> [((Int, Int), SctRel)] -> SctGraph
mkSctGraph src src_shapes dst dst_shapes raw =
  SctGraph src dst src_shapes dst_shapes
    (foldr insertEdge [] (sortBy (\(k1, _) (k2, _) -> compare k1 k2) raw))
  where
    insertEdge (k, r) ((k', r') : rest) | k == k' = (k, max r r') : rest
    insertEdge e rest                             = e : rest

-- | Compose two graphs when the target of the first is the source of the
-- second and their call contexts are compatible.
composeSct :: SctGraph -> SctGraph -> Maybe SctGraph
composeSct (SctGraph f1 g1 s1 d1 es1) (SctGraph g2 h2 s2 d2 es2)
  | g1 /= g2                             = Nothing
  | not (and (zipWith unifyShape d1 s2)) = Nothing
  | otherwise = Just $ mkSctGraph f1 s1 h2 d2
      [ ((i, k), comp r1 r2)
      | ((i, j1), r1) <- es1
      , ((j2, k), r2) <- es2
      , j1 == j2 ]
  where
    comp SctStrict _       = SctStrict
    comp _       SctStrict = SctStrict
    comp SctEq   SctEq     = SctEq

-- | The pattern of one parameter in a row.
data SizePat = SizeVar !Id | SizeCon !DataCon ![Type] ![SizePat]

-- | An argument of a call, as far as a pattern can describe it.
data SizeArg
  = ArgVar !Id
  | ArgCon !DataCon ![Type] ![SizeArg]
  | ArgApp !Id         -- ^ A variable applied to arguments
  | ArgOther

-- | How to compare arguments with patterns, and whether to record call
-- contexts. See Note [Size-change termination].
data SctOptions = SctOptions
  { sct_extended_order :: !Bool
  , sct_contexts       :: !Bool
  }

-- | The order and the graphs of the source tables.
basicSct :: SctOptions
basicSct = SctOptions { sct_extended_order = False, sct_contexts = False }

-- | The extended order, without call contexts.
extendedNoContextSct :: SctOptions
extendedNoContextSct = SctOptions { sct_extended_order = True, sct_contexts = False }

-- | The extended order, with call contexts.
extendedSct :: SctOptions
extendedSct = SctOptions { sct_extended_order = True, sct_contexts = True }

patArg :: SizePat -> SizeArg
patArg (SizeVar v)        = ArgVar v
patArg (SizeCon dc ts ps) = ArgCon dc ts (map patArg ps)

-- | Strict structural subpatterns of an inductive pattern.
-- Coinductive constructors do not establish well-founded inductive subterms.
-- See Note [Coinductive datatypes and future SizedTypes] in GHC.Tc.Gen.Totality.
strictSubPats :: SizePat -> [SizePat]
strictSubPats (SizeVar _) = []
strictSubPats (SizeCon dc _ ps)
  | isCoinductiveTyCon (dataConTyCon dc) = []
  | otherwise                            = ps ++ concatMap strictSubPats ps

sameArg :: SizeArg -> SizeArg -> Bool
sameArg (ArgVar a) (ArgVar b) = a == b
sameArg (ArgCon dc1 ts1 as1) (ArgCon dc2 ts2 as2) =
  dc1 == dc2 && equalLength ts1 ts2 && eqTypes ts1 ts2 &&
  equalLength as1 as2 && and (zipWith sameArg as1 as2)
sameArg _ _ = False

-- | Compare an argument with the pattern of a parameter.
-- See Note [Size-change termination].
sizeRel :: SctOptions -> SizePat -> SizeArg -> Maybe SctRel
sizeRel opts pat arg
  | any (sameArg arg . patArg) (strictSubPats pat) = Just SctStrict
  | sameArg arg (patArg pat)                        = Just SctEq
  | sct_extended_order opts                         = extended
  | otherwise                                       = Nothing
  where
    extended = case (arg, pat) of
      (ArgApp f, _) -> sizeRel opts pat (ArgVar f)
      (ArgCon dc ts as, SizeCon dc' ts' ps)
        | dc == dc', equalLength ts ts', eqTypes ts ts', equalLength as ps
        , not (isCoinductiveTyCon (dataConTyCon dc))
        , Just rels <- sequence (zipWith (sizeRel opts) ps as)
        -> Just (if SctStrict `elem` rels then SctStrict else SctEq)
      _ -> Nothing

patShape :: SizePat -> Shape
patShape (SizeVar _)       = ShapeAny
patShape (SizeCon dc _ ps) = ShapeCon dc (map patShape ps)

-- | The shape of an argument: the shape of the pattern it equals, or of its
-- constructor.
argShape :: [SizePat] -> SizeArg -> Shape
argShape pats arg
  | p : _ <- [ p | p <- pats, sameArg arg (patArg p) ] = patShape p
  | ArgCon dc _ as <- arg = ShapeCon dc (map (argShape pats) as)
  | otherwise = ShapeAny

-- | The graph of one call from function @src@, in a row with the parameter
-- patterns @pats@, to function @dst@ with the arguments @args@.
callGraph :: SctOptions -> Int -> [SizePat] -> Int -> [SizeArg] -> SctGraph
callGraph opts src pats dst args =
  callGraphWithSizeEdges opts src pats dst args [] []

-- | Like 'callGraph', also inserting proven value-parameter size edges
-- @val_edges@ in the non-negative domain @(i, j)@ alongside 'sizeRel', and
-- proven @Size@ parameter edges @size_edges@ in the disjoint negative domain
-- @(-(si + 1), -(sj + 1))@.
callGraphWithSizeEdges
  :: SctOptions
  -> Int
  -> [SizePat]
  -> Int
  -> [SizeArg]
  -> [((Int, Int), SctRel)]
  -> [((Int, Int), SctRel)]
  -> SctGraph
callGraphWithSizeEdges opts src pats dst args val_edges size_edges =
  mkSctGraph src src_shapes dst dst_shapes $
    [ ((i, j), rel)
    | (i, pat_i) <- zip [0 ..] pats
    , (j, arg_j) <- zip [0 ..] args
    , Just rel <- [sizeRel opts pat_i arg_j] ]
    ++ val_edges
    ++ [ ((-(si + 1), -(sj + 1)), rel)
       | ((si, sj), rel) <- size_edges ]
  where
    (src_shapes, dst_shapes)
      | sct_contexts opts = (map patShape pats, map (argShape pats) args)
      | otherwise         = ([], [])

-- | Maximum number of distinct graphs in a size-change closure.
maxSctGraphs :: Int
maxSctGraphs = 4096

-- | The result of the size-change test.
data SctVerdict
  = SctTerminates
  | SctNoDecrease !SctGraph ![Int]
    -- ^ An idempotent self-loop without a strict diagonal edge, and the
    -- indices of the generators whose composition gives it
  | SctTooLarge
    -- ^ The closure exceeded 'maxSctGraphs' graphs and the fallback did not
    -- prove termination

-- | The size-change termination test. Runs a fast Stage-0 structural and
-- lexicographic measure check before falling back to full matrix closure, so
-- large mutually recursive SCCs that decrease structurally on one parameter
-- (or a lexicographic tuple of parameters) do not hit 'maxSctGraphs'.
-- If closure exceeds its bound, try a polynomial thread preserver test.
-- A witness names generators by their index in the argument list.
-- See Note [Size-change termination].
sizeChange :: [SctGraph] -> SctVerdict
sizeChange initial
  | structuralMeasureTerminates initial = SctTerminates
  | otherwise = go closure0 (Map.toList closure0) []
  where
    gens       = zip [0 :: Int ..] initial
    closure0   = Map.fromListWith (\_new old -> old) [ (g, [i]) | (i, g) <- gens ]
    uniqueGens = [ (i, g) | (g, i : _) <- Map.toList closure0 ]

    go closure _ _
      | Map.size closure > maxSctGraphs
      = if threadPreserverTerminates (map snd uniqueGens)
        then SctTerminates else SctTooLarge
    go closure [] [] = check closure
    go closure [] pending = go closure (reverse pending) []
    go closure ((g, path) : todo) pending =
      let step (m, acc) (i, h)
            | Map.size m > maxSctGraphs = (m, acc)
            | Just g' <- composeSct g h
            , not (g' `Map.member` m) =
                let path' = i : path in (Map.insert g' path' m, (g', path') : acc)
            | otherwise = (m, acc)
          (closure', pending') = foldl' step (closure, pending) uniqueGens
      in go closure' todo pending'

    check closure = case [ kv | kv@(g, _) <- Map.toList closure, noDecrease g ] of
      (g, path) : _ -> SctNoDecrease g (reverse path)
      []            -> SctTerminates

    noDecrease g@(SctGraph f h _ _ es) =
      f == h && composeSct g g == Just g &&
      not (any (\((i, j), r) -> i == j && r == SctStrict) es)

{- Note [Thread preservers after closure overflow]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Use the minimum and maximum rankings of Ben-Amram and Lee, Ranking
Functions for Size-Change Termination II (LMCS, 2009), Lemmas 3.5 and 3.9.

In a cyclic SCC, select a nonempty set of parameters at each function.
For every call, each selected source parameter must have a size-change
edge to a selected target parameter. The minimum size of the selected
parameters cannot increase. A call strictly decreases this minimum if
every selected source parameter has a strict edge to a selected target
parameter. This includes whichever source parameter attains the minimum.
The same test on transposed arcs ranks by maximum. Each selected target
parameter has a selected predecessor at least as large. On a strict
call each selected target has a strictly larger predecessor.

Compute each selection by pruning unsupported parameters to a fixed
point. For each call, try requiring strict support on that call and
weak support everywhere else. This can exclude a parameter that stays
equal and would prevent a strict decrease in the largest selection.
Keep call sites separate. An edge on one site does not justify a bound
on another call to the same function.

Remove all calls for which either orientation proves a strict decrease.
Each may have a different ranking, but every ranking is non-increasing
on all calls in the component. An infinite execution can take each
removed call only finitely many times, so its tail would stay in a cyclic
SCC of the remaining calls. Apply the same test there. If no call can
be removed, the test gives no verdict. It ignores constructor contexts,
which only adds possible paths to check.

There are at most P + 1 pruning passes per component, where P is the
number of source parameter positions in the chosen orientation. Each
pass examines the input arcs. For C calls, try at most C + 1 selections
in each orientation. There are at most C + 1 levels of SCC checks.
Every recursive step removes a call, and the components at each level
are disjoint.
-}

-- | Prove termination using minimum and maximum rankings in each cyclic component.
-- See Note [Thread preservers after closure overflow].
threadPreserverTerminates :: [SctGraph] -> Bool
threadPreserverTerminates = all check . cyclicSccEdgeGroups
  where
    check calls =
      let indexed = zip [0 :: Int ..] calls
          strict = strictCalls indexed `Set.union` strictCalls (map transposeCall indexed)
          remaining = [g | (i, g) <- indexed, i `Set.notMember` strict]
      in not (Set.null strict) && threadPreserverTerminates remaining

    transposeCall (i, SctGraph src dst _ _ arcs) =
      (i, mkSctGraph dst [] src [] [((j, k), r) | ((k, j), r) <- arcs])

    strictCalls calls =
      let initial = Map.fromListWith Set.union
            [ (src, Set.fromList [i | ((i, _), _) <- arcs])
            | (_, SctGraph src _ _ _ arcs) <- calls ]
          prune forced current =
            let next = foldl' (pruneCall forced current) current calls
            in if next == current || not (nonempty next) then next else prune forced next
          weak = prune Nothing initial
      in if nonempty weak
         then Set.fromList [i | (i, SctGraph src dst _ _ arcs) <- calls
                              , let strict = supported (== SctStrict) (selectedAt weak dst) arcs
                              , not (Set.disjoint (selectedAt weak src) strict)
                              , nonempty (prune (Just i) weak)]
         else Set.empty

    nonempty = all (not . Set.null) . Map.elems

    pruneCall forced selected acc (i, SctGraph src dst _ _ arcs) =
      let sources = supported (\r -> Just i /= forced || r == SctStrict) (selectedAt selected dst) arcs
      in Map.adjust (Set.intersection sources) src acc

    selectedAt selected f = Map.findWithDefault Set.empty f selected

    supported rel targets arcs =
      Set.fromList [i | ((i, j), r) <- arcs, rel r, j `Set.member` targets]

-- | Partition calls into cyclic SCCs and discard calls outside cycles.
cyclicSccEdgeGroups :: [SctGraph] -> [[SctGraph]]
cyclicSccEdgeGroups gs =
  let adj = foldl' (\m (SctGraph s d _ _ _) ->
                      Map.insertWith (++) d []
                        (Map.insertWith (++) s [d] m))
                   Map.empty gs
      nodes = [ DigraphNode u u (Set.toAscList (Set.fromList ds))
              | (u, ds) <- Map.toAscList adj ]
      sccs = stronglyConnCompFromEdgedVerticesOrd nodes
      cyclicSets = [ Set.fromList vs | CyclicSCC vs <- sccs ]
      edgesIn s = [ g | g@(SctGraph src dst _ _ _) <- gs
                      , src `Set.member` s
                      , dst `Set.member` s ]
  in filter (not . null) (map edgesIn cyclicSets)

-- | Fast Stage-0 structural termination check. Repeatedly finds a per-function
-- parameter index @p(f)@ such that every call edge @f -> g@ in a cyclic SCC
-- is non-increasing (@SctEq@ or @SctStrict@) from @p(f)@ to @p(g)@ and at
-- least one edge is strictly decreasing (@SctStrict@), eliminates the strictly
-- decreasing edges, restricts the remaining edges to their cyclic SCCs
-- (dropping acyclic @SctEq@ chains such as desugared @fail_@ join points or
-- @check -> synth@ wrappers), and checks each remaining cyclic SCC.
--
-- Soundness: any infinite call chain can decrease the well-founded subterm
-- size @size(v_{p(f)})@ only finitely many times, so its infinite tail must
-- stay inside one cyclic SCC of the remaining non-strict edges. Every
-- candidate assignment is explicitly verified by 'validMeasure'.
structuralMeasureTerminates :: [SctGraph] -> Bool
structuralMeasureTerminates initial = all (go maxLexRounds) (cyclicSccEdgeGroups initial)
  where
    maxLexRounds :: Int
    maxLexRounds = 8

    go _ [] = True
    go 0 _  = False
    go rounds gs =
      case findMeasure True gs of
        Just _  -> True
        Nothing -> case findMeasure False gs of
          Nothing -> False
          Just p  ->
            let nonStrict = filter (not . isStrictUnder p) gs
                remGroups = cyclicSccEdgeGroups nonStrict
            in length nonStrict < length gs && all (go (rounds - 1)) remGroups

    isStrictUnder p (SctGraph s d _ _ es) =
      case (Map.lookup s p, Map.lookup d p) of
        (Just i, Just j) -> ((i, j), SctStrict) `elem` es
        _                -> False

    validMeasure p gs =
      all (\(SctGraph s d _ _ es) ->
            case (Map.lookup s p, Map.lookup d p) of
              (Just i, Just j) -> any (\(k, _) -> k == (i, j)) es
              _                -> False) gs
      && any (isStrictUnder p) gs

    findMeasure :: Bool -> [SctGraph] -> Maybe (Map.Map Int Int)
    findMeasure strictOnly gs = do
      let edgePairs (SctGraph s d _ _ es) =
            let ps = [ k | (k, r) <- es, not strictOnly || r == SctStrict ]
            in (s, d, ps)
          edges = map edgePairs gs
      if any (\(_, _, ps) -> null ps) edges
        then Nothing
        else do
          let addNode m (s, d, ps)
                | s == d =
                    let diag = Set.fromList [ i | (i, j) <- ps, i == j ]
                    in Map.insertWith Set.intersection s diag m
                | otherwise =
                    let ss = Set.fromList (map fst ps)
                        ds = Set.fromList (map snd ps)
                    in Map.insertWith Set.intersection d ds
                         (Map.insertWith Set.intersection s ss m)
              cands0 = foldl' addNode Map.empty edges
          cands <- pruneArcs edges cands0
          let strictSrcs = foldl' (\m (SctGraph s _ _ _ es) ->
                                    let ss = Set.fromList [ i | ((i, _), SctStrict) <- es ]
                                    in Map.insertWith Set.union s ss m)
                                  Map.empty gs
          snd (search edges strictSrcs gs 1024 Map.empty cands)

    pruneArcs :: [(Int, Int, [(Int, Int)])] -> Map.Map Int (Set.Set Int)
              -> Maybe (Map.Map Int (Set.Set Int))
    pruneArcs edges cands
      | any Set.null (Map.elems cands) = Nothing
      | otherwise =
          let step m (s, d, ps)
                | s == d =
                    let cs  = Map.findWithDefault Set.empty s m
                        cs' = Set.fromList [ i | (i, j) <- ps, i == j, i `Set.member` cs ]
                    in Map.insert s cs' m
                | otherwise =
                    let cs  = Map.findWithDefault Set.empty s m
                        cd  = Map.findWithDefault Set.empty d m
                        ps' = [ (i, j) | (i, j) <- ps, i `Set.member` cs, j `Set.member` cd ]
                        cs' = Set.fromList (map fst ps')
                        cd' = Set.fromList (map snd ps')
                    in Map.insert d cd' (Map.insert s cs' m)
              cands' = foldl' step cands edges
          in if cands' == cands
               then if any Set.null (Map.elems cands') then Nothing else Just cands'
               else pruneArcs edges cands'

    search
      :: [(Int, Int, [(Int, Int)])]
      -> Map.Map Int (Set.Set Int)
      -> [SctGraph]
      -> Int
      -> Map.Map Int Int
      -> Map.Map Int (Set.Set Int)
      -> (Int, Maybe (Map.Map Int Int))
    search edges strictSrcs gs fuel assigned remaining
      | Map.null remaining =
          if validMeasure assigned gs then (fuel, Just assigned) else (fuel, Nothing)
      | fuel <= 0 = (0, Nothing)
      | otherwise =
          let liveFor (u, cs) =
                let ok i = all (\(s, d, ps) ->
                      (s /= u || maybe True (\j -> (i, j) `elem` ps) (Map.lookup d assigned))
                      && (d /= u || maybe True (\j -> (j, i) `elem` ps) (Map.lookup s assigned))
                      && (s /= u || d /= u || (i, i) `elem` ps)) edges
                    strict_u = Map.findWithDefault Set.empty u strictSrcs
                    (pref, rest) = partition (`Set.member` strict_u) (filter ok (Set.toAscList cs))
                in (u, null pref, pref ++ rest)
              ordered = sortBy (comparing (\(_, noPref, live) -> (length live, noPref)))
                               (map liveFor (Map.toAscList remaining))
          in case ordered of
               [] -> (fuel, Nothing)
               (u, _, live) : _ ->
                 let rem' = Map.delete u remaining
                     tryVals f [] = (f, Nothing)
                     tryVals f (i : is)
                       | f <= 0 = (0, Nothing)
                       | otherwise =
                           case search edges strictSrcs gs (f - 1) (Map.insert u i assigned) rem' of
                             res@(_, Just _) -> res
                             (f', Nothing)   -> tryVals f' is
                 in tryVals fuel live

-- | Does the size-change test accept the graphs?
checkSctGraphs :: [SctGraph] -> Bool
checkSctGraphs gs = case sizeChange gs of
  SctTerminates -> True
  _             -> False
