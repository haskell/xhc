-- | Core expression walk and per-SCC size-change analysis for totality
-- checking.
module GHC.Tc.Gen.Totality.Walk
  ( NodeShape (..)
  , NodeDef (..)
  , WalkEnv (..)
  , CallSite (..)
  , BadItem (..)
  , resolveBestReason
  , WalkOut (..)
  , andOut
  , bad
  , badCast
  , assumed
  , assumedTrusted
  , pendingBoot
  , provOut
  , analyseUnit
  , isLocalNode
  , walkNode
  , walkNodeWithUsage
  ) where

import GHC.Prelude

import GHC.Builtin.KnownKeys
  ( closeCoIdKey, coerceSizeIdKey, delayIdKey, forceIdKey
  , patErrorIdKey, recConErrorIdKey, recSelErrorIdKey, typeErrorIdKey, unpackCStringAppendIdKey
  , unpackCStringAppendUtf8IdKey, unpackCStringFoldrIdKey, unpackCStringFoldrUtf8IdKey
  , unpackCStringIdKey, unpackCStringUtf8IdKey, cstringLengthIdKey
  , unsafeCoercePrimIdKey, unsafeEqualityProofIdKey, unsatisfiableIdKey, withDictClassKey )
import GHC.Builtin.Modules (gHC_TYPES)
import GHC.Builtin.PrimOps (PrimOp (TagToEnumOp), isComparisonPrimOp)
import GHC.Builtin.WiredIn.Size
  ( SizeOrdRel, isAnySizeKind, isSizeEvidenceId, isSizeEvidencePredTy
  , isSizeLoweredPrimId, splitSizeOrdPred_maybe )
import GHC.Builtin.WiredIn.Types (boolTyCon)
import GHC.Core
  ( Alt (..), AltCon (..), Bind (..), CoreArg, CoreExpr, Expr (..)
  , collectArgs, isNativeIndexDataAlt, isValArg, mkApps, splitNativeIndexedDataAlt )
import GHC.Core.Class (classAllSelIds, classKey)
import GHC.Core.DataCon (DataCon, dataConRepArity, dataConTyCon)
import GHC.Core.FVs (exprFreeVars)
import GHC.Core.Predicate (getClassPredTys_maybe, isDictTy)
import GHC.Core.Size
  ( entailsSizeStrictDecrease, entailsSizeWeakDecrease, mkSizeGraphPure, sizeGraphHasContradiction )
import GHC.Core.TyCo.FVs (tyCoVarsOfType)
import GHC.Core.TyCo.Rep (Coercion, Type (..))
import GHC.Core.TyCon (isCoinductiveTyCon, tyConName)
import GHC.Core.Type (coreFullView, mkTyVarTy, tyConAppTyCon_maybe)
import GHC.Core.Utils (exprType)
import GHC.Data.FastString (fsLit)
import GHC.Data.Graph.Directed (Node (..), SCC (..), flattenSCC, stronglyConnCompFromEdgedVerticesUniq)
import GHC.Tc.Gen.SizeChange
  ( SctRel (..), SctVerdict (..), SizeArg (..), SizePat (..), callGraphWithSizeEdges
  , extendedNoContextSct, extendedSct, sizeChange )
import GHC.Tc.Gen.Totality.PrimOps (isSafeLiteralPrimOpApp, isTotalPrimOp)
import GHC.Tc.Gen.Totality.SizeSummary
  ( ExprSizeInfo (..), ValSizeGraph, addValGraphParams, applySizeBoundRel
  , bindVarSizeInfo, evalExprSize, extendValGraphDataAlt, forgetValGraph
  , infoRelToVar, initValSizeGraph )
import GHC.Tc.Gen.Totality.Subterm (firstOrderRecFields, hoRecFields, isFunLikeType)
import GHC.Tc.Gen.Totality.Types
import GHC.Types.Id
  ( Id, idName, idType, isClassOpId_maybe, isDFunId
  , isFCallId, isJoinId, isPrimOpId_maybe )
import GHC.Types.Literal (Literal (LitString))
import GHC.Types.Name (Name, getOccName, isDefaultMethodOcc, isExternalName, nameModule_maybe, occNameFS)
import GHC.Types.Name.Env (NameEnv, lookupNameEnv, mkNameEnv)
import GHC.Types.Name.Set (elemNameSet, emptyNameSet, extendNameSet)
import GHC.Types.Totality
  ( CallbackArgBound (..), DFunFieldTotality (..), DictParamFootprint
  , DictUsage (..), ReasonKind (ReasonRuleHead), SizeBoundRel (..), SizeSummary (..)
  , TotalityAssumptions (..), TotalityInfo (..), TotalityProvenance (..)
  , TotalityVerdict (..), dfunFieldWholeVerdict, emptyTotalityAssumptions
  , fillStrippedAssumptions, isEmptyTotalityAssumptions, lookupDictUsage
  , mergeDictUsage, mergeTotalityAssumptions, mergeTotalityProv, nestPathUsage
  , terminatingAssumptions, totalityDictFootprint, totalitySizeSummary
  , trustedAssumptions )
import GHC.Types.Unique (hasKey)
import GHC.Types.Var (TyVar, Var, isCoVar, isId, isTyVar, tyVarKind)
import GHC.Types.Var.Env
  ( VarEnv, delVarEnv, delVarEnvList, emptyVarEnv, extendVarEnv
  , extendVarEnvList, lookupVarEnv, mkVarEnv )
import GHC.Types.Var.Set
  ( VarSet, elemVarSet, emptyVarSet
  , extendVarSet, extendVarSetList, intersectsVarSet, mkVarSet )
import GHC.Utils.Misc (equalLength)

import qualified Data.ByteString.Char8 as BS8
import qualified Data.IntMap.Strict as IntMap
import Data.List (sortBy)
import qualified Data.List as List
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import Data.Ord (comparing)
import qualified Data.Semigroup as Semi

{- Note [Totality of desugared Core]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The classifier works on the desugared Core of each top-level binding, after
the simple optimiser ('totalitySimpleOpt'). Core is small and has no
syntactic sugar: guards, `where` and `let` helpers, `if`, multi-way `if`,
literals, records and `seq` are all ordinary Core. Agda, foetus and Rocq
also check elaborated core terms rather than source syntax.

Units and nodes. A unit is one strongly connected component of the
top-level bindings. Its nodes are the top-level members and every local
`let`, `letrec` or join point binding in them. A node that is bound to a
lambda has the lambda's value binders (dictionary and coercion binders
included) as its own parameters, also when casts separate the lambdas
('splitNodeRhs'). Another `let`-bound value is part of the node that binds
it, but a `letrec`-bound value is a node with no own parameter. A top-level
binding that is only a cast of another one, such as `f = f_inner |> co`
from the desugarer, stands for that one: a call of `f` is a call of
`f_inner`.

Lambda lifting. A local node that is defined inside node N takes the
parameters of N, as they are at the definition, before its own parameters.
A call of the local node passes these parameters unchanged. This is how
Agda gets where-functions: they are module-level functions with the module
parameters. So a helper that passes a captured subterm back to the enclosing
function, as in
    f (Succ n) acc = go acc where go a = f n (Succ a)
gives the call `go -> f` with `n` smaller than the parameter of `f`.

Patterns. Each node keeps one 'SizePat' for each of its parameters. A `case`
on a parameter, or on a variable inside a parameter's pattern, refines that
pattern in the alternative, as `bs_pats` does in GHC.Tc.Gen.SourceTable. A
case binder and a `let` of a variable are aliases. A cast does not change a
size.

Obligations. The walk visits every expression of a node and records these
violations:
  * a call of a bottoming identifier ('isDeadEndId', for example `error` and
    `undefined`; `typeError` of a deferred type error; `recConError` of a
    missing record field). `patError` counts only when the coverage check
    did not cover the binding; see Note [Advisory totality report] in GHC.Tc.Gen.Totality;
  * a match on, or an application of, a constructor of a non-positive
    TyCon (see Note [Positivity through type families and indices] in GHC.Tc.Gen.Totality);
  * a cast whose source or target type reaches a non-positive TyCon. A
    newtype has no match or construction in Core, only a cast, so without
    this rule Curry's paradox through a newtype would pass;
  * any occurrence, as a call or as a value, of a binding or an import whose
    status is not total;
  * a foreign call, a primitive operation that can fail
    ('isTotalPrimOp'), and `unsafeEqualityProof`, `unsafeCoerce#`
    and the method of `WithDict`;
  * a dictionary or instance method whose instance is not verified as total
    (see Note [Totality of class instances and methods] in GHC.Tc.Gen.Totality.Dict). Equality evidence
    is a coercion, so it is total.

A TERMINATING pragma on a function does not waive the obligations above
(coverage, bottoming calls, non-positive datatypes, unsafe operations,
rewrite rules, or calls to unknown bindings). When every member of a
recursive SCC carries a TERMINATING pragma (or is a local binding inside one),
the checker skips the escaping-recursion and size-change tests for that SCC
and classifies the SCC as `total assuming TERMINATING`, recording its own
name and any transitive TERMINATING assumptions from its callees. Even when
size-change would prove termination, the pragma still records the assumption
(see Note [The TERMINATING pragma] in GHC.Tc.Gen.SourceTable). A certified
type-valued function with the pragma is likewise `total assuming TERMINATING`
when its coverage holds.

A call of a function-typed or dictionary-typed variable (a parameter, a
lambda-bound variable or a constructor field) is allowed: this is the
relative totality of Note [Advisory totality report] in GHC.Tc.Gen.Totality. Strict positivity
makes it sound: without it, a total argument is not well defined.

Termination. The walk records every call of a node of the unit, with the
caller's current patterns and the arguments. The nodes form SCCs. For a
cyclic SCC, the calls between its members give the graphs of the
size-change test, with the extended order and call contexts
(see Note [Size-change termination] in GHC.Tc.Gen.SizeChange). A member
that occurs as a value inside its own SCC, for example `size` in
`mapL size ts` inside `size`, escapes the call graph, so the SCC is not
total.

A function whose result is a type (a large elimination) has the runtime Core
`typeError "evaluated type expression"#`: its equations live only in its
source table. Such a function is total when GHC certified its equations as a
source table, because the certification checks that the equations
terminate (see Note [Certifying source equations from Core] in
GHC.Tc.Gen.SourceTable). The walk does not apply to its runtime Core, but
its coverage check does. A type-valued function without a certified table
is not total.
-}

-- | The parameters of a node: how many come from the enclosing node, and how
-- many are its own, for both value parameters and @Size@ type parameters.
-- See Note [Totality of desugared Core].
data NodeShape = NodeShape
  { ns_prefix         :: !Int
  , ns_arity          :: !Int
  , ns_size_prefix    :: !Int
  , ns_size_positions :: ![Int]
  }

-- | A node of a unit, ready to walk.
data NodeDef = NodeDef
  { nd_var         :: !Id
  , nd_body        :: !CoreExpr
  , nd_env         :: !WalkEnv
  , nd_extra       :: ![BadItem]
    -- ^ Reasons that do not come from the walk, such as missing cases
  , nd_extra_assumed :: !TotalityAssumptions
    -- ^ Pragma assumptions from outer casts on the node RHS
  , nd_asserted_by :: !(Maybe Name)
    -- ^ The enclosing top-level TERMINATING binding, if any
  , nd_trusted_by  :: !(Maybe Name)
    -- ^ The enclosing top-level TRUSTED binding, if any
  }

-- | The walk environment of one node.
data WalkEnv = WalkEnv
  { we_self       :: !Id
  , we_pats       :: ![SizePat]
  , we_aliases    :: !(VarEnv Id)
  , we_dict_exprs :: !(VarEnv CoreExpr)
    -- ^ Local non-recursive dictionary bindings deferred until use so direct
    -- method selection and per-method footprints check only the projected
    -- fields of a dictionary function.
    -- See Note [Per-method dictionary totality footprints] in GHC.Tc.Gen.Totality.Dict.
  , we_known      :: !(VarEnv (DataCon, [Id]))
  , we_ho_funs    :: !(VarEnv Id)
    -- ^ Higher-order recursive fields (satisfying 'isHoRecField') and partial
    -- applications thereof, mapped to the originating pattern-bound field.
    -- Applying a variable in this map to value arguments produces a strict
    -- structural subterm of that originating field's constructor pattern.
    -- See Note [Higher-order structural subterms and Acc] in GHC.Tc.Gen.Totality.Subterm.
  , we_ho_vals    :: !(VarEnv Id)
    -- ^ Non-function inductive subterm values obtained by fully applying a
    -- 'we_ho_funs' variable or by projecting a direct first-order same-SCC
    -- inductive field from a 'we_ho_vals' value. Never consulted as a
    -- function head.
    -- See Note [Higher-order structural subterms and Acc] in GHC.Tc.Gen.Totality.Subterm.
  , we_param_vars :: ![Id]
    -- ^ Original value-parameter binders parallel to 'we_pats' (enclosing then
    -- own), used as target roots when querying 'we_val_graph'.
  , we_val_graph  :: !ValSizeGraph
    -- ^ Value-size difference graph in scope at the current expression.
    -- See Note [Internal size summaries] in GHC.Tc.Gen.Totality.SizeSummary.
  , we_nodes            :: !(VarEnv NodeShape)
  , we_checked          :: Bool
  , we_allow_type_error :: !Bool
    -- ^ 'True' inside a certified type-valued function (large elimination),
    -- whose desugared RHS uses @typeError "evaluated type expression"#@.
  , we_bound            :: !VarSet
    -- ^ The variables that the top-level binding binds. Other free
    -- variables that are not top-level bindings are evidence bindings of
    -- the module.
  , we_size_params      :: ![TyVar]
    -- ^ In-scope @Size@-kinded type parameters of this node (enclosing then own).
  , we_size_givens      :: ![(SizeOrdRel, Type, Type)]
    -- ^ Local Given @(<#)@ and @(<=#)@ facts from lambda and constructor binders.
  }

-- | One call of a node of the unit.
data CallSite = CallSite
  { cs_caller     :: !Id
  , cs_callee     :: !Id
  , cs_pats       :: ![SizePat]
  , cs_args       :: ![SizeArg]
  , cs_val_edges  :: ![((Int, Int), SctRel)]
  , cs_size_edges :: ![((Int, Int), SctRel)]
  }

-- | A lazy obligation recorded during 'walkNode'. Deferred cast checks are
-- skipped in 'resolveBestReason' as soon as an earlier obligation of rank
-- @<= 3@ is found, because 'castReason' can only return 'NonPositiveType' or
-- 'LargeProjection' (rank 3).
data BadItem
  = BadReason !TotalityReason
  | BadCast !Coercion

-- | Select the earliest obligation with minimal 'reasonRank', matching
-- @minimumBy (comparing reasonRank)@ while avoiding redundant coercion checks
-- once a reason of rank @<= 3@ is already present.
resolveBestReason :: ClassifyCtx -> [BadItem] -> Maybe TotalityReason
resolveBestReason ctx = go Nothing
  where
    go best [] = best
    go best (BadReason r : rest) = case best of
      Just b | reasonRank r >= reasonRank b -> go best rest
      _                                     -> go (Just r) rest
    go best (BadCast co : rest) = case best of
      Just b | reasonRank b <= 3 -> go best rest
      _ -> case castReason ctx co of
        Just r  -> go (Just r) rest
        Nothing -> go best rest

-- | What the walk of a node finds.
data WalkOut = WalkOut
  { wo_bad        :: [BadItem]
  , wo_assumed    :: !TotalityAssumptions
  , wo_boot       :: [Name]
  , wo_prov       :: !TotalityProvenance
  , wo_productive :: !Bool
  , wo_calls      :: [CallSite]
  , wo_refs       :: [Id]
  , wo_vals       :: [Id]
  , wo_defs       :: [NodeDef]
  }

instance Semi.Semigroup WalkOut where
  (<>) = andOut

-- | Combine the findings of two walks.
andOut :: WalkOut -> WalkOut -> WalkOut
andOut (WalkOut a1 m1 bo1 p1 pr1 b1 c1 d1 e1) (WalkOut a2 m2 bo2 p2 pr2 b2 c2 d2 e2) =
  WalkOut (a1 ++ a2) (mergeTotalityAssumptions m1 m2) (bo1 ++ bo2)
          (mergeTotalityProv p1 p2) (pr1 || pr2) (b1 ++ b2) (c1 ++ c2) (d1 ++ d2) (e1 ++ e2)

instance Monoid WalkOut where
  mempty = WalkOut [] emptyTotalityAssumptions [] CoreTotalityProv False [] [] [] []

bad :: TotalityReason -> WalkOut
bad r = mempty { wo_bad = [BadReason r] }

badCast :: Coercion -> WalkOut
badCast co = mempty { wo_bad = [BadCast co] }

assumed :: TotalityAssumptions -> WalkOut
assumed ta = mempty { wo_assumed = ta }

assumedTrusted :: [Name] -> WalkOut
assumedTrusted [] = mempty
assumedTrusted ns = mempty { wo_assumed = trustedAssumptions ns }

pendingBoot :: [Name] -> WalkOut
pendingBoot [] = mempty
pendingBoot ns = mempty { wo_boot = ns }

provOut :: TotalityProvenance -> WalkOut
provOut CoreTotalityProv = mempty
provOut p                = mempty { wo_prov = p }

-- | Does the walker give this local binding a node of its own?
-- See Note [Totality of desugared Core].
isLocalNode :: Id -> CoreExpr -> Bool
isLocalNode b rhs =
  isJoinId b || any isId bndrs || any (isAnySizeKind . tyVarKind) (filter isTyVar bndrs)
  where (_, bndrs, _) = splitNodeParams rhs

-- | Classify the members of one unit, and the local nodes of the funext
-- proofs in them. See Note [Totality of desugared Core] and
-- Note [Function extensionality] in GHC.Tc.Gen.App.
analyseUnit
  :: ClassifyCtx
  -> NameEnv TotalityStatus
  -> NameEnv LocalDFunSummary
  -> NameEnv SizeSummary
  -> [(TopBinding, BindingCore)]
  -> [(Name, TotalityStatus)]
analyseUnit ctx status_env dfun_summaries size_summaries members =
  [ (tbName tb, status)
  | (tb, bc) <- members
  , let status = case bc_coverage bc of
          Just r | null (bc_pairs bc) ->
            if tbName tb `elemNameSet` cc_declared_partial ctx
              then NotTotal r
              else if tbName tb `elemNameSet` cc_trusted ctx
                then TotalAssuming (trustedAssumptions [tbName tb])
                else UnknownTotality r
          _ -> case [ b | (b, _) <- bc_pairs bc, idName b == tbName tb ] of
                 b : _ -> fromMaybe (UnknownTotality UnsupportedBinding) (lookupVarEnv node_status b)
                 []
                   | tbName tb `elemNameSet` cc_trusted ctx
                   , not (tbName tb `elemNameSet` cc_declared_partial ctx) ->
                       TotalAssuming (trustedAssumptions [tbName tb])
                   | otherwise -> UnknownTotality UnsupportedBinding
  ] ++
  [ (idName v, status)
  | (d, _) <- walked
  , let v = nd_var d
  , idName v `elemNameSet` cc_funext_proofs ctx
  , Just status <- [lookupVarEnv node_status v]
  ]
  where
    -- The pairs of all members, once each: the members of a pattern
    -- binding share one desugaring.
    top_pairs :: [(Id, CoreExpr, BindingCore)]
    top_pairs = go emptyNameSet [ (b, rhs, bc) | (_, bc) <- members, (b, rhs) <- bc_pairs bc ]
      where
        go _ [] = []
        go seen (p@(b, _, _) : ps)
          | idName b `elemNameSet` seen = go seen ps
          | otherwise = p : go (extendNameSet seen (idName b)) ps

    -- The node that a call of a top-level binding calls, with its shape. A
    -- binding that is only a cast of another one, as the desugarer makes for
    -- some signatures, stands for that one, provided the alias has no own
    -- totality obligations (non-positive cast, coverage failure, rewrite rule,
    -- TERMINATING pragma, or large-elimination status).
    top_shapes :: NameEnv (Id, NodeShape)
    top_shapes = mkNameEnv [ (idName b, target emptyVarSet b rhs bc) | (b, rhs, bc) <- top_pairs ]
      where
        info = mkVarEnv [ (b, (rhs, bc)) | (b, rhs, bc) <- top_pairs ]
        hasOwnObligation b rhs_cos bc =
          any (isJust . castReason ctx) rhs_cos
          || any (not . null . cc_cast_assumed_trusted ctx) rhs_cos
          || isJust (bc_coverage bc)
          || not (bc_checked bc)
          || any (\(_, bc') -> isJust (bc_coverage bc'))
               [ (tb, bc') | (tb, bc') <- members, tbName tb == idName b ]
          || idName b `elemNameSet` cc_rule_heads ctx
          || cc_rewritten ctx b
          || idName b `elemNameSet` cc_asserted ctx
          || idName b `elemNameSet` cc_trusted ctx
          || isLargeElim (idType b)
        -- The set stops a cycle of aliases such as @x = y; y = x@.
        target seen b rhs bc = case splitNodeParams rhs of
          (rhs_cos, [], Var y)
            | not (hasOwnObligation b rhs_cos bc)
            , not (y `elemVarSet` seen')
            , Just (rhs', bc') <- lookupVarEnv info y
            -> target seen' y rhs' bc'
          (_, bndrs, _) ->
            (b, NodeShape 0 (length (filter isId bndrs)) 0 (sizePositions bndrs))
          where seen' = extendVarSet seen b

    sizePositions :: [Var] -> [Int]
    sizePositions bndrs =
      [ pos | (pos, tv) <- zip [0 :: Int ..] (filter isTyVar bndrs), isAnySizeKind (tyVarKind tv) ]

    ownSizeParams :: [Var] -> [TyVar]
    ownSizeParams bndrs =
      [ tv | tv <- filter isTyVar bndrs, isAnySizeKind (tyVarKind tv) ]

    sizeGivensOfIds :: [Id] -> [(SizeOrdRel, Type, Type)]
    sizeGivensOfIds ids =
      [ ord | v <- ids, Just ord <- [splitSizeOrdPred_maybe (idType v)] ]

    top_defs =
      [ NodeDef
          { nd_var   = b
          , nd_body  = inner
          , nd_env   = WalkEnv
              { we_self       = b
              , we_pats       = map SizeVar own
              , we_aliases    = emptyVarEnv
              , we_dict_exprs = emptyVarEnv
              , we_known      = emptyVarEnv
              , we_ho_funs    = emptyVarEnv
              , we_ho_vals    = emptyVarEnv
              , we_param_vars = own
              , we_val_graph  = initValSizeGraph (cc_non_pos ctx) own
              , we_nodes      = emptyVarEnv
              , we_checked    = bc_checked bc
              , we_allow_type_error = isLargeElim (idType b) && cc_certified ctx (idName b)
              , we_bound      = mkVarSet own
              , we_size_params = ownSizeParams bndrs
              , we_size_givens = sizeGivensOfIds own
              }
          , nd_extra = [ BadReason r | (tb, bc') <- members, tbName tb == idName b, Just r <- [bc_coverage bc'] ]
                       ++ [ BadReason UncheckedLargeElim | isLargeElim (idType b), not (cc_certified ctx (idName b)) ]
                       ++ [ BadReason RuleHead | idName b `elemNameSet` cc_rule_heads ctx || cc_rewritten ctx b ]
                       ++ [ BadReason r | Just r <- [cc_dfun_reason ctx b] ]
                       ++ [ BadReason LargeProjection | bc_large_step bc ]
                       ++ map BadCast rhs_cos
          , nd_extra_assumed = case concatMap (cc_cast_assumed_trusted ctx) rhs_cos of
              [] -> emptyTotalityAssumptions
              ns -> trustedAssumptions ns
          , nd_asserted_by = if idName b `elemNameSet` cc_asserted ctx
                             then Just (idName b)
                             else Nothing
          , nd_trusted_by = if idName b `elemNameSet` cc_trusted ctx
                            then Just (idName b)
                            else Nothing
          }
      | (b, rhs, bc) <- top_pairs
      , let (rhs_cos, bndrs, inner) = splitNodeParams rhs
            own = filter isId bndrs
      ]

    walked :: [(NodeDef, WalkOut)]
    walked = go top_defs
      where
        go [] = []
        go (d : ds) = let out = walkNode ctx status_env dfun_summaries size_summaries top_shapes d
                      in (d, out) : go (wo_defs out ++ ds)

    order :: VarEnv Int
    order = mkVarEnv [ (nd_var d, i) | (i, (d, _)) <- zip [0 ..] walked ]

    node_sccs = stronglyConnCompFromEdgedVerticesUniq
      [ DigraphNode dw (nd_var d) (filter (isJust . lookupVarEnv order) (wo_refs out))
      | dw@(d, out) <- walked ]

    node_status :: VarEnv TotalityStatus
    node_status = foldl' classifyNodeScc emptyVarEnv node_sccs

    classifyNodeScc acc scc =
      let ms      = sortBy (comparing (\(d, _) -> lookupVarEnv order (nd_var d))) (flattenSCC scc)
          in_scc  = mkVarSet (map (nd_var . fst) ms)
          callee_bad out =
            [ CallsNotTotal (idName v) r
            | v <- wo_refs out
            , not (v `elemVarSet` in_scc)
            , Just st <- [lookupVarEnv acc v]
            , case st of { TotalPendingBoot {} -> False; _ -> True }
            , Just r  <- [statusReason st] ]
          own (d, out)
            | any isLargeElimReason (nd_extra d) = Just UncheckedLargeElim
            | otherwise = resolveBestReason ctx (nd_extra d ++ wo_bad out ++ map BadReason (callee_bad out))
          isLargeElimReason (BadReason UncheckedLargeElim) = True
          isLargeElimReason _                              = False
          owns = [ (d, r) | m@(d, _) <- ms, isNothing (nd_trusted_by d), Just r <- [own m] ]
          all_asserted = all (\m -> isJust (nd_asserted_by (fst m)) || isJust (nd_trusted_by (fst m))) ms
          scc_assumed =
            foldl' mergeTotalityAssumptions emptyTotalityAssumptions $
              [ terminatingAssumptions [nm] | (d, _) <- ms, Just nm <- [nd_asserted_by d] ]
              ++ [ trustedAssumptions [nm] | (d, _) <- ms, Just nm <- [nd_trusted_by d] ]
              ++ [ nd_extra_assumed d | (d, _) <- ms ]
              ++ [ wo_assumed out | (_, out) <- ms ]
              ++ [ ta
                 | (_, out) <- ms
                 , v <- wo_refs out
                 , not (v `elemVarSet` in_scc)
                 , Just st <- [lookupVarEnv acc v]
                 , Just ta <- [case st of
                                 TotalAssuming t        -> Just t
                                 TotalPendingBoot _ t _ -> Just t
                                 _                      -> Nothing] ]
          scc_boot = nubSortNames $
            concat [ wo_boot out | (_, out) <- ms ]
            ++ concat [ bs
                      | (_, out) <- ms
                      , v <- wo_refs out
                      , not (v `elemVarSet` in_scc)
                      , Just (TotalPendingBoot _ _ bs) <- [lookupVarEnv acc v] ]
          scc_prov =
            foldl' mergeTotalityProv CoreTotalityProv $
              [ wo_prov out | (_, out) <- ms ]
              ++ [ p
                 | (_, out) <- ms
                 , v <- wo_refs out
                 , not (v `elemVarSet` in_scc)
                 , Just st <- [lookupVarEnv acc v]
                 , Just p  <- [case st of
                                 Total pr                -> Just pr
                                 Productive pr           -> Just pr
                                 TotalPendingBoot pr _ _ -> Just pr
                                 _                       -> Nothing] ]
          calls_productive =
            any (\(_, out) ->
                  wo_productive out
                  || any (\v -> not (v `elemVarSet` in_scc)
                                && case lookupVarEnv acc v of
                                     Just (Productive _) -> True
                                     _                   -> False)
                         (wo_refs out))
                ms
          withAssumed (Total p)
            | not (null scc_boot) =
                TotalPendingBoot (mergeTotalityProv p scc_prov) scc_assumed scc_boot
            | not (isEmptyTotalityAssumptions scc_assumed) = TotalAssuming scc_assumed
            | otherwise = Total (mergeTotalityProv p scc_prov)
          withAssumed (Productive p)
            | not (null scc_boot) =
                TotalPendingBoot (mergeTotalityProv p scc_prov) scc_assumed scc_boot
            | not (isEmptyTotalityAssumptions scc_assumed) = TotalAssuming scc_assumed
            | otherwise = Productive (mergeTotalityProv p scc_prov)
          withAssumed s = s
          failStatus d r
            | idName (nd_var d) `elemNameSet` cc_declared_partial ctx
              || isUnconditionalBottomExpr (we_allow_type_error (nd_env d)) (nd_body d)
            = NotTotal r
            | otherwise
            = UnknownTotality r
          escapes = [ v | (_, out) <- ms, v <- wo_vals out, v `elemVarSet` in_scc ]
          cyclic = case scc of
            CyclicSCC {} -> True
            AcyclicSCC _ -> False
          calls = [ c | (_, out) <- ms, c <- wo_calls out, cs_callee c `elemVarSet` in_scc ]
          trustedResult d
            | Just nm <- nd_trusted_by d =
                if idName (nd_var d) `elemNameSet` cc_declared_partial ctx
                  then Just (NotTotal DeclaredPartial)
                  else Just (TotalAssuming (mergeTotalityAssumptions (trustedAssumptions [nm]) scc_assumed))
            | otherwise = Nothing
          verdict
            | (d0, r0) : _ <- owns =
                \d -> fromMaybe
                        (case lookup (nd_var d) [ (nd_var d', r) | (d', r) <- owns ] of
                           Just r  -> failStatus d r
                           Nothing -> failStatus d (CallsNotTotal (idName (nd_var d0)) r0))
                        (trustedResult d)
            | not all_asserted, v : _ <- escapes =
                \d -> fromMaybe (failStatus d (EscapingRecursion (idName v))) (trustedResult d)
            | cyclic, not all_asserted =
                let status = case sizeChangeStatus ms calls of
                      Total CoreTotalityProv
                        | all (\(d, _) -> isJust (resultCoinductiveTyCon (cc_fam_envs ctx) (exprType (nd_body d)))) ms ->
                            Productive CoreTotalityProv
                      other -> other
                in \d -> fromMaybe
                           (case status of
                              UnknownTotality r -> failStatus d (startCycleReason (idName (nd_var d)) r)
                              _ | idName (nd_var d) `elemNameSet` cc_declared_partial ctx
                                -> NotTotal DeclaredPartial
                              _ -> withAssumed status)
                           (trustedResult d)
            | otherwise = \d ->
                fromMaybe
                  (if idName (nd_var d) `elemNameSet` cc_declared_partial ctx
                     then NotTotal DeclaredPartial
                     else if calls_productive
                             && isJust (resultCoinductiveTyCon (cc_fam_envs ctx) (exprType (nd_body d)))
                       then withAssumed (Productive CoreTotalityProv)
                       else withAssumed (Total CoreTotalityProv))
                  (trustedResult d)
      in foldl' (\m (d, _) -> extendVarEnv m (nd_var d) (verdict d)) acc ms

    sizeChangeStatus ms calls =
      let idx = mkVarEnv [ (nd_var d, i) | (i, (d, _)) <- zip [0 :: Int ..] ms ]
          ix v = fromMaybe 0 (lookupVarEnv idx v)
          mkGraphs opts =
            [ callGraphWithSizeEdges opts (ix (cs_caller c)) (cs_pats c)
                (ix (cs_callee c)) (cs_args c) (cs_val_edges c) (cs_size_edges c)
            | c <- calls ]
          -- Try without call contexts first (a sound over-approximation) to
          -- avoid C x C shape blowup on large ADTs before refining with contexts.
          verdict = case sizeChange (mkGraphs extendedNoContextSct) of
            SctTerminates -> SctTerminates
            _             -> sizeChange (mkGraphs extendedSct)
      in case verdict of
           SctTerminates -> Total CoreTotalityProv
           SctTooLarge   -> UnknownTotality TooManyGraphs
           SctNoDecrease _ path ->
             let path_calls = [ c | i <- path, Just c <- [listToMaybe (drop i calls)] ]
                 names = case path_calls of
                   c : _ -> idName (cs_caller c) : map (idName . cs_callee) path_calls
                   []    -> []
             in UnknownTotality (NoDecrease names)

    -- Report the cycle of a 'NoDecrease' reason from the node itself.
    startCycleReason n (NoDecrease ns@(_ : _))
      | (pre, post@(_ : _)) <- break (== n) (init ns) = NoDecrease (post ++ pre ++ [n])
    startCycleReason _ r = r

-- | Walk the body of one node. See Note [Totality of desugared Core].
walkNode
  :: ClassifyCtx
  -> NameEnv TotalityStatus
  -> NameEnv LocalDFunSummary
  -> NameEnv SizeSummary
  -> NameEnv (Id, NodeShape)
  -> NodeDef
  -> WalkOut
walkNode ctx status_env dfun_summaries size_summaries top_shapes def =
  walkNodeWithUsage ctx status_env dfun_summaries size_summaries top_shapes Nothing def

-- | Walk the body of one node, optionally checking the top expression as a
-- dictionary argument against a specific 'DictUsage'.
walkNodeWithUsage
  :: ClassifyCtx
  -> NameEnv TotalityStatus
  -> NameEnv LocalDFunSummary
  -> NameEnv SizeSummary
  -> NameEnv (Id, NodeShape)
  -> Maybe DictUsage
  -> NodeDef
  -> WalkOut
walkNodeWithUsage ctx status_env dfun_summaries size_summaries top_shapes mb_usage def = case mb_usage of
  Just usage -> walkDictArg (nd_env def) usage (nd_body def)
  Nothing    -> walkExpr (nd_env def) (nd_body def)
  where
    this_mod   = cc_this_mod ctx
    non_pos    = cc_non_pos ctx
    is_safe_co = isNothing . castReason ctx

    walkExpr :: WalkEnv -> CoreExpr -> WalkOut
    walkExpr env expr = case expr of
      Var v -> walkHead env False v []
      Lit _ -> mempty
      App {} -> case collectArgs expr of
        (f, args)
          | (head_cos, Var v) <- peelHead f ->
              foldMap castOut head_cos `andOut` walkHead env (not (null head_cos)) v args
          | (head_cos, Lam b inner) <- peelHead f, a : rest <- args ->
              -- Track immediate beta-redexes emitted by dependent foreach
              -- desugaring so subterm refinement flows to outer parameters.
              let (arg_out, env')
                    | isId b && isValArg a = (walkExpr env a, aliasTo env b a (forget [b] env))
                    | otherwise            = (mempty, forget [b] env)
              in foldMap castOut head_cos `andOut` arg_out `andOut` walkExpr env' (mkApps inner rest)
          | otherwise -> walkExpr env f `andOut` foldMap (walkExpr env) args
      Lam b body ->
        let env1 = forget [b] env
            env2 | isId b, Just ord <- splitSizeOrdPred_maybe (idType b)
                 = env1 { we_size_givens = ord : we_size_givens env1 }
                 | otherwise = env1
        in walkExpr env2 body
      Let bind body -> walkLet env bind body
      Case scrut b _ alts ->
        walkExpr env scrut `andOut` foldMap (walkAlt env scrut b) alts
      Cast inner co -> castOut co `andOut` walkExpr env inner
      Tick _ inner -> walkExpr env inner
      Type _ -> mempty
      Coercion co -> castOut co
      Pack _ _ inner -> walkExpr env inner
      Unpack _ x pkg body ->
        walkExpr env pkg `andOut` walkExpr (aliasTo env x pkg (forget [x] env)) body

    castOut co =
      badCast co `andOut` assumedTrusted (cc_cast_assumed_trusted ctx co)

    hasUntrustedRule v =
      idName v `elemNameSet` cc_rule_heads ctx || cc_rewritten ctx v

    isStringLitExpr (Lit (LitString _)) = True
    isStringLitExpr (Tick _ e)          = isStringLitExpr e
    isStringLitExpr _                   = False

    isEvaluatedTypeErrorLit (Lit (LitString bs)) =
      BS8.unpack bs == "evaluated type expression"
    isEvaluatedTypeErrorLit (Tick _ e) = isEvaluatedTypeErrorLit e
    isEvaluatedTypeErrorLit _          = False

    isTrueId v =
      nameModule_maybe (idName v) == Just gHC_TYPES
      && occNameFS (getOccName (idName v)) == fsLit "isTrue#"

    isTotalComparisonExpr e = case collectArgs (stripTicks e) of
      (Var op_id, op_args)
        | Just op <- isPrimOpId_maybe op_id
        , isTotalPrimOp op
        , isComparisonPrimOp op
        , not (hasUntrustedRule op_id)
        , length (filter isValArg op_args) == 2
        -> True
      _ -> False
      where
        stripTicks (Tick _ inner) = stripTicks inner
        stripTicks other          = other

    walkHead :: WalkEnv -> Bool -> Id -> [CoreExpr] -> WalkOut
    walkHead env has_head_cast v args
      -- Certified type-valued functions compile their type-expression RHS to
      -- @typeError "evaluated type expression"#@. Tolerate that sentinel only
      -- inside a certified large elimination, never in value-level functions.
      | v `hasKey` typeErrorIdKey
      , we_allow_type_error env
      , [msg] <- val_args
      , isEvaluatedTypeErrorLit msg
      = mempty

      -- GHC.Internal.Types.isTrue# and tagToEnum# @Bool are total when
      -- applied directly to a pure total comparison primop (which returns
      -- only 0# or 1#). Arbitrary Int# arguments remain rejected.
      | isTrueId v
      , not (hasUntrustedRule v)
      , arg : rest <- val_args
      , isTotalComparisonExpr arg
      = walkExpr env arg `andOut` foldMap (walkExpr env) rest

      | Just TagToEnumOp <- isPrimOpId_maybe v
      , not (hasUntrustedRule v)
      , Type ty_arg : rest_args <- args
      , tyConAppTyCon_maybe (coreFullView ty_arg) == Just boolTyCon
      , arg : rest <- filter isValArg rest_args
      , isTotalComparisonExpr arg
      = walkExpr env arg `andOut` foldMap (walkExpr env) rest

      -- Division, remainder, unchecked shifts, and chr# are total when a
      -- literal argument satisfies the safety precondition of the primop.
      -- See Note [Total primitive operations] in GHC.Tc.Gen.Totality.PrimOps.
      | Just op <- isPrimOpId_maybe v
      , not (hasUntrustedRule v)
      , isSafeLiteralPrimOpApp (cc_word_bits ctx) op val_args
      = foldMap (walkExpr env) args

      -- String-literal unpacking helpers are total only when applied to a
      -- static string literal and not rewritten by an untrusted rule.
      | any (v `hasKey`) literalKeys
      , not (hasUntrustedRule v)
      , addr : rest <- val_args
      , isStringLitExpr addr
      = foldMap (walkExpr env) rest

      -- Runtime calls from a value-level function to a type-valued function
      -- (large elimination) evaluate @typeError "evaluated type expression"#@.
      | not (we_allow_type_error env)
      , not (v `elemVarSet` we_bound env)
      , isLargeElim (idType v)
      = bad (CallsBottom (idName v)) `andOut` foldMap (walkExpr env) args

      -- Class selector applied to a dictionary: check only the selected field
      -- when the dictionary resolves to a checked DFun (local or imported).
      -- See Note [Totality of class instances and methods] in GHC.Tc.Gen.Totality.Dict and
      -- Note [Per-method dictionary totality footprints] in GHC.Tc.Gen.Totality.Dict.
      | not has_head_cast
      , Just cls <- isClassOpId_maybe v
      , classKey cls /= withDictClassKey
      , not (hasUntrustedRule v)
      , Just sel_idx <- List.elemIndex v (classAllSelIds cls)
      , d : rest <- val_args
      = walkDictArg env (DictFields [(sel_idx, DictWhole)]) d
          `andOut` foldMap (walkExpr env) rest

      -- Imported default method with known dictionary selections applied to a
      -- local dictionary function: check the default method verdict and walk
      -- only the selected fields of the local dictionary function.
      -- See Note [Totality of class instances and methods] in GHC.Tc.Gen.Totality.Dict.
      | isDefaultMethodOcc (getOccName (idName v))
      , isExternalName (idName v)
      , nameModule_maybe (idName v) /= Just this_mod
      , not (hasUntrustedRule v)
      , TotalityDefault verdict (Just sel_idxs) <- cc_imported_totality ctx v
      , d : rest <- val_args
      , Just (ldf, dfun_args) <- resolveLocalDFunInWalk 16 env d
      , not (hasUntrustedRule (ldf_id ldf))
      , equalLength (ldf_bndrs ldf) dfun_args
      , let is_bad_co = isJust . castReason ctx
      , Just fields <- traverse (\i -> listToMaybe (drop i (ldf_fields ldf))
                                       >>= substCoreAndCheckCos is_bad_co
                                             (zip (ldf_bndrs ldf) dfun_args) (ldf_cos ldf))
                                sel_idxs
      = importedVerdictOut v verdict
          `andOut` foldMap (walkExpr env) dfun_args
          `andOut` foldMap (walkExpr env) fields
          `andOut` foldMap (walkExpr env) rest

      -- See Note [Internal size summaries] in GHC.Tc.Gen.Totality.SizeSummary.
      | isNothing (nodeShape env v)
      , not has_head_cast
      , Just comb_out <- verifiedTotalCombinatorOut env v
      , Just ss <- lookupSizeSummary v
      , length val_args == ssArity ss
      , not (null (ssCallbacks ss))
      = let fp = callDictFootprint env has_head_cast v
        in comb_out `andOut` walkSizeSummaryCallbacks env fp ss val_args

      | otherwise =
          let fp = callDictFootprint env has_head_cast v
          in headOut `andOut`
               if null fp
                 then foldMap (walkExpr env) args
                 else walkArgsWithFootprint env fp args
      where
        val_args = filter isValArg args
        headOut = case nodeShape env v of
          Just (node, shape)
            | length val_args >= ns_arity shape ->
                let actual_args = take (ns_arity shape) val_args
                    arg_infos   = map (evalValSize env) actual_args
                in mempty { wo_calls = [ CallSite
                                           { cs_caller     = we_self env
                                           , cs_callee     = node
                                           , cs_pats       = we_pats env
                                           , cs_args       = map patArg (take (ns_prefix shape) (we_pats env))
                                                             ++ map (sizeArgOf env) actual_args
                                           , cs_val_edges  = valCallEdges env shape arg_infos
                                           , cs_size_edges = sizeCallEdges env shape args } ]
                          , wo_refs = [node] }
            -- A partial application supplies fixed leading arguments and
            -- captures them in a closure, which is equivalent to eta-expanding
            -- the missing parameters with unknown ('ArgOther') size bounds.
            -- Model it as a 'CallSite' whenever at least one value argument
            -- (or all explicit size arguments under SizedTypes) is supplied:
            -- if the captured arguments already strictly decrease under SCT,
            -- every future invocation terminates; otherwise SCT rejects it.
            -- A bare reference with no supplied arguments still reports
            -- 'EscapingRecursion'.
            | let has_all_sizes = not (null (ns_size_positions shape))
                               && allSizeArgsSupplied shape args
            , has_all_sizes || not (null val_args) ->
                let arg_infos = map (evalValSize env) val_args
                    sz_edges  = if has_all_sizes
                                then sizeCallEdges env shape args
                                else []
                in mempty { wo_calls = [ CallSite
                                           { cs_caller     = we_self env
                                           , cs_callee     = node
                                           , cs_pats       = we_pats env
                                           , cs_args       = map patArg (take (ns_prefix shape) (we_pats env))
                                                             ++ map (sizeArgOf env) val_args
                                                             ++ replicate (ns_arity shape - length val_args) ArgOther
                                           , cs_val_edges  = valCallEdges env shape arg_infos
                                           , cs_size_edges = sz_edges } ]
                          , wo_refs = [node] }
            | otherwise -> mempty { wo_refs = [node], wo_vals = [node] }
          Nothing -> idOut env v

    evalValSize :: WalkEnv -> CoreExpr -> ExprSizeInfo
    evalValSize env = evalExprSize non_pos is_safe_co lookupSizeSummary (we_val_graph env)

    valCallEdges :: WalkEnv -> NodeShape -> [ExprSizeInfo] -> [((Int, Int), SctRel)]
    valCallEdges env shape arg_infos =
      [ ((i, ns_prefix shape + own_j), toSctRel rel)
      | (i, param_i) <- zip [0 :: Int ..] (we_param_vars env)
      , (own_j, arg_info) <- zip [0 :: Int ..] arg_infos
      , Just rel <- [infoRelToVar non_pos (we_val_graph env) arg_info param_i]
      ]
      where
        toSctRel SizeLt = SctStrict
        toSctRel SizeLe = SctEq

    allSizeArgsSupplied :: NodeShape -> [CoreExpr] -> Bool
    allSizeArgsSupplied shape args =
      let ty_args = [ ty | Type ty <- args ]
      in all (\pos -> isJust (listToMaybe (drop pos ty_args))) (ns_size_positions shape)

    sizeCallEdges :: WalkEnv -> NodeShape -> [CoreExpr] -> [((Int, Int), SctRel)]
    sizeCallEdges env shape args
      | null (we_size_params env)       = []
      | sizeGraphHasContradiction graph = []
      | otherwise =
          [ ((i, j), rel)
          | (i, param_tv) <- zip [0 ..] (we_size_params env)
          , let param_ty = mkTyVarTy param_tv
          , (j, arg_ty) <- zip [0 ..] callee_size_args
          , Just rel <- [ if entailsSizeStrictDecrease graph arg_ty param_ty
                            then Just SctStrict
                            else if entailsSizeWeakDecrease graph arg_ty param_ty
                              then Just SctEq
                              else Nothing ]
          ]
      where
        graph = mkSizeGraphPure (we_size_givens env)
        ty_args = [ ty | Type ty <- args ]
        supplied =
          [ arg_ty
          | pos <- ns_size_positions shape
          , Just arg_ty <- [listToMaybe (drop pos ty_args)]
          ]
        callee_size_args =
          map mkTyVarTy (take (ns_size_prefix shape) (we_size_params env)) ++ supplied

    callDictFootprint :: WalkEnv -> Bool -> Id -> DictParamFootprint
    callDictFootprint env has_head_cast v
      | has_head_cast            = []
      | isJust (nodeShape env v) = []
      | hasUntrustedRule v       = []
      | Just fp <- lookupNameEnv (cc_dict_footprints ctx) (idName v)
      , Just st <- lookupNameEnv status_env (idName v)
      , isTotalOrAssumingStatus st = fp
      | isExternalName (idName v)
      , nameModule_maybe (idName v) /= Just this_mod
      , not (cc_source_import ctx (idName v))
      , let info = cc_imported_totality ctx v
      , isTotalOrAssumingInfo info = totalityDictFootprint info
      | otherwise                = []

    walkArgsWithFootprint :: WalkEnv -> DictParamFootprint -> [CoreExpr] -> WalkOut
    walkArgsWithFootprint env fp = go 0
      where
        go _ [] = mempty
        go !i (a : as)
          | isValArg a = walkDictArg env (lookupDictUsage fp i) a `andOut` go (i + 1) as
          | otherwise  = walkExpr env a `andOut` go i as

    matchSuperSel :: CoreExpr -> Maybe (Int, CoreExpr)
    matchSuperSel e = case collectArgs (stripTicksOnly e) of
      (fun, args)
        | Var sel <- stripTicksOnly fun
        , Just cls <- isClassOpId_maybe sel
        , classKey cls /= withDictClassKey
        , not (hasUntrustedRule sel)
        , Just sel_idx <- List.elemIndex sel (classAllSelIds cls)
        , [inner_d] <- filter isValArg args
        -> Just (sel_idx, inner_d)
      _ -> Nothing

    -- Check a dictionary argument against its required 'DictUsage'.
    -- Falls back conservatively to 'walkExpr' whenever the expression does not
    -- resolve cleanly to a checked local or imported DFun.
    walkDictArg :: WalkEnv -> DictUsage -> CoreExpr -> WalkOut
    walkDictArg env DictWhole expr = walkExpr env expr
    walkDictArg env usage0 expr0   = go (16 :: Int) env usage0 expr0
      where
        go 0 e_env _ e = walkExpr e_env e
        go fuel e_env usage e = case collectArgs (stripTicksOnly e) of
          (fun, args)
            | Var x <- stripTicksOnly fun
            , Just rhs <- lookupDictExpr e_env x ->
                go (fuel - 1) (e_env { we_dict_exprs = delVarEnv (we_dict_exprs e_env) x })
                   usage (mkApps rhs args)
          _ | Just (sel_idx, inner_d) <- matchSuperSel e ->
                go (fuel - 1) e_env (nestPathUsage [sel_idx] usage) inner_d
            | Just (dfun, dfun_args, mb_local, own_v, fields) <- resolveTrackedDFun e ->
                checkDFunUsage e_env e dfun dfun_args mb_local own_v fields usage
            | otherwise -> walkExpr e_env e

    resolveTrackedDFun
      :: CoreExpr
      -> Maybe (Id, [CoreArg], Maybe LocalDFunSummary, TotalityVerdict, [DFunFieldTotality])
    resolveTrackedDFun expr = case collectArgs (stripTicksOnly expr) of
      (fun, args)
        | Var df <- stripTicksOnly fun
        , isDFunId df
        , Just (res_cls, _) <- getClassPredTys_maybe (exprType expr)
        , Just (df_cls, _)  <- getClassPredTys_maybe (dfunHead (idType df))
        , res_cls == df_cls ->
            case lookupNameEnv dfun_summaries (idName df) of
              Just lds
                | TotalityDFunInfo own_v fields <- lds_info lds ->
                    Just (df, args, Just lds, own_v, fields)
              _ | isExternalName (idName df)
                , nameModule_maybe (idName df) /= Just this_mod
                , not (cc_source_import ctx (idName df))
                , TotalityDFunInfo own_v fields <- cc_imported_totality ctx df ->
                    Just (df, args, Nothing, own_v, fields)
                | otherwise -> Nothing
      _ -> Nothing

    resolveTrackedDict :: Int -> WalkEnv -> CoreExpr -> Bool
    resolveTrackedDict 0 _ _ = False
    resolveTrackedDict fuel env expr = case collectArgs (stripTicksOnly expr) of
      (fun, args)
        | Var x <- stripTicksOnly fun
        , Just rhs <- lookupDictExpr env x ->
            resolveTrackedDict (fuel - 1) (env { we_dict_exprs = delVarEnv (we_dict_exprs env) x }) (mkApps rhs args)
      _ | Just (_, inner_d) <- matchSuperSel expr ->
            resolveTrackedDict (fuel - 1) env inner_d
        | otherwise -> isJust (resolveTrackedDFun expr)

    checkDFunUsage
      :: WalkEnv
      -> CoreExpr
      -> Id
      -> [CoreArg]
      -> Maybe LocalDFunSummary
      -> TotalityVerdict
      -> [DFunFieldTotality]
      -> DictUsage
      -> WalkOut
    checkDFunUsage env orig_expr dfun dfun_args mb_local own_v fields usage
      | hasUntrustedRule dfun =
          if nameModule_maybe (idName dfun) == Just this_mod
            then bad (CallsNotTotal (idName dfun) RuleHead)
            else bad (CallsImported (idName dfun) ReasonRuleHead Nothing)
      | otherwise = case usage of
          DictWhole -> walkExpr env orig_expr
          DictFields reqs ->
            let val_args = filter isValArg dfun_args
                n_val    = length val_args
                own_out  = dfunVerdictOut dfun (mb_local >>= lds_own_reason) own_v
                init_req = IntMap.fromList [ (j, DictFields []) | j <- [0 .. n_val - 1] ]
            in case evalReqs True n_val fields reqs (own_out, init_req) of
                 Nothing -> walkExpr env orig_expr
                 Just (ver_out, slot_reqs) ->
                   ver_out `andOut` foldMap (walkOneDFunArg slot_reqs) (zip [0 :: Int ..] val_args)
      where
        walkOneDFunArg slot_reqs (j, arg_j) =
          walkDictArg env (IntMap.findWithDefault DictWhole j slot_reqs) arg_j

        evalReqs :: Bool
                 -> Int
                 -> [DFunFieldTotality]
                 -> [(Int, DictUsage)]
                 -> (WalkOut, IntMap.IntMap DictUsage)
                 -> Maybe (WalkOut, IntMap.IntMap DictUsage)
        evalReqs _ _ _ [] acc = Just acc
        evalReqs is_top n_val fs ((k, sub_u) : rest) acc = do
          fld <- listToMaybe (drop k fs)
          let local_r = if is_top
                          then mb_local >>= (\lds -> listToMaybe (drop k (lds_field_reasons lds))) >>= id
                          else Nothing
          acc' <- evalOneField n_val local_r fld sub_u acc
          evalReqs is_top n_val fs rest acc'

        evalOneField :: Int
                     -> Maybe TotalityReason
                     -> DFunFieldTotality
                     -> DictUsage
                     -> (WalkOut, IntMap.IntMap DictUsage)
                     -> Maybe (WalkOut, IntMap.IntMap DictUsage)
        evalOneField n_val local_r fld sub_u (v_acc, r_acc) = case fld of
          DFunField v fp ->
            let v_acc' = v_acc `andOut` dfunVerdictOut dfun local_r v
                r_acc' = mergeFpIntoReq n_val fp r_acc
            in Just (v_acc', r_acc')
          DFunSuperField v sub_fs fp -> case sub_u of
            DictWhole ->
              let v_acc' = v_acc `andOut` dfunVerdictOut dfun local_r v
                  r_acc' = mergeFpIntoReq n_val fp r_acc
              in Just (v_acc', r_acc')
            DictFields [] -> Just (v_acc, r_acc)
            DictFields sub_reqs -> evalReqs False n_val sub_fs sub_reqs (v_acc, r_acc)
          DFunParamField slot path
            | slot >= 0 && slot < n_val ->
                let r_acc' = IntMap.insertWith mergeDictUsage slot (nestPathUsage path sub_u) r_acc
                in Just (v_acc, r_acc')
            | otherwise -> Nothing

        mergeFpIntoReq n_val fp r_acc =
          foldl' (\m j -> IntMap.insertWith mergeDictUsage j (lookupDictUsage fp j) m)
                 r_acc [0 .. n_val - 1]

    dfunVerdictOut :: Id -> Maybe TotalityReason -> TotalityVerdict -> WalkOut
    dfunVerdictOut dfun mb_local_r verdict = case verdict of
      VerdictTotal p          -> provOut p
      VerdictProductive p     -> provOut p `andOut` mempty { wo_productive = True }
      VerdictTotalAssuming ta -> assumed (fillStrippedAssumptions (idName dfun) ta)
      VerdictTotalPendingBoot p ta bs ->
        provOut p `andOut` assumed (fillStrippedAssumptions (idName dfun) ta) `andOut` pendingBoot bs
      _ -> case mb_local_r of
             Just r  -> bad (CallsNotTotal (idName dfun) r)
             Nothing -> verdictOut (idName dfun) verdict

    verifiedTotalCombinatorOut :: WalkEnv -> Id -> Maybe WalkOut
    verifiedTotalCombinatorOut _ v
      | v `hasKey` patErrorIdKey
        || v `hasKey` typeErrorIdKey
        || v `hasKey` recConErrorIdKey
        || v `hasKey` recSelErrorIdKey
        || v `hasKey` unsafeEqualityProofIdKey
        || v `hasKey` unsafeCoercePrimIdKey = Nothing
      | hasUntrustedRule v = Nothing
      | isUncheckedDeadEndId v = Nothing
      | isJust (dataConOf v) || isFCallId v || isJust (isPrimOpId_maybe v) || isJust (isClassOpId_maybe v) = Nothing
      | isLargeElim (idType v) = Nothing
      | Just status <- lookupNameEnv status_env (idName v) = case status of
          Total p          -> Just (provOut p)
          Productive p     -> Just (provOut p `andOut` mempty { wo_productive = True })
          TotalAssuming ta -> Just (assumed ta)
          _                -> Nothing
      | isExternalName (idName v)
      , nameModule_maybe (idName v) /= Just this_mod
      , TotalityFun verdict <- cc_imported_totality ctx v = case verdict of
          VerdictTotal p          -> Just (provOut p)
          VerdictProductive p     -> Just (provOut p `andOut` mempty { wo_productive = True })
          VerdictTotalAssuming ta -> Just (assumed (fillStrippedAssumptions (idName v) ta))
          _                       -> Nothing
      | otherwise = Nothing

    -- Consult verified 'SizeSummary' entries ONLY for strictly earlier local
    -- SCCs and verified, rule-free, non-boot imports.
    -- See Note [Internal size summaries] in GHC.Tc.Gen.Totality.SizeSummary.
    lookupSizeSummary :: Id -> Maybe SizeSummary
    lookupSizeSummary v
      | hasUntrustedRule v = Nothing
      | Just (Total CoreTotalityProv) <- lookupNameEnv status_env name =
          lookupNameEnv size_summaries name
      | Nothing <- lookupNameEnv status_env name
      , isExternalName name
      , nameModule_maybe name /= Just this_mod
      , not (cc_source_import ctx name)
      , let info = cc_imported_totality ctx v
      , TotalityFun (VerdictTotal CoreTotalityProv) <- info =
          totalitySizeSummary info
      | otherwise = Nothing
      where
        name = idName v

    walkSizeSummaryCallbacks :: WalkEnv -> DictParamFootprint -> SizeSummary -> [CoreExpr] -> WalkOut
    walkSizeSummaryCallbacks env fp ss val_args =
      foldMap walkOne (zip [0 :: Int ..] val_args)
      where
        by_cb :: IntMap.IntMap (Map.Map Int [(Int, SizeBoundRel)])
        by_cb = foldl' addCab IntMap.empty (ssCallbacks ss)
          where
            addCab m (CallbackArgBound cb k root rel) =
              IntMap.insertWith (Map.unionWith (++)) cb (Map.singleton k [(root, rel)]) m

        evalSlotSpec :: [(Int, SizeBoundRel)] -> [ExprSizeInfo]
        evalSlotSpec root_rels =
          [ applySizeBoundRel rel (evalValSize env (val_args !! root))
          | (root, rel) <- root_rels ]

        walkOne (i, arg) = case IntMap.lookup i by_cb of
          Just param_map | not (Map.null param_map) ->
            let max_k = foldl' max 0 (Map.keys param_map)
                slot_specs =
                  [ fmap evalSlotSpec (Map.lookup k param_map)
                  | k <- [0 .. max_k] ]
            in walkCallbackArg env slot_specs arg
          _ -> walkDictArg env (lookupDictUsage fp i) arg

    walkCallbackArg :: WalkEnv -> [Maybe [ExprSizeInfo]] -> CoreExpr -> WalkOut
    walkCallbackArg env slot_specs cb_expr =
      let (cb_cos, cb_tvs, core_cb) = peelCb cb_expr
          env0    = forget cb_tvs env
          cos_out = foldMap castOut cb_cos
      in case peelValLams (length slot_specs) core_cb of
           (val_bndrs@(_ : _), lam_body)
             | let (bound_specs, rem_specs) = splitAt (length val_bndrs) slot_specs
             , Just bound_combos <- combosOf bound_specs ->
                 cos_out `andOut` foldMap (walkLamCombo env0 val_bndrs rem_specs lam_body) bound_combos
           ([], _)
             | (head_e, cb_args) <- collectArgs core_cb
             , (head_cos, Var f) <- peelHead head_e
             , Just (node, shape) <- nodeShape env0 f
             , let val_prefix = filter isValArg cb_args
             , length val_prefix + length slot_specs >= ns_arity shape
             , Just cb_combos <- combosOf slot_specs ->
                 let prefix_infos = map (evalValSize env0) val_prefix
                 in cos_out
                      `andOut` foldMap castOut head_cos
                      `andOut` foldMap (walkExpr env0) cb_args
                      `andOut` mempty
                        { wo_calls =
                            [ let arg_infos = take (ns_arity shape)
                                                (prefix_infos ++ map (fromMaybe topSizeInfo) assigned)
                              in CallSite
                                   { cs_caller     = we_self env0
                                   , cs_callee     = node
                                   , cs_pats       = we_pats env0
                                   , cs_args       = map patArg (take (ns_prefix shape) (we_pats env0))
                                                     ++ take (ns_arity shape)
                                                          (map (sizeArgOf env0) val_prefix
                                                           ++ replicate (length assigned) ArgOther)
                                   , cs_val_edges  = valCallEdges env0 shape arg_infos
                                   , cs_size_edges = sizeCallEdges env0 shape cb_args
                                   }
                            | assigned <- cb_combos
                            ]
                        , wo_refs = [node]
                        }
           _ -> walkExpr env cb_expr
      where
        maxCallbackCombos :: Int
        maxCallbackCombos = 16

        topSizeInfo :: ExprSizeInfo
        topSizeInfo = ExprSizeInfo emptyVarEnv False IntMap.empty True

        combosOf :: [Maybe [ExprSizeInfo]] -> Maybe [[Maybe ExprSizeInfo]]
        combosOf = go 1
          where
            go _ [] = Just [[]]
            go !n (ms : rest) =
              let choices = case ms of
                    Just xs -> map Just xs
                    Nothing -> [Nothing]
                  k       = length choices
                  n'      = n * k
              in if k == 0 || n' > maxCallbackCombos
                   then Nothing
                   else do
                     rest_combos <- go n' rest
                     pure [ c : ts | c <- choices, ts <- rest_combos ]

        peelCb e = case e of
          Cast inner co           -> let (cs, tvs, h) = peelCb inner in (co : cs, tvs, h)
          Tick _ inner            -> peelCb inner
          Lam b inner | isTyVar b -> let (cs, tvs, h) = peelCb inner in (cs, b : tvs, h)
          _                       -> ([], [], e)

        peelValLams :: Int -> CoreExpr -> ([Id], CoreExpr)
        peelValLams 0 e = ([], e)
        peelValLams n (Lam b inner)
          | isId b = let (bs, bdy) = peelValLams (n - 1) inner in (b : bs, bdy)
        peelValLams _ e = ([], e)

        walkLamCombo env0 val_bndrs rem_specs lam_body assigned =
          let env_f = forget val_bndrs env0
              vg1 = foldl' (\vg (b, mb_info) -> case mb_info of
                              Just info | not (isFunLikeType (cc_fam_envs ctx) (idType b)) ->
                                bindVarSizeInfo non_pos b info vg
                              _ -> vg)
                           (we_val_graph env_f) (zip val_bndrs assigned)
              env1 = env_f { we_val_graph = vg1 }
          in if null rem_specs
               then walkExpr env1 lam_body
               else walkCallbackArg env1 rem_specs lam_body

    nodeShape env v = case lookupVarEnv (we_nodes env) v of
      Just s  -> Just (v, s)
      Nothing -> lookupNameEnv top_shapes (idName v)

    idOut :: WalkEnv -> Id -> WalkOut
    idOut env v
      | v `hasKey` patErrorIdKey =
          if we_checked env then mempty else bad (CallsBottom name)
      | v `hasKey` typeErrorIdKey = bad DeferredTypeError
      | v `hasKey` recConErrorIdKey = bad MissingRecordField
      | v `hasKey` recSelErrorIdKey = bad (PartialSelector (idName (we_self env)))
      | v `hasKey` unsafeEqualityProofIdKey || v `hasKey` unsafeCoercePrimIdKey = bad (UnsafeId name)
      | isSizeEvidenceId v || isSizeLoweredPrimId v
        || v `hasKey` coerceSizeIdKey || v `hasKey` delayIdKey || v `hasKey` forceIdKey
        || v `hasKey` closeCoIdKey = mempty
      | isExternalName name
      , hasUntrustedRule v =
          if nameModule_maybe name == Just this_mod
            then bad (CallsNotTotal name RuleHead)
            else bad (CallsImported name ReasonRuleHead Nothing)
      -- See Note [Totality of Unsatisfiable] in GHC.Tc.Gen.Totality.Types.
      | v `hasKey` unsatisfiableIdKey = mempty
      | isUncheckedDeadEndId v = bad (CallsBottom name)
      | Just dc <- dataConOf v =
          let tc = dataConTyCon dc
          in if non_pos tc
               then bad (NonPositiveType (tyConName tc))
               else assumedTrusted (cc_assumed_trusted_deps ctx tc)
      | isFCallId v = bad (ForeignCall name)
      | Just op <- isPrimOpId_maybe v =
          if isTotalPrimOp op then mempty else bad (UnsafePrimOp name)
      | Just cls <- isClassOpId_maybe v =
          if classKey cls == withDictClassKey then bad (UnsafeId name) else mempty
      | Just dict_rhs <- lookupVarEnv (we_dict_exprs env) v =
          walkExpr (env { we_dict_exprs = delVarEnv (we_dict_exprs env) v }) dict_rhs
      | Just status <- lookupNameEnv status_env name =
          localStatusOut v status
      | not (isExternalName name) =
          if v `elemVarSet` we_bound env
             || isEqualityEvidence (idType v)
             || isSizeEvidencePredTy (idType v)
            then mempty
            else bad (UsesInstance (idType v))
      | nameModule_maybe name == Just this_mod =
          bad (CallsUnclassified name)
      | otherwise = importedOut v
      where
        name = idName v

    localStatusOut v status = case status of
      Total p          -> provOut p
      Productive p     -> provOut p `andOut` mempty { wo_productive = True }
      TotalAssuming ta -> assumed ta
      TotalPendingBoot p ta bs -> provOut p `andOut` assumed ta `andOut` pendingBoot bs
      _ | Just r <- statusReason status ->
        if not (isExternalName (idName v)) && isDictTy (idType v)
          then case r of
            UsesInstance {}   -> bad r
            CallsNotTotal {}  -> bad r
            CallsImported {}  -> bad r
            CallsUnchecked {} -> bad r
            _                 -> bad (UsesInstance (dfunHead (idType v)))
          else bad (CallsNotTotal (idName v) r)
        | otherwise -> mempty

    verdictOut name verdict = case verdict of
      VerdictTotal p            -> provOut p
      VerdictProductive p       -> provOut p `andOut` mempty { wo_productive = True }
      VerdictTotalAssuming ta   -> assumed (fillStrippedAssumptions name ta)
      VerdictTotalPendingBoot p ta bs ->
        provOut p `andOut` assumed (fillStrippedAssumptions name ta) `andOut` pendingBoot bs
      VerdictNotTotal k c       -> bad (CallsImported name k c)
      VerdictUnknown k c        -> bad (CallsImported name k c)

    importedVerdictOut v verdict
      | idName v `elemNameSet` cc_rule_heads ctx || cc_rewritten ctx v =
          bad (CallsImported (idName v) ReasonRuleHead Nothing)
      | otherwise = verdictOut (idName v) verdict

    -- See Note [Totality of imported functions] in GHC.Tc.Gen.Totality and
    -- Note [Deferred boot-import totality verdicts] in GHC.Tc.Gen.Totality.
    importedOut v
      | name `elemNameSet` cc_rule_heads ctx || cc_rewritten ctx v =
          bad (CallsImported name ReasonRuleHead Nothing)
      | otherwise = case cc_imported_totality ctx v of
          TotalityFun verdict       -> verdictOut name verdict
          TotalityDFunInfo own fs   -> verdictOut name own `andOut` foldMap (verdictOut name . dfunFieldWholeVerdict) fs
          TotalityDefault verdict _ -> verdictOut name verdict
          TotalityUnchecked
            | cc_source_import ctx name -> pendingBoot [name]
            | isDFunId v                -> bad (UsesInstance (dfunHead (idType v)))
            | otherwise                 -> bad (CallsUnchecked name)
      where
        name = idName v

    lookupDictExpr env x = case lookupVarEnv (we_dict_exprs env) x of
      Just e  -> Just e
      Nothing -> lookupVarEnv (cc_ev_env ctx) x

    -- Resolve a dictionary expression to a local dictionary function
    -- application during the walk, without stripping unsafe casts.
    resolveLocalDFunInWalk :: Int -> WalkEnv -> CoreExpr -> Maybe (LocalDFun, [CoreArg])
    resolveLocalDFunInWalk 0 _ _ = Nothing
    resolveLocalDFunInWalk fuel env expr = do
      inner <- stripSafeCasts (isJust . castReason ctx) expr
      case collectArgs inner of
        (Var df, args)
          | Just ldf <- lookupNameEnv (cc_local_dfuns ctx) (idName df)
          , not (hasUntrustedRule df)
          -> Just (ldf, args)
        (Var x, args)
          | Just rhs <- lookupDictExpr env x
          -> resolveLocalDFunInWalk (fuel - 1) env (mkApps rhs args)
        _ -> Nothing

    literalKeys =
      [ unpackCStringIdKey, unpackCStringUtf8IdKey, unpackCStringAppendIdKey
      , unpackCStringAppendUtf8IdKey, unpackCStringFoldrIdKey, unpackCStringFoldrUtf8IdKey
      , cstringLengthIdKey ]

    peelHead e = case e of
      Cast inner co -> let (inner_cos, h) = peelHead inner in (co : inner_cos, h)
      Tick _ inner  -> peelHead inner
      _             -> ([], e)

    walkLet :: WalkEnv -> Bind Id -> CoreExpr -> WalkOut
    walkLet env (NonRec b rhs) body
      -- Inline trivial identity wrappers @let b = rhs in b@ (including those
      -- emitted by AbsBinds for non-recursive polymorphic local helpers and
      -- dependent nested-match join points) instead of creating a node that
      -- immediately escapes as a bare value.
      | (body_cos, Var b') <- peelHead body
      , b == b' =
          foldMap castOut body_cos `andOut` walkExpr env rhs
      | isNodeRhs b rhs =
          let (shape, d) = localNode env env b rhs
              env' = env { we_nodes = extendVarEnv (we_nodes env) b shape }
          in mempty { wo_defs = [d] } `andOut` walkExpr (withNode (forget [b] env') (b, shape)) body
      | isDictTy (idType b)
      , resolveTrackedDict 16 env rhs
      , varOccursFreeIn b body =
          let env' = (aliasTo env b rhs (forget [b] env))
                       { we_dict_exprs = extendVarEnv (we_dict_exprs env) b rhs }
          in walkExpr env' body
      | otherwise = walkExpr env rhs `andOut` walkExpr (aliasTo env b rhs (forget [b] env)) body
    walkLet env (Rec [(b, rhs)]) body
      | not (b `elemVarSet` exprFreeVars rhs) =
          walkLet env (NonRec b rhs) body
    walkLet env (Rec pairs) body =
      let shapes =
            [ (b, let (_, bndrs, _) = splitNodeParams rhs
                  in NodeShape (length (we_pats env)) (length (filter isId bndrs))
                               (length (we_size_params env)) (sizePositionsLocal bndrs))
            | (b, rhs) <- pairs ]
          env'   = env { we_nodes = foldl' (\m (b, s) -> extendVarEnv m b s) (we_nodes env) shapes }
          defs   = [ snd (localNode env env' b rhs) | (b, rhs) <- pairs ]
      in mempty { wo_defs = defs } `andOut` walkExpr env' body

    withNode env (b, shape) = env { we_nodes = extendVarEnv (we_nodes env) b shape }

    sizePositionsLocal bndrs =
      [ pos | (pos, tv) <- zip [0 :: Int ..] (filter isTyVar bndrs), isAnySizeKind (tyVarKind tv) ]
    ownSizeParamsLocal bndrs =
      [ tv | tv <- filter isTyVar bndrs, isAnySizeKind (tyVarKind tv) ]
    sizeGivensOfIdsLocal ids =
      [ ord | v <- ids, Just ord <- [splitSizeOrdPred_maybe (idType v)] ]

    isNodeRhs = isLocalNode

    -- A local node: its lifted parameters are the current parameters of the
    -- enclosing node, then its own. See Note [Totality of desugared Core].
    localNode :: WalkEnv -> WalkEnv -> Id -> CoreExpr -> (NodeShape, NodeDef)
    localNode outer scope b rhs =
      let (rhs_cos, bndrs, inner) = splitNodeParams rhs
          own     = filter isId bndrs
          own_szs = ownSizeParamsLocal bndrs
          shape   = NodeShape (length (we_pats outer)) (length own)
                              (length (we_size_params outer)) (sizePositionsLocal bndrs)
          env     = (forget (own ++ own_szs) scope)
                      { we_self        = b
                      , we_pats        = we_pats outer ++ map SizeVar own
                      , we_param_vars  = we_param_vars outer ++ own
                      , we_val_graph   = addValGraphParams non_pos own
                                           (forgetValGraph (own ++ own_szs) (we_val_graph outer))
                      , we_size_params = we_size_params outer ++ own_szs
                      , we_size_givens = sizeGivensOfIdsLocal own ++ we_size_givens outer }
      in (shape, NodeDef { nd_var = b, nd_body = inner, nd_env = env
                         , nd_extra = map BadCast rhs_cos
                         , nd_extra_assumed = case concatMap (cc_cast_assumed_trusted ctx) rhs_cos of
                             [] -> emptyTotalityAssumptions
                             ns -> trustedAssumptions ns
                         , nd_asserted_by = nd_asserted_by def
                         , nd_trusted_by  = nd_trusted_by def })

    walkAlt :: WalkEnv -> CoreExpr -> Id -> Alt Id -> WalkOut
    walkAlt env scrut b (Alt con fields rhs) = posOut `andOut` walkExpr env2 rhs
      where
        -- Strip any trailing native-index alias CoVar from dependent DataAlts
        -- so constructor pattern arity matches constructor application arity
        -- in SCT and aligns with dataConRepArgTys.
        ordinary_fields = case con of
          DataAlt dc
            | Just (ordinary, cv) <- splitNativeIndexedDataAlt dc fields
            , isCoVar cv -> ordinary
            | isNativeIndexDataAlt dc fields
            , (ordinary, [cv]) <- splitAt (dataConRepArity dc) fields
            , isCoVar cv -> ordinary
          _ -> fields
        val_fields = filter isId ordinary_fields
        -- Omit equality-evidence fields from SCT patterns and known-constructor
        -- maps so rebuilt GADT nodes with fresh equality evidence still match.
        -- See Note [Equality-evidence fields in size-change patterns] in GHC.Tc.Gen.Totality.Types.
        size_fields = filter (not . isEqualityEvidence . idType) val_fields
        posOut = case con of
          DataAlt dc ->
            let tc = dataConTyCon dc
            in if non_pos tc
                 then bad (NonPositiveType (tyConName tc))
                 else assumedTrusted (cc_assumed_trusted_deps ctx tc)
          _ -> mempty
        scrut_info = evalValSize env scrut
        env_clean = forget (b : fields) env
        env1 = aliasTo env b scrut env_clean
        -- See Note [Higher-order structural subterms and Acc] in GHC.Tc.Gen.Totality.Subterm and
        -- Note [Internal size summaries] in GHC.Tc.Gen.Totality.SizeSummary.
        env2 = case con of
          DataAlt dc ->
            let mb_root  = hoValRoot env scrut
                ho_fs    = hoRecFields (cc_fam_envs ctx) non_pos (cc_same_scc ctx) dc ordinary_fields
                ho_pairs = [ (f, fromMaybe f mb_root) | f <- ho_fs ]
                fo_pairs = case mb_root of
                  Just root ->
                    [ (x, root)
                    | x <- firstOrderRecFields (cc_fam_envs ctx) non_pos (cc_same_scc ctx) dc ordinary_fields
                    ]
                  Nothing -> []
                vg_alt = extendValGraphDataAlt non_pos b scrut_info dc fields (we_val_graph env_clean)
                env_ho = env1
                  { we_ho_funs     = extendVarEnvList (we_ho_funs env1) ho_pairs
                  , we_ho_vals     = extendVarEnvList (we_ho_vals env1) fo_pairs
                  , we_val_graph   = vg_alt
                  , we_size_givens = sizeGivensOfIdsLocal val_fields ++ we_size_givens env1
                  }
            in case scrutVar env scrut of
                 Just v | not (isCoinductiveTyCon (dataConTyCon dc)) -> refine dc size_fields v env_ho
                 _ -> env_ho
          _ -> env1

    scrutVar env e = case stripCastsAndTypeArgs e of
      Var v -> Just (resolve env v)
      _     -> Nothing

    resolve env v = maybe v (resolve env) (lookupVarEnv (we_aliases env) v)

    -- Replace the pattern variable v by the constructor pattern of the
    -- alternative, and record v as a known constructor application.
    refine dc fields v env =
      env { we_pats  = map (replacePat v (SizeCon dc [] (map SizeVar fields))) (we_pats env)
          , we_known = extendVarEnv (we_known env) v (dc, fields) }

    replacePat v new pat = case pat of
      SizeVar u | u == v    -> new
                | otherwise -> pat
      SizeCon dc ts ps      -> SizeCon dc ts (map (replacePat v new) ps)

    aliasTo env_before b e env_after =
      let e_info   = evalValSize env_before e
          env_vg   = env_after { we_val_graph = bindVarSizeInfo non_pos b e_info (we_val_graph env_after) }
      in case stripCasts e of
        Var v | v /= b -> env_vg { we_aliases = extendVarEnv (we_aliases env_vg) b (resolve env_before v) }
        _ | Just root <- hoPartialFunRoot env_before e b
          -> env_vg { we_ho_funs = extendVarEnv (we_ho_funs env_vg) b root }
        _ | Var v <- stripCastsAndTypeArgs e
          , v /= b
          , not (isFunLikeType (cc_fam_envs ctx) (idType b))
          -> env_vg { we_aliases = extendVarEnv (we_aliases env_vg) b (resolve env_before v) }
        _ | Just root <- hoValRoot env_before e
          , not (isFunLikeType (cc_fam_envs ctx) (idType b))
          -> env_vg { we_ho_vals = extendVarEnv (we_ho_vals env_vg) b root }
        _ -> env_vg

    forget vs env =
      let tvs = filter isTyVar vs
          tv_set = mkVarSet tvs
          givens'
            | null tvs  = we_size_givens env
            | otherwise =
                [ g | g@(_, l, r) <- we_size_givens env
                    , not (tyCoVarsOfType l `intersectsVarSet` tv_set)
                    , not (tyCoVarsOfType r `intersectsVarSet` tv_set) ]
      in env
        { we_bound       = extendVarSetList (we_bound env) vs
        , we_aliases     = delVarEnvList (we_aliases env) vs
        , we_dict_exprs  = delVarEnvList (we_dict_exprs env) vs
        , we_known       = delVarEnvList (we_known env) vs
        , we_ho_funs     = delVarEnvList (we_ho_funs env) vs
        , we_ho_vals     = delVarEnvList (we_ho_vals env) vs
        , we_val_graph   = forgetValGraph vs (we_val_graph env)
        , we_nodes       = delVarEnvList (we_nodes env) vs
        , we_size_givens = givens' }

    -- Look up a local higher-order recursive field (or partial application
    -- thereof). Never consults 'we_ho_vals'.
    -- See Note [Higher-order structural subterms and Acc] in GHC.Tc.Gen.Totality.Subterm.
    hoFunRoot env f
      | not (isExternalName (idName f))
      , isNothing (nodeShape env f)
      = lookupVarEnv (we_ho_funs env) (resolve env f)
      | otherwise = Nothing

    -- Originating field of a partial application of a 'we_ho_funs' variable
    -- whose bound result still has a function type.
    hoPartialFunRoot env e b = case collectArgs (stripCasts e) of
      (Var f, args)
        | not (null args)
        , Just root <- hoFunRoot env f
        , not (any isValArg args) || isFunLikeType (cc_fam_envs ctx) (idType b)
        -> Just root
      _ -> Nothing

    -- Originating field of an expression that evaluates to a non-function
    -- strict structural subterm value.
    -- See Note [Erased type applications in structural subterms].
    hoValRoot env e = case stripCastsAndTypeArgs e of
      Var x -> lookupVarEnv (we_ho_vals env) (resolve env x)
      _ -> case collectArgs (stripCasts e) of
        (Var f, args)
          | any isValArg args
          , Just root <- hoFunRoot env f
          , not (isFunLikeType (cc_fam_envs ctx) (exprType e))
          -> Just root
        _ -> Nothing

    patArg (SizeVar v)        = ArgVar v
    patArg (SizeCon dc ts ps) = ArgCon dc ts (map patArg ps)

    -- The size of an argument, as far as a pattern can describe it.
    -- See Note [Equality-evidence fields in size-change patterns] in GHC.Tc.Gen.Totality.Types
    -- and Note [Erased type applications in structural subterms].
    sizeArgOf :: WalkEnv -> CoreExpr -> SizeArg
    sizeArgOf env e = case collectArgs (stripCasts e) of
      (Var f, args)
        | Just dc <- dataConOf f
        -> ArgCon dc [] (map (sizeArgOf env) (filter isSizeValArg args))
      _ | Var x <- stripCastsAndTypeArgs e ->
        let x' = resolve env x
        in case lookupVarEnv (we_ho_vals env) x' of
             Just root -> ArgApp root
             Nothing   -> case lookupVarEnv (we_known env) x' of
               Just (dc, fs) -> ArgCon dc [] (map (sizeArgOf env . Var) fs)
               Nothing       -> ArgVar x'
      (Var f, args)
        | any isValArg args
        , Just root <- hoFunRoot env f
        , not (isFunLikeType (cc_fam_envs ctx) (exprType e))
        -> ArgApp root
      _ -> ArgOther

    isSizeValArg :: CoreExpr -> Bool
    isSizeValArg arg
      | not (isValArg arg) = False
      | Coercion _ <- arg  = False
      | otherwise          = not (isEqualityEvidence (exprType arg))

{- Note [Erased type applications in structural subterms]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
An inductive constructor field can have a rank-N polymorphic type with no
value arguments, such as:

  Node :: (forall a. Tree a) -> Tree w
  VNode :: (forall (a :: N) -> VisTree a) -> VisTree w

After type erasure, applying a pattern-bound field @k@ only to type arguments
(@App (Var k) (Type ty)@) denotes the exact same runtime value @k@.

Therefore 'stripCastsAndTypeArgs' peels only casts, ticks, and 'Type'
arguments (never value or coercion arguments). Using it in 'sizeArgOf',
'scrutVar', 'hoValRoot', and non-function 'aliasTo' bindings (and preserving
'varSizeInfo' for type-only applications in 'evalAppHead' in
GHC.Tc.Gen.Totality.SizeSummary) lets SCT recognize @k \@Z@, @k Z@, nested
matches on @k \@Z@, and local aliases @let y = k \@Z@ as strict structural
subterms of @Node k@.

Soundness invariants preserved:
  * Any coercion stripped by 'stripCastsAndTypeArgs' is still checked by
    'walkExpr' via 'castOut' before reaching size extraction.
  * Value and coercion arguments are never stripped, so polymorphic function
    fields such as @WrapId :: (forall a. a -> a) -> WrapId@ applied to a value
    argument (@f \@WrapId w@) still fall through to 'ArgOther'.
  * In 'aliasTo', 'hoPartialFunRoot' runs before the type-only variable branch
    and the type-only branch requires @not (isFunLikeType (idType b))@, so
    partial applications of higher-order recursive fields remain in
    'we_ho_funs'.
  * Coinductive datatypes are never refined into 'we_pats', 'we_ho_vals', or
    'ValSizeGraph', so recursion over coinductive polymorphic fields stays
    rejected.
-}
