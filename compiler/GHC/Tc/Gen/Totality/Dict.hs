{-# LANGUAGE PatternSynonyms #-}
-- | Per-method dictionary totality footprints, local dictionary-function
-- summaries, and local instance/default-method de-virtualization.
module GHC.Tc.Gen.Totality.Dict
  ( collectDictParams
  , dictSlotsOf
  , paramClassOf
  , matchDictArg
  , exprDictUsage
  , dictUsageMapToFootprint
  , computeModuleDictFootprints
  , extractLocalScWrapper
  , buildLocalDFunSummary
  , defaultMethodSelections
  , dfunPositivityReason
  , extractLocalDFun
  , extractLocalDefault
  , acyclicDictEnv
  , keepUnusedArgs
  , matchLocalDFun
  , resolveLocalDictExpr
  , resolveLocalDictOps
  ) where

import GHC.Prelude

import GHC.Builtin.KnownKeys (withDictClassKey)
import GHC.Builtin.WiredIn.Size (isAnySizeKind, splitSizeOrdPred_maybe)
import GHC.Core (Alt (..), AltCon (..), Bind (..), CoreArg, CoreExpr, Expr (..), collectArgs, isValArg, mkApps, mkLams)
import GHC.Core.Class (Class, classAllSelIds, classKey, classSCTheta, classTyCon)
import GHC.Core.FVs (exprFreeIds, exprFreeVars, exprSomeFreeVarsList)
import GHC.Core.Make (mkWildValBinder)
import GHC.Core.Multiplicity (pattern ManyTy)
import GHC.Core.Positivity (DeclPositivity (..))
import GHC.Core.Predicate (getClassPredTys_maybe, isDictTy)
import GHC.Core.TyCo.Rep (Coercion, Type (..))
import GHC.Core.TyCon (TyCon, isNewTyCon, tyConName, tyConSingleDataCon_maybe)
import GHC.Core.Type (coreFullView)
import GHC.Core.Utils (exprType)
import GHC.Data.Graph.Directed (Node (..), SCC (..), flattenSCC, stronglyConnCompFromEdgedVerticesUniq)
import GHC.Tc.Gen.SizeChange (SizePat (..))
import GHC.Tc.Gen.Totality.SizeSummary (initValSizeGraph)
import GHC.Tc.Gen.Totality.Types
import GHC.Tc.Gen.Totality.Walk
  ( NodeDef (..), WalkEnv (..), WalkOut (..), resolveBestReason, walkNode, walkNodeWithUsage )
import GHC.Types.Id (Id, idName, idType, isClassOpId_maybe, isDFunId)
import GHC.Types.Name (Name, getOccName, isDefaultMethodOcc, isExternalName, nameModule_maybe)
import GHC.Types.Name.Env (NameEnv, emptyNameEnv, extendNameEnvList, lookupNameEnv, mkNameEnv)
import GHC.Types.Name.Set (elemNameSet, emptyNameSet, extendNameSet, mkNameSet)
import GHC.Types.Totality
  ( DFunFieldTotality (..), DictParamFootprint, DictUsage (..), SizeSummary
  , TotalityInfo (..), TotalityProvenance (..), TotalityVerdict (..)
  , emptyTotalityAssumptions, filterTotalityAssumptions
  , isEmptyTotalityAssumptions, lookupDictUsage, maxDictUsageDepth
  , mergeDictUsage, mergeTotalityAssumptions, nestPathUsage
  , terminatingAssumptions, totalityDictFootprint, trustedAssumptions )
import GHC.Types.Var (isId, isNonCoVarId, isTyVar, tyVarKind, varType)
import GHC.Types.Var.Env (VarEnv, delVarEnv, delVarEnvList, emptyVarEnv, extendVarEnv, lookupVarEnv, mkVarEnv)
import GHC.Types.Var.Set (delVarSet, delVarSetList, elemVarSet, extendVarSet, mkVarSet, unitVarSet)
import GHC.Unit.Module (Module)
import GHC.Utils.Misc (equalLength)

import qualified Data.IntMap.Strict as IntMap
import qualified Data.List as List
import Data.Maybe (isJust, listToMaybe)

{- Note [Per-method dictionary totality footprints]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A polymorphic function that takes a class dictionary parameter often projects
only a subset of the dictionary's methods (for example, @fromIntegral@ projects
only @toInteger@ from @Integral@ and @fromInteger@ from @Num@; @subtract@
projects only @(-)@ from @Num@). Passing a dictionary whose other methods are
partial or unverified must not taint callers that never invoke those methods.

1. Function footprints ('DictParamFootprint').
   In topological SCC order, 'computeModuleDictFootprints' walks the Core body
   of each top-level binding and records, for each class-dictionary value
   parameter slot, a conservative 'DictUsage':
     * A direct class selector application @sel d args@ records the projected
       field index (in 'classAllSelIds' order). Nested superclass projections
       (inline or via non-recursive @let@ bindings) extend the projection path
       up to 'maxDictUsageDepth'.
     * A call to an earlier local or imported rule-free function with a known
       footprint composes the callee's slot usage onto the argument's path
       (after verifying the class matches).
     * Calls between members of the same SCC propagate usage through a bounded
       least fixpoint.
     * Any other occurrence of the dictionary (returning it, storing it in a
       constructor, scrutinising it in a @case@, casting it, or passing it to a
       lambda, unknown function, or rule head) collapses its usage to
       'DictWhole'.
   Slots with 'DictWhole' are omitted from 'DictParamFootprint'; unused
   dictionary slots are recorded explicitly as @DictFields []@.

2. Dictionary-function summaries ('TotalityDFunInfo').
   Immediately after classifying each SCC, 'buildLocalDFunSummary' builds a
   'LocalDFunSummary' for every local dictionary function in that SCC:
     * The DFun's own verdict records DFun-level failures (recursion,
       non-positivity, rewrite rules, missing cases, or plugin refutation), so
       even an unused dictionary parameter still rejects an invalid DFun.
     * Each field records its own verdict and how it uses the DFun's own
       context-dictionary parameters ('DFunField').
     * A superclass field backed by a parameter projection records
       'DFunParamField', and a superclass field backed by a known DFun
       application records 'DFunSuperField' with composed per-field summaries
       (omitted when the superclass is already unconditionally total with no
       context parameters).

3. Call-site checking ('walkDictArg').
   When 'walkHead' visits a direct class selector or a rule-free call to a
   verified-total (or @TERMINATING@-assumed) function with no head cast, it
   checks each dictionary argument against its required 'DictUsage'. If the
   argument resolves (through acyclic evidence bindings, local dictionary lets,
   and superclass selectors, without stripping casts) to a checked local or
   imported DFun, only the required fields and their transitive context-dict
   requirements are checked. Any non-DFun argument, unchecked DFun, rule head,
   cast, or escaping usage falls back conservatively to the full 'walkExpr'.
-}

-- | Collect outer value-level lambda parameters (including dictionaries and
-- coercions, excluding type binders) without stripping outer casts.
collectDictParams :: CoreExpr -> ([Id], CoreExpr)
collectDictParams rhs = case stripTicksOnly rhs of
  Lam b body ->
    let (params, rest) = collectDictParams body
    in (if isId b then b : params else params, rest)
  body -> ([], body)

-- | Extract the class dictionary parameter slots from a Core value parameter list.
dictSlotsOf :: [Id] -> [(Int, Id, Class)]
dictSlotsOf params =
  [ (i, p, cls)
  | (i, p) <- zip [0 :: Int ..] params
  , isNonCoVarId p
  , Just (cls, _) <- [getClassPredTys_maybe (idType p)]
  , classKey cls /= withDictClassKey
  ]

-- | Look up the class expected at zero-based Core value-argument slot @target@
-- of a function type (matching 'filter isId' and 'filter isValArg').
paramClassOf :: Type -> Int -> Maybe Class
paramClassOf ty0 target = go 0 ty0
  where
    go !idx ty = case coreFullView ty of
      ForAllTy _ _ res -> go idx res
      FunTy { ft_arg = arg, ft_res = res }
        | idx == target -> check_cls arg
        | otherwise     -> go (idx + 1) res
      DepFunTy _ bndr res
        | idx == target -> check_cls (varType bndr)
        | otherwise     -> go (idx + 1) res
      DepDictTy d res
        | idx == target -> check_cls (varType d)
        | otherwise     -> go (idx + 1) res
      _ -> Nothing

    check_cls arg = case getClassPredTys_maybe arg of
      Just (cls, _) | classKey cls /= withDictClassKey -> Just cls
      _                                                -> Nothing

-- | Match an expression that is a tracked dictionary parameter or a bounded
-- chain of rule-free superclass projections applied to one (without stripping
-- casts).
matchDictArg
  :: (Id -> Bool)
  -> VarEnv (Int, [Int], Class)
  -> CoreExpr
  -> Maybe (Int, [Int], Class)
matchDictArg is_rule_head env expr = case stripTicksOnly expr of
  Var x -> lookupVarEnv env x
  e@App {}
    | (fun, args) <- collectArgs e
    , Var sel <- stripTicksOnly fun
    , Just cls <- isClassOpId_maybe sel
    , classKey cls /= withDictClassKey
    , not (is_rule_head sel)
    , Just sel_idx <- List.elemIndex sel (classAllSelIds cls)
    , [inner_d] <- filter isValArg args
    , Just (slot, path, d_cls) <- matchDictArg is_rule_head env inner_d
    , cls == d_cls
    , length path < maxDictUsageDepth
    , Just (res_cls, _) <- getClassPredTys_maybe (exprType e)
    , classKey res_cls /= withDictClassKey
    -> Just (slot, path ++ [sel_idx], res_cls)
  _ -> Nothing

-- | Walk a Core expression to collect direct dictionary usages on tracked
-- parameter slots and same-SCC forwarding edges.
-- See Note [Per-method dictionary totality footprints].
exprDictUsage
  :: (Id -> Bool)
  -> (Id -> Maybe DictParamFootprint)
  -> NameEnv (Int, [(Int, Class)])
  -> VarEnv (Int, [Int], Class)
  -> IntMap.IntMap DictUsage
  -> CoreExpr
  -> (IntMap.IntMap DictUsage, [(Int, [Int], Int, Int)])
exprDictUsage is_rule_head lookup_fp scc_targets env0 init_usage expr0 =
  go env0 (init_usage, []) expr0
  where
    addUsage slot u (um, es) =
      (IntMap.insertWith mergeDictUsage slot u um, es)

    addEdge edge (um, es) = (um, edge : es)

    go :: VarEnv (Int, [Int], Class)
       -> (IntMap.IntMap DictUsage, [(Int, [Int], Int, Int)])
       -> CoreExpr
       -> (IntMap.IntMap DictUsage, [(Int, [Int], Int, Int)])
    go env acc expr = case expr of
      Lit _      -> acc
      Type _     -> acc
      Coercion _ -> acc
      Var x
        | Just (slot, path, _) <- lookupVarEnv env x
        -> addUsage slot (nestPathUsage path DictWhole) acc
        | otherwise -> acc
      Tick _ e   -> go env acc e
      Cast e _   -> go env acc e
      Pack _ _ e -> go env acc e
      Lam b body -> go (delVarEnv env b) acc body
      Unpack tv x pkg body ->
        let acc1 = go env acc pkg
        in go (delVarEnvList env [tv, x]) acc1 body
      Case scrut b _ alts ->
        let acc1 = go env acc scrut
            goAlt a (Alt _ bs rhs) = go (delVarEnvList env (b : bs)) a rhs
        in foldl' goAlt acc1 alts
      Let (NonRec b r) body -> bindArg env acc b r body
      Let (Rec prs) body ->
        let env' = delVarEnvList env (map fst prs)
            acc1 = foldl' (\a (_, r) -> go env' a r) acc prs
        in go env' acc1 body
      App {} ->
        let (fun, args) = collectArgs expr
            val_args    = filter isValArg args
        in case stripTicksOnly fun of
             Var sel
               | Just cls <- isClassOpId_maybe sel
               , classKey cls /= withDictClassKey
               , not (is_rule_head sel)
               , Just sel_idx <- List.elemIndex sel (classAllSelIds cls)
               , d_arg : rest <- val_args
               , Just (slot, path, d_cls) <- matchDictArg is_rule_head env d_arg
               , cls == d_cls ->
                   let acc1 = addUsage slot (nestPathUsage (path ++ [sel_idx]) DictWhole) acc
                   in foldl' (go env) acc1 rest
             Var g
               | not (is_rule_head g)
               , Just (dst_idx, dst_slots) <- lookupNameEnv scc_targets (idName g) ->
                   foldl' (stepSccArg env dst_idx dst_slots) acc (zip [0 :: Int ..] val_args)
               | not (is_rule_head g)
               , Just fp_g <- lookup_fp g ->
                   foldl' (stepKnownArg env g fp_g) acc (zip [0 :: Int ..] val_args)
             Lam b inner
               | arg : rest <- args ->
                   bindArg env acc b arg (mkApps inner rest)
             _ ->
               let acc1 = go env acc fun
               in foldl' (go env) acc1 args

    bindArg env acc b r body
      | isId b
      , isValArg r
      , Just info <- matchDictArg is_rule_head env r =
          go (extendVarEnv env b info) acc body
      | otherwise =
          let acc1 = go env acc r
          in go (delVarEnv env b) acc1 body

    stepSccArg env dst_idx dst_slots acc (j, arg_j)
      | Just (slot, path, d_cls) <- matchDictArg is_rule_head env arg_j
      , Just dst_cls <- lookup j dst_slots
      , d_cls == dst_cls =
          addEdge (slot, path, dst_idx, j) acc
      | otherwise = go env acc arg_j

    stepKnownArg env g fp_g acc (j, arg_j) =
      let u_j = lookupDictUsage fp_g j
      in case matchDictArg is_rule_head env arg_j of
           Just (slot, path, d_cls)
             | u_j /= DictWhole
             , paramClassOf (idType g) j == Just d_cls ->
                 addUsage slot (nestPathUsage path u_j) acc
           _ -> go env acc arg_j

-- | Convert a slot-usage map into a canonical 'DictParamFootprint' (omitting
-- 'DictWhole' entries).
dictUsageMapToFootprint :: IntMap.IntMap DictUsage -> DictParamFootprint
dictUsageMapToFootprint mp =
  [ (slot, u) | (slot, u) <- IntMap.toAscList mp, u /= DictWhole ]

-- | Compute per-parameter dictionary footprints for all top-level bindings in
-- topological SCC order.
-- See Note [Per-method dictionary totality footprints].
computeModuleDictFootprints
  :: Module
  -> (Id -> Bool)
  -> (Name -> Bool)
  -> (Id -> TotalityInfo)
  -> [SCC (TopBinding, BindingCore)]
  -> NameEnv DictParamFootprint
computeModuleDictFootprints this_mod is_rule_head is_source_imp imported_totality =
  foldl' addScc emptyNameEnv
  where
    addScc acc scc =
      let lookup_fp v
            | is_rule_head v = Nothing
            | Just fp <- lookupNameEnv acc (idName v) = Just fp
            | isExternalName (idName v)
            , nameModule_maybe (idName v) /= Just this_mod
            , not (is_source_imp (idName v))
            , let info = imported_totality v
            , isTotalOrAssumingInfo info
            , let fp = totalityDictFootprint info
            , not (null fp)
            = Just fp
            | otherwise = Nothing

          raw_binds = dedupByName emptyNameSet
            [ (b, rhs)
            | (_, bc) <- flattenSCC scc
            , (b, rhs) <- bc_pairs bc
            , not (isDFunId b)
            , not (is_rule_head b)
            ]

          analyzed =
            [ (idx, b, rhs, params, body, dictSlotsOf params)
            | (idx, (b, rhs)) <- zip [0 :: Int ..] raw_binds
            , let (params, body) = collectDictParams rhs
            ]

          scc_targets = mkNameEnv
            [ (idName b, (idx, [ (i, cls) | (i, _, cls) <- dslots ]))
            | (idx, b, _, _, _, dslots) <- analyzed
            , not (null dslots)
            ]

          (init_state, all_edges, alias_fps) = foldl' collectMember (IntMap.empty, [], []) analyzed

          collectMember (st, es, aliases) (idx, b, rhs, params, body, dslots)
            | null dslots =
                case matchTrivialAlias lookup_fp b params rhs of
                  Just fp -> (st, es, (idName b, fp) : aliases)
                  Nothing -> (st, es, aliases)
            | otherwise =
                let env0 = mkVarEnv [ (p, (i, [], cls)) | (i, p, cls) <- dslots ]
                    um0  = IntMap.fromList [ (i, DictFields []) | (i, _, _) <- dslots ]
                    (um1, local_edges) = exprDictUsage is_rule_head lookup_fp scc_targets env0 um0 body
                    tagged_edges = [ (idx, s, p, d, ds) | (s, p, d, ds) <- local_edges ]
                in (IntMap.insert idx um1 st, tagged_edges ++ es, aliases)

          solved = runFixpoint 256 init_state all_edges
          new_fps = case solved of
            Nothing -> alias_fps
            Just final_state ->
              alias_fps ++
              [ (idName b, fp)
              | (idx, b, _, _, _, dslots) <- analyzed
              , not (null dslots)
              , Just um <- [IntMap.lookup idx final_state]
              , let fp = dictUsageMapToFootprint um
              , not (null fp)
              ]
      in extendNameEnvList acc new_fps

    dedupByName _ [] = []
    dedupByName seen (p@(b, _) : rest)
      | idName b `elemNameSet` seen = dedupByName seen rest
      | otherwise                   = p : dedupByName (extendNameSet seen (idName b)) rest

    matchTrivialAlias lookup_fp b params rhs
      | null params
      , (fun, args) <- collectArgs (stripTicksOnly rhs)
      , Var g <- stripTicksOnly fun
      , not (any isValArg args)
      , not (is_rule_head g)
      , Just fp_g <- lookup_fp g
      , all (\(slot, _) -> paramClassOf (idType b) slot == paramClassOf (idType g) slot) fp_g
      = Just fp_g
      | otherwise = Nothing

    runFixpoint :: Int
                -> IntMap.IntMap (IntMap.IntMap DictUsage)
                -> [(Int, Int, [Int], Int, Int)]
                -> Maybe (IntMap.IntMap (IntMap.IntMap DictUsage))
    runFixpoint 0 _ _ = Nothing
    runFixpoint fuel state edges =
      let (changed, state') = foldl' stepEdge (False, state) edges
      in if changed
           then runFixpoint (fuel - 1) state' edges
           else Just state'

    stepEdge (changed, state) (src_idx, src_slot, path, dst_idx, dst_slot) =
      let dst_u  = maybe DictWhole (IntMap.findWithDefault DictWhole dst_slot) (IntMap.lookup dst_idx state)
          pushed = nestPathUsage path dst_u
          src_um = IntMap.findWithDefault IntMap.empty src_idx state
          old_u  = IntMap.findWithDefault DictWhole src_slot src_um
          new_u  = mergeDictUsage old_u pushed
      in if new_u == old_u
           then (changed, state)
           else (True, IntMap.insert src_idx (IntMap.insert src_slot new_u src_um) state)

-- | Extract a local non-recursive superclass helper ($cp...) whose body has no
-- unsafe outer coercions.
extractLocalScWrapper :: (Coercion -> Bool) -> Id -> CoreExpr -> Maybe LocalScWrapper
extractLocalScWrapper is_bad_co b rhs
  | Just _ <- getClassPredTys_maybe (dfunHead (idType b))
  , let (rhs_cos, bndrs, body) = splitNodeRhs rhs
  , not (any is_bad_co rhs_cos)
  = Just (LocalScWrapper bndrs body rhs_cos)
  | otherwise = Nothing

-- | Build per-field verdicts, parameter footprints, and superclass summaries
-- for a local dictionary function immediately after its SCC is classified.
-- See Note [Totality of class instances and methods] and
-- Note [Per-method dictionary totality footprints].
buildLocalDFunSummary
  :: ClassifyCtx
  -> NameEnv TotalityStatus
  -> NameEnv LocalDFunSummary
  -> NameEnv SizeSummary
  -> LocalDFun
  -> TotalityStatus
  -> LocalDFunSummary
buildLocalDFunSummary ctx status_env dfun_summaries size_summaries ldf status
  | Just worst <- statusReason status
  , Just r <- if isDFunOwnFailure worst then Just worst else cc_dfun_reason ctx dfun =
      let v = verdictOf status
          n = length (ldf_fields ldf)
      in LocalDFunSummary
           { lds_info          = TotalityDFunInfo v (replicate n (DFunField v []))
           , lds_own_reason    = Just r
           , lds_field_reasons = replicate n (Just r)
           }
  | otherwise =
      let own_v = case status of
            Total (PluginTotalityProv ps) -> VerdictTotal (PluginTotalityProv ps)
            Productive p                  -> VerdictProductive p
            _ | idName dfun `elemNameSet` cc_trusted ctx ->
                  VerdictTotalAssuming (filterTotalityAssumptions isExternalName (trustedAssumptions [idName dfun]))
              | idName dfun `elemNameSet` cc_asserted ctx ->
                  VerdictTotalAssuming (filterTotalityAssumptions isExternalName (terminatingAssumptions [idName dfun]))
            _ -> VerdictTotal CoreTotalityProv
          (fld_infos, fld_reasons) = unzip
            [ buildOneField idx field
            | (idx, field) <- zip [0 :: Int ..] (ldf_fields ldf)
            ]
      in LocalDFunSummary
           { lds_info          = TotalityDFunInfo own_v fld_infos
           , lds_own_reason    = Nothing
           , lds_field_reasons = fld_reasons
           }
  where
    dfun       = ldf_id ldf
    own_ids    = filter isId (ldf_bndrs ldf)
    dslots     = dictSlotsOf own_ids
    dict_env   = mkVarEnv [ (p, (i, [], cls)) | (i, p, cls) <- dslots ]
    init_um    = IntMap.fromList [ (i, DictFields []) | (i, _, _) <- dslots ]
    n_sc       = length (classSCTheta (ldf_cls ldf))
    is_bad_co  = isJust . cc_cast_reason ctx
    is_rule v  = idName v `elemNameSet` cc_rule_heads ctx || cc_rewritten ctx v

    lookup_fp v
      | is_rule v = Nothing
      | Just fp <- lookupNameEnv (cc_dict_footprints ctx) (idName v)
      , Just st <- lookupNameEnv status_env (idName v)
      , isTotalOrAssumingStatus st = Just fp
      | isExternalName (idName v)
      , nameModule_maybe (idName v) /= Just (cc_this_mod ctx)
      , not (cc_source_import ctx (idName v))
      , let info = cc_imported_totality ctx v
      , isTotalOrAssumingInfo info
      , let fp = totalityDictFootprint info
      , not (null fp) = Just fp
      | otherwise = Nothing

    isDFunOwnFailure r = case r of
      MissingCases {}      -> True
      NonPositiveType {}   -> True
      LargeProjection      -> True
      EscapingRecursion {} -> True
      NoDecrease {}        -> True
      TooManyGraphs        -> True
      RuleHead             -> True
      UnsupportedBinding   -> True
      PluginRefuted {}     -> True
      _                    -> False

    mkFieldNode expr = NodeDef
      { nd_var   = dfun
      , nd_body  = expr
      , nd_env   = WalkEnv
          { we_self       = dfun
          , we_pats       = map SizeVar own_ids
          , we_aliases    = emptyVarEnv
          , we_dict_exprs = emptyVarEnv
          , we_known      = emptyVarEnv
          , we_ho_funs    = emptyVarEnv
          , we_ho_vals    = emptyVarEnv
          , we_param_vars = own_ids
          , we_val_graph  = initValSizeGraph (cc_non_pos ctx) own_ids
          , we_nodes      = emptyVarEnv
          , we_checked    = True
          , we_allow_type_error = False
          , we_bound      = mkVarSet own_ids
          , we_size_params = [ tv | tv <- filter isTyVar (ldf_bndrs ldf), isAnySizeKind (tyVarKind tv) ]
          , we_size_givens = [ ord | v <- own_ids, Just ord <- [splitSizeOrdPred_maybe (idType v)] ]
          }
      , nd_extra       = []
      , nd_extra_assumed = emptyTotalityAssumptions
      , nd_asserted_by = Nothing
      , nd_trusted_by  = Nothing
      }

    outToStatus expr out
      | idName dfun `elemNameSet` cc_trusted ctx
      , not (idName dfun `elemNameSet` cc_declared_partial ctx)
      = (TotalAssuming (mergeTotalityAssumptions (trustedAssumptions [idName dfun]) (wo_assumed out)), Nothing)
      | not (null (wo_defs out)) = (status, statusReason status)
      | Just r <- resolveBestReason ctx (wo_bad out) = case status of
          Total _      -> (status, Nothing)
          Productive _ -> (status, Nothing)
          _ ->
            let st | isUnconditionalBottomExpr False expr = NotTotal r
                   | otherwise                            = UnknownTotality r
            in (st, Just r)
      | otherwise = case nubSortNames (wo_boot out) of
          bs@(_ : _) -> (TotalPendingBoot (wo_prov out) (wo_assumed out) bs, Just (CallsSourceImport (head bs)))
          [] ->
            if isEmptyTotalityAssumptions (wo_assumed out)
              then if wo_productive out
                      && isJust (resultCoinductiveTyCon (cc_fam_envs ctx) (exprType expr))
                     then (Productive (wo_prov out), Nothing)
                     else (Total (wo_prov out), Nothing)
              else (TotalAssuming (wo_assumed out), Nothing)

    evalFieldExpr field =
      outToStatus field (walkNode ctx status_env dfun_summaries size_summaries emptyNameEnv (mkFieldNode field))

    evalFieldExprUsage u expr =
      fst (outToStatus expr (walkNodeWithUsage ctx status_env dfun_summaries size_summaries emptyNameEnv (Just u) (mkFieldNode expr)))

    fieldFootprint field
      | null dslots = []
      | otherwise   =
          let (um, _) = exprDictUsage is_rule lookup_fp emptyNameEnv dict_env init_um field
          in dictUsageMapToFootprint um

    buildOneField idx field =
      let (st, mb_r) = evalFieldExpr field
          ver        = verdictOf st
          fp         = fieldFootprint field
          info
            | idx < n_sc = buildSuperField ver fp field
            | otherwise  = DFunField ver fp
      in (info, mb_r)

    resolveSuperExpr :: Int -> CoreExpr -> Maybe CoreExpr
    resolveSuperExpr 0 e = Just e
    resolveSuperExpr fuel e = do
      inner <- stripSafeCasts is_bad_co e
      case collectArgs inner of
        (Var v, args)
          | Just rhs <- lookupVarEnv (cc_ev_env ctx) v ->
              resolveSuperExpr (fuel - 1) (mkApps rhs args)
          | Just lsw <- lookupNameEnv (cc_local_sc_wrappers ctx) (idName v)
          , not (is_rule v)
          , equalLength (lsw_bndrs lsw) args
          , Just body' <- substCoreAndCheckCos is_bad_co (zip (lsw_bndrs lsw) args) (lsw_cos lsw) (lsw_body lsw) ->
              resolveSuperExpr (fuel - 1) body'
        _ -> Just inner

    lookupKnownDFunInfo :: Id -> Maybe (TotalityVerdict, [DFunFieldTotality])
    lookupKnownDFunInfo v
      | is_rule v = Nothing
      | Just lds <- lookupNameEnv dfun_summaries (idName v)
      , TotalityDFunInfo sub_own sub_fs <- lds_info lds
      = Just (sub_own, sub_fs)
      | isDFunId v
      , isExternalName (idName v)
      , nameModule_maybe (idName v) /= Just (cc_this_mod ctx)
      , not (cc_source_import ctx (idName v))
      , TotalityDFunInfo sub_own sub_fs <- cc_imported_totality ctx v
      = Just (sub_own, sub_fs)
      | otherwise = Nothing

    buildSuperField :: TotalityVerdict -> DictParamFootprint -> CoreExpr -> DFunFieldTotality
    buildSuperField whole_v whole_fp field =
      case resolveSuperExpr 8 field of
        Just resolved
          | VerdictTotal CoreTotalityProv <- whole_v
          , Just (slot, path, _) <- matchDictArg is_rule dict_env resolved
          -> DFunParamField slot path
          | (Var sub_df, sub_args) <- collectArgs (stripTicksOnly resolved)
          , Just (res_cls, _) <- getClassPredTys_maybe (exprType resolved)
          , Just (df_cls, _)  <- getClassPredTys_maybe (dfunHead (idType sub_df))
          , res_cls == df_cls
          , Just (sub_own, sub_fs) <- lookupKnownDFunInfo sub_df
          -> if whole_v == VerdictTotal CoreTotalityProv && null dslots
               then DFunField whole_v whole_fp
               else let sub_val_args = filter isValArg sub_args
                        composed = map (composeSubField 1 sub_own sub_val_args) sub_fs
                    in DFunSuperField whole_v composed whole_fp
        _ -> DFunField whole_v whole_fp

    composeSubField :: Int -> TotalityVerdict -> [CoreExpr] -> DFunFieldTotality -> DFunFieldTotality
    composeSubField _ sub_own sub_val_args (DFunParamField sub_slot sub_path) =
      case listToMaybe (drop sub_slot sub_val_args) of
        Just arg
          | sub_own == VerdictTotal CoreTotalityProv
          , Just (slot, path, _) <- matchDictArg is_rule dict_env arg
          , length path + length sub_path <= maxDictUsageDepth
          -> DFunParamField slot (path ++ sub_path)
          | otherwise ->
              let u = nestPathUsage sub_path DictWhole
                  usage_at j = if j == sub_slot then u else DictFields []
                  (v', fp') = evalSubArgs sub_own (VerdictTotal CoreTotalityProv) usage_at sub_val_args
              in DFunField v' fp'
        Nothing -> DFunField sub_own []
    composeSubField _ sub_own sub_val_args (DFunField sv sfp) =
      let (v', fp') = evalSubArgs sub_own sv (lookupDictUsage sfp) sub_val_args
      in DFunField v' fp'
    composeSubField depth sub_own sub_val_args (DFunSuperField sv sfs sfp) =
      let (v', fp') = evalSubArgs sub_own sv (lookupDictUsage sfp) sub_val_args
      in if depth >= maxDictUsageDepth - 1 || (v' == VerdictTotal CoreTotalityProv && null dslots)
           then DFunField v' fp'
           else DFunSuperField v' (map (composeSubField (depth + 1) sub_own sub_val_args) sfs) fp'

    evalSubArgs
      :: TotalityVerdict
      -> TotalityVerdict
      -> (Int -> DictUsage)
      -> [CoreExpr]
      -> (TotalityVerdict, DictParamFootprint)
    evalSubArgs sub_own sv usage_at sub_val_args =
      let (v_final, um_final) = foldl' step (combineTwoVerdicts sub_own sv, init_um) (zip [0 :: Int ..] sub_val_args)
      in (v_final, dictUsageMapToFootprint um_final)
      where
        step (v_acc, um_acc) (j, arg_j) =
          let u_j = usage_at j
          in case matchDictArg is_rule dict_env arg_j of
               Just (slot, path, _) ->
                 (v_acc, IntMap.insertWith mergeDictUsage slot (nestPathUsage path u_j) um_acc)
               Nothing ->
                 let st_j   = evalFieldExprUsage u_j arg_j
                     v_acc' = combineTwoVerdicts v_acc (verdictOf st_j)
                     fvs    = exprFreeIds arg_j
                     um_acc' = foldl' (\m (slot, p, _) ->
                                         if p `elemVarSet` fvs
                                           then IntMap.insert slot DictWhole m
                                           else m)
                                      um_acc dslots
                 in (v_acc', um_acc')

-- | Which dictionary fields a default method selects from its class dictionary
-- parameter, or 'Nothing' if the dictionary escapes.
-- See Note [Totality of class instances and methods].
defaultMethodSelections :: CoreExpr -> Maybe [Int]
defaultMethodSelections rhs = case break isNonCoVarId bndrs of
  (_, d_bndr : _)
    | Just (cls, _) <- getClassPredTys_maybe (idType d_bndr)
    -> nubSortInts <$> go cls (unitVarSet d_bndr) body
  _ -> Nothing
  where
    (_, bndrs, body) = splitNodeRhs rhs

    go cls aliases expr = case expr of
      Var x
        | x `elemVarSet` aliases -> Nothing
        | otherwise              -> Just []
      Lit _      -> Just []
      Type _     -> Just []
      Coercion _ -> Just []
      App {} ->
        let (f, args) = collectArgs expr
            val_args  = filter isValArg args
        in case (stripCasts f, val_args) of
             (Var sel, d : rest)
               | isClassOpId_maybe sel == Just cls
               , Just sel_idx <- List.elemIndex sel (classAllSelIds cls)
               , Var x <- stripCasts d
               , x `elemVarSet` aliases
               -> (sel_idx :) . concat <$> traverse (go cls aliases) rest
             _ -> (++) <$> go cls aliases f <*> (concat <$> traverse (go cls aliases) args)
      Lam b inner -> go cls (delVarSet aliases b) inner
      Let (NonRec b r) inner -> case stripCasts r of
        Var x | x `elemVarSet` aliases -> go cls (extendVarSet aliases b) inner
        _ -> (++) <$> go cls aliases r <*> go cls (delVarSet aliases b) inner
      Let (Rec prs) inner ->
        let aliases' = delVarSetList aliases (map fst prs)
        in (++) <$> (concat <$> traverse (go cls aliases' . snd) prs) <*> go cls aliases' inner
      Case scrut b _ alts ->
        let goAlt (Alt _ bs r) = go cls (delVarSetList aliases (b : bs)) r
        in (++) <$> go cls aliases scrut <*> (concat <$> traverse goAlt alts)
      Cast e _          -> go cls aliases e
      Tick _ e          -> go cls aliases e
      Pack _ _ e        -> go cls aliases e
      Unpack tv x p b   -> (++) <$> go cls aliases p <*> go cls (delVarSetList aliases [tv, x]) b

    nubSortInts = dedup . List.sort
      where
        dedup []       = []
        dedup [x]      = [x]
        dedup (x:y:xs)
          | x == y     = dedup (y:xs)
          | otherwise  = x : dedup (y:xs)

{- Note [Totality of class instances and methods]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Type-class dictionaries, dictionary functions ($f...), instance methods
($c...), superclass bindings ($cp...), default methods ($dm...), and
top-level evidence bindings ($d...) are checked alongside user bindings, while
remaining hidden from user-facing reports ('tbUser = False').

1. Relative totality for class selectors.
   A class method or superclass selector (other than 'WithDict') is a total
   projection on its dictionary argument. Checking a call @op @tys d args@
   therefore reduces to checking @d@ and @args@. An unapplied selector (for
   example after eta-reduction) is total relative to its dictionary argument.

2. De-virtualizing local instances and local default methods.
   A recursive or mutually recursive instance method calls itself through a
   class selector applied to its own dictionary function, for example
   @sz @Nat $dSize n@ where @$dSize = $fSizeNat@. Without de-virtualization,
   @$csz@ and @$fSizeNat@ form a spurious cycle and size-change cannot see
   the direct recursive call.
   'resolveLocalDictOps' performs bounded-fuel specialization before SCC
   analysis:
     * @op @tys d rest@ where @d@ expands through acyclic top-level evidence
       bindings, local dictionary bindings, and superclass selectors to a
       local dictionary function @$f@ reduces to the selected field of @$f@
       with @$f@'s binders substituted.
     * @$dm @tys d rest@ where @$dm@ is a local default method and @d@
       expands to a local dictionary function substitutes @$dm@'s dictionary
       binder and simplifies, which accepts non-circular defaults (such as
       superclass defaults) and exposes circular default cycles (such as an
       @Eq@ instance that defaults both @(==)@ and @(/=)@) as non-decreasing
       recursion.
     * Dead dictionary-typed @let@ bindings are dropped, and remaining
       dictionary @let@ bindings float inside outer lambdas so 'splitNodeRhs'
       exposes all method parameters to the size-change checker.

   Only acyclic dictionary bindings enter 'ev_env' ('acyclicDictEnv'). Cyclic
   top-level evidence bindings (for example from UndecidableInstances) stay in
   the SCC graph and fail totality checking.

3. Interface verdicts for dictionary functions and default methods.
   Under -fwrite-totality:
     * A dictionary function records 'TotalityDFunInfo' with its own verdict
       and per-field summaries (superclasses, then methods). Direct method
       selection @op ($f ...)@ and calls to verified functions with a
       'DictParamFootprint' check only the projected fields and their
       transitive context-dictionary requirements, while an escaping dictionary
       checks every field of the dictionary.
       See Note [Per-method dictionary totality footprints].
     * A default method records 'TotalityDefault' with its own verdict and
       the indices of the fields it selects from its dictionary parameter (or
       'Nothing' if the dictionary escapes). When an instance in another
       module applies an imported default method to its own dictionary
       function, the walk checks the default method's verdict and walks only
       the selected fields of the local dictionary function, rejecting
       cross-module circular defaults while accepting acyclic ones.
     * An imported dictionary function with 'TotalityUnchecked' (for example
       from a package built without -fwrite-totality) is rejected as
       'UsesInstance'.
-}

-- | Why the dictionaries of a local dictionary function are not positive, if so.
-- The class is non-positive, or it uses an open family and the dictionary type
-- of this instance is not known completely.
-- See Note [Instances of classes with open families] in GHC.Tc.Gen.Totality.
dfunPositivityReason
  :: (TyCon -> DeclPositivity) -> ([Type] -> TyCon -> [Type] -> Bool) -> Id -> Maybe TotalityReason
dfunPositivityReason positivity reaches_opaque dfun
  | Just (cls, tys) <- getClassPredTys_maybe (dfunHead (idType dfun))
  , let tc = classTyCon cls
  , case positivity tc of
      PositiveDecl    -> False
      NonPositiveDecl -> True
      DeferredClass   -> reaches_opaque (dfunContext (idType dfun)) tc tys
  = Just (NonPositiveType (tyConName tc))
  | otherwise = Nothing

-- | Extract the class, binders, field expressions, and outer coercions of a
-- local dictionary function. Handles both data-constructor dictionaries and
-- newtype single-field dictionaries, refusing any dictionary whose outer
-- coercions touch a non-positive datatype.
extractLocalDFun :: (Coercion -> Bool) -> Id -> CoreExpr -> Maybe LocalDFun
extractLocalDFun is_bad_co dfun rhs
  | isDFunId dfun
  , Just (cls, _) <- getClassPredTys_maybe (dfunHead (idType dfun))
  , let (rhs_cos, bndrs, body) = splitNodeRhs rhs
  , not (any is_bad_co rhs_cos)
  = let sels = classAllSelIds cls
        tc   = classTyCon cls
        mb_fields_cos = case tyConSingleDataCon_maybe tc of
          Just dc
            | let (body_cos, inner) = peelCasts body
            , not (any is_bad_co body_cos)
            , (Var con, args) <- collectArgs inner
            , dataConOf con == Just dc
            , let val_args = filter isValArg args
            , equalLength val_args sels
            -> Just (val_args, rhs_cos ++ body_cos)
          _ | isNewTyCon tc
            , [_] <- sels
            -> Just ([body], rhs_cos)
            | otherwise -> Nothing
    in fmap (\(fs, cos) -> LocalDFun dfun cls bndrs fs cos) mb_fields_cos
  | otherwise = Nothing

-- | Extract the type binders, class dictionary binder, body, and outer
-- coercions of a local default method, refusing any default method whose
-- outer coercions touch a non-positive datatype.
extractLocalDefault :: (Coercion -> Bool) -> Id -> CoreExpr -> Maybe LocalDefault
extractLocalDefault is_bad_co dm rhs
  | isDefaultMethodOcc (getOccName (idName dm))
  , let (rhs_cos, bndrs, body) = splitNodeRhs rhs
  , not (any is_bad_co rhs_cos)
  , (ty_bndrs, d_bndr : rest_bndrs) <- break isNonCoVarId bndrs
  , isJust (getClassPredTys_maybe (idType d_bndr))
  = Just (LocalDefault (ty_bndrs ++ [d_bndr]) (mkLams rest_bndrs body) rhs_cos)
  | otherwise = Nothing

-- | Keep only acyclic top-level dictionary bindings for dictionary expansion.
-- Cyclic evidence bindings remain cyclic in the main SCC graph so they fail.
acyclicDictEnv :: [(Id, CoreExpr)] -> VarEnv CoreExpr
acyclicDictEnv pairs = mkVarEnv
  [ p
  | AcyclicSCC p <- sccs
  ]
  where
    ev_set = mkNameSet (map (idName . fst) pairs)
    nodes  =
      [ DigraphNode p (idName b)
          [ idName v | v <- exprSomeFreeVarsList isId rhs, idName v `elemNameSet` ev_set ]
      | p@(b, rhs) <- pairs
      ]
    sccs = stronglyConnCompFromEdgedVerticesUniq nodes

-- | Wrap unused dictionary or context value arguments in a default-alt 'Case'
-- so the totality walk still checks them after local dictionary reduction.
keepUnusedArgs :: [CoreExpr] -> CoreExpr -> CoreExpr
keepUnusedArgs [] body = body
keepUnusedArgs (a : as) body =
  let body' = keepUnusedArgs as body
      wild  = mkWildValBinder ManyTy (exprType a)
  in Case a wild (exprType body') [Alt DEFAULT [] body']

-- | Match a resolved dictionary expression against a local dictionary function
-- (optionally requiring a specific class) without stripping unsafe casts.
matchLocalDFun
  :: (Coercion -> Bool) -> NameEnv LocalDFun -> Maybe Class -> CoreExpr
  -> Maybe (LocalDFun, [CoreArg])
matchLocalDFun is_bad_co local_dfuns mb_cls expr = do
  inner <- stripSafeCasts is_bad_co expr
  case collectArgs inner of
    (Var df, args)
      | Just ldf <- lookupNameEnv local_dfuns (idName df)
      , maybe True (== ldf_cls ldf) mb_cls
      -> Just (ldf, args)
    _ -> Nothing

-- | Expand a dictionary expression through local and top-level dictionary
-- bindings and superclass selections to reach a local dictionary function,
-- collecting any unused value arguments dropped by superclass selections.
resolveLocalDictExpr
  :: Int
  -> (Coercion -> Bool)
  -> (Id -> Bool)
  -> VarEnv CoreExpr
  -> NameEnv LocalDFun
  -> CoreExpr
  -> Maybe (CoreExpr, [CoreExpr])
resolveLocalDictExpr 0 _ _ _ _ _ = Nothing
resolveLocalDictExpr fuel is_bad_co is_rule_head denv local_dfuns expr = do
  inner <- stripSafeCasts is_bad_co expr
  case collectArgs inner of
    (Var df, args)
      | isJust (lookupNameEnv local_dfuns (idName df))
      , not (is_rule_head df)
      -> Just (mkApps (Var df) args, [])
    (Var sel, args)
      | Just cls <- isClassOpId_maybe sel
      , classKey cls /= withDictClassKey
      , not (is_rule_head sel)
      , Just sel_idx <- List.elemIndex sel (classAllSelIds cls)
      , [inner_d] <- filter isValArg args
      , Just (inner_res, inner_dropped) <-
          resolveLocalDictExpr (fuel - 1) is_bad_co is_rule_head denv local_dfuns inner_d
      , Just (ldf, dfun_args) <- matchLocalDFun is_bad_co local_dfuns (Just cls) inner_res
      , equalLength (ldf_bndrs ldf) dfun_args
      , Just field <- listToMaybe (drop sel_idx (ldf_fields ldf))
      , Just field' <- substCoreAndCheckCos is_bad_co (zip (ldf_bndrs ldf) dfun_args) (ldf_cos ldf) field
      -> let field_fvs = exprFreeVars field
             unused =
               [ arg
               | (bndr, arg) <- zip (ldf_bndrs ldf) dfun_args
               , isValArg arg
               , not (bndr `elemVarSet` field_fvs)
               ]
         in do
           (res, more_dropped) <-
             resolveLocalDictExpr (fuel - 1) is_bad_co is_rule_head denv local_dfuns field'
           Just (res, inner_dropped ++ unused ++ more_dropped)
    (Var x, args)
      | Just rhs <- lookupVarEnv denv x
      -> resolveLocalDictExpr (fuel - 1) is_bad_co is_rule_head denv local_dfuns (mkApps rhs args)
    _ -> Nothing

-- | De-virtualize local class method selections and local default method
-- instantiations on local dictionary functions while preserving unused
-- context/superclass dictionary arguments, non-positive cast obligations, and
-- rewrite-rule checks.
-- See Note [Totality of class instances and methods].
resolveLocalDictOps
  :: (Coercion -> Bool)
  -> (Id -> Bool)
  -> VarEnv CoreExpr
  -> NameEnv LocalDFun
  -> NameEnv LocalDefault
  -> CoreExpr
  -> CoreExpr
resolveLocalDictOps is_bad_co is_rule_head ev_env local_dfuns local_dms = go 16 ev_env
  where
    go :: Int -> VarEnv CoreExpr -> CoreExpr -> CoreExpr
    go 0 _ expr = expr
    go fuel denv expr = case expr of
      App {} ->
        let (f, args) = collectArgs expr
            args' = map (go fuel denv) args
        in case stripSafeCasts is_bad_co f of
          Just (Var v)
            -- Class selector applied to a local dictionary function.
            | Just cls <- isClassOpId_maybe v
            , classKey cls /= withDictClassKey
            , not (is_rule_head v)
            , Just sel_idx <- List.elemIndex v (classAllSelIds cls)
            , (_, d : post_args) <- break isValArg args'
            , Just (resolved, dropped) <- resolveLocalDictExpr fuel is_bad_co is_rule_head denv local_dfuns d
            , Just (ldf, dfun_args) <- matchLocalDFun is_bad_co local_dfuns (Just cls) resolved
            , equalLength (ldf_bndrs ldf) dfun_args
            , Just field <- listToMaybe (drop sel_idx (ldf_fields ldf))
            , Just field' <- substCoreAndCheckCos is_bad_co (zip (ldf_bndrs ldf) dfun_args) (ldf_cos ldf) field
            -> let field_fvs = exprFreeVars field
                   unused = dropped ++
                     [ arg
                     | (bndr, arg) <- zip (ldf_bndrs ldf) dfun_args
                     , isValArg arg
                     , not (bndr `elemVarSet` field_fvs)
                     ]
               in keepUnusedArgs unused (go (fuel - 1) denv (mkApps field' post_args))

            -- Local default method applied to a local dictionary function.
            | Just ldm <- lookupNameEnv local_dms (idName v)
            , not (is_rule_head v)
            , length args' >= length (ldm_bndrs ldm)
            , let (dm_args, rest_args) = splitAt (length (ldm_bndrs ldm)) args'
            , Just d <- listToMaybe (reverse dm_args)
            , Just (resolved, dropped) <- resolveLocalDictExpr fuel is_bad_co is_rule_head denv local_dfuns d
            , isJust (matchLocalDFun is_bad_co local_dfuns Nothing resolved)
            , let dm_args' = init dm_args ++ [resolved]
            , Just body' <- substCoreAndCheckCos is_bad_co (zip (ldm_bndrs ldm) dm_args') (ldm_cos ldm) (ldm_body ldm)
            -> let body_fvs = exprFreeVars (ldm_body ldm)
                   unused = dropped ++
                     [ arg
                     | (bndr, arg) <- zip (ldm_bndrs ldm) dm_args'
                     , isValArg arg
                     , not (bndr `elemVarSet` body_fvs)
                     ]
               in keepUnusedArgs unused (go (fuel - 1) denv (mkApps body' rest_args))

          _ -> mkApps (go fuel denv f) args'

      Let (NonRec b rhs) body ->
        let rhs' = go fuel denv rhs
            denv'
              | isDictTy (idType b) = extendVarEnv denv b rhs'
              | otherwise           = delVarEnv denv b
            body' = go fuel denv' body
        in if isDictTy (idType b)
             then if not (varOccursFreeIn b body')
                    then body'
                    else floatDictLet b rhs' body'
             else Let (NonRec b rhs') body'

      Let (Rec prs) body ->
        let denv' = delVarEnvList denv (map fst prs)
        in Let (Rec [ (b, go fuel denv' r) | (b, r) <- prs ]) (go fuel denv' body)

      Lam b body ->
        Lam b (go fuel (delVarEnv denv b) body)

      Case scrut b ty alts ->
        let scrut' = go fuel denv scrut
            denv1  = delVarEnv denv b
            goAlt (Alt con bs rhs) = Alt con bs (go fuel (delVarEnvList denv1 bs) rhs)
        in Case scrut' b ty (map goAlt alts)

      Cast e co -> Cast (go fuel denv e) co
      Tick t e  -> Tick t (go fuel denv e)
      Pack t1 t2 e -> Pack t1 t2 (go fuel denv e)
      Unpack tv x pkg body ->
        Unpack tv x (go fuel denv pkg) (go fuel (delVarEnvList denv [tv, x]) body)
      _ -> expr

    -- Float a non-recursive dictionary let inside outer lambdas so
    -- 'splitNodeRhs' exposes all method parameters to size-change analysis.
    floatDictLet b rhs body = case body of
      Lam x inner
        | x /= b
        , not (x `elemVarSet` exprFreeVars rhs)
        -> Lam x (floatDictLet b rhs inner)
      _ -> Let (NonRec b rhs) body
