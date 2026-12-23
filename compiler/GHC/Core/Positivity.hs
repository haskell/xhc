-- | Strict positivity, datatype SCC analysis, and coinductive field-laziness
-- checks on Core algebraic datatypes.
-- See Note [Positivity through type families and indices] and
-- Note [Coinductive datatypes and future SizedTypes] in GHC.Tc.Gen.Totality.
module GHC.Core.Positivity
  ( PosFamEnv (..)
  , defaultPosFamEnv
  , defaultLogicalPosFamEnv
  , FamReachCache
  , isAlgDataTyCon
  , isAlgOrClassTyCon
  , compareSpanAndName
  , collectAllFams
  , closedFamilyBranches
  , closedFamilyBranchesWith
  , assumedTrustedDepsFn
  , mkFamReachCache
  , extendFamReachEnv
  , lookupFamReachEnv
  , mkEqSpecsClean
  , computeDatatypeSccs
  , DeclPositivity (..)
  , findNonPositiveDatatypes
  , tyConPositivity
  , nonPositiveEquation
  , dictReachesOpaque
  , isStrictlyPositiveDatatype
  , normaliseField
  , whnfField
  , reachableTyConsWith
  , reachableFromTyConsSetWith
  , reachableFromTyConsWith
  , reachableFromTyConsSet
  , isOpaqueFamilyWith
  , isOpaqueEmptyClosed
  , kindHoldsTypes
  , kindHoldsTypesState
  , isLargerKind
  , isProjectingFamily
  , hasDirectRecTyCon
  , mentionsTyConsWith
  , hasHigherKinded
  , tyConsUnderFamily
  , isStrictFieldType
  , coinductiveStrictRecFields
  ) where

import GHC.Prelude

import GHC.Builtin.KnownKeys (cONSTRAINTTyConKey, tYPETyConKey)
import GHC.Builtin.WiredIn.Size (isDelayedTyCon)
import GHC.Core.Coercion.Axiom
  ( ClosedTyFam (..), CoAxBranch, coAxBranchLHS, coAxBranchRHS, coAxBranchTyVars, coAxiomBranches
  , coAxiomName, coAxiomSingleBranch, fromBranches )
import GHC.Core.Size (expandDelayedBody)
import GHC.Core.DataCon
  ( DataCon, dataConEqSpecPreds, dataConFullSig, dataConImplBangs
  , dataConOrigArgTys, dataConRepArgBinders, dataConUnivTyVars, eqSpecPair, isBanged
  , isVanillaDataCon )
import GHC.Core.FamInstEnv
  ( FamInstEnvs, famInstAxiom, familyInstances, familyInstancesFor, normaliseTypeWithFuel
  , reduceTyFamApp_maybe )
import GHC.Core.Multiplicity (Scaled (..), scaledThing)
import GHC.Core.Reduction (reductionReducedType)
import GHC.Core.RoughMap (RoughMatchTc, instanceCantMatch, roughMatchTcs)
import GHC.Core.TyCo.Compare (eqType, eqTypes)
import GHC.Core.TyCo.FVs (tyCoVarsOfType, tyCoVarsOfTypes, tyConsOfType, tyConsOfTypes)
import GHC.Core.TyCo.Rep (Kind, Type (..))
import GHC.Core.TyCo.Subst
  ( extendSubstInScopeSetFromSource
  , extendTvSubst
  , mkEmptySubst
  , substTyVarBndr
  )
import GHC.Core.TyCon
  ( Role (Nominal, Representational)
  , TyCon
  , closedFamilyTyConCoAxiom_maybe
  , closedTypeFamily_maybe
  , isAbstractTyCon
  , isAlgTyCon
  , isAssumedTrustedTyCon
  , isClassTyCon
  , isCoinductiveTyCon
  , isFamilyTyCon
  , isOpenFamilyTyCon
  , isPromotedDataCon
  , isTypeFamilyTyCon
  , isTypeSynonymTyCon
  , tyConArity
  , tyConDataCons
  , tyConName
  , tyConResKind
  , tyConTyVars
  )
import GHC.Core.Type
  ( coreFullView
  , expandTypeSynonyms
  , getTyVar_maybe
  , isCoercionTy
  , isLiftedTypeKind
  , isTypeLikeKind
  , mkTvSubstPrs
  , mkTyVarTy
  , mkTyConApp
  , mkTyVarTys
  , splitAppTys
  , substTy
  , substTyWithUnchecked
  , substVarBndrs
  , tyConAppTyCon_maybe
  , typeKind
  , splitFunTys
  )
import GHC.Core.Unify (UnifyResultM (..), alwaysBindFam, alwaysBindTv, tcUnifyTysFG)
import GHC.Data.Graph.Directed
  ( Node (..)
  , SCC (..)
  , flattenSCC
  , stronglyConnCompFromEdgedVerticesUniq
  )
import GHC.Types.Id (Id, idMult)
import GHC.Types.Name
  ( Name
  , getOccName
  , isTcOcc
  , nameModule_maybe
  , nameSrcSpan
  , occNameString
  , sourceTableTermOcc
  , stableNameCmp
  , uninterpretedTermOcc
  )
import GHC.Types.Name.Env
  ( NameEnv, elemNameEnv, emptyNameEnv, extendNameEnv, extendNameEnvList
  , isEmptyNameEnv, lookupNameEnv, mkNameEnv, nonDetNameEnvElts )
import GHC.Types.Name.Set
  ( NameSet, elemNameSet, emptyNameSet, extendNameSet, extendNameSetList
  , mkNameSet, unitNameSet )
import GHC.Types.SrcLoc (SrcSpan (..))
import GHC.Types.Unique (hasKey)
import GHC.Types.Unique.Set
  ( UniqSet, emptyUniqSet, minusUniqSet, mkUniqSet, nonDetEltsUniqSet
  , unionManyUniqSets, unionUniqSets )
import GHC.Types.Var (Var, binderType, binderVar, isCoVar, tyVarKind, varType)
import GHC.Types.Var.Env (mkInScopeSet)
import GHC.Types.Var.Set
  ( VarSet
  , delVarSet
  , delVarSetList
  , elemVarSet
  , emptyVarSet
  , extendVarSet
  , intersectVarSet
  , mapUnionVarSet
  , isEmptyVarSet
  , minusVarSet
  , mkVarSet
  , sizeVarSet
  , unionVarSet
  , unitVarSet
  )
import GHC.Unit.Module (Module, moduleUnit)
import GHC.Utils.Misc (equalLength, lengthAtLeast, lengthIs, lengthLessThan, splitAtList)

import Control.Monad (mfilter)
import Data.Bifunctor (first, second)
import qualified Data.IntMap as IntMap
import Data.List (isPrefixOf, sortBy)
import Data.Maybe (fromMaybe, isJust, isNothing)

-- | Module-local family resolution and opacity policy for positivity checking.
-- See Note [Equationless closed and uninterpreted families in positivity] in GHC.Tc.Gen.Totality.
data PosFamEnv = PosFamEnv
  { pfe_resolve       :: TyCon -> TyCon
  , pfe_is_source_imp :: Name -> Bool
  , pfe_safe_empty    :: !NameSet
  , pfe_projecting    :: !(NameEnv Bool)
    -- ^ For the families of the module: the result of 'isProjectingFamily'.
  , pfe_open_ok       :: !Bool
    -- ^ An application of an open family is not an occurrence. Only
    -- 'declPositivity' sets it, to find the classes that it defers.
  , pfe_stuck_ok      :: !Bool
    -- ^ A stuck family application can stand in a strictly positive position.
    -- Only 'nonPositiveEquation' sets it, for the right side of an equation.
  }

-- | Conservative default 'PosFamEnv' (no local 'TyCon' refresh, no safe
-- empty or uninterpreted families).
defaultPosFamEnv :: PosFamEnv
defaultPosFamEnv = PosFamEnv
  { pfe_resolve       = id
  , pfe_is_source_imp = const False
  , pfe_safe_empty    = emptyNameSet
  , pfe_projecting    = emptyNameEnv
  , pfe_open_ok       = False
  , pfe_stuck_ok      = False
  }

-- | Conservative pure 'PosFamEnv' for logical strict positivity checks.
defaultLogicalPosFamEnv :: PosFamEnv
defaultLogicalPosFamEnv = defaultPosFamEnv

-- | Sort and deduplicate names deterministically by 'stableNameCmp'.
nubSortNames :: [Name] -> [Name]
nubSortNames = dedup . sortBy stableNameCmp
  where
    dedup []       = []
    dedup [x]      = [x]
    dedup (x:y:xs)
      | x == y     = dedup (y:xs)
      | otherwise  = x : dedup (y:xs)

-- | Order source-level declarations deterministically by source span and name.
compareSpanAndName :: SrcSpan -> Name -> SrcSpan -> Name -> Ordering
compareSpanAndName sp1 nm1 sp2 nm2 =
  case compareSpan sp1 sp2 of
    EQ  -> stableNameCmp nm1 nm2
    ord -> ord
  where
    compareSpan (RealSrcSpan r1 _) (RealSrcSpan r2 _) = compare r1 r2
    compareSpan (RealSrcSpan _ _)  _                  = LT
    compareSpan _                  (RealSrcSpan _ _)  = GT
    compareSpan _                  _                  = EQ

-- | Return 'True' when @ty@ is not known to have lifted levity (for example an
-- unlifted or unboxed field type). Never panics on representation-polymorphic
-- types.
isStrictFieldType :: Type -> Bool
isStrictFieldType ty = not (isLiftedTypeKind (typeKind ty))

-- | Return the strict recursive fields of a coinductive algebraic datatype.
-- Each triple records the constructor, the 1-based source field index, and
-- the field type. A field is recursive when it reaches @tc@ or any peer in
-- the recursive datatype SCC of @tc@.
-- See Note [Coinductive datatypes and future SizedTypes] in GHC.Tc.Gen.Totality.
coinductiveStrictRecFields
  :: PosFamEnv
  -> FamReachCache
  -> FamInstEnvs
  -> NameEnv ([TyCon], NameSet)
  -> TyCon
  -> [(DataCon, Int, Type)]
coinductiveStrictRecFields pos_env fam_cache fam_envs scc_env tc
  | not (isCoinductiveTyCon tc) || isAbstractTyCon tc = []
  | otherwise =
      [ (dc, idx, field_ty)
      | dc <- tyConDataCons tc
      , (idx, Scaled _ field_ty, impl_bang) <-
          zip3 [1 :: Int ..] (dataConOrigArgTys dc) (dataConImplBangs dc)
      , isBanged impl_bang || isStrictFieldType field_ty
      , not (isDelayedField field_ty)
      , mentionsTyConsWith pos_env fam_cache fam_envs scc_names field_ty
      ]
  where
    isDelayedField ty =
      maybe False isDelayedTyCon (tyConAppTyCon_maybe (coreFullView (expandTypeSynonyms ty)))
    scc_names =
      maybe (unitNameSet (tyConName tc)) snd
            (lookupNameEnv scc_env (tyConName tc))

-- | Is @tc@ a concrete algebraic datatype (data or newtype), and not a class?
-- Only such a type gives a size decrease or an index-only argument. The
-- positivity check itself uses 'isAlgOrClassTyCon'.
-- See Note [Class dictionaries in positivity] in GHC.Tc.Gen.Totality.
isAlgDataTyCon :: TyCon -> Bool
isAlgDataTyCon tc = isAlgOrClassTyCon tc && not (isClassTyCon tc)

-- | Is @tc@ a concrete algebraic datatype or class? These are the nodes of the
-- SCC graph and the containers that the positivity check expands.
-- See Note [Class dictionaries in positivity] in GHC.Tc.Gen.Totality.
isAlgOrClassTyCon :: TyCon -> Bool
isAlgOrClassTyCon tc =
  isAlgTyCon tc && not (isAbstractTyCon tc) && not (isFamilyTyCon tc)

-- | Compute the mutually recursive SCCs of datatypes and classes reachable
-- within the same unit from a seed list of 'TyCon's (covering both local and
-- same-unit imported ones, including @hs-boot@ cycles).
computeDatatypeSccs :: PosFamEnv -> FamReachCache -> FamInstEnvs -> [TyCon] -> NameEnv ([TyCon], NameSet)
computeDatatypeSccs pos_env fam_cache fam_envs seeds = mkNameEnv
  [ (tyConName t, (ts, names))
  | scc <- stronglyConnCompFromEdgedVerticesUniq
             [ DigraphNode t (tyConName t) (map tyConName next) | (t, next) <- refined_reached ]
  , let ts    = flattenSCC scc
        names = mkNameSet (map tyConName ts)
  , t <- ts
  ]
  where
    reached = go emptyNameSet (nodesOf seeds)
    -- A field of an imported declaration can still refer to the abstract TyCon
    -- of an hs-boot file. See Note [Abstract types in positivity] in GHC.Tc.Gen.Totality.
    nodesOf = filter isAlgOrClassTyCon . map (pfe_resolve pos_env)
    go _ [] = []
    go seen (t : ts)
      | tyConName t `elemNameSet` seen = go seen ts
      | otherwise =
          let next = fastNext t
          in (t, next) : go (extendNameSet seen (tyConName t)) (next ++ ts)

    -- First compute SCCs using the fast un-normalised closed-family closure.
    -- Only refine a multi-member SCC when one of its members has a family
    -- subterm or cast whose over-approximated closure hits another SCC member.
    coarse_sccs = stronglyConnCompFromEdgedVerticesUniq
      [ DigraphNode t (tyConName t) (map tyConName next) | (t, next) <- reached ]
    needs_refine = mkNameEnv
      [ (tyConName t, scc_set)
      | CyclicSCC ts@(_ : _ : _) <- coarse_sccs
      , let scc_set = mkNameSet (map tyConName ts)
      , t <- ts
      , any (fieldNeedsRefine scc_set t) (conTys t)
      ]
    refined_reached
      | isEmptyNameEnv needs_refine = reached
      | otherwise =
          [ case lookupNameEnv needs_refine (tyConName t) of
              Just scc_set -> (t, refineNext scc_set t)
              Nothing      -> (t, next)
          | (t, next) <- reached
          ]

    sameUnit t t' =
      fmap moduleUnit (nameModule_maybe (tyConName t))
        == fmap moduleUnit (nameModule_maybe (tyConName t'))

    conTys t =
      [ ty
      | dc <- tyConDataCons t
      , let (_, _, _, theta, orig_args, _) = dataConFullSig dc
      , ty <- dataConEqSpecPreds dc ++ theta ++ map scaledThing orig_args
      ]

    fastNext t =
      [ t'
      | t' <- nodesOf $ nonDetEltsUniqSet $ unionManyUniqSets
                [ let ty' = expandTypeSynonyms ty
                      raw = nonDetEltsUniqSet (tyConsOfType ty')
                      fast = reachableFromTyConsSetWith fam_cache raw
                  in if any isOpenFamilyTyCon (nonDetEltsUniqSet fast)
                       then mkUniqSet (reachableTyConsWith fam_cache fam_envs ty')
                       else fast
                | ty <- conTys t
                ]
      , isAlgOrClassTyCon t'
      , sameUnit t t'
      ]

    fieldNeedsRefine scc_set t ty =
      let ty' = expandTypeSynonyms ty
      in any (\t' -> isAlgOrClassTyCon t' && t' /= t && tyConName t' `elemNameSet` scc_set)
             (nonDetEltsUniqSet (tyConsUnderFamily fam_cache ty'))

    refineNext scc_set t =
      [ t'
      | t' <- nodesOf $ nonDetEltsUniqSet $ unionManyUniqSets
                [ let ty' = expandTypeSynonyms ty
                      raw = nonDetEltsUniqSet (tyConsOfType ty')
                      fast = reachableFromTyConsSetWith fam_cache raw
                      needs_norm =
                        any isOpenFamilyTyCon (nonDetEltsUniqSet fast)
                          || any (\u -> isAlgOrClassTyCon u && u /= t && tyConName u `elemNameSet` scc_set)
                                 (nonDetEltsUniqSet (tyConsUnderFamily fam_cache ty'))
                  in if needs_norm
                       then mkUniqSet (reachableTyConsWith fam_cache fam_envs ty')
                       else fast
                | ty <- conTys t
                ]
      , isAlgOrClassTyCon t'
      , sameUnit t t'
      ]

-- | Collect the 'TyCon's reachable from any type-family subterm or cast inside
-- a synonym-expanded type. Normalisation can add or remove a 'TyCon' only if
-- that 'TyCon' belongs to this set.
tyConsUnderFamily :: FamReachCache -> Type -> UniqSet TyCon
tyConsUnderFamily fam_cache = go
  where
    go ty = case coreFullView ty of
      TyConApp tc args
        | isFamilyTyCon tc
        -> reachableFromTyConsSetWith fam_cache
             (tc : nonDetEltsUniqSet (tyConsOfTypes args))
        | otherwise
        -> unionManyUniqSets (map go args)
      AppTy f a -> go f `unionUniqSets` go a
      FunTy _ _ w a b -> go w `unionUniqSets` go a `unionUniqSets` go b
      ForAllTy _ bndr body -> go (binderType bndr) `unionUniqSets` go body
      DepFunTy _ b body -> go (varType b) `unionUniqSets` go (idMult b) `unionUniqSets` go body
      ExistsTy _ tv body -> go (varType tv) `unionUniqSets` go body
      DepDictTy b body -> go (varType b) `unionUniqSets` go body
      CastTy t co ->
        go t `unionUniqSets`
          reachableFromTyConsSetWith fam_cache (nonDetEltsUniqSet (tyConsOfType (CoercionTy co)))
      TermAppTy _ arg -> go arg
      ClassAppTy _ insts dict operand kind ->
        unionManyUniqSets (map go (dict : operand : kind : insts))
      _ -> emptyUniqSet

-- | Collect all @TRUSTED@-assumed algebraic 'TyCon' names reachable from
-- each datatype or class 'TyCon' (including the 'TyCon' itself), across modules
-- and package boundaries. Memoised over the supplied universe.
-- See Note [The TRUSTED pragma] in GHC.Tc.Gen.Totality.
assumedTrustedDepsFn
  :: FamReachCache -> FamInstEnvs -> NameSet -> [TyCon] -> TyCon -> [Name]
assumedTrustedDepsFn fam_cache fam_envs local_trusted_tcs universe =
  \tc -> fromMaybe (compute tc) (lookupNameEnv memo (tyConName tc))
  where
    is_assumed tc =
      isAssumedTrustedTyCon tc || tyConName tc `elemNameSet` local_trusted_tcs
    memo = mkNameEnv [ (tyConName tc, compute tc) | tc <- universe ]
    compute tc
      | not (isAlgOrClassTyCon tc) = []
      | otherwise = nubSortNames (go emptyNameSet [tc])
    go _ [] = []
    go seen (t : ts)
      | tyConName t `elemNameSet` seen = go seen ts
      | otherwise =
          let seen' = extendNameSet seen (tyConName t)
              here  = [ tyConName t | is_assumed t ]
              next  = [ t'
                      | dc <- tyConDataCons t
                      , let (_, _, _, theta, orig_args, _) = dataConFullSig dc
                      , ty <- dataConEqSpecPreds dc ++ theta ++ map scaledThing orig_args
                      , let ty' = expandTypeSynonyms ty
                            raw = nonDetEltsUniqSet (tyConsOfType ty')
                            fast = reachableFromTyConsSetWith fam_cache raw
                            tcs' = if any isOpenFamilyTyCon (nonDetEltsUniqSet fast)
                                     then reachableTyConsWith fam_cache fam_envs ty'
                                     else nonDetEltsUniqSet fast
                      , t' <- tcs'
                      , isAlgOrClassTyCon t'
                      , not (tyConName t' `elemNameSet` seen')
                      ]
          in here ++ go seen' (next ++ ts)

-- | The result of the positivity check for one declaration.
data DeclPositivity
  = PositiveDecl
  | DeferredClass
    -- ^ A class that is strictly positive except for applications of open
    -- families. The check of each instance decides.
    -- See Note [Instances of classes with open families] in GHC.Tc.Gen.Totality.
  | NonPositiveDecl
  deriving Eq

-- | Check one datatype or class against its SCC.
declPositivity :: PosFamEnv -> FamReachCache -> FamInstEnvs -> NameEnv Bool
               -> NameSet -> TyCon -> DeclPositivity
declPositivity pos_env fam_cache fam_envs eq_clean scc_names tc
  | positive pos_env                                        = PositiveDecl
  | isClassTyCon tc, positive pos_env { pfe_open_ok = True } = DeferredClass
  | otherwise                                               = NonPositiveDecl
  where
    positive env = isStrictlyPositiveDatatype env fam_cache fam_envs eq_clean scc_names tc

-- | Is a TyCon strictly positive? Local and same-unit imported datatypes
-- and classes share one SCC graph so cross-module @hs-boot@ cycles are detected. Any
-- TyCon discovered later (for example through synonym or family expansion)
-- computes its SCC on demand. The table is lazy, so each TyCon in the
-- universe is analysed at most once. An imported TyCon is checked with the
-- family instances of its own module (@home_envs@).
-- See Note [Positivity through type families and indices] and
-- Note [The verdict of the declaring module] in GHC.Tc.Gen.Totality.
tyConPositivity :: PosFamEnv -> FamReachCache -> FamInstEnvs -> (TyCon -> FamInstEnvs)
                -> Module -> NameSet -> NameSet
                -> NameEnv ([TyCon], NameSet) -> [TyCon] -> TyCon -> DeclPositivity
tyConPositivity pos_env fam_cache fam_envs home_envs this_mod local_trusted_tcs local_non_pos scc_env universe = \tc ->
  fromMaybe (compute tc) (lookupNameEnv memo (tyConName tc))
  where
    is_assumed_trusted tc =
      isAssumedTrustedTyCon tc || tyConName tc `elemNameSet` local_trusted_tcs
    memo = mkNameEnv [ (tyConName tc, compute tc) | tc <- universe ]
    -- Lazily cache per-TyCon eq-spec cleanliness across all members of each SCC.
    eq_specs_memo = mkNameEnv
      [ ( tyConName m
        , not (any (mentionsTyConsWith pos_env fam_cache (home_envs m) scc_names)
                   (concatMap dataConEqSpecPreds (tyConDataCons m)))
        )
      | (scc_members, scc_names) <- nonDetNameEnvElts scc_env
      , m <- scc_members
      ]
    compute tc
      | is_assumed_trusted tc = PositiveDecl
      | isLocal tc, tyConName tc `elemNameSet` local_non_pos = NonPositiveDecl
      | not (isAlgOrClassTyCon tc) = PositiveDecl
      | isLocal tc, not (isClassTyCon tc) = PositiveDecl
      | otherwise =
          let (scc_names, eq_clean) = sccOf tc
          in declPositivity pos_env fam_cache (home_envs tc) eq_clean scc_names tc

    isLocal tc = nameModule_maybe (tyConName tc) == Just this_mod
    sccOf tc = case lookupNameEnv scc_env (tyConName tc) of
      Just (_, nms) -> (nms, eq_specs_memo)
      Nothing ->
        let (ms, nms) = fromMaybe ([tc], unitNameSet (tyConName tc))
                          (lookupNameEnv (computeDatatypeSccs pos_env fam_cache fam_envs [tc]) (tyConName tc))
        in (nms, mkEqSpecsClean pos_env fam_cache (home_envs tc) ms nms)

-- | Lazily compute, for each member of a datatype SCC, whether its GADT
-- equality specs avoid reaching any member of the SCC or any opaque family.
mkEqSpecsClean :: PosFamEnv -> FamReachCache -> FamInstEnvs -> [TyCon] -> NameSet -> NameEnv Bool
mkEqSpecsClean pos_env fam_cache fam_envs scc_members scc_names = mkNameEnv
  [ ( tyConName m
    , not (any (mentionsTyConsWith pos_env fam_cache fam_envs scc_names)
               (concatMap dataConEqSpecPreds (tyConDataCons m)))
    )
  | m <- scc_members
  ]

-- | Find the data, newtype and class declarations of the module that contain a
-- non-strictly-positive recursive occurrence, including mutual recursion
-- across @hs-boot@ files within the same unit.
-- See Note [Positivity through type families and indices] in GHC.Tc.Gen.Totality.
findNonPositiveDatatypes :: PosFamEnv -> FamInstEnvs -> Module -> NameSet -> [TyCon] -> [TyCon]
findNonPositiveDatatypes pos_env fam_envs this_mod local_trusted_tcs tcs =
  [ tc
  | tc <- sortBy (\a b -> compareSpanAndName (nameSrcSpan (tyConName a)) (tyConName a)
                                             (nameSrcSpan (tyConName b)) (tyConName b)) local_tcs
  , not (is_assumed_trusted tc)
  , let (scc_members, scc_names) =
          fromMaybe ([tc], unitNameSet (tyConName tc))
                    (lookupNameEnv scc_env (tyConName tc))
        eq_clean = mkEqSpecsClean pos_env fam_cache fam_envs scc_members scc_names
        -- Report a local datatype if it fails strict positivity itself, or if
        -- a non-local mutually recursive partner (via hs-boot) fails strict
        -- positivity in their shared SCC.
        fails m = declPositivity pos_env fam_cache fam_envs eq_clean scc_names m == NonPositiveDecl
        fails_itself = fails tc
        fails_imported_partner =
          any (\m -> nameModule_maybe (tyConName m) /= Just this_mod
                     && not (is_assumed_trusted m)
                     && fails m)
              scc_members
  , fails_itself || fails_imported_partner
  ]
  where
    is_assumed_trusted tc =
      isAssumedTrustedTyCon tc || tyConName tc `elemNameSet` local_trusted_tcs
    -- The analysis includes generated TyCons, such as the representation
    -- TyCons of data family instances; the report leaves them out.
    local_tcs =
      [ tc
      | tc <- tcs
      , isAlgOrClassTyCon tc
      , nameModule_maybe (tyConName tc) == Just this_mod
      ]
    fam_cache = mkFamReachCache pos_env fam_envs local_tcs
    scc_env = computeDatatypeSccs pos_env fam_cache fam_envs local_tcs

-- | Collect all family 'TyCon's reachable from @seeds@, same-unit datatype
-- and class fields, and closed-family equation right-hand sides.
collectAllFams :: (TyCon -> TyCon) -> FamInstEnvs -> [TyCon] -> [TyCon]
collectAllFams resolve fam_envs = go emptyNameSet emptyNameSet []
  where
    go _ _ acc [] = acc
    go seen_d seen_f acc (tc0 : rest)
      | isFamilyTyCon tc =
          if nm `elemNameSet` seen_f
            then go seen_d seen_f acc rest
            else
              let rhs_tcs = nonDetEltsUniqSet $ unionManyUniqSets
                    [ let ty = expandTypeSynonyms (coAxBranchRHS br)
                          raw_set = tyConsOfType ty
                      in if any isOpenFamilyTyCon (nonDetEltsUniqSet raw_set)
                           then tyConsOfType (normaliseField fam_envs ty) `unionUniqSets` raw_set
                           else raw_set
                    | br <- closedFamilyBranches tc
                    ]
                  more = [ t' | t' <- rhs_tcs, isFamilyTyCon (resolve t') ]
              in go seen_d (extendNameSet seen_f nm) (tc : acc) (more ++ rest)
      | isAlgOrClassTyCon tc
      , not (nm `elemNameSet` seen_d) =
          let u = fmap moduleUnit (nameModule_maybe nm)
              raw_tcs = nonDetEltsUniqSet $ tyConsOfTypes
                [ expandTypeSynonyms ty
                | dc <- tyConDataCons tc
                , let (_, _, _, theta, orig_args, _) = dataConFullSig dc
                , ty <- dataConEqSpecPreds dc ++ theta ++ map scaledThing orig_args
                ]
              more = [ t' | t' <- raw_tcs
                          , let t'' = resolve t'
                          , isFamilyTyCon t''
                            || (isAlgOrClassTyCon t''
                                && fmap moduleUnit (nameModule_maybe (tyConName t'')) == u) ]
          in go (extendNameSet seen_d nm) seen_f acc (more ++ rest)
      | otherwise = go seen_d seen_f acc rest
      where
        tc = resolve tc0
        nm = tyConName tc

-- | Memoised map from a closed type family 'TyCon' to the deduplicated set of
-- 'TyCon's reachable through its equations.
type FamReachCache = TyCon -> UniqSet TyCon

-- | Build a per-module closed-family reachability cache covering all closed
-- families reachable from @seeds@ and from the constructor signatures of
-- same-unit datatypes and classes reachable from @seeds@. Each closed-family
-- equation RHS is expanded and scanned at most once.
mkFamReachCache :: PosFamEnv -> FamInstEnvs -> [TyCon] -> FamReachCache
mkFamReachCache pos_env fam_envs seeds =
  lookupFamReachEnv pos_env fam_envs (extendFamReachEnv pos_env fam_envs emptyNameEnv seeds)

-- | Wrap a memoised closed-family reachability table as a 'FamReachCache'.
lookupFamReachEnv :: PosFamEnv -> FamInstEnvs -> NameEnv (UniqSet TyCon) -> FamReachCache
lookupFamReachEnv pos_env fam_envs fam_env = \tc0 ->
  let tc = pfe_resolve pos_env tc0
  in fromMaybe (reachableFromTyConsSet pos_env fam_envs [tc]) (lookupNameEnv fam_env (tyConName tc))

-- | Incrementally extend a closed-family reachability table with all closed
-- families reachable from @seeds@ and from same-unit datatype fields, reusing
-- entries already present in @prev_env@.
extendFamReachEnv
  :: PosFamEnv
  -> FamInstEnvs
  -> NameEnv (UniqSet TyCon)
  -> [TyCon]
  -> NameEnv (UniqSet TyCon)
extendFamReachEnv pos_env fam_envs prev_env seeds = fam_env
  where
    -- Collect initial closed families from @seeds@ and same-unit datatype fields.
    seed_fams = collectFams emptyNameSet emptyNameSet seeds []

    collectFams _ _ [] acc = acc
    collectFams seen_d seen_f (tc0 : rest) acc
      | isFamilyTyCon tc =
          if tyConName tc `elemNameSet` seen_f || tyConName tc `elemNameEnv` prev_env
            then collectFams seen_d seen_f rest acc
            else collectFams seen_d (extendNameSet seen_f (tyConName tc)) rest (tc : acc)
      | isAlgOrClassTyCon tc
      , not (tyConName tc `elemNameSet` seen_d) =
          let u = fmap moduleUnit (nameModule_maybe (tyConName tc))
              raw_tcs = nonDetEltsUniqSet $ tyConsOfTypes
                [ expandTypeSynonyms ty
                | dc <- tyConDataCons tc
                , let (_, _, _, theta, orig_args, _) = dataConFullSig dc
                , ty <- dataConEqSpecPreds dc ++ theta ++ map scaledThing orig_args
                ]
              more = [ t' | t' <- raw_tcs
                          , let t'' = pfe_resolve pos_env t'
                          , isFamilyTyCon t''
                            || (isAlgOrClassTyCon t''
                                && fmap moduleUnit (nameModule_maybe (tyConName t'')) == u) ]
          in collectFams (extendNameSet seen_d (tyConName tc)) seen_f (more ++ rest) acc
      | otherwise = collectFams seen_d seen_f rest acc
      where
        tc = pfe_resolve pos_env tc0

    -- Build the closed-family dependency graph once for newly discovered families.
    fam_graph = buildGraph emptyNameSet seed_fams
    buildGraph _ [] = []
    buildGraph seen (fam0 : fams)
      | tyConName fam `elemNameSet` seen || tyConName fam `elemNameEnv` prev_env =
          buildGraph seen fams
      | otherwise =
          let direct = directFamTyCons pos_env fam_envs fam
              next_fams = [ tc | tc <- nonDetEltsUniqSet direct
                               , isFamilyTyCon (pfe_resolve pos_env tc)
                               , tyConName tc /= tyConName fam ]
          in (fam, direct, next_fams)
               : buildGraph (extendNameSet seen (tyConName fam)) (next_fams ++ fams)
      where
        fam = pfe_resolve pos_env fam0

    fam_sccs = stronglyConnCompFromEdgedVerticesUniq
      [ DigraphNode (fam, direct, next_fams) (tyConName fam) (map tyConName next_fams)
      | (fam, direct, next_fams) <- fam_graph
      ]

    -- Fold SCCs in reverse topological order so downstream families are already cached.
    fam_env = foldl' addScc prev_env fam_sccs
      where
        addScc env scc =
          let members = flattenSCC scc
              combined = unionManyUniqSets $
                [ mkUniqSet [fam] `unionUniqSets` direct
                | (fam, direct, _) <- members ]
                ++ [ cached
                   | (_, _, nexts) <- members
                   , nxt <- nexts
                   , Just cached <- [lookupNameEnv env (tyConName nxt)]
                   ]
          in extendNameEnvList env [ (tyConName fam, combined) | (fam, _, _) <- members ]

-- | Direct 'TyCon's mentioned by the equations of a closed type family.
directFamTyCons :: PosFamEnv -> FamInstEnvs -> TyCon -> UniqSet TyCon
directFamTyCons pos_env fam_envs fam =
  unionManyUniqSets
    [ let raw_set = tyConsOfType ty
      in if any isOpenFamilyTyCon (nonDetEltsUniqSet raw_set)
           then tyConsOfType (normaliseField fam_envs ty) `unionUniqSets` raw_set
           else raw_set
    | branch <- closedFamilyBranchesWith pos_env fam
    , let ty = expandTypeSynonyms (coAxBranchRHS branch)
    ]

-- | Normalise the type families of a constructor field.
-- See Note [Positivity through type families and indices] in GHC.Tc.Gen.Totality.
normaliseField :: FamInstEnvs -> Type -> Type
normaliseField fam_envs ty =
  let ty' = expandTypeSynonyms ty
  in if any isFamilyTyCon (nonDetEltsUniqSet (tyConsOfType ty'))
       then reductionReducedType (normaliseTypeWithFuel 64 fam_envs Nominal ty')
       else ty'

-- | Normalise only if the outer head is a type family application.
whnfField :: FamInstEnvs -> Type -> Type
whnfField fam_envs ty = case splitAppTys (coreFullView ty) of
  (fun, _) | Just tc <- tyConAppTyCon_maybe (coreFullView fun)
           , isFamilyTyCon tc
           -> normaliseField fam_envs ty
  _        -> ty

-- | The TyCons that a type mentions after normalisation, including the TyCons
-- on the right-hand sides of the closed family equations that it reaches.
-- See Note [Positivity through type families and indices] in GHC.Tc.Gen.Totality.
reachableTyConsWith :: FamReachCache -> FamInstEnvs -> Type -> [TyCon]
reachableTyConsWith fam_cache fam_envs ty0 =
  reachableFromTyConsWith fam_cache fam_envs
    (nonDetEltsUniqSet (tyConsOfType (normaliseField fam_envs ty0)))

-- | Does the dictionary type @tc tys@ of a class, or the context @theta@ of its
-- instance, reach something that the check cannot see completely: an application
-- of an opaque family, or an abstract declaration? The search goes through the
-- constructors of the datatypes and classes of all packages, and sees the fields
-- of each declaration as its own module does.
-- See Note [Instances of classes with open families] in GHC.Tc.Gen.Totality.
dictReachesOpaque :: PosFamEnv -> FamReachCache -> FamInstEnvs -> (TyCon -> FamInstEnvs)
                  -> [Type] -> TyCon -> [Type] -> Bool
dictReachesOpaque pos_env fam_cache fam_envs home_envs theta class_tc tys =
  go emptyNameSet (concatMap (tycons emptyNameSet fam_envs) (theta ++ dictTypes emptyNameEnv [mkTyConApp class_tc tys]))
  where
    -- Replace each dictionary type by the arguments and the types in the
    -- dictionary, because a dictionary contains the dictionaries of its
    -- superclasses. A class with too many different arguments stays as it is.
    dictTypes _ [] = []
    dictTypes seen (ty : rest) = case coreFullView ty of
      TyConApp tc args
        | is_dict, any (eqTypes args) done -> dictTypes seen rest
        | is_dict, length done < maxDicts  ->
            args ++ dictTypes (extendNameEnv seen (tyConName tc) (args : done))
                      (map (substTyWithUnchecked (tyConTyVars tc) args) (conTypes tc) ++ rest)
        where
          is_dict = isClassTyCon tc && not (isOpaqueTyConWith pos_env tc)
          done    = fromMaybe [] (lookupNameEnv seen (tyConName tc))
      _ -> ty : dictTypes seen rest

    maxDicts = 10 :: Int

    go _ [] = False
    go seen (tc0 : tcs)
      | tyConName tc `elemNameSet` seen = go seen tcs
      | isOpaqueTyConWith pos_env tc = True
      | otherwise =
          go (extendNameSet seen (tyConName tc)) (concatMap (tycons emptyNameSet (home_envs tc)) (conTypes tc) ++ tcs)
      where
        tc = pfe_resolve pos_env tc0

    conTypes tc =
      [ substTyWithUnchecked univ_tvs (mkTyVarTys (tyConTyVars tc)) ty
      | dc <- tyConDataCons tc
      , let (univ_tvs, _, _, con_theta, orig_args, _) = dataConFullSig dc
      , ty <- dataConEqSpecPreds dc ++ con_theta ++ map scaledThing orig_args
      ]

    -- At the representational role, an application of a data family becomes the
    -- TyCon of its instance. Expand the synonyms that an equation brings in
    -- first: in @type D1 = M1 D@, the arguments of @D1@ have the nominal role.
    tycons inside envs ty0 =
      filter (not . isTypeFamilyTyCon) (nonDetEltsUniqSet (tyConsOfType ty)) ++ concatMap family (famApps ty)
      where
        ty = reductionReducedType $ normaliseTypeWithFuel 64 envs Representational $
               expandTypeSynonyms (normaliseField envs ty0)

        -- A type-level lambda is a family without its last arguments. Reduce it
        -- at fresh variables, so that its equation has the actual arguments. Do
        -- not repeat this for a family inside its own result.
        family (tc, Just args)
          | args `lengthLessThan` tyConArity tc
          , not (tyConName tc `elemNameSet` inside)
          , Just redn <- reduceTyFamApp_maybe envs Nominal tc (args ++ missingArgs tc args)
          = tycons (extendNameSet inside (tyConName tc)) envs (reductionReducedType redn)
        family (tc, Just _)  = reachableFromTyConsWith fam_cache envs [tc]
        -- Only in a coercion, which holds no value.
        family (_, Nothing)  = []

    missingArgs tc args =
      let (given, missing) = splitAtList args (tyConTyVars tc)
          subst0 = extendSubstInScopeSetFromSource (mkTvSubstPrs (zip given args)) (tyCoVarsOfTypes args)
      in mkTyVarTys (snd (substVarBndrs subst0 missing))

-- | Cached variant of 'reachableFromTyConsSet' returning a 'UniqSet'.
reachableFromTyConsSetWith :: FamReachCache -> [TyCon] -> UniqSet TyCon
reachableFromTyConsSetWith fam_cache initial_tcs =
  unionManyUniqSets (mkUniqSet initial_tcs : [ fam_cache tc | tc <- initial_tcs, isFamilyTyCon tc ])

-- | Expand an initial list of 'TyCon's using the per-module closed-family
-- reachability cache.
reachableFromTyConsWith :: FamReachCache -> FamInstEnvs -> [TyCon] -> [TyCon]
reachableFromTyConsWith fam_cache _ initial_tcs =
  nonDetEltsUniqSet (reachableFromTyConsSetWith fam_cache initial_tcs)

-- | Set-returning uncached closed-family reachability fallback.
reachableFromTyConsSet :: PosFamEnv -> FamInstEnvs -> [TyCon] -> UniqSet TyCon
reachableFromTyConsSet pos_env fam_envs initial_tcs =
  go seen0 (concatMap familyRhss fams0) (mkUniqSet initial_tcs)
  where
    fams0 = [ tc' | tc <- initial_tcs, let tc' = pfe_resolve pos_env tc, isFamilyTyCon tc' ]
    seen0 = mkNameSet (map tyConName fams0)

    go _ [] acc = acc
    go seen (ty : tys) acc =
      let raw_set = tyConsOfType ty
          -- Closed family applications in a branch RHS are already traversed
          -- transitively via 'familyRhss', and synonyms are already expanded.
          -- Only normalise the RHS when it mentions an open family.
          tc_set
            | any isOpenFamilyTyCon (nonDetEltsUniqSet raw_set)
            = tyConsOfType (normaliseField fam_envs ty) `unionUniqSets` raw_set
            | otherwise
            = raw_set
          new_tcs = nonDetEltsUniqSet (tc_set `minusUniqSet` acc)
          fams    = [ tc' | tc <- new_tcs
                          , let tc' = pfe_resolve pos_env tc
                          , isFamilyTyCon tc'
                          , not (tyConName tc' `elemNameSet` seen) ]
          seen'   = extendNameSetList seen (map tyConName fams)
      in go seen' (concatMap familyRhss fams ++ tys) (acc `unionUniqSets` tc_set)

    familyRhss fam = map (expandTypeSynonyms . coAxBranchRHS) (closedFamilyBranchesWith pos_env fam)

-- | The equations of a closed type family.
closedFamilyBranches :: TyCon -> [CoAxBranch]
closedFamilyBranches fam =
  maybe [] (fromBranches . coAxiomBranches) (closedFamilyTyConCoAxiom_maybe fam)

-- | The equations of a closed type family after refreshing local 'TyCon's.
closedFamilyBranchesWith :: PosFamEnv -> TyCon -> [CoAxBranch]
closedFamilyBranchesWith pos_env = closedFamilyBranches . pfe_resolve pos_env

-- | Is this family opaque for strict-positivity checking?
-- See Note [Equationless closed and uninterpreted families in positivity] in GHC.Tc.Gen.Totality.
isOpaqueFamilyWith :: PosFamEnv -> TyCon -> Bool
isOpaqueFamilyWith pos_env tc0 =
  let tc = pfe_resolve pos_env tc0
  in isFamilyTyCon tc
       && not (pfe_open_ok pos_env && isOpenFamilyTyCon tc)
       && (case closedTypeFamily_maybe tc of
             Just (CTF (Just _))     -> projecting tc
             Just (CTF_Scoped _ _ _) -> projecting tc
             Just (CTF Nothing)      -> isOpaqueEmptyClosed pos_env tc
             Just CTF_Abstract       -> True
             Just (CTF_BuiltIn _)    -> True
             Nothing                 -> True)
       && kindHoldsTypes (tyConResKind tc)
  where
    projecting tc = fromMaybe (isProjectingFamily tc) (lookupNameEnv (pfe_projecting pos_env) (tyConName tc))

-- | Does this TyCon hide what it stands for: an opaque family, or an abstract
-- type of an hs-boot file that the module does not define itself?
-- See Note [Abstract types in positivity] in GHC.Tc.Gen.Totality.
isOpaqueTyConWith :: PosFamEnv -> TyCon -> Bool
isOpaqueTyConWith pos_env tc =
  isOpaqueFamilyWith pos_env tc
    || (isAbstractTyCon tc && isAbstractTyCon (pfe_resolve pos_env tc))

-- | True if an equationless closed family ('CTF Nothing') can stand for
-- hidden equations (withheld @T:@ tables, @P1:/P2:@ placeholders, @hs-boot@
-- imports, or unverified @U:@ families).
isOpaqueEmptyClosed :: PosFamEnv -> TyCon -> Bool
isOpaqueEmptyClosed pos_env tc
  | pfe_is_source_imp pos_env nm      = True
  | isJust (sourceTableTermOcc occ)   =
      not (nm `elemNameSet` pfe_safe_empty pos_env)
  | isSourcePairOcc occ               = True
  | isJust (uninterpretedTermOcc occ) =
      not (nm `elemNameSet` pfe_safe_empty pos_env)
  | otherwise                         = False
  where
    nm  = tyConName tc
    occ = getOccName nm
    isSourcePairOcc o =
      isTcOcc o && ("P1:" `isPrefixOf` occNameString o || "P2:" `isPrefixOf` occNameString o)

-- | Can a type of this kind be, or contain, the type of a value?
-- See Note [Positivity through type families and indices] in GHC.Tc.Gen.Totality.
kindHoldsTypes :: Kind -> Bool
kindHoldsTypes = fst . kindHoldsTypesState emptyNameSet

-- | Variant of 'kindHoldsTypes' that threads a set of algebraic 'TyCon's
-- already proven not to hold types when applied to type-free arguments.
kindHoldsTypesState :: NameSet -> Kind -> (Bool, NameSet)
kindHoldsTypesState known_safe k0 = case go emptyNameSet known_safe k0 of
  (True, _)      -> (True, known_safe)
  res@(False, _) -> res
  where
    -- @seen@ tracks algebraic TyCons on the current path when their arguments
    -- can hold types or are unsaturated; @no_types@ caches algebraic TyCons
    -- already proven not to hold types on type-free saturated arguments,
    -- avoiding exponential re-walks of mutually recursive first-order syntax
    -- datatypes.
    go :: NameSet -> NameSet -> Kind -> (Bool, NameSet)
    go seen no_types k = case coreFullView k of
      TyVarTy tv -> go seen no_types (varType tv)

      TyConApp tc args
        | isTypeTc tc || isFamilyTyCon tc || isClassTyCon tc
          || isAbstractTyCon tc || isTypeSynonymTyCon tc
        -> (True, no_types)
        | isAlgTyCon tc
        -> if length args == tyConArity tc
             then case anyState (go seen) no_types args of
                    (False, no_types1)
                      | tyConName tc `elemNameSet` no_types1
                      -> (False, no_types1)
                      | otherwise
                      -> let no_types2 = extendNameSet no_types1 (tyConName tc)
                         in anyState (conHoldsTypes seen args) no_types2 (tyConDataCons tc)
                    (True, _)
                      | tyConName tc `elemNameSet` seen
                      -> (True, no_types)
                      | otherwise
                      -> let seen' = extendNameSet seen (tyConName tc)
                         in anyState (conHoldsTypes seen' args) no_types (tyConDataCons tc)
             else if tyConName tc `elemNameSet` seen
                    then anyState (go seen) no_types args
                    else let seen' = extendNameSet seen (tyConName tc)
                         in anyState (conHoldsTypes seen' args) no_types (tyConDataCons tc)
        | otherwise
        -> anyState (go seen) no_types args

      AppTy f a -> orState (go seen) no_types f a

      FunTy { ft_arg = arg, ft_res = res } -> orState (go seen) no_types arg res

      ForAllTy _ bndr body -> orState (go seen) no_types (binderType bndr) body

      DepFunTy _ b body -> orState (go seen) no_types (varType b) body

      ExistsTy _ tv body -> orState (go seen) no_types (varType tv) body

      DepDictTy b body -> orState (go seen) no_types (varType b) body

      CastTy t _ -> go seen no_types t

      LitTy _ -> (False, no_types)

      CoercionTy _ -> (False, no_types)

      TermVarTy v -> go seen no_types (varType v)

      TermAppTy f arg -> orState (go seen) no_types (varType f) arg

      ClassAppTy _ insts dict operand kind ->
        anyState (go seen) no_types (dict : operand : kind : insts)

    isTypeTc tc = tc `hasKey` tYPETyConKey || tc `hasKey` cONSTRAINTTyConKey

    orState f st x y = case f st x of
      res@(True, _) -> res
      (False, st')  -> f st' y

    anyState _ st [] = (False, st)
    anyState f st (x : xs) = case f st x of
      res@(True, _) -> res
      (False, st')  -> anyState f st' xs

    conHoldsTypes :: NameSet -> [Type] -> NameSet -> DataCon -> (Bool, NameSet)
    conHoldsTypes seen' args no_types dc =
      let (univ_tvs, ex_tvs, _, _, orig_args, _) = dataConFullSig dc
          (univ_args, extra_args) = splitAt (length univ_tvs) args
          (bound_tvs, bound_args) = unzip
            [ (tv, arg) | (tv, arg) <- zip univ_tvs univ_args
                        , not (isCoercionTy arg) ]
          rem_univ_tvs = drop (length univ_args) univ_tvs
          tys_to_check
            | null bound_tvs
            = map varType rem_univ_tvs
                ++ map varType ex_tvs
                ++ map scaledThing orig_args
                ++ extra_args
            | otherwise
            = let src_fvs = tyCoVarsOfTypes (map varType rem_univ_tvs
                                             ++ map varType ex_tvs
                                             ++ map scaledThing orig_args)
                  subst0 = extendSubstInScopeSetFromSource
                             (mkTvSubstPrs (zip bound_tvs bound_args)) src_fvs
                  (subst1, rem_univ_tvs') = substVarBndrs subst0 rem_univ_tvs
                  (subst2, ex_tvs') = substVarBndrs subst1 ex_tvs
              in map varType rem_univ_tvs'
                   ++ map varType ex_tvs'
                   ++ map (substTy subst2 . scaledThing) orig_args
                   ++ extra_args
      in anyState (go seen') no_types tys_to_check

-- | Is the kind of a part of a type larger than the kind of the whole type?
-- See Note [Taking something large out of a type] in GHC.Tc.Gen.Totality.
isLargerKind :: Kind -> Kind -> Bool
isLargerKind part whole
  | part `eqType` whole, (_, _, res) <- splitFunTys part, isTypeLikeKind res = False
  | otherwise = maybe True (> fst (kindOrder whole)) (snd (kindOrder part))

-- | The lowest and the highest order that a kind can have. The order is -1 for a
-- kind that holds no types, and 0 for 'Type'. There is no highest order for a kind
-- variable, and for data that stores something large or hidden.
-- See Note [Taking something large out of a type] in GHC.Tc.Gen.Totality.
kindOrder :: Kind -> (Int, Maybe Int)
kindOrder k = case coreFullView k of
  _ | isTypeLikeKind k -> (0, Just 0)
  FunTy { ft_arg = a, ft_res = r } ->
    let (arg_low, arg_high) = kindOrder a
        (res_low, res_high) = kindOrder r
    in (above arg_low `max` res_low, max <$> (above <$> arg_high) <*> res_high)
  _ | not (kindHoldsTypes k) -> (-1, Just (-1))
    | storesPlainTypes [] k  -> (0, Just 0)
    | otherwise              -> (-1, Nothing)
  where
    above n = if n < 0 then n else n + 1

-- | Does this kind hold only types of kind 'Type', as @[Type]@ does?
storesPlainTypes :: [TyCon] -> Kind -> Bool
storesPlainTypes seen k = case coreFullView k of
  _ | isTypeLikeKind k -> True
  TyConApp tc args
    | isFamilyTyCon tc || isAbstractTyCon tc || not (isAlgTyCon tc) -> not (kindHoldsTypes k)
    | not (all (storesPlainTypes seen) [ arg | (tv, arg) <- zip (tyConTyVars tc) args
                                             , isTypeLikeKind (tyVarKind tv) ]) -> False
    | tc `elem` seen -> True
    | otherwise ->
        all (\dc -> let (univ_tvs, ex_tvs, _, _, orig_args, _) = dataConFullSig dc
                    in (all isCoVar ex_tvs || not (kindHoldsTypes k))
                         && equalLength univ_tvs args
                         && all (storesPlainTypes (tc : seen) . substTyWithUnchecked univ_tvs args . scaledThing)
                                orig_args)
            (tyConDataCons tc)
  _ -> not (kindHoldsTypes k)

-- | Does an equation of this closed family take something too large out of a
-- pattern? See Note [Taking something large out of a type] in GHC.Tc.Gen.Totality.
isProjectingFamily :: TyCon -> Bool
isProjectingFamily = any (isProjectingEquation (const False) id) . closedFamilyBranches

-- | Does an equation take something too large out of a pattern, and use it on the
-- right side? A variable that a pattern also gives without such a step does not
-- count: its other occurrences only have to match. A field type of a datatype in
-- the patterns does not count either, if the first argument accepts the datatype.
-- The second argument replaces the variables in a kind by what a use knows of them.
-- See Note [Taking something large out of a type] in GHC.Tc.Gen.Totality.
isProjectingEquation :: (TyCon -> Bool) -> (Kind -> Kind) -> CoAxBranch -> Bool
isProjectingEquation use_fields inst br =
  any (\tv -> not (tv `elemVarSet` given) && tv `elemVarSet` used) [ tv | (tv, True) <- occs ]
  where
    lhs   = map expandTypeSynonyms (coAxBranchLHS br)
    used  = used_in (expandTypeSynonyms (coAxBranchRHS br))
    occs  = concatMap (walk False) lhs
    given = mkVarSet [ tv | (tv, False) <- occs ]

    -- Each variable of a pattern, and if a step that leads to it is too large.
    walk :: Bool -> Type -> [(Var, Bool)]
    walk too_large pat = case coreFullView pat of
      TyVarTy tv -> [(tv, too_large)]
      TyConApp con args
        | isPromotedDataCon con -> concatMap (walk too_large) args
        | otherwise             -> concatMap (step too_large pat) args
      AppTy f a -> concatMap (step too_large pat) [f, a]
      FunTy { ft_arg = a, ft_res = r } -> walk too_large a ++ walk too_large r
      CastTy t _ -> walk too_large t
      _ -> []

    step too_large whole part =
      walk (too_large || isLargerKind (inst (typeKind part)) (inst (typeKind whole))) part

    -- The variables of the right side outside the field types.
    used_in ty
      | any (eqType ty) fields = emptyVarSet
      | otherwise = case ty of
          TyConApp _ args -> mapUnionVarSet used_in args
          AppTy f a       -> used_in f `unionVarSet` used_in a
          _               -> tyCoVarsOfType ty

    fields =
      [ substTyWithUnchecked (dataConUnivTyVars dc) args (scaledThing field)
      | TyConApp con args <- lhs
      , isAlgDataTyCon con, use_fields con, args `lengthIs` tyConArity con
      , dc <- tyConDataCons con, isVanillaDataCon dc
      , field <- dataConOrigArgTys dc ]

-- | Does @ty@ contain a non-family, non-synonym 'TyCon' in @rec_tcs@ outside
-- any type-family application or coercion? Normalisation cannot remove such
-- an occurrence.
hasDirectRecTyCon :: NameSet -> Type -> Bool
hasDirectRecTyCon rec_tcs = go
  where
    go ty = case coreFullView ty of
      TyConApp tc args
        | isFamilyTyCon tc || isTypeSynonymTyCon tc -> False
        | tyConName tc `elemNameSet` rec_tcs        -> True
        | otherwise                                 -> any go args
      FunTy _ _ w a b       -> go w || go a || go b
      AppTy f a             -> go f || go a
      ForAllTy _ bndr b     -> go (binderType bndr) || go b
      DepFunTy _ bndr b     -> go (varType bndr) || go (idMult bndr) || go b
      ExistsTy _ tv b       -> go (varType tv) || go b
      DepDictTy d b         -> go (varType d) || go b
      CastTy t _            -> go t
      TermAppTy _ a         -> go a
      ClassAppTy _ is d o k -> go d || go o || go k || any go is
      _                     -> False

-- | Does a type reach one of the given TyCons, an opaque family or an abstract type?
mentionsTyConsWith :: PosFamEnv -> FamReachCache -> FamInstEnvs -> NameSet -> Type -> Bool
mentionsTyConsWith pos_env fam_cache fam_envs rec_tcs ty
  | hasDirectRecTyCon rec_tcs ty = True
  | otherwise =
      let ty' = expandTypeSynonyms ty
      in hasDirectRecTyCon rec_tcs ty'
           || let fast = nonDetEltsUniqSet $
                    reachableFromTyConsSetWith fam_cache (nonDetEltsUniqSet (tyConsOfType ty'))
              in any (\tc -> tyConName tc `elemNameSet` rec_tcs || isOpaqueTyConWith pos_env tc || isOpenFamilyTyCon tc) fast
                   && any (\tc -> tyConName tc `elemNameSet` rec_tcs || isOpaqueTyConWith pos_env tc)
                          (reachableTyConsWith fam_cache fam_envs ty')

-- | Does a kind contain a function or quantifier arrow?
hasHigherKinded :: Kind -> Bool
hasHigherKinded k = case coreFullView k of
  FunTy {}        -> True
  ForAllTy {}     -> True
  DepFunTy {}     -> True
  TyConApp _ args -> any hasHigherKinded args
  AppTy f a       -> hasHigherKinded f || hasHigherKinded a
  CastTy t _      -> hasHigherKinded t
  _               -> False

-- | Check that every constructor of a data, newtype or class declaration is
-- strictly positive with respect to its mutually recursive SCC.
isStrictlyPositiveDatatype :: PosFamEnv -> FamReachCache -> FamInstEnvs -> NameEnv Bool
                           -> NameSet -> TyCon -> Bool
isStrictlyPositiveDatatype pos_env fam_cache fam_envs scc_eq_specs_clean scc_names tc
  | isDelayedTyCon tc = True
  | otherwise =
      fromMaybe True (lookupNameEnv scc_eq_specs_clean (tyConName tc))
        && go_dcs emptyNameSet (tyConDataCons tc)
  where
    go_dcs _ [] = True
    go_dcs safe0 (dc : dcs) = case strictlyPositiveCon safe0 dc of
      (True, safe1) -> go_dcs safe1 dcs
      (False, _)    -> False

    strictlyPositiveCon :: NameSet -> DataCon -> (Bool, NameSet)
    strictlyPositiveCon safe0 dc =
      let (_, ex_tvs, eq_spec, theta, orig_args, _) = dataConFullSig dc
          arg_binders = dataConRepArgBinders dc ++ repeat Nothing
          eq_rhss = [ expandTypeSynonyms rhs | spec <- eq_spec, let (_, rhs) = eqSpecPair spec ]
          collect_risky (s, acc) tv = case kindHoldsTypesState s (tyVarKind tv) of
            (True, s')  -> (s', tv : acc)
            (False, s') -> (s', acc)
          (safe1, risky_list) = foldl' collect_risky (safe0, []) ex_tvs
          risky = mkVarSet risky_list
          hk_risky = [ tv | tv <- risky_list, hasHigherKinded (tyVarKind tv) ]
          theta_fvs = tyCoVarsOfTypes theta
          eq_spec_fvs = tyCoVarsOfTypes (dataConEqSpecPreds dc)
          arg_infos
            | isEmptyVarSet risky = []
            | otherwise =
                [ (ty, tyCoVarsOfType ty)
                | arg <- orig_args
                , let raw = scaledThing arg
                , not (isEmptyVarSet (tyCoVarsOfType raw `intersectVarSet` risky))
                , let ty = normaliseField fam_envs raw
                ]
          -- Existential variables that appear in @theta@ or alongside a
          -- recursive TyCon inside a non-recursive container field can never
          -- be sealed.
          rec_linked_risky
            | isEmptyVarSet risky = emptyVarSet
            | otherwise = mkVarSet
                [ tv
                | tv <- risky_list
                , tv `elemVarSet` theta_fvs
                  || any (\(ty, fvs) ->
                       tv `elemVarSet` fvs
                         && not (isDirectRecApp ty)
                         && mentionsTyConsWith pos_env fam_cache fam_envs scc_names ty)
                         arg_infos
                ]
          -- Compute sealed equational-law existentials (and sealed retained
          -- field binders) of @dc@.
          -- See Note [Sealed equational-law existentials in positivity].
          sealed_ex
            | isEmptyVarSet risky = emptyVarSet
            | otherwise =
                let init_ex = mkVarSet
                      [ tv
                      | tv <- risky_list
                      , not (tv `elemVarSet` eq_spec_fvs)
                      , not (tv `elemVarSet` rec_linked_risky)
                      ]
                    field_slots =
                      [ (mb, expandTypeSynonyms (scaledThing arg))
                      | (mb, arg) <- zip arg_binders orig_args ]
                    init_ret = mkVarSet
                      [ b
                      | (Just b, field_ty) <- field_slots
                      , not (b `elemVarSet` eq_spec_fvs)
                      , not (b `elemVarSet` theta_fvs)
                      , not (mentionsTyConsWith pos_env fam_cache fam_envs scc_names field_ty)
                      , isEmptyVarSet (tyCoVarsOfType field_ty `intersectVarSet` risky)
                      ]
                in computeSealedLawVars pos_env fam_cache fam_envs safe1 scc_names
                     rec_linked_risky risky init_ex init_ret field_slots
          -- An unsealed existential variable that appears alongside an
          -- unsealed higher-kinded risky variable in a field can be equated
          -- to a higher-kinded application, so treat it as carrying a
          -- recursive occurrence across all fields.
          unsealed_hk = [ tv | tv <- hk_risky, not (tv `elemVarSet` sealed_ex) ]
          eq_risky
            | isEmptyVarSet risky = emptyVarSet
            | otherwise =
                rec_linked_risky `unionVarSet` mkVarSet
                  [ tv
                  | tv <- risky_list
                  , not (tv `elemVarSet` sealed_ex)
                  , not (hasHigherKinded (tyVarKind tv))
                  , any (\(_, fvs) ->
                      tv `elemVarSet` fvs && any (`elemVarSet` fvs) unsealed_hk)
                      arg_infos
                  ]
          check_field raw_ty
            | not (isEmptyVarSet sealed_ex)
            , not (isEmptyVarSet (tyCoVarsOfType (expandTypeSynonyms raw_ty) `intersectVarSet` sealed_ex))
            = True
            | otherwise
            = strictlyPositiveInSet pos_env fam_cache fam_envs scc_eq_specs_clean safe1
                scc_names eq_risky risky eq_rhss raw_ty
          ok = not (any (mentionsTyConsWith pos_env fam_cache fam_envs scc_names) theta)
                 && all (check_field . scaledThing) orig_args
      in (ok, safe1)

    isDirectRecApp ty = case tyConAppTyCon_maybe (coreFullView ty) of
      Just hd -> tyConName hd `elemNameSet` scc_names
      Nothing -> False

{- Note [Sealed equational-law existentials in positivity]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A constructor can existentially quantify an operation over a polymorphic
carrier and bundle equational laws for that operation, for example:

  data Assoc a where
    MkAssoc :: forall a (op :: a -> a -> a).
               (foreach (x :: a) -> op (op x x) x :~: x) -> Assoc a

  data SemigroupBundle a where
    MkSemigroup :: forall a (op :: a %U -> a %U -> a).
                   (foreach (x :: a) -> foreach (y :: a) -> Inspect (op x y)) ->
                   IsSemigroup op ->
                   SemigroupBundle a

Because @a :: Type@ can be instantiated to @Type@, 'kindHoldsTypes' puts @op@
in the risky existential set. In general, a higher-kinded existential @c@ in
an equality field can encode non-termination without recursion:

  data BadEqIndex (a :: Type) (b :: Type) where
    MkBadEqIndex :: forall (c :: Type -> Type) (b :: Type).
                    (b :~: c (c ())) -> BadEqIndex (c ()) b

  data BadEqNoEqSpec (a :: Type) (b :: Type) where
    MkBadEqNoEqSpec :: forall (c :: Type -> Type) (a :: Type) (b :: Type).
                       (a :~: c ()) -> (b :~: c (c ())) -> BadEqNoEqSpec a b

Every such exploit must either identify @c@ with an outer type constructor
(through @eq_spec@, @theta@, or an equality mentioning a universal parameter
or concrete type constructor) or store a value of a type built from @c@.

'computeSealedLawVars' finds the greatest fixpoint of existential variables
@sealed_ex@ (and optional retained field binders @sealed_ret@ such as the
identity element @e@ in a monoid bundle) such that:

  1. No variable in @sealed_ex@ appears in @eq_spec@, in @theta@, or
     alongside a recursive 'TyCon' in any field.
  2. Every constructor field that mentions @sealed_ex@ or @sealed_ret@ is a
     sealed equality-law field ('is_law_field'): after peeling @forall@ and
     @foreach@ binders whose kinds are ambient-safe, the body is a non-recursive
     algebraic container (such as @(:~:)@, @Inspect@, @IsSemigroup@, or
     @IsMonoid@) whose constructors have no existentials and no active @theta@,
     whose active and @eq_spec@-linked parameters receive only sealed law terms
     ('is_law_term'), and whose active fields are recursively sealed law fields.
  3. A sealed law term contains only variables from @sealed_ex@ and local law
     binders, applications, and promoted data constructors of non-type-holding
     kinds. It contains no universal parameters, no concrete type constructors
     such as @()@, no type families, and no arrows.

When the enclosing datatype is later used as a container inside another
recursive datatype (such as @data WrapAssoc = MkWrapAssoc (Assoc WrapAssoc)@),
'strictlyPositiveInSet' checks the constructor fields directly without sealing,
so negative occurrences of the carrier @a@ under @foreach (x :: a)@ stay
rejected.
-}

-- | Compute the greatest fixpoint of sealed equational-law existential
-- variables of a constructor.
-- See Note [Sealed equational-law existentials in positivity].
computeSealedLawVars
  :: PosFamEnv -> FamReachCache -> FamInstEnvs -> NameSet -> NameSet
  -> VarSet -> VarSet -> VarSet -> VarSet -> [(Maybe Id, Type)]
  -> VarSet
computeSealedLawVars pos_env fam_cache fam_envs safe_kinds scc_names
                     rec_linked risky init_ex init_ret field_slots =
  fix init_ex init_ret
  where
    kindHolds k = fst (kindHoldsTypesState safe_kinds k)

    top_forbidden = risky `unionVarSet` rec_linked

    safe_ambient forbidden ty =
      let ty' = expandTypeSynonyms ty
          fvs = tyCoVarsOfType ty'
      in isEmptyVarSet (fvs `intersectVarSet` forbidden)
           && not (mentionsTyConsWith pos_env fam_cache fam_envs scc_names ty')

    is_law_term allowed_ex local_vars ty0 = case coreFullView (expandTypeSynonyms ty0) of
      TyVarTy tv  -> tv `elemVarSet` allowed_ex || tv `elemVarSet` local_vars
      TermVarTy v -> v `elemVarSet` local_vars
      AppTy f a   -> is_law_term allowed_ex local_vars f && is_law_term allowed_ex local_vars a
      TyConApp tc args
        | isPromotedDataCon tc
        , not (kindHolds (tyConResKind tc))
        -> all (is_law_term allowed_ex local_vars) args
      _ -> False

    is_law_field seen forbidden allowed_ex local_vars ty0 =
      let ty = expandTypeSynonyms ty0
      in if any isFamilyTyCon (nonDetEltsUniqSet (tyConsOfType ty))
           then False
           else case coreFullView ty of
             ForAllTy _ bndr body ->
               let tv = binderVar bndr
               in safe_ambient forbidden (binderType bndr)
                    && is_law_field seen (delVarSet forbidden tv) (delVarSet allowed_ex tv)
                         (extendVarSet local_vars tv) body
             DepFunTy _ bndr body ->
               safe_ambient forbidden (varType bndr)
                 && safe_ambient forbidden (idMult bndr)
                 && is_law_field seen (delVarSet forbidden bndr) (delVarSet allowed_ex bndr)
                      (extendVarSet local_vars bndr) body
             TyConApp c args
               | isAlgDataTyCon c
               , not (tyConName c `elemNameSet` seen)
               , not (tyConName c `elemNameSet` scc_names)
               , let c_tvs = tyConTyVars c
               , equalLength args c_tvs
               -> let pairs = zip c_tvs args
                      active_c = mkVarSet
                        [ tv | (tv, arg) <- pairs
                             , not (isEmptyVarSet (tyCoVarsOfType (expandTypeSynonyms arg)
                                                     `intersectVarSet` allowed_ex)) ]
                      active_args_ok =
                        all (\(_, arg) -> is_law_term allowed_ex local_vars arg)
                            [ p | p@(tv, _) <- pairs, tv `elemVarSet` active_c ]
                      other_args_ok =
                        all (\(_, arg) -> safe_ambient forbidden arg)
                            [ p | p@(tv, _) <- pairs, not (tv `elemVarSet` active_c) ]
                      sub_local = mkVarSet
                        [ tv | (tv, arg) <- pairs
                             , not (tv `elemVarSet` active_c)
                             , is_law_term allowed_ex local_vars arg ]
                      seen' = extendNameSet seen (tyConName c)
                      check_con cdc =
                        let (univ_tvs, ex_tvs', eq_spec', theta', orig_args', _) = dataConFullSig cdc
                            inst = substTyWithUnchecked univ_tvs (mkTyVarTys c_tvs)
                            eqs = [ (inst (mkTyVarTy l), inst r)
                                  | s <- eq_spec', let (l, r) = eqSpecPair s ]
                            eq_linked = closeEqActive active_c eqs
                            eq_specs_ok =
                              all (\(l, r) ->
                                    if isEmptyVarSet (tyCoVarsOfType l `intersectVarSet` eq_linked)
                                         && isEmptyVarSet (tyCoVarsOfType r `intersectVarSet` eq_linked)
                                      then True
                                      else is_law_term active_c sub_local l
                                             && is_law_term active_c sub_local r)
                                  eqs
                            dc_theta = map (expandTypeSynonyms . inst) theta'
                            theta_ok = all (safe_ambient active_c) dc_theta
                            arg_bndrs' = dataConRepArgBinders cdc ++ repeat Nothing
                            field_slots' =
                              [ (mb, expandTypeSynonyms (inst (scaledThing a)))
                              | (mb, a) <- zip arg_bndrs' orig_args' ]
                            cdc_ret_ids = mkVarSet
                              [ b | (Just b, fty) <- field_slots'
                                  , safe_ambient active_c fty ]
                            sub_local' = sub_local `unionVarSet` cdc_ret_ids
                            fields_ok = all (\(_, fty) ->
                              let fvs = tyCoVarsOfType fty
                                  uses_active = not (isEmptyVarSet (fvs `intersectVarSet` active_c))
                                  uses_ret    = not (isEmptyVarSet (fvs `intersectVarSet` cdc_ret_ids))
                              in if uses_active || uses_ret
                                   then is_law_field seen' active_c active_c sub_local' fty
                                   else safe_ambient active_c fty)
                              field_slots'
                        in null ex_tvs' && eq_specs_ok && theta_ok && fields_ok
                  in not (isEmptyVarSet active_c)
                       && active_args_ok
                       && other_args_ok
                       && all check_con (tyConDataCons c)
             _ -> False

    fix cand_ex cand_ret
      | isEmptyVarSet cand_ex = emptyVarSet
      | otherwise =
          let (bad_ex, bad_ret) = foldl' check_slot (emptyVarSet, emptyVarSet) field_slots
          in if isEmptyVarSet bad_ex && isEmptyVarSet bad_ret
               then cand_ex
               else fix (cand_ex `minusVarSet` bad_ex) (cand_ret `minusVarSet` bad_ret)
      where
        check_slot (acc_ex, acc_ret) (_, fty) =
          let fvs = tyCoVarsOfType fty
              hit_ex  = fvs `intersectVarSet` cand_ex
              hit_ret = fvs `intersectVarSet` cand_ret
          in if isEmptyVarSet hit_ex && isEmptyVarSet hit_ret
               then (acc_ex, acc_ret)
               else if is_law_field emptyNameSet top_forbidden cand_ex cand_ret fty
                      then (acc_ex, acc_ret)
                      else (acc_ex `unionVarSet` hit_ex, acc_ret `unionVarSet` hit_ret)

-- | Close a set of active type variables under constructor GADT equalities.
closeEqActive :: VarSet -> [(Type, Type)] -> VarSet
closeEqActive tvs eqs =
  let step acc (l, r)
        | not (isEmptyVarSet (tyCoVarsOfType l `intersectVarSet` acc))
          || not (isEmptyVarSet (tyCoVarsOfType r `intersectVarSet` acc))
        = acc `unionVarSet` tyCoVarsOfType l `unionVarSet` tyCoVarsOfType r
        | otherwise = acc
      tvs' = foldl' step tvs eqs
  in if sizeVarSet tvs' == sizeVarSet tvs
       then tvs
       else closeEqActive tvs' eqs

-- | Check that a type parameter @param_tv@ of a recursive algebraic datatype
-- @tc@ never occurs in a non-strictly-positive position in any constructor of
-- @tc@.
paramPositiveInTyCon :: FamInstEnvs -> NameSet -> TyCon -> Var -> Bool
paramPositiveInTyCon fam_envs rec_tcs tc param_tv =
  all check_con (tyConDataCons tc)
  where
    tc_tvs = tyConTyVars tc
    check_con dc =
      let (univ_tvs, _, eq_spec, theta, orig_args, _) = dataConFullSig dc
          inst = substTyWithUnchecked univ_tvs (mkTyVarTys tc_tvs)
          eqs = [ (inst (mkTyVarTy lhs), inst rhs)
                | spec <- eq_spec, let (lhs, rhs) = eqSpecPair spec ]
          active = closeEqActive (unitVarSet param_tv) eqs
          dc_theta = map (normaliseField fam_envs . inst) theta
          fields = map (normaliseField fam_envs . inst . scaledThing) orig_args
      in all (\t -> isEmptyVarSet (tyCoVarsOfType t `intersectVarSet` active)) dc_theta
           && all (pos_in emptyNameSet active) fields

    pos_in seen active ty0
      | isEmptyVarSet (tyCoVarsOfType ty0 `intersectVarSet` active) = True
      | otherwise = case coreFullView ty0 of
          TyVarTy _ -> True
          FunTy _ _ _ a b ->
            isEmptyVarSet (tyCoVarsOfType a `intersectVarSet` active)
              && pos_in seen active b
          DepFunTy _ bndr b ->
            isEmptyVarSet (tyCoVarsOfType (varType bndr) `intersectVarSet` active)
              && isEmptyVarSet (tyCoVarsOfType (idMult bndr) `intersectVarSet` active)
              && pos_in seen active b
          ForAllTy _ bndr b ->
            isEmptyVarSet (tyCoVarsOfType (binderType bndr) `intersectVarSet` active)
              && pos_in seen (delVarSet active (binderVar bndr)) b
          ExistsTy _ tv b ->
            isEmptyVarSet (tyCoVarsOfType (varType tv) `intersectVarSet` active)
              && pos_in seen (delVarSet active tv) b
          DepDictTy d b ->
            isEmptyVarSet (tyCoVarsOfType (varType d) `intersectVarSet` active)
              && pos_in seen active b
          CastTy t _ -> pos_in seen active t
          app@(AppTy {})
            | (fun, args) <- splitAppTys app
            , Just _ <- getTyVar_maybe fun
            -> all (\a -> isEmptyVarSet (tyCoVarsOfType a `intersectVarSet` active)
                          || isJust (getTyVar_maybe (coreFullView a))) args
          TyConApp tc' args
            | isPromotedDataCon tc'
            -> all (pos_in seen active) args
            | isDelayedTyCon tc'
            , [_, s_arg, f_arg] <- args
            -> isEmptyVarSet (tyCoVarsOfType s_arg `intersectVarSet` active)
                 && let avoid = active `unionVarSet` tyCoVarsOfType f_arg
                        (j_tv, body) = expandDelayedBody (Just fam_envs) avoid f_arg
                    in pos_in seen (delVarSet active j_tv) (normaliseField fam_envs body)
            | tyConName tc' `elemNameSet` rec_tcs || tyConName tc' `elemNameSet` seen
            -> all (pos_in seen active) args
            | isAlgOrClassTyCon tc'
            , let tc'_tvs = tyConTyVars tc'
            , equalLength args tc'_tvs
            -> all (pos_in seen active) args &&
               let sub_active = mkVarSet
                     [ tv | (tv, arg) <- zip tc'_tvs args
                          , not (isEmptyVarSet (tyCoVarsOfType arg `intersectVarSet` active)) ]
                   seen' = extendNameSet seen (tyConName tc')
                   check_sub dc' =
                     let (u_tvs, _, eqs', th', o_args, _) = dataConFullSig dc'
                         inst' = substTyWithUnchecked u_tvs (mkTyVarTys tc'_tvs)
                         eq_prs = [ (inst' (mkTyVarTy l), inst' r)
                                  | s <- eqs', let (l, r) = eqSpecPair s ]
                         dc_act = closeEqActive sub_active eq_prs
                         th_norm = map (normaliseField fam_envs . inst') th'
                         fs_norm = map (normaliseField fam_envs . inst' . scaledThing) o_args
                     in all (\t -> isEmptyVarSet (tyCoVarsOfType t `intersectVarSet` dc_act)) th_norm
                          && all (pos_in seen' dc_act) fs_norm
               in isEmptyVarSet sub_active || all check_sub (tyConDataCons tc')
          _ -> False

-- | Check whether @arg@ is a family-free, first-order generative type that
-- occurs as a strict structural subterm of one of the constructor's GADT
-- @eq_spec@ right-hand sides reached strictly through generative non-family,
-- non-recursive constructors.
-- See Note [Positivity through type families and indices] in GHC.Tc.Gen.Totality.
isStrictGenerativeEqSpecSubterm :: FamInstEnvs -> NameSet -> VarSet -> [Type] -> Type -> Bool
isStrictGenerativeEqSpecSubterm fam_envs rec_tcs risky_tvs eq_rhss arg0 =
  let arg_norm
        | any isFamilyTyCon (nonDetEltsUniqSet (tyConsOfType (expandTypeSynonyms arg0)))
        = normaliseField fam_envs arg0
        | otherwise
        = expandTypeSynonyms arg0
      arg_risky = tyCoVarsOfType arg_norm `intersectVarSet` risky_tvs
  in not (null eq_rhss)
       && not (isEmptyVarSet arg_risky)
       && not (any (hasHigherKinded . tyVarKind) (nonDetEltsUniqSet arg_risky))
       && is_gen_arg arg_norm
       && any (strict_subterm arg_norm) eq_rhss
  where
    is_gen_arg ty = case coreFullView ty of
      TyVarTy _ -> True
      TyConApp tc args
        | isAlgDataTyCon tc || isPromotedDataCon tc
        , not (tyConName tc `elemNameSet` rec_tcs)
        -> all is_gen_arg args
        | otherwise -> False
      FunTy _ _ _ a b -> is_gen_arg a && is_gen_arg b
      LitTy _ -> True
      _ -> False

    strict_subterm needle rhs = case coreFullView (expandTypeSynonyms rhs) of
      TyConApp tc args
        | isAlgDataTyCon tc || isPromotedDataCon tc
        , not (tyConName tc `elemNameSet` rec_tcs)
        -> any (subterm needle) args
      FunTy _ _ _ a b -> subterm needle a || subterm needle b
      _ -> False

    subterm needle ty =
      let ty' = expandTypeSynonyms ty
      in ty' `eqType` needle || strict_subterm needle ty'

-- | Check that no 'TyCon' in 'initial_rec_tcs' occurs to the left of an arrow,
-- inside a binder kind, under a type family, or in a non-strictly-positive
-- container argument; and that no variable in @initial_risky_tvs@ occurs there
-- either. A risky variable in a strictly positive position is harmless.
-- See Note [Positivity through type families and indices] in GHC.Tc.Gen.Totality.
strictlyPositiveInSet :: PosFamEnv -> FamReachCache -> FamInstEnvs
                      -> NameEnv Bool -> NameSet -> NameSet -> VarSet -> VarSet -> [Type] -> Type -> Bool
strictlyPositiveInSet pos_env fam_cache fam_envs scc_eq_specs_clean safe_kinds
                      initial_rec_tcs initial_pos_tvs initial_risky_tvs initial_eq_rhss ty_in =
  go True initial_rec_tcs initial_pos_tvs initial_risky_tvs initial_eq_rhss ty_in
  where
    kindHolds k = fst (kindHoldsTypesState safe_kinds k)
    hasFamily ty =
      any isFamilyTyCon (nonDetEltsUniqSet (tyConsOfType (expandTypeSynonyms ty)))

    no_occ rec_tcs pos_tvs ty
      | isEmptyVarSet (tyCoVarsOfType ty `intersectVarSet` pos_tvs)
      = not (mentionsTyConsWith pos_env fam_cache fam_envs rec_tcs ty)
      | hasFamily ty
      = let ty' = normaliseField fam_envs ty
        in isEmptyVarSet (tyCoVarsOfType ty' `intersectVarSet` pos_tvs)
             && not (mentionsTyConsWith pos_env fam_cache fam_envs rec_tcs ty')
      | otherwise = False

    no_risk rec_tcs pos_tvs risky_tvs ty =
      let fvs = tyCoVarsOfType ty
          hit_var = not (isEmptyVarSet (fvs `intersectVarSet` pos_tvs))
                      || not (isEmptyVarSet (fvs `intersectVarSet` risky_tvs))
      in if not hit_var
           then not (mentionsTyConsWith pos_env fam_cache fam_envs rec_tcs ty)
           else if hasFamily ty
                  then let ty' = normaliseField fam_envs ty
                           fvs' = tyCoVarsOfType ty'
                       in isEmptyVarSet (fvs' `intersectVarSet` pos_tvs)
                            && isEmptyVarSet (fvs' `intersectVarSet` risky_tvs)
                            && not (mentionsTyConsWith pos_env fam_cache fam_envs rec_tcs ty')
                  else False

    safeAppArg rec_tcs pos_tvs risky_tvs arg
      | no_risk rec_tcs pos_tvs risky_tvs arg = True
      | no_occ rec_tcs pos_tvs arg
      , let arg' = whnfField fam_envs arg
      , Just tv <- getTyVar_maybe (coreFullView arg')
      , not (hasHigherKinded (tyVarKind tv))
      = True
      | otherwise = False

    eqSpecsSafe same_rec rec_tcs pos_tvs tc
      | same_rec
      , isEmptyVarSet pos_tvs
      , Just ok <- lookupNameEnv scc_eq_specs_clean (tyConName tc)
      = ok
      | otherwise
      = all (\dc -> let (univ_tvs, _, _, _, _, _) = dataConFullSig dc
                        outer_pos = delVarSetList pos_tvs univ_tvs
                    in all (no_occ rec_tcs outer_pos . expandTypeSynonyms) (dataConEqSpecPreds dc))
            (tyConDataCons tc)

    -- See Note [Index-only negative arguments in positivity].
    negArgSafe rec_tcs pos_tvs risky_tvs ty
      | no_risk rec_tcs pos_tvs risky_tvs ty = True
      | no_occ rec_tcs pos_tvs ty
      = let ty' = if hasFamily ty then normaliseField fam_envs ty else ty
        in no_occ rec_tcs pos_tvs ty'
             && isIndexOnlyNegArg rec_tcs pos_tvs 8 emptyNameEnv emptyNameEnv risky_tvs ty'
      | otherwise = False

    isIndexOnlyNegArg rec_tcs pos_tvs fuel abs_seen conc_seen risky_tvs ty0
      | no_risk rec_tcs pos_tvs risky_tvs ty0 = True
      | fuel <= (0 :: Int) = False
      | otherwise = case coreFullView (expandTypeSynonyms ty0) of
          TyConApp tc args
            | isAlgDataTyCon tc
            , not (isCoinductiveTyCon tc)
            , not (isAssumedTrustedTyCon tc)
            , not (tyConName tc `elemNameSet` rec_tcs)
            , let tc_tvs = tyConTyVars tc
            , equalLength args tc_tvs
            , not (any hasFamily args)
            -> let tc_nm = tyConName tc
                   kept_tvs = keptKindClosure tc_tvs
                   kept_args = [ arg | (tv, arg) <- zip tc_tvs args
                                     , tv `elemVarSet` kept_tvs ]
                   has_seen env key =
                     maybe False (any (eqTypes key)) (lookupNameEnv env tc_nm)
                   add_seen env key =
                     extendNameEnv env tc_nm (key : fromMaybe [] (lookupNameEnv env tc_nm))
               in if has_seen abs_seen kept_args || has_seen conc_seen args
                    then True
                    else let (abs_args, abs_tvs) =
                               abstractNonKeptArgs kept_tvs risky_tvs pos_tvs tc_tvs args
                             abs_risky = risky_tvs `unionVarSet` mkVarSet abs_tvs
                             abs_seen' = add_seen abs_seen kept_args
                             parametric_ok =
                               not (null abs_tvs)
                                 && all (check_index_con abs_seen' emptyNameEnv abs_risky abs_args)
                                        (tyConDataCons tc)
                             conc_seen' = add_seen conc_seen args
                             concrete_ok =
                               all (check_index_con abs_seen conc_seen' risky_tvs args)
                                   (tyConDataCons tc)
                         in parametric_ok || concrete_ok
          _ -> False
      where
        -- Collect higher-kinded parameters of @tc@ together with all earlier
        -- parameters free in their kinds so partial abstraction stays well-kinded.
        keptKindClosure tc_tvs =
          let step tv acc
                | hasHigherKinded (tyVarKind tv) || tv `elemVarSet` acc
                = extendVarSet (acc `unionVarSet` tyCoVarsOfType (tyVarKind tv)) tv
                | otherwise = acc
          in foldr step emptyVarSet tc_tvs

        -- Keep concrete arguments for @kept_tvs@ and replace all other
        -- parameters with fresh opaque 'TyVar's whose kinds are substituted
        -- under the prefix telescope.
        abstractNonKeptArgs kept_tvs risky pos tc_tvs args =
          let in_scope = mkInScopeSet
                (tyCoVarsOfTypes (args ++ map varType tc_tvs)
                   `unionVarSet` mkVarSet tc_tvs
                   `unionVarSet` risky
                   `unionVarSet` pos)
              go_step (sub, acc_args, acc_tvs) (tv, arg)
                | tv `elemVarSet` kept_tvs
                = (extendTvSubst sub tv arg, arg : acc_args, acc_tvs)
                | otherwise
                = let (sub', tv') = substTyVarBndr sub tv
                  in (sub', mkTyVarTy tv' : acc_args, tv' : acc_tvs)
              (_, rev_args, rev_tvs) =
                foldl' go_step (mkEmptySubst in_scope, [], []) (zip tc_tvs args)
          in (reverse rev_args, reverse rev_tvs)

        check_index_con abs_s conc_s cur_risky cur_args dc
          | not (equalLength univ_tvs cur_args) = False
          | not (all isNothing (dataConRepArgBinders dc)) = False
          | otherwise =
              let eq_rhss_dc = [ rhs | spec <- eq_spec, let (_, rhs) = eqSpecPair spec ]
                  raw_mults  = [ m | Scaled m _ <- orig_args ]
                  raw_fields = map scaledThing orig_args
                  src_fvs = tyCoVarsOfTypes
                              (map varType ex_tvs ++ eq_rhss_dc ++ theta ++ raw_mults ++ raw_fields)
                              `unionVarSet` cur_risky
                              `unionVarSet` pos_tvs
                  subst0 = extendSubstInScopeSetFromSource
                             (mkTvSubstPrs (zip univ_tvs cur_args)) src_fvs
                  (subst1, ex_tvs') = substVarBndrs subst0 ex_tvs
                  -- Mark every existential variable of @dc@ as risky so a
                  -- constructor cannot smuggle a risky value through an
                  -- equality witness or constraint.
                  risky_tvs' = cur_risky `unionVarSet` mkVarSet ex_tvs'
                  eq_rhss' = map (substTy subst1) eq_rhss_dc
                  theta'   = map (substTy subst1) theta
                  mults'   = map (substTy subst1) raw_mults
                  fields'  = map (substTy subst1) raw_fields
              in all (no_occ rec_tcs pos_tvs . varType) ex_tvs'
                   && all (no_occ rec_tcs pos_tvs) eq_rhss'
                   && all (no_risk rec_tcs pos_tvs risky_tvs') theta'
                   && all (no_risk rec_tcs pos_tvs risky_tvs') mults'
                   && all (\f_ty -> no_occ rec_tcs pos_tvs f_ty
                                      && isIndexOnlyNegArg rec_tcs pos_tvs (fuel - 1) abs_s conc_s risky_tvs' f_ty)
                          fields'
          where
            (univ_tvs, ex_tvs, eq_spec, theta, orig_args, _) = dataConFullSig dc

    -- See Note [Abstract types in positivity] in GHC.Tc.Gen.Totality.
    resolve_head ty = case ty of
      TyConApp tc args -> TyConApp (pfe_resolve pos_env tc) args
      _                -> ty

    go same_rec rec_tcs pos_tvs risky_tvs eq_rhss ty0
      | no_risk rec_tcs pos_tvs risky_tvs ty0 = True
      | otherwise = case resolve_head (coreFullView ty0) of
          TyVarTy _ -> True
          FunTy _ _ _ a b ->
            negArgSafe rec_tcs pos_tvs risky_tvs a && go same_rec rec_tcs pos_tvs risky_tvs eq_rhss b
          DepFunTy _ bndr b ->
            negArgSafe rec_tcs pos_tvs risky_tvs (varType bndr)
              && no_risk rec_tcs pos_tvs risky_tvs (idMult bndr)
              && go same_rec rec_tcs pos_tvs risky_tvs eq_rhss b
          ForAllTy _ bndr b ->
            let tv = binderVar bndr
                eq_rhss' = filter (not . elemVarSet tv . tyCoVarsOfType) eq_rhss
            in no_risk rec_tcs pos_tvs risky_tvs (binderType bndr)
                 && go same_rec rec_tcs (delVarSet pos_tvs tv) (delVarSet risky_tvs tv) eq_rhss' b
          ExistsTy _ tv b ->
            let risky_tvs'
                  | kindHolds (varType tv) = extendVarSet risky_tvs tv
                  | otherwise              = delVarSet risky_tvs tv
                eq_rhss' = filter (not . elemVarSet tv . tyCoVarsOfType) eq_rhss
            in no_risk rec_tcs pos_tvs risky_tvs (varType tv)
                 && go same_rec rec_tcs (delVarSet pos_tvs tv) risky_tvs' eq_rhss' b
          DepDictTy d b ->
            no_risk rec_tcs pos_tvs risky_tvs (varType d) && go same_rec rec_tcs pos_tvs risky_tvs eq_rhss b
          CastTy t _ -> go same_rec rec_tcs pos_tvs risky_tvs eq_rhss t
          app@(AppTy {})
            | (fun, args) <- splitAppTys app
            -> case coreFullView fun of
                 TyVarTy _ ->
                   if no_occ rec_tcs pos_tvs fun
                     then all (safeAppArg rec_tcs pos_tvs risky_tvs) args
                     else all (no_risk rec_tcs pos_tvs risky_tvs) args
                 TyConApp tc fam_args | isFamilyTyCon tc ->
                   go_family same_rec rec_tcs pos_tvs risky_tvs eq_rhss app (fam_args ++ args)
                 _ -> False
          TyConApp tc args
            | isFamilyTyCon tc
            -> go_family same_rec rec_tcs pos_tvs risky_tvs eq_rhss ty0 args
          TyConApp tc args
            | isPromotedDataCon tc
            -> all (go same_rec rec_tcs pos_tvs risky_tvs eq_rhss) args
            -- An abstract type is harmless in a strictly positive position, but
            -- it can use its arguments to the left of an arrow.
            -- See Note [Abstract types in positivity] in GHC.Tc.Gen.Totality.
            | isAbstractTyCon tc
            -> all (no_risk rec_tcs pos_tvs risky_tvs) args
            | isDelayedTyCon tc
            , [_, s_arg, f_arg] <- args
            -> no_risk rec_tcs pos_tvs risky_tvs s_arg
                 && let avoid = pos_tvs `unionVarSet` risky_tvs `unionVarSet` tyCoVarsOfType f_arg
                        (j_tv, body) = expandDelayedBody (Just fam_envs) avoid f_arg
                        eq_rhss' = filter (not . elemVarSet j_tv . tyCoVarsOfType) eq_rhss
                    in go same_rec rec_tcs (delVarSet pos_tvs j_tv) (delVarSet risky_tvs j_tv) eq_rhss' body
            | isAlgOrClassTyCon tc
            , let tc_tvs = tyConTyVars tc
            , eqSpecsSafe same_rec rec_tcs pos_tvs tc
            -> if tyConName tc `elemNameSet` rec_tcs
                 then length args <= length tc_tvs &&
                      all (\(tv, arg) ->
                        no_risk rec_tcs pos_tvs risky_tvs arg
                          || whnfField fam_envs arg `eqType` mkTyVarTy tv
                          || (no_occ rec_tcs pos_tvs arg
                              && (paramPositiveInTyCon fam_envs rec_tcs tc tv
                                  || isStrictGenerativeEqSpecSubterm fam_envs rec_tcs risky_tvs eq_rhss arg)))
                          (zip tc_tvs args)
                 else equalLength args tc_tvs &&
                      all (go same_rec rec_tcs pos_tvs risky_tvs eq_rhss) args &&
                      let active_pos = mkVarSet
                            [ tv | (tv, arg) <- zip tc_tvs args
                                 , not (safeAppArg rec_tcs pos_tvs risky_tvs arg) ]
                          active_risky = mkVarSet
                            [ tv | (tv, arg) <- zip tc_tvs args
                                 , safeAppArg rec_tcs pos_tvs risky_tvs arg
                                 , not (no_risk rec_tcs pos_tvs risky_tvs arg) ]
                          rec_tcs' = extendNameSet rec_tcs (tyConName tc)
                          check_dc dc =
                            let (univ_tvs, ex_tvs, eq_spec, theta, orig_args, _) = dataConFullSig dc
                                inst = substTyWithUnchecked univ_tvs (mkTyVarTys tc_tvs)
                                eqs = [ (inst (mkTyVarTy lhs), inst rhs)
                                      | spec <- eq_spec, let (lhs, rhs) = eqSpecPair spec ]
                                dc_eq_rhss = map (expandTypeSynonyms . snd) eqs
                                dc_pos0 = closeEqActive active_pos eqs
                                dc_risky0 = closeEqActive active_risky eqs `minusVarSet` dc_pos0
                                dc_theta = map inst theta
                                fields = map (inst . scaledThing) orig_args
                                ex_risky = mkVarSet
                                  [ tv | tv <- ex_tvs, kindHolds (inst (tyVarKind tv)) ]
                                is_container_eq_field ty = case coreFullView ty of
                                  TyConApp hd _ -> not (tyConName hd `elemNameSet` rec_tcs')
                                  _             -> False
                                dc_ex_pos
                                  | isEmptyVarSet ex_risky = emptyVarSet
                                  | otherwise = mkVarSet
                                      [ tv
                                      | raw_field <- fields
                                      , not (isEmptyVarSet (tyCoVarsOfType raw_field `intersectVarSet` ex_risky))
                                      , let field = if hasFamily raw_field
                                                      then normaliseField fam_envs raw_field
                                                      else raw_field
                                      , is_container_eq_field field
                                      , not (no_occ rec_tcs' dc_pos0 field)
                                      , tv <- ex_tvs
                                      , tv `elemVarSet` ex_risky
                                      , tv `elemVarSet` tyCoVarsOfType field
                                      ]
                                dc_pos = dc_pos0 `unionVarSet` dc_ex_pos
                                dc_risky = dc_risky0 `minusVarSet` dc_pos
                            in all (no_risk rec_tcs' dc_pos dc_risky) dc_theta
                                 && all (go False rec_tcs' dc_pos dc_risky dc_eq_rhss) fields
                      in (isEmptyVarSet active_pos && isEmptyVarSet active_risky) ||
                         all check_dc (tyConDataCons tc)
          _ -> False

    -- An application of a type family. A stuck one is accepted only in an
    -- equation, and only if nothing risky is in its arguments.
    go_family same_rec rec_tcs pos_tvs risky_tvs eq_rhss ty0 args
      | ty1 `eqType` ty0 = pfe_stuck_ok pos_env && all (no_risk rec_tcs pos_tvs risky_tvs) args
      | otherwise        = go same_rec rec_tcs pos_tvs risky_tvs eq_rhss ty1
      where
        ty1 = normaliseField fam_envs ty0

-- | An equation of a type family, for 'nonPositiveEquation'.
data FamEquation = FamEquation
  { fe_id         :: !Int             -- ^ The number of the equation in its table
  , fe_branch     :: !CoAxBranch
  , fe_rough      :: [RoughMatchTc]   -- ^ The heads of the patterns
  , fe_bad        :: Bool             -- ^ Is the right side non-positive? Lazy.
  , fe_projecting :: Bool             -- ^ 'isProjectingEquation' for unknown kinds. Lazy.
  }

-- | The equations of the type families that some types can reach.
-- See Note [The table of family equations] in GHC.Tc.Gen.Totality.
data EquationTable = EquationTable
  { et_families :: NameEnv ([FamEquation], Bool)
    -- ^ The equations of each family. Can a search from the family find a
    -- non-positive equation? Lazy.
  , et_reach    :: IntMap.IntMap [Name]
    -- ^ For the equations of these families: what a search from the right side finds.
    -- Lazy.
  }

-- | Can a step with a type family in one of these types use a non-positive
-- equation? The result names these families, in no fixed order. An equation is
-- non-positive if its right side has an application of an opaque family that is not
-- in a strictly positive position, seen with the family instances of its own module
-- (@home_envs@), or if it takes something too large out of a pattern
-- ('isProjectingEquation').
-- See Note [Non-positive equations of type families] in GHC.Tc.Gen.Totality.
nonPositiveEquation :: PosFamEnv -> FamReachCache -> FamInstEnvs -> (Name -> FamInstEnvs) -> (TyCon -> Bool)
                    -> [TyCon] -> [Type] -> [Name]
nonPositiveEquation pos_env fam_cache fam_envs home_envs non_pos universe =
  search . concatMap famApps
  where
    search apps =
      let (names, stuck) = select table_of maxReductions apps
      in names ++ concat [ IntMap.findWithDefault [] (fe_id eqn) (et_reach table) | (table, eqn) <- stuck ]

    -- The table of the module, or a new one for a family that the module does not mention.
    table_of tc
      | tyConName tc `elemNameEnv` et_families module_table = module_table
      | otherwise                                           = mk_table [tc]
    module_table = mk_table (filter isTypeFamilyTyCon universe)

    maxReductions = 64 :: Int

    -- The families of these applications with a non-positive equation that the
    -- application can use, and the equations whose right sides are still to search.
    select _ _ [] = ([], [])
    select tables fuel ((tc, mb_args) : apps)
      -- An open family can have an equation for each instance in the program. If the
      -- application reduces, look only at the equations that match, and not at the table.
      | isOpenFamilyTyCon tc
      , Just args <- args'
      , Just redn <- reduct
      = if any is_bad (usable (map instance_equation (familyInstancesFor fam_envs tc args)))
          then found else continue_with redn
      | not risky        = select tables fuel apps
      | any is_bad in_use = found
      | Just redn <- reduct = continue_with redn
      -- A local equality can select each of the equations.
      | otherwise = second ([ (table, eqn) | (eqn, _) <- in_use ] ++) (select tables fuel apps)
      where
        args'  = map (normaliseField fam_envs) <$> mfilter (`lengthAtLeast` tyConArity tc) mb_args
        reduct = case args' of
          Just args | fuel > 0 -> reduceTyFamApp_maybe fam_envs Nominal tc args
          _                    -> Nothing
        table         = tables tc
        (eqns, risky) = fromMaybe ([], True) (lookupNameEnv (et_families table) (tyConName tc))
        in_use        = usable eqns
        found         = first (tyConName tc :) (select tables fuel apps)
        continue_with redn = select tables (fuel - 1) (famApps (reductionReducedType redn) ++ apps)
        usable these = case args' of
          Nothing   -> [ (eqn, id) | eqn <- these ]
          Just args ->
            [ (eqn, inst) | let rough = roughMatchTcs args, eqn <- these
                          , not (instanceCantMatch (fe_rough eqn) rough)
                          , Just inst <- [instantiation (fe_branch eqn) args] ]

    is_bad (eqn, inst) =
      fe_bad eqn || (fe_projecting eqn && isProjectingEquation (not . non_pos) inst (fe_branch eqn))

    -- What the variables of an equation stand for at these arguments. The result is
    -- Nothing if the equation is apart from the arguments. If unification does not
    -- decide, the variables stay unknown. Rename them first.
    instantiation br args =
      let in_scope   = mkInScopeSet (tyCoVarsOfTypes args)
          (rename, _) = substVarBndrs (mkEmptySubst in_scope) (coAxBranchTyVars br)
      in case tcUnifyTysFG alwaysBindFam alwaysBindTv (map (substTy rename) (coAxBranchLHS br)) args of
           SurelyApart     -> Nothing
           Unifiable subst -> Just (substTy subst . substTy rename)
           MaybeApart {}   -> Just id

    mk_table tcs = table
      where
        table = EquationTable
          { et_families = foldl' add_family emptyNameEnv family_sccs
          , et_reach    = foldl' add_reach IntMap.empty equation_sccs }

        explored = explore 0 emptyNameSet tcs

        explore _ _ [] = []
        explore n seen (tc : rest)
          | tyConName tc `elemNameSet` seen = explore n seen rest
          | otherwise =
              (tc, eqns, next) : explore (n + length eqns) (extendNameSet seen (tyConName tc)) (next ++ rest)
          where
            eqns = zipWith (\eqn i -> eqn { fe_id = i }) (equations tc) [n ..]
            next = filter isTypeFamilyTyCon $ nonDetEltsUniqSet $ tyConsOfTypes
                     [ expandTypeSynonyms (coAxBranchRHS (fe_branch eqn)) | eqn <- eqns ]

        -- Both lists of components have each component after those that it uses.
        family_sccs = stronglyConnCompFromEdgedVerticesUniq
          [ DigraphNode family (tyConName tc) (map tyConName next) | family@(tc, _, next) <- explored ]

        add_family env scc =
          let members = flattenSCC scc
              risky   = or [ any can_be_bad eqns || any (maybe False snd . lookupNameEnv env . tyConName) next
                           | (_, eqns, next) <- members ]
          in extendNameEnvList env [ (tyConName tc, (eqns, risky)) | (tc, eqns, _) <- members ]

        can_be_bad eqn = fe_bad eqn || fe_projecting eqn

        equation_sccs = stronglyConnCompFromEdgedVerticesUniq
          [ DigraphNode (eqn, names, map fe_id next) (fe_id eqn) (map fe_id next)
          | (tc, eqns, _) <- explored, maybe False snd (lookupNameEnv (et_families table) (tyConName tc)), eqn <- eqns
          , let (names, used) = select (const table) maxReductions (famApps (coAxBranchRHS (fe_branch eqn)))
                next          = map snd used ]

        add_reach env scc =
          let members = flattenSCC scc
              names   = nubSortNames $ concat
                [ found ++ concatMap (\n -> IntMap.findWithDefault [] n env) next | (_, found, next) <- members ]
          in foldl' (\e (eqn, _, _) -> IntMap.insert (fe_id eqn) names e) env members

    -- The equations of a family. The table gives them their numbers.
    equations tc0 =
      map instance_equation (familyInstances fam_envs tc) ++
      map (equation (tyConName tc)) (closedFamilyBranches tc)
      where
        tc = pfe_resolve pos_env tc0

    instance_equation inst = let ax = famInstAxiom inst in equation (coAxiomName ax) (coAxiomSingleBranch ax)

    equation home br = FamEquation
      { fe_id         = 0
      , fe_branch     = br
      , fe_rough      = roughMatchTcs (coAxBranchLHS br)
      , fe_bad        = bad home br
      , fe_projecting = isProjectingEquation (not . non_pos) id br
      }

    -- Is an opaque family reachable from this family?
    opaque_below tc =
      isFamilyTyCon tc && fromMaybe (compute_opaque tc) (lookupNameEnv opaque_memo (tyConName tc))
    opaque_memo = mkNameEnv
      [ (tyConName tc, compute_opaque tc)
      | tc <- nonDetEltsUniqSet (reachableFromTyConsSetWith fam_cache (filter isFamilyTyCon universe))
      , isFamilyTyCon tc ]
    compute_opaque tc = any (isOpaqueFamilyWith pos_env) $ nonDetEltsUniqSet $
      reachableFromTyConsSetWith fam_cache [tc]

    -- Cheap test first: most equations mention no opaque family.
    bad home br = reaches_opaque raw_rhs && reaches_opaque rhs && not positive_rhs
      where
        raw_rhs = expandTypeSynonyms (coAxBranchRHS br)
        reaches_opaque ty = any opaque_below (nonDetEltsUniqSet (tyConsOfType ty))
        -- A data family with a visible instance is a datatype, also if the
        -- application is not saturated, as URec Char is in Rep.
        rhs = reductionReducedType (normaliseTypeWithFuel 64 (home_envs home) Representational raw_rhs)
        positive_rhs =
          strictlyPositiveInSet pos_env { pfe_stuck_ok = True } fam_cache (home_envs home) emptyNameEnv
            emptyNameSet emptyNameSet emptyVarSet emptyVarSet [] rhs

-- | The applications of type families in a type, with at most as many arguments as
-- the arity. A family in a coercion has no known arguments.
famApps :: Type -> [(TyCon, Maybe [Type])]
famApps = go . expandTypeSynonyms
  where
    go ty = case coreFullView ty of
      TyConApp tc args
        | isTypeFamilyTyCon tc -> (tc, Just (take (tyConArity tc) args)) : concatMap go args
        | otherwise            -> concatMap go args
      AppTy f a            -> go f ++ go a
      FunTy _ m w a b      -> go m ++ go w ++ go a ++ go b
      ForAllTy m bndr body -> go m ++ go (binderType bndr) ++ go body
      DepFunTy _ b body    -> go (varType b) ++ go (idMult b) ++ go body
      ExistsTy _ tv body   -> go (varType tv) ++ go body
      DepDictTy b body     -> go (varType b) ++ go body
      CastTy t co          -> go t ++ unknown (CoercionTy co)
      CoercionTy {}        -> unknown ty
      TermAppTy f arg      -> go (varType f) ++ go arg
      TermVarTy v          -> go (varType v)
      ClassAppTy _ insts dict operand kind -> concatMap go (dict : operand : kind : insts)
      TyVarTy {}           -> []
      LitTy {}             -> []

    unknown ty = [ (tc, Nothing) | tc <- nonDetEltsUniqSet (tyConsOfType ty), isTypeFamilyTyCon tc ]

{- Note [Index-only negative arguments in positivity]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A kind-polymorphic GADT can bind an existential index @y :: t@ whose kind
variable @t :: Type@ could be instantiated to @Type@ or a type-holding data
kind. For example:

  data Mem (y :: t) (ys :: [t]) where
    MemHere  :: Mem y (y : ys)
    MemThere :: Mem y ys -> Mem y (z : ys)

  data Distinct (ys :: [t]) where
    DistinctNil  :: Distinct '[]
    DistinctCons :: (Mem y ys -> Void) -> Distinct ys -> Distinct (y : ys)

Because 'kindHoldsTypes' returns 'True' for @t@, @y@ and @ys@ enter
@risky_tvs@. We cannot allow @y@ in an arbitrary negative position merely
because @y@ appears inside @y : ys@ in @eq_spec@: if @t@ is instantiated to
@data Box = MkBox ([Box] -> Type)@ and a negative container unpacks @y@ into
a value field @c '[MkBox c]@, then @w x@(Cons f _) = f (MkUnpack x)@ loops
without recursion.

Instead, 'negArgSafe' accepts a negative domain @a@ that is free of @rec_tcs@
and @pos_tvs@ when 'isIndexOnlyNegArg' proves that @a@ is built solely from
inductive, non-trusted algebraic datatypes whose constructors hold no runtime
payloads, multiplicities, retained binders, or class constraints mentioning
@risky_tvs@ or any existential variable bound by those constructors.

Cycle cutoffs must not ignore first-order parameters while checking concrete
arguments: polymorphic recursion can swap parameters, change a flag that
selects a type-family branch, or replace a safe @Type@ argument with a
value-carrying one on a second visit. 'isIndexOnlyNegArg' therefore uses two
scoped memo environments:

  1. Parametric abstraction (@abs_seen@): keep concrete arguments only for
     higher-kinded parameters and their kind dependencies (@kept_tvs@), and
     replace all other parameters with fresh opaque risky 'TyVar's. A visit
     that matches @abs_seen@ on @(tc, kept_args)@ is sound by parametricity,
     because the abstracted parameters were verified for arbitrary values
     (covering recursive witnesses such as @Mem@ and @Any ((:~:) y) ys@).
  2. Exact concrete fallback (@conc_seen@): if parametric abstraction fails
     (for example on @(Mem y '[y], Int)@), check the constructors at the
     concrete arguments with the original @abs_seen@, cutting off only when
     @conc_seen@ already records @tc@ at the exact same @args@ (bounded by
     fuel).

Because no value of a recursive or risky-dependent type can be placed inside
@a@, the negative field preserves strict positivity.
-}
