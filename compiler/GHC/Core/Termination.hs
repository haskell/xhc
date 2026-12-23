-- | Checks for arguments at logical Core binders.
module GHC.Core.Termination
  ( isFiniteLogicalArgument
  , isFiniteLogicalArgumentIn
  , isFiniteLogicalArgumentWith
  , isFiniteLogicalArgumentInWith
  , isFiniteLogicalArgumentForLint
  , isFiniteLogicalArgumentCertified
  , isFiniteLogicalFunctionBody
  , isFiniteLogicalFunctionBodyWith
  , isFiniteLogicalIndex
  , isPublishedLogicalConstructorFn
  , isCoreTotalLogicalFn
  , isFiniteLogicalUnfolding
  , logicalConstructorFnSig_maybe
  , logicalResultFnSig_maybe
  , certifyLogicalResultBinds
  , certifiedResults
  , isLogicalProofType
  , checkLogicalDefinitionBinds
  , checkLogicalDefinitionBindsWithBreakpoints
  , logicalCertificateFacts
  , LogicalIndexedFailure(..)
  , logicalProofEqualityKind_maybe
  , isLogicalProofResultType
  , isLogicalProofArrow
  , isLogicalIndexedPremise
  , isLogicalArgumentCo
  , isLogicalIndexedDomain
  , isLogicalProofArgument
  , isLogicalProofArgumentForLint
  , isLogicalEqualityCon
  , isLogicalEqualityAlias
  , logicalProofSignature
  , LogicalLevel(..)
  , logicalLevel0
  , logicalLevel1
  , LogicalSoundnessFailure(..)
  , totalityInfoAssumesPragmas
  , checkLogicalDomainType
  , checkLogicalTypePredicative
  , checkLogicalTypeWith
    -- * Shared strict positivity core
  , PosFamEnv(..)
  , defaultLogicalPosFamEnv
  , FamReachCache
  , isAlgDataTyCon
  , isAlgOrClassTyCon
  , computeDatatypeSccs
  , mkFamReachCache
  , mkEqSpecsClean
  , isStrictlyPositiveDatatype
  , normaliseField
  , whnfField
  , reachableTyConsWith
  , reachableFromTyConsSetWith
  , reachableFromTyConsWith
  , reachableFromTyConsSet
  , closedFamilyBranches
  , closedFamilyBranchesWith
  , isOpaqueFamilyWith
  , isOpaqueEmptyClosed
  , kindHoldsTypes
  , kindHoldsTypesState
  , hasDirectRecTyCon
  , mentionsTyConsWith
  , hasHigherKinded
  , tyConsUnderFamily
  ) where

import GHC.Prelude

import Control.Applicative ((<|>))

import GHC.Builtin.Modules (gHC_INTERNAL_DATA_TYPE_EQUALITY)
import GHC.Builtin.KnownKeys (cONSTRAINTTyConKey, extSizeTyConKey, sizeMaxTyConKey,
                              sizeTyConKey, tYPETyConKey, unsafeReflDataConKey)
import GHC.Builtin.WiredIn.Size (isSizeKind)
import GHC.Builtin.WiredIn.Prim (intPrimTy, wordPrimTy)
import GHC.Builtin.WiredIn.Types (manyDataConTy, tupleTyCon, unboxedUnitDataCon, unboxedUnitTy, unmatchableDataConTy)
import GHC.Core (Alt(..), AltCon(..), Bind(..), CoreExpr, CoreProgram, CoreRule(..),
                 Expr(..), collectArgs, collectArgsTicks, collectBinders, flattenBinds, isAutoRule,
                 isTypeArg, isValArg, ltAlt, mkApps, ruleActivation)
import GHC.Core.Coercion (Role(Nominal, Representational), coercionKind, coercionLKind, coercionRole, coercionType, isReflCo, isReflexiveCo)
import GHC.Core.Coercion.Axiom (Branched, ClosedTyFam(..), CoAxiom, CoAxiomRule(BranchedAxiom, UnbranchedAxiom),
                                coAxBranchRHS, sourceProofAxiomRules,
                                coAxBranchTyVars, coAxiomBranches, fromBranches)
import GHC.Core.DataCon (DataCon, dataConCannotMatch, dataConEqSpecPreds, dataConExTyCoVars, dataConFullSig,
                         dataConInstArgTys, dataConInstOrigArgTys, dataConOrigArgTys,
                         dataConOrigResTy, dataConOtherTheta, dataConRepArgBinders,
                         dataConRepArgTys, dataConRepType, dataConStupidTheta, dataConTeleBndrs, dataConTyCon,
                         dataConUnivTyVars, dataConWorkId, dataConWrapId_maybe, eqSpecType)
import GHC.Core.FamInstEnv (FamInstEnvs, emptyFamInstEnvs, reduceTyFamApp_maybe)
import GHC.Core.FVs (exprFreeVars, orphNamesOfExprs)
import GHC.Core.Map.Type (TypeMap, emptyTypeMap, extendTypeMap, lookupTypeMap)
import GHC.Core.Positivity
  ( FamReachCache
  , PosFamEnv(..)
  , closedFamilyBranches
  , closedFamilyBranchesWith
  , computeDatatypeSccs
  , defaultLogicalPosFamEnv
  , extendFamReachEnv
  , hasDirectRecTyCon
  , hasHigherKinded
  , isAlgDataTyCon
  , isAlgOrClassTyCon
  , isOpaqueEmptyClosed
  , isOpaqueFamilyWith
  , isStrictlyPositiveDatatype
  , kindHoldsTypes
  , kindHoldsTypesState
  , lookupFamReachEnv
  , mentionsTyConsWith
  , mkEqSpecsClean
  , mkFamReachCache
  , normaliseField
  , reachableFromTyConsSet
  , reachableFromTyConsSetWith
  , reachableFromTyConsWith
  , reachableTyConsWith
  , tyConsUnderFamily
  , whnfField
  )
import GHC.Core.Reduction (reductionReducedType)
import GHC.Core.TyCo.Compare (eqType, eqTypes)
import GHC.Core.TyCo.FVs (coVarsOfCo, tyConsOfType, tyCoVarsOfType, tyCoVarsOfTypes)
import GHC.Core.TyCo.Rep (Coercion(AppCo, AxiomCo, CoVarCo, FunCo, GRefl, Refl, SelCo, SubCo, SymCo, TransCo,
                                   TyConAppCo, UnivCo, fco_afl,
                                   fco_afr, fco_arg, fco_ma, fco_mult, fco_res, uco_lty, uco_rty),
                          CoSel(SelTyCon), Kind, Mult, MCoercion(..), Type(..), UnivCoDeps(NoUnivCoDeps),
                          UnivCoProvenance(SubMultProv), scaledThing)
import GHC.Core.TyCon (TyCon, closedTypeFamily_maybe, isBoxedDataTyCon,
                       isAbstractTyCon, isAssumedTrustedTyCon, isClassTyCon,
                       isCoinductiveTyCon, isDataFamilyTyCon, isEnumerationTyCon, isFamilyTyCon, isLogicalResultTyCon,
                       isNamedTyConBinder, isNewTyCon, isPrimTyCon,
                       isPromotedDataCon, isPromotedDataCon_maybe, isTcTyCon,
                       isTypeFamilyTyCon, isTypeSynonymTyCon, isVanillaAlgTyCon, newTyConRhs, synTyConDefn_maybe,
                       tyConArity, tyConBinders, tyConDataCons, tyConDataCons_maybe, tyConName, tyConResKind, tyConTyVars)
import GHC.Core.Type (coreFullView, coreView,
                      isLiftedTypeKind, isManyTy, isNativeClosedIndexType, isOneTy, mkAppTys,
                      mkVisFunTyManyU, nativeLiftedNewtypeField_maybe, nativeMachineFieldRep_maybe,
                      splitAppTys,
                      splitFunTy_maybe, splitTyConApp_maybe, substTy, substTyWith,
                      tcIsLiftedTypeKind, typeKind)
import GHC.Core.Utils (applyTypeToArgs_maybe, exprType, isEmptyTy, stripTicksE)
import GHC.Data.FastString (fsLit)
import GHC.Data.Pair (Pair(..))
import GHC.Tc.Gen.SizeChange (SctGraph, SctRel(..), SctVerdict(..), basicSct,
                            callGraphWithSizeEdges, sizeChange)
import GHC.Tc.Gen.Totality.PrimOps (isTotalPrimOp)
import GHC.Types.Basic (Boxity(Boxed), isOneShotInfo)
import GHC.Types.Id (Id, idCoreRules, idInfo, idInlinePragma, idMult, idName, idOneShotInfo,
                     isDataConWorkId, isDataConWorkId_maybe, isDataConWrapId, isDataConWrapId_maybe, isExportedId,
                     isGlobalId, isJoinId, isPrimOpId_maybe, isWithheldBodyId, mkSysLocal)
import GHC.Types.Id.Info (LogicalResultStatus(FiniteArgumentsResult), hasDeclaredLogicalResult,
                          logicalResultInfo, logicalResultStatus, totalityInfo)
import GHC.Types.Literal (literalType)
import GHC.Types.InlinePragma (isNeverActive, isOpaquePragma)
import GHC.Types.Name (Name, mkTcOcc, nameModule_maybe, nameOccName)
import GHC.Types.Name.Env (NameEnv, emptyNameEnv, extendNameEnv, extendNameEnvList,
                           lookupNameEnv, mapNameEnv, nonDetNameEnvElts, plusNameEnv)
import GHC.Types.Name.Set (NameSet, delFromNameSet, delListFromNameSet, elemNameSet, emptyNameSet,
                           extendNameSet, extendNameSetList, isEmptyNameSet, mkNameSet,
                           unionNameSet, unitNameSet)
import GHC.Types.Tickish (CoreTickish, GenTickish(Breakpoint), tickishCounts)
import GHC.Types.Totality (TotalityInfo(..), TotalityProvenance(..), TotalityVerdict(..),
                           isEmptyTotalityAssumptions, isPluginTotalityProv)
import GHC.Types.Unique (hasKey, mkUniqueGrimilyWithTag)
import GHC.Types.Unique.Set (UniqSet, nonDetEltsUniqSet)
import GHC.Types.Var (CoVar, Var, VarBndr(..), DepFunTyFlag(VisibleDepFun),
                      FunTyFlag(FTF_Logical, FTF_T_T), TerminationMode(LogicalMode),
                      binderType, isCoVar, isFUNArg, isLocalId, isNonCoVarId,
                      isTyVar, tyVarKind, varTermMode, varType)
import GHC.Types.Var.Env (VarEnv, delVarEnv, delVarEnvList, emptyVarEnv, extendInScopeSet, extendVarEnv,
                          extendVarEnvList, lookupVarEnv, mkInScopeSet, mkVarEnv, uniqAway)
import GHC.Types.Var.Set (VarSet, allVarSet, elemVarSet, emptyVarSet, isEmptyVarSet,
                          extendVarSet, extendVarSetList,
                          mkVarSet, unionVarSet, unitVarSet)
import GHC.Utils.Misc (equalLength, splitAtList)

import Control.Monad (foldM, forM_, unless, when)
import GHC.Data.Graph.Directed (Node(..), SCC(..), stronglyConnCompFromEdgedVerticesUniq)
import Data.Maybe (fromMaybe, isJust, isNothing)

-- | Finite values and the validated continuation used by match compilation.
data LogicalFact = FiniteValue | FiniteFallback | UncheckedValue

-- | Recognize a tree of fully applied constructors of closed types and
-- variables whose lexical binders establish the logical judgment.
-- The caller checks the ordinary Core type of the expression.
-- See Note [Finite constructor arguments].
isFiniteLogicalArgument :: (Id -> Bool) -> CoreExpr -> Bool
isFiniteLogicalArgument = isFiniteLogicalArgumentWith (const Nothing)

-- | Like 'isFiniteLogicalArgument', and also admit saturated calls to
-- published nonrecursive constructor functions supplied by @lookup_fn@ or
-- certified in interfaces via 'logicalResultInfo'.
-- See Note [Published logical constructor functions] and
-- Note [Certified logical return values].
isFiniteLogicalArgumentWith :: (Id -> Maybe CoreExpr) -> (Id -> Bool) -> CoreExpr -> Bool
isFiniteLogicalArgumentWith = finiteLogicalArgumentWith False

finiteLogicalArgumentWith :: Bool -> (Id -> Maybe CoreExpr) -> (Id -> Bool) -> CoreExpr -> Bool
finiteLogicalArgumentWith through_breakpoints =
    finiteLogicalArgument through_breakpoints Nothing declaredResult
      (\v -> isGlobalId v && logicalResultInfo (idInfo v))

-- | Generalization of 'isFiniteLogicalArgumentWith' parameterized by the
-- predicate recognizing already-certified logical-result bindings.
-- See Note [Certified logical return values].
isFiniteLogicalArgumentCertified :: (Id -> Bool) -> (Id -> Maybe CoreExpr) -> (Id -> Bool) -> CoreExpr -> Bool
isFiniteLogicalArgumentCertified = finiteLogicalArgument False Nothing declaredResult

-- The whole-body check also needs a derivation for each local definition.
finiteLogicalArgument :: Bool -- ^ Look through GHCi breakpoints in Core Lint
                      -> Maybe (Type -> Bool)
                      -> (Id -> Bool) -- ^ Certified at the declared premises
                      -> (Id -> Bool) -- ^ Certified if all arguments are finite
                      -> (Id -> Maybe CoreExpr)
                      -> (Id -> Bool)
                      -> CoreExpr
                      -> Bool
finiteLogicalArgument through_breakpoints domain_check is_declared is_certified lookup_fn in_scope expr =
    check emptyVarEnv expr
  where
    domain_ok = fromMaybe (const True) domain_check
    whole_body = isJust domain_check

    eligible_binding v =
      not (isDataConWorkId v)
      && not (isDataConWrapId v)
      && not (isOpaquePragma (idInlinePragma v))
      && not (totalityInfoAssumesPragmas (totalityInfo (idInfo v)))

    skip_tick = skipLogicalTick through_breakpoints

    check locals value = case collectArgsTicks skip_tick value of
      (Var v, [], _)
        | finiteValue locals v -> True
        | isLocalId v, isNonCoVarId v, is_machine_rep (varType v) -> True
        | eligible_binding v
        , isNativeClosedIndexType (varType v)
        , is_certified v
        -> True
        | isGlobalId v
        , eligible_binding v
        , not (isWithheldBodyId v)
        , isNativeClosedIndexType (varType v)
        , Just body <- lookup_fn v
        , exprType body `eqType` varType v
        , isFiniteLogicalArgument (const False) body
        -> True
      (Var v, [Var unit], _)
        | Just FiniteFallback <- lookupVarEnv locals v
        , unit == dataConWorkId unboxedUnitDataCon -> True
      (Lit lit, [], _)
        | is_machine_rep (literalType lit) -> True
      (Var worker, [field], _)
        | Just con <- isDataConWorkId_maybe worker
        , let result = dataConOrigResTy con
        , Just rep <- nativeMachineFieldRep_maybe result
        , exprType field `eqType` rep
        , domain_ok result
        -> check locals field
      (Var worker, args, _)
        | Just con <- isDataConWrapId_maybe worker
        , isNewTyCon (dataConTyCon con), dataConWorkId con == worker
        , let (type_args, fields) = span isTypeArg args
              actuals = [ty | Type ty <- type_args]
              univs = dataConUnivTyVars con
        , univs `equalLength` actuals
        , let result = substTyWith univs actuals (dataConOrigResTy con)
        , checkNewtypeField result, domain_ok result
        , [field] <- fields, [field_ty] <- dataConInstOrigArgTys con actuals
        , fieldType field field_ty
        -> check locals field
      (Var constructor, args, _)
        | let is_worker = isDataConWorkId constructor
        , Just con <- if is_worker then isDataConWorkId_maybe constructor
                                   else isDataConWrapId_maybe constructor
        , is_worker || dataConWrapId_maybe con == Just constructor
        , let (type_args, fields) = span isTypeArg args
              actuals = [ty | Type ty <- type_args]
              univs = dataConUnivTyVars con
              res = dataConOrigResTy con
              res_ty = if null univs then res else substTyWith univs actuals res
        , univs `equalLength` actuals
        , isNativeClosedIndexType res_ty
        , domain_ok res_ty
        , let field_tys | is_worker = dataConInstArgTys con actuals
                        | otherwise = dataConInstOrigArgTys con actuals
        , fields `equalLength` field_tys
        -> and [fieldType field ty && check locals field | (field, ty) <- zip fields field_tys]
      (Var fun, args@(_:_), _)
        | eligible_binding fun
        , is_certified fun
        , Just (domains, _res_ty) <- logicalResultDomains (is_declared fun) (varType fun)
        , equalLength domains args
        , and (zipWith (checkCallArg locals) domains args)
        -> True
        | isGlobalId fun
        , eligible_binding fun
        , not (isWithheldBodyId fun)
        , Just body <- lookup_fn fun
        , Just (domains, res_ty) <- logicalConstructorFnSig_maybe (varType fun)
        , equalLength domains args
        , and (zipWith (\d a -> check locals a && exprType a `eqType` d) domains args)
        , isFiniteLogicalFunctionBody domains res_ty body
        -> True
      (Let (Rec [(v, rhs)]) (Var result), [], _)
        | isNonCoVarId v, not (isJoinId v), result == v
        -> check (extendVarEnv locals v UncheckedValue) rhs
      (lam@Lam{}, args@(_:_), _)
        | let (binders, body) = collectBinders lam
        , equalLength binders args
        -> and (zipWith (checkLambdaArg locals) binders args)
           && check (extendVarEnvList locals [(v, FiniteValue) | v <- binders]) body
      (Let (NonRec v rhs) body, [], _)
        | isNonCoVarId v, not (isJoinId v)
        -> let fact = bindingFact locals v rhs
           in (not whole_body || checkedFact fact)
              && check (extendVarEnv locals v fact) body
      (Case scrut b result alts, [], _)
        | isNonCoVarId b, not (isJoinId b)
        , Just (tc, actuals) <- splitTyConApp_maybe (varType b)
        , isNativeClosedIndexType (varType b)
        , exhaustive tc alts
        -> check locals scrut
           && exprType scrut `eqType` varType b
           && all (checkAlt tc actuals (extendVarEnv locals b FiniteValue) result) alts
      (Cast body co, [], _) | isReflCo co -> check locals body
      (Cast body co, [], _)
        | coercionRole co == Representational
        , Pair source target <- coercionKind co
        , Just source_rep <- nativeMachineFieldRep_maybe source
        , Just target_rep <- nativeMachineFieldRep_maybe target
        , source_rep `eqType` target_rep
        , domain_ok target
        -> check locals body
      (Cast body co, [], _)
        | coercionRole co == Representational
        , checkedNewtypeFieldCast co
        , let Pair _ target = coercionKind co
        , domain_ok target
        -> check locals body
      (Cast head_expr co, args@(_:_), _)
        | isMultiplicityWeakeningCo co
        -> check locals (mkApps head_expr args)
      _ -> False

    is_machine_rep ty = ty `eqType` intPrimTy || ty `eqType` wordPrimTy

    checkNewtypeField ty
      | isJust (nativeMachineFieldRep_maybe ty) = True
      | Just (field, _) <- nativeLiftedNewtypeField_maybe ty
      = isNativeClosedIndexType field
      | otherwise = False

    checkedNewtypeFieldCast (SymCo co) = checkedNewtypeFieldCast co
    checkedNewtypeFieldCast co@(AxiomCo (UnbranchedAxiom axiom) args)
      | all isReflCo args
      , Pair source target <- coercionKind co
      , Just (field, expected) <- nativeLiftedNewtypeField_maybe source
      = axiom == expected && target `eqType` field && isNativeClosedIndexType field
    checkedNewtypeFieldCast _ = False

    checkCallArg locals (needs_finite, domain) arg =
      exprType arg `eqType` domain
      && (if needs_finite
            then check locals arg
            else not whole_body || programmaticOperand arg)

    -- The whole-body checker still requires a proof for source local
    -- declarations. Allow programmatic operands without nested bindings.
    programmaticOperand e = case e of
      Let{} -> False
      Lam _ body -> programmaticOperand body
      App f a -> programmaticOperand f && programmaticOperand a
      Case scrut _ _ alts -> programmaticOperand scrut
                            && all (\(Alt _ _ rhs) -> programmaticOperand rhs) alts
      Cast body _ -> programmaticOperand body
      Tick _ body -> programmaticOperand body
      Pack _ _ body -> programmaticOperand body
      Unpack _ _ pkg body -> programmaticOperand pkg && programmaticOperand body
      _ -> True

    checkedFact UncheckedValue = False
    checkedFact _              = True

    finiteValue locals v = case lookupVarEnv locals v of
      Just FiniteValue -> True
      Just _ -> False
      Nothing -> in_scope v

    bindingFact locals fn (Lam token body)
      | isNonCoVarId token, isOneShotInfo (idOneShotInfo token)
      , varType token `eqType` unboxedUnitTy
      , check (extendVarEnv locals token UncheckedValue) body
      , varType fn `eqType` mkVisFunTyManyU unboxedUnitTy (exprType body)
      = FiniteFallback
    bindingFact locals _ rhs
      | check locals rhs = FiniteValue
      | otherwise = UncheckedValue

    fieldType expr ty = exprType expr `eqType` scaledThing ty

    checkLambdaArg locals v arg =
      isNonCoVarId v && not (isJoinId v)
      && isNativeClosedIndexType (varType v)
      && check locals arg && exprType arg `eqType` varType v

    -- See Note [Finite constructor arguments].
    exhaustive _ [] = False
    exhaustive _ (Alt DEFAULT [] _ : alts) =
      all (isJust . alternative) alts && and (zipWith ltAlt alts (drop 1 alts))
    exhaustive tc alts = Just (tyConDataCons tc) == traverse alternative alts
    alternative (Alt (DataAlt con) _ _) = Just con
    alternative _ = Nothing

    checkAlt tc actuals locals result (Alt con fields rhs) = case con of
      DEFAULT | null fields -> checkRhs locals
      DataAlt dc
        | dataConTyCon dc == tc
        , dataConUnivTyVars dc `equalLength` actuals
        , let types = if null actuals then dataConRepArgTys dc else dataConInstArgTys dc actuals
        , equalLength fields types && and (zipWith validField fields types)
        -> checkRhs (extendVarEnvList locals [(v, FiniteValue) | v <- fields])
      _ -> False
      where
        checkRhs env = check env rhs && exprType rhs `eqType` result

    validField v field =
      isNonCoVarId v && not (isJoinId v) && varType v `eqType` scaledThing field

-- | Consult the finite values established by enclosing Core binders.
isFiniteLogicalArgumentIn :: VarEnv Bool -> CoreExpr -> Bool
isFiniteLogicalArgumentIn = isFiniteLogicalArgumentInWith (const Nothing)

-- | Consult enclosing Core binders and published nonrecursive constructor bodies.
isFiniteLogicalArgumentInWith :: (Id -> Maybe CoreExpr) -> VarEnv Bool -> CoreExpr -> Bool
isFiniteLogicalArgumentInWith lookup_fn env =
    isFiniteLogicalArgumentWith lookup_fn (fromMaybe False . lookupVarEnv env)

-- | Check a finite value under GHCi breakpoint instrumentation.
-- See Note [Finite constructor arguments].
isFiniteLogicalArgumentForLint :: (Id -> Maybe CoreExpr) -> VarEnv Bool -> CoreExpr -> Bool
isFiniteLogicalArgumentForLint lookup_fn env =
    finiteLogicalArgumentWith True lookup_fn (fromMaybe False . lookupVarEnv env)

-- | Recognize an exported, non-withheld, non-OPAQUE binding whose type can
-- supply a published logical constructor function.
-- See Note [Published logical constructor functions].
isPublishedLogicalConstructorFn :: Id -> Bool
isPublishedLogicalConstructorFn v =
  isExportedId v
  && not (isWithheldBodyId v)
  && not (isOpaquePragma (idInlinePragma v))
  && not (totalityInfoAssumesPragmas (totalityInfo (idInfo v)))
  && isJust (logicalConstructorFnSig_maybe (varType v))

-- | Return 'True' when @v@ carries an unconditional built-in totality verdict
-- from GHC's own checker (excluding unchecked, partial, productive, plugin,
-- pending-boot, and pragma-assumed verdicts, as well as DFuns and defaults).
-- See Note [Totality-certified logical return values].
isExactCoreTotal :: Id -> Bool
isExactCoreTotal v = case totalityInfo (idInfo v) of
  TotalityFun (VerdictTotal CoreTotalityProv) -> True
  _                                           -> False

-- | Recognize an exported, non-withheld, non-OPAQUE binding proven total by
-- GHC's built-in totality checker whose type is a closed structural logical
-- function or 0-ary CAF.
-- See Note [Totality-certified logical return values].
isCoreTotalLogicalFn :: Id -> Bool
isCoreTotalLogicalFn v =
  isExportedId v
  && not (isWithheldBodyId v)
  && not (isOpaquePragma (idInlinePragma v))
  && isExactCoreTotal v
  && (isJust (logicalConstructorFnSig_maybe (varType v))
      || isNativeClosedIndexType (varType v))

-- | Check whether an unfolding of a certified 'logicalResultInfo' binding is
-- a pure finite constructor body safe to inline into a logical context.
-- Totality-certified recursive, @letrec@, or helper-calling bodies return
-- 'False' so the simplifier keeps the call as @Var f@ inside @%L@ modules.
-- See Note [Totality-certified logical return values].
isFiniteLogicalUnfolding :: Id -> CoreExpr -> Bool
isFiniteLogicalUnfolding v unf
  | Just (doms, res) <- logicalResultFnSig_maybe v
  = finiteLogicalFunctionBody Nothing (const False) (const False) doms res unf
  | isNativeClosedIndexType (varType v)
  = exprType unf `eqType` varType v && isFiniteLogicalArgument (const False) unf
  | otherwise
  = False

-- | Predicative universe level inferred for a type in the logical fragment (%L).
-- See Note [Logical sorts and universe stratification].
newtype LogicalLevel = LogicalLevel { unLogicalLevel :: Int }
  deriving (Eq, Ord)

-- | Small predicative level (L0): strictly positive predicative datatypes
-- and values.
logicalLevel0 :: LogicalLevel
logicalLevel0 = LogicalLevel 0

-- | First large predicative level (L1): Rank-1 polymorphic signatures and
-- type-classifying kinds over L0.
logicalLevel1 :: LogicalLevel
logicalLevel1 = LogicalLevel 1

-- | Reason why a type, datatype, or binding cannot enter the logical fragment (%L).
-- See Note [Logical sorts and universe stratification].
data LogicalSoundnessFailure
  = LogicalNonPositiveDatatype !Name
  | LogicalCoinductiveDatatype !Name
  | LogicalTrustedDatatype !Name
  | LogicalAssumedTotalBinding !Name
  | LogicalUniverseViolation !Type

-- | Report whether recorded totality evidence relies on a @TERMINATING@ or
-- @TRUSTED@ pragma or a non-core plugin verdict.
-- See Note [Logical sorts and universe stratification].
totalityInfoAssumesPragmas :: TotalityInfo -> Bool
totalityInfoAssumesPragmas info = case info of
  TotalityUnchecked    -> False
  TotalityFun v        -> verdict_assumes v
  TotalityDFunInfo v _ -> verdict_assumes v
  TotalityDefault v _  -> verdict_assumes v
  where
    verdict_assumes (VerdictTotalAssuming _)              = True
    verdict_assumes (VerdictTotal (PluginTotalityProv _)) = True
    verdict_assumes (VerdictTotalPendingBoot p ta _)      =
      isPluginTotalityProv p || not (isEmptyTotalityAssumptions ta)
    verdict_assumes _                                     = False

-- | Check that a logical domain type is a small (L0) strictly positive,
-- non-TRUSTED predicative type.
-- See Note [Logical sorts and universe stratification].
checkLogicalDomainType :: FamInstEnvs
                       -> NameSet
                       -> Type
                       -> Either LogicalSoundnessFailure ()
checkLogicalDomainType fam_envs trusted_tcs ty = do
  lvl <- checkLogicalTypeWith fam_envs trusted_tcs ty
  if lvl <= logicalLevel0
    then Right ()
    else Left (LogicalUniverseViolation ty)

-- | Check that a type is predicatively stratified (at most L1 for signatures
-- and kinds, with no Type :: Type self-typing, impredicative constructors,
-- non-positive datatypes, TRUSTED datatypes, or unexpanded open families).
-- See Note [Logical sorts and universe stratification].
checkLogicalTypePredicative :: FamInstEnvs
                            -> NameSet
                            -> Type
                            -> Either LogicalSoundnessFailure LogicalLevel
checkLogicalTypePredicative = checkLogicalTypeWith

-- | Infer the predicative universe level of a type in %L while checking
-- strict positivity (via the shared SCC/family/GADT positivity checker),
-- guarded newtypes, absence of TRUSTED datatypes, and predicative
-- stratification on demand. Fails closed on unexpanded open/opaque type
-- families, abstract datatypes, unknown type constructors, and fuel
-- exhaustion.
-- See Note [Logical sorts and universe stratification].
checkLogicalTypeWith :: FamInstEnvs
                     -> NameSet
                     -> Type
                     -> Either LogicalSoundnessFailure LogicalLevel
checkLogicalTypeWith fam_envs trusted_tcs root_ty =
    fst (checkLogicalTypeWithState fam_envs trusted_tcs emptyLogicalCheckCache root_ty)

-- | Memoized state threaded across repeated 'checkLogicalTypeWithState' calls
-- in a module. Caches both verified and failed algebraic/class 'TyCon' SCCs,
-- closed type family definitions, top-level checked 'Type' expressions, and
-- incremental positivity reachability / SCC tables.
data LogicalCheckCache = LogicalCheckCache
  { lcc_tycons  :: !(NameEnv (Either LogicalSoundnessFailure ()))
  , lcc_fams    :: !(NameEnv (Either LogicalSoundnessFailure LogicalLevel))
  , lcc_types   :: !(TypeMap (Either LogicalSoundnessFailure LogicalLevel))
  , lcc_fam_env :: !(NameEnv (UniqSet TyCon))
  , lcc_scc_env :: !(NameEnv ([TyCon], NameSet))
  }

emptyLogicalCheckCache :: LogicalCheckCache
emptyLogicalCheckCache =
  LogicalCheckCache emptyNameEnv emptyNameEnv emptyTypeMap emptyNameEnv emptyNameEnv

data CheckErr
  = CheckOutOfFuel
  | CheckFailed !LogicalSoundnessFailure

-- | Per-call traversal state tracking 'TyCon's and closed type families already
-- visited in the current 'checkLogicalTypeWithState' call so mutually recursive
-- SCCs are never re-walked exponentially, while deferring global cache commits
-- until the enclosing cycle succeeds with no errors.
data LocalVis = LocalVis
  { lv_tcs  :: !NameSet
  , lv_fams :: !(NameEnv LogicalLevel)
  }

emptyLocalVis :: LocalVis
emptyLocalVis = LocalVis emptyNameSet emptyNameEnv

-- | Strict state-and-error monad that preserves 'LogicalCheckCache' even when
-- a sub-check fails, so verified and failed 'TyCon's, closed families, and
-- positivity tables stay memoized across the module.
newtype LC a = LC { unLC :: LogicalCheckCache -> LocalVis -> (Either CheckErr a, LogicalCheckCache, LocalVis) }

instance Functor LC where
  fmap f (LC g) = LC $ \c v -> case g c v of
    (Right a, !c', !v') -> (Right (f a), c', v')
    (Left e,  !c', !v') -> (Left e, c', v')

instance Applicative LC where
  pure a = LC $ \c v -> (Right a, c, v)
  LC ff <*> LC fa = LC $ \c v -> case ff c v of
    (Left e,  !c', !v') -> (Left e, c', v')
    (Right f, !c', !v') -> case fa c' v' of
      (Left e,  !c'', !v'') -> (Left e, c'', v'')
      (Right a, !c'', !v'') -> (Right (f a), c'', v'')

instance Monad LC where
  LC fa >>= k = LC $ \c v -> case fa c v of
    (Left e,  !c', !v') -> (Left e, c', v')
    (Right a, !c', !v') -> unLC (k a) c' v'

getCache :: LC LogicalCheckCache
getCache = LC $ \c v -> (Right c, c, v)

modifyCache :: (LogicalCheckCache -> LogicalCheckCache) -> LC ()
modifyCache f = LC $ \c v -> let !c' = f c in (Right (), c', v)

getVis :: LC LocalVis
getVis = LC $ \c v -> (Right v, c, v)

modifyVis :: (LocalVis -> LocalVis) -> LC ()
modifyVis f = LC $ \c v -> let !v' = f v in (Right (), c, v')

failLC :: LogicalSoundnessFailure -> LC a
failLC err = LC $ \c v -> (Left (CheckFailed err), c, v)

outOfFuelLC :: LC a
outOfFuelLC = LC $ \c v -> (Left CheckOutOfFuel, c, v)

catchLC :: LC a -> (CheckErr -> LC a) -> LC a
catchLC (LC m) handler = LC $ \c v -> case m c v of
  (Right a, !c', !v') -> (Right a, c', v')
  (Left e,  !c', !v') -> unLC (handler e) c' v'

-- | Like 'checkLogicalTypeWith', threading 'LogicalCheckCache' so repeated
-- checks in the same module memoize both verified and failed 'TyCon' SCCs,
-- closed type families, positivity SCC tables, and top-level types.
checkLogicalTypeWithState :: FamInstEnvs
                          -> NameSet
                          -> LogicalCheckCache
                          -> Type
                          -> (Either LogicalSoundnessFailure LogicalLevel, LogicalCheckCache)
checkLogicalTypeWithState fam_envs trusted_tcs init_cache root_ty
  | should_cache_type root_ty
  , Just res <- lookupTypeMap (lcc_types init_cache) root_ty
  = (res, init_cache)
  | otherwise =
      case unLC (infer emptyNameSet default_fuel root_ty) init_cache emptyLocalVis of
        (Right (lvl, _), !c1, !vis1) ->
          let tc_ok = [ (nm, Right ()) | nm <- nonDetEltsUniqSet (lv_tcs vis1) ]
              c2 = if null tc_ok
                     then c1
                     else c1 { lcc_tycons = extendNameEnvList (lcc_tycons c1) tc_ok }
              c3 = if all (== logicalLevel0) (nonDetNameEnvElts (lv_fams vis1))
                     then c2 { lcc_fams = plusNameEnv (lcc_fams c2)
                                            (mapNameEnv (const (Right logicalLevel0)) (lv_fams vis1)) }
                     else c2
              c4 = if should_cache_type root_ty
                     then c3 { lcc_types = extendTypeMap (lcc_types c3) root_ty (Right lvl) }
                     else c3
          in (Right lvl, c4)
        (Left (CheckFailed e), !c1, _) ->
          let c2 = if should_cache_type root_ty
                     then c1 { lcc_types = extendTypeMap (lcc_types c1) root_ty (Left e) }
                     else c1
          in (Left e, c2)
        (Left CheckOutOfFuel, !c1, _) ->
          (Left (LogicalUniverseViolation root_ty), c1)
  where
    default_fuel :: Int
    default_fuel = 64

    should_cache_type :: Type -> Bool
    should_cache_type (LitTy _)      = False
    should_cache_type (CoercionTy _) = False
    should_cache_type _              = True

    is_trusted_tc tc =
      isAssumedTrustedTyCon tc || tyConName tc `elemNameSet` trusted_tcs

    is_type_sort_tc tc =
      tc `hasKey` tYPETyConKey
        || tc `hasKey` cONSTRAINTTyConKey
        || tc `hasKey` sizeTyConKey
        || tc `hasKey` extSizeTyConKey

    -- Normalise outermost type family applications (including oversaturated
    -- applications via 'splitAppTys') with a strict fuel bound, failing closed
    -- when fuel is exhausted while reduction can still make progress.
    view_type :: Int -> Type -> LC (Int, Type)
    view_type fuel ty0 =
      let ty1 = coreFullView ty0
      in case splitAppTys ty1 of
           (TyConApp tc head_args, extra_args)
             | isTypeFamilyTyCon tc
             , let all_args = head_args ++ extra_args
             , let arity = tyConArity tc
             , length all_args >= arity
             , let (sat_args, rest_args) = splitAt arity all_args
             , Just red <- reduceTyFamApp_maybe fam_envs Nominal tc sat_args ->
                 if fuel > 0
                   then view_type (fuel - 1) (mkAppTys (reductionReducedType red) rest_args)
                   else outOfFuelLC
           _ -> pure (fuel, ty1)

    -- Mark which TyCon parameters are named kind parameters mentioned in a
    -- later binder's kind/type or in the result kind (for example @k@ in
    -- @Proxy :: forall k. k -> Type@ or @k1, k2@ in @(~#) :: forall k1 k2. k1 -> k2 -> TYPE ...@).
    kind_param_flags :: TyCon -> [Bool]
    kind_param_flags tc = go (tyConBinders tc)
      where
        res_fvs = tyCoVarsOfType (tyConResKind tc)
        go [] = []
        go (bndr@(Bndr tv _) : rest) =
          let later_fvs = res_fvs `unionVarSet` tyCoVarsOfTypes (map binderType rest)
          in (isNamedTyConBinder bndr && tv `elemVarSet` later_fvs) : go rest

    check_kind_predicative :: NameSet -> Int -> Kind -> LC NameSet
    check_kind_predicative active_tcs fuel k = do
      (lk, deps) <- infer active_tcs fuel k
      if lk <= logicalLevel1
        then pure deps
        else failLC (LogicalUniverseViolation k)

    check_small_predicative :: NameSet -> Int -> Type -> LC NameSet
    check_small_predicative active_tcs fuel t = do
      (lt, deps) <- infer active_tcs fuel t
      if lt <= logicalLevel0
        then pure deps
        else failLC (LogicalUniverseViolation t)

    check_co_endpoints :: NameSet -> Int -> Coercion -> LC NameSet
    check_co_endpoints active_tcs fuel co = case co of
      TransCo c1 c2 -> do
        d1 <- check_co_endpoints active_tcs fuel c1
        d2 <- check_co_endpoints active_tcs fuel c2
        pure (d1 `unionNameSet` d2)
      SymCo c -> check_co_endpoints active_tcs fuel c
      SubCo c -> check_co_endpoints active_tcs fuel c
      Refl ty -> check_kind_predicative active_tcs fuel ty
      GRefl _ ty mco -> do
        d1 <- check_kind_predicative active_tcs fuel ty
        d2 <- case mco of
                MRefl   -> pure emptyNameSet
                MCo kco -> check_co_endpoints active_tcs fuel kco
        pure (d1 `unionNameSet` d2)
      UnivCo { uco_lty = l, uco_rty = r } -> do
        d1 <- check_kind_predicative active_tcs fuel l
        d2 <- check_kind_predicative active_tcs fuel r
        pure (d1 `unionNameSet` d2)
      _ -> do
        let Pair l r = coercionKind co
        d1 <- check_kind_predicative active_tcs fuel l
        d2 <- check_kind_predicative active_tcs fuel r
        pure (d1 `unionNameSet` d2)

    infer :: NameSet -> Int -> Type -> LC (LogicalLevel, NameSet)
    infer active_tcs fuel0 ty0
      | fuel0 <= 0 = outOfFuelLC
      | otherwise = do
          (fuel, ty) <- view_type fuel0 ty0
          case ty of
            TyVarTy tv -> do
              (lk, d1) <- infer active_tcs fuel (tyVarKind tv)
              pure (LogicalLevel (max 0 (unLogicalLevel lk - 1)), d1)
            TermVarTy v -> do
              (lk, d1) <- infer active_tcs fuel (varType v)
              pure (LogicalLevel (max 0 (unLogicalLevel lk - 1)), d1)
            TermAppTy f arg -> do
              if totalityInfoAssumesPragmas (totalityInfo (idInfo f))
                then failLC (LogicalAssumedTotalBinding (idName f))
                else do
                  (lf, d1) <- infer active_tcs fuel (varType f)
                  (la, d2) <- infer active_tcs fuel arg
                  if la > logicalLevel0
                    then failLC (LogicalUniverseViolation ty)
                    else pure (max (LogicalLevel (max 0 (unLogicalLevel lf - 1))) la, d1 `unionNameSet` d2)
            ClassAppTy _ insts dict operand kind -> do
              d1 <- foldM (\acc a -> do
                             (la, d') <- infer active_tcs fuel a
                             unless (la <= logicalLevel1) $
                               failLC (LogicalUniverseViolation ty)
                             pure (acc `unionNameSet` d'))
                          emptyNameSet insts
              d2 <- check_small_predicative active_tcs fuel dict
              d3 <- check_small_predicative active_tcs fuel operand
              d4 <- check_kind_predicative active_tcs fuel kind
              pure (logicalLevel0, d1 `unionNameSet` d2 `unionNameSet` d3 `unionNameSet` d4)
            LitTy _ -> pure (logicalLevel0, emptyNameSet)
            CoercionTy co -> do
              d1 <- check_co_endpoints active_tcs fuel co
              pure (logicalLevel0, d1)
            CastTy t co -> do
              d1 <- check_co_endpoints active_tcs fuel co
              (lt, d2) <- infer active_tcs fuel t
              pure (lt, d1 `unionNameSet` d2)
            AppTy f a -> do
              (lf, d1) <- infer active_tcs fuel f
              (la, d2) <- infer active_tcs fuel a
              if la > logicalLevel0
                then failLC (LogicalUniverseViolation ty)
                else pure (max lf la, d1 `unionNameSet` d2)
            FunTy _ ma mult arg res -> do
              d1 <- check_small_predicative active_tcs fuel ma
              d2 <- check_small_predicative active_tcs fuel mult
              (la, d3) <- infer active_tcs fuel arg
              (lr, d4) <- infer active_tcs fuel res
              pure (max la lr, d1 `unionNameSet` d2 `unionNameSet` d3 `unionNameSet` d4)
            DepFunTy _ b res -> do
              d1 <- check_small_predicative active_tcs fuel (idMult b)
              (lb, d2) <- infer active_tcs fuel (varType b)
              (lr, d3) <- infer active_tcs fuel res
              pure (max lb lr, d1 `unionNameSet` d2 `unionNameSet` d3)
            DepDictTy b res -> do
              (lb, d1) <- infer active_tcs fuel (varType b)
              (lr, d2) <- infer active_tcs fuel res
              pure (max lb lr, d1 `unionNameSet` d2)
            ForAllTy ma (Bndr tv _) body -> do
              d1 <- check_small_predicative active_tcs fuel ma
              (lk, d2) <- infer active_tcs fuel (tyVarKind tv)
              (lb, d3) <- infer active_tcs fuel body
              pure (max lk lb, d1 `unionNameSet` d2 `unionNameSet` d3)
            ExistsTy _ tv body -> do
              (lk, d1) <- infer active_tcs fuel (tyVarKind tv)
              (lb, d2) <- infer active_tcs fuel body
              pure (max lk lb, d1 `unionNameSet` d2)
            TyConApp tc args
              | is_type_sort_tc tc -> do
                  d1 <- foldM (\acc a -> do
                                 (la, d') <- infer active_tcs fuel a
                                 unless (la <= logicalLevel0) $
                                   failLC (LogicalUniverseViolation ty)
                                 pure (acc `unionNameSet` d'))
                              emptyNameSet args
                  pure (logicalLevel1, d1)
              | Just dc <- isPromotedDataCon_maybe tc -> do
                  let parent = dataConTyCon dc
                  d1 <- check_alg_or_class_tycon active_tcs parent
                  d2 <- check_tycon_args active_tcs fuel ty tc args
                  pure (logicalLevel0, d1 `unionNameSet` d2)
              | isAlgOrClassTyCon tc -> do
                  d1 <- check_alg_or_class_tycon active_tcs tc
                  d2 <- check_tycon_args active_tcs fuel ty tc args
                  pure (logicalLevel0, d1 `unionNameSet` d2)
              | isPrimTyCon tc -> do
                  d1 <- check_tycon_args active_tcs fuel ty tc args
                  pure (logicalLevel0, d1)
              | isTypeFamilyTyCon tc ->
                  check_stuck_type_family active_tcs fuel ty tc args
              | isDataFamilyTyCon tc ->
                  -- Unreduced open data family: fail closed.
                  failLC (LogicalNonPositiveDatatype (tyConName tc))
              | isAbstractTyCon tc || isTcTyCon tc ->
                  -- Abstract (hs-boot) or unfinished datatype: fail closed.
                  failLC (LogicalNonPositiveDatatype (tyConName tc))
              | isTypeSynonymTyCon tc ->
                  -- Unsaturated type synonym: fail closed.
                  failLC (LogicalUniverseViolation ty)
              | otherwise ->
                  -- Any unrecognized TyCon fails closed.
                  failLC (LogicalUniverseViolation ty)

    check_closed_fam_def :: NameSet -> TyCon -> CoAxiom Branched
                         -> LC (LogicalLevel, NameSet)
    check_closed_fam_def active_tcs tc ax = do
      cache <- getCache
      let fam_name = tyConName tc
      case lookupNameEnv (lcc_fams cache) fam_name of
        Just (Right lvl) -> pure (lvl, emptyNameSet)
        Just (Left err)  -> failLC err
        Nothing -> do
          vis <- getVis
          case lookupNameEnv (lv_fams vis) fam_name of
            Just lvl -> pure (lvl, unitNameSet fam_name)
            Nothing ->
              catchLC
                (do modifyVis (\v -> v { lv_fams = extendNameEnv (lv_fams v) fam_name logicalLevel0 })
                    (rk, d_rk) <- infer active_tcs default_fuel (tyConResKind tc)
                    let base_lvl = LogicalLevel (max 0 (unLogicalLevel rk - 1))
                    modifyVis (\v -> v { lv_fams = extendNameEnv (lv_fams v) fam_name base_lvl })
                    let branches = fromBranches (coAxiomBranches ax)
                    (fam_lvl, deps) <-
                      foldM (\(acc_lvl, acc_d) br -> do
                               d_tvs <- foldM (\d tv -> do
                                                 d' <- check_kind_predicative active_tcs default_fuel (tyVarKind tv)
                                                 pure (d `unionNameSet` d'))
                                              acc_d (coAxBranchTyVars br)
                               (blvl, d_rhs) <- infer active_tcs default_fuel (coAxBranchRHS br)
                               pure (max acc_lvl blvl, d_tvs `unionNameSet` d_rhs))
                            (base_lvl, d_rk) branches
                    modifyVis (\v -> v { lv_fams = extendNameEnv (lv_fams v) fam_name fam_lvl })
                    let outer_deps = delFromNameSet deps fam_name
                    when (isEmptyNameSet outer_deps) $
                      modifyCache (\c -> c { lcc_fams = extendNameEnv (lcc_fams c) fam_name (Right fam_lvl) })
                    pure (fam_lvl, outer_deps))
                (\e -> case e of
                   CheckFailed err -> do
                     modifyCache (\c -> c { lcc_fams = extendNameEnv (lcc_fams c) fam_name (Left err) })
                     failLC err
                   CheckOutOfFuel -> outOfFuelLC)

    check_stuck_type_family :: NameSet -> Int -> Type -> TyCon -> [Type]
                            -> LC (LogicalLevel, NameSet)
    check_stuck_type_family active_tcs fuel ty tc args
      | tc `hasKey` sizeMaxTyConKey = do
          d1 <- check_tycon_args active_tcs fuel ty tc args
          pure (logicalLevel0, d1)
      | otherwise =
      case closedTypeFamily_maybe tc of
        Just (CTF (Just ax)) -> do
          (fam_lvl, d_fam) <- check_closed_fam_def active_tcs tc ax
          d_args <- check_tycon_args active_tcs fuel ty tc args
          pure (fam_lvl, d_fam `unionNameSet` d_args)
        Just (CTF Nothing)
          | not (isOpaqueEmptyClosed defaultLogicalPosFamEnv tc) -> do
              d1 <- check_tycon_args active_tcs fuel ty tc args
              (rk, d2) <- infer active_tcs fuel (tyConResKind tc)
              pure (LogicalLevel (max 0 (unLogicalLevel rk - 1)), d1 `unionNameSet` d2)
        Just (CTF_BuiltIn _)
          | not (kindHoldsTypes (tyConResKind tc)) -> do
              d1 <- check_tycon_args active_tcs fuel ty tc args
              pure (logicalLevel0, d1)
        _ ->
          -- Open type families, abstract closed families (hs-boot), withheld
          -- source tables (T:f), pair placeholders, uninterpreted families
          -- (U:f), and unknown families fail closed.
          failLC (LogicalUniverseViolation ty)

    check_tycon_args :: NameSet -> Int -> Type -> TyCon -> [Type] -> LC NameSet
    check_tycon_args active_tcs fuel whole_ty tc args =
      go emptyNameSet (kind_param_flags tc) args
      where
        go acc _ [] = pure acc
        go acc flags (arg : rest) = do
          let is_kind_param = case flags of { f : _ -> f; [] -> False }
              rest_flags    = case flags of { _ : fs -> fs; [] -> [] }
          (la, d') <- infer active_tcs fuel arg
          let acc' = acc `unionNameSet` d'
          if is_kind_param
            then if la <= logicalLevel1
                   then go acc' rest_flags rest
                   else failLC (LogicalUniverseViolation whole_ty)
            else if la <= logicalLevel0
                   then go acc' rest_flags rest
                   else failLC (LogicalUniverseViolation whole_ty)

    get_or_compute_scc :: TyCon -> LC (FamReachCache, [TyCon], NameSet)
    get_or_compute_scc tc = do
      cache <- getCache
      let tc_name = tyConName tc
      case lookupNameEnv (lcc_scc_env cache) tc_name of
        Just (ms, nms) ->
          pure (lookupFamReachEnv defaultLogicalPosFamEnv fam_envs (lcc_fam_env cache), ms, nms)
        Nothing -> do
          let fam_env'  = extendFamReachEnv defaultLogicalPosFamEnv
                            fam_envs (lcc_fam_env cache) [tc]
              fam_cache = lookupFamReachEnv defaultLogicalPosFamEnv fam_envs fam_env'
              new_sccs  = computeDatatypeSccs defaultLogicalPosFamEnv fam_cache fam_envs [tc]
              scc_env'  = plusNameEnv (lcc_scc_env cache) new_sccs
              (ms, nms) = fromMaybe ([tc], unitNameSet tc_name) (lookupNameEnv new_sccs tc_name)
          modifyCache (\c -> c { lcc_fam_env = fam_env', lcc_scc_env = scc_env' })
          pure (fam_cache, ms, nms)

    check_alg_or_class_tycon :: NameSet -> TyCon -> LC NameSet
    check_alg_or_class_tycon active_tcs tc
      | is_trusted_tc tc = failLC (LogicalTrustedDatatype (tyConName tc))
      | isCoinductiveTyCon tc = failLC (LogicalCoinductiveDatatype (tyConName tc))
      | isAbstractTyCon tc || isTcTyCon tc = failLC (LogicalNonPositiveDatatype (tyConName tc))
      | otherwise = do
          cache <- getCache
          let tc_name = tyConName tc
          case lookupNameEnv (lcc_tycons cache) tc_name of
            Just (Right ()) -> pure emptyNameSet
            Just (Left err) -> failLC err
            Nothing
              | tc_name `elemNameSet` active_tcs -> pure (unitNameSet tc_name)
              | otherwise -> do
                  vis <- getVis
                  if tc_name `elemNameSet` lv_tcs vis
                    then pure (unitNameSet tc_name)
                    else do
                      (fam_cache, scc_members, scc_names) <- get_or_compute_scc tc
                      let scc_name_list = map tyConName scc_members
                          eq_clean = mkEqSpecsClean defaultLogicalPosFamEnv fam_cache fam_envs scc_members scc_names
                          active_tcs' = extendNameSetList active_tcs scc_name_list
                      catchLC
                        (do forM_ scc_members $ \m -> do
                              when (is_trusted_tc m) $
                                failLC (LogicalTrustedDatatype (tyConName m))
                              when (isCoinductiveTyCon m) $
                                failLC (LogicalCoinductiveDatatype (tyConName m))
                              when_newtype_guarded (unitNameSet (tyConName m)) default_fuel m
                              unless (isStrictlyPositiveDatatype
                                        defaultLogicalPosFamEnv fam_cache fam_envs eq_clean scc_names m) $
                                failLC (LogicalNonPositiveDatatype (tyConName m))
                              -- Check universal TyVar kinds and existential TyVar/CoVar kinds
                              -- against the SCC and opaque families.
                              when (any (mentionsTyConsWith defaultLogicalPosFamEnv fam_cache fam_envs scc_names . varType)
                                        (tyConTyVars m)) $
                                failLC (LogicalNonPositiveDatatype (tyConName m))
                              forM_ (tyConDataCons m) $ \dc ->
                                when (any (mentionsTyConsWith defaultLogicalPosFamEnv fam_cache fam_envs scc_names . varType)
                                          (dataConExTyCoVars dc)) $
                                  failLC (LogicalNonPositiveDatatype (tyConName m))
                            deps <-
                              foldM (\acc m -> do
                                       d1 <- check_kind_predicative active_tcs' default_fuel (tyConResKind m)
                                       d2 <- foldM (\d tv -> do
                                                      d' <- check_kind_predicative active_tcs' default_fuel (tyVarKind tv)
                                                      pure (d `unionNameSet` d'))
                                                   (acc `unionNameSet` d1) (tyConTyVars m)
                                       d3 <- foldM (\d dc -> do
                                                      d' <- check_datacon_predicative active_tcs' default_fuel dc
                                                      pure (d `unionNameSet` d'))
                                                   d2 (tyConDataCons m)
                                       if isNewTyCon m
                                         then do
                                           d4 <- check_small_predicative active_tcs' default_fuel (snd (newTyConRhs m))
                                           pure (d3 `unionNameSet` d4)
                                         else pure d3)
                                    emptyNameSet scc_members
                            let outer_deps = delListFromNameSet deps scc_name_list
                            modifyVis (\v -> v { lv_tcs = extendNameSetList (lv_tcs v) scc_name_list })
                            when (isEmptyNameSet outer_deps) $
                              modifyCache (\c -> c { lcc_tycons = extendNameEnvList (lcc_tycons c)
                                                                    [ (nm, Right ()) | nm <- scc_name_list ] })
                            pure outer_deps)
                        (\e -> case e of
                           CheckFailed err -> do
                             modifyCache (\c -> c { lcc_tycons = extendNameEnvList (lcc_tycons c)
                                                                   [ (nm, Left err) | nm <- scc_name_list ] })
                             failLC err
                           CheckOutOfFuel -> outOfFuelLC)

    -- Reject unguarded recursive newtypes (for example @newtype Loop = Loop Loop@).
    when_newtype_guarded :: NameSet -> Int -> TyCon -> LC ()
    when_newtype_guarded seen fuel tc
      | not (isNewTyCon tc) = pure ()
      | otherwise = do
          let (_, rhs) = newTyConRhs tc
          (fuel', rhs') <- view_type fuel rhs
          case rhs' of
            TyConApp tc' _
              | tyConName tc' `elemNameSet` seen ->
                  failLC (LogicalNonPositiveDatatype (tyConName tc))
              | isNewTyCon tc', not (isTcTyCon tc'), not (isAbstractTyCon tc') ->
                  when_newtype_guarded (extendNameSet seen (tyConName tc')) fuel' tc'
            _ -> pure ()

    check_datacon_predicative :: NameSet -> Int -> DataCon -> LC NameSet
    check_datacon_predicative active_tcs fuel dc = do
      let (_, ex_tvs, _, theta, orig_args, _) = dataConFullSig dc
      d1 <- foldM (\acc tv -> do
                     d' <- if isCoVar tv
                             then check_small_predicative active_tcs fuel (varType tv)
                             else if isSizeKind (tyVarKind tv)
                                    then pure emptyNameSet
                                    else check_small_predicative active_tcs fuel (tyVarKind tv)
                     pure (acc `unionNameSet` d'))
                  emptyNameSet ex_tvs
      d2 <- foldM (\acc p -> do
                     d' <- check_small_predicative active_tcs fuel p
                     pure (acc `unionNameSet` d'))
                  d1 (dataConEqSpecPreds dc)
      d3 <- foldM (\acc p -> do
                     d' <- check_small_predicative active_tcs fuel p
                     pure (acc `unionNameSet` d'))
                  d2 theta
      foldM (\acc sfty -> do
               d' <- check_small_predicative active_tcs fuel (scaledThing sfty)
               pure (acc `unionNameSet` d'))
            d3 orig_args

-- | Split a monomorphic function type over closed structural domains into its
-- argument types and closed structural result type.
-- See Note [Published logical constructor functions].
logicalConstructorFnSig_maybe :: Type -> Maybe ([Type], Type)
logicalConstructorFnSig_maybe = logicalFunctionDomains (\_ ty -> ty)

-- | The finite-argument requirements of a result certificate.
logicalResultFnSig_maybe :: Id -> Maybe ([(Bool, Type)], Type)
logicalResultFnSig_maybe v = logicalResultDomains (declaredResult v) (varType v)

declaredResult :: Id -> Bool
declaredResult v = isGlobalId v && hasDeclaredLogicalResult (idInfo v)

logicalResultDomains :: Bool -> Type -> Maybe ([(Bool, Type)], Type)
logicalResultDomains declared = logicalFunctionDomains require_finite
  where require_finite flag domain = (not declared || flag == FTF_Logical, domain)

logicalFunctionDomains :: (FunTyFlag -> Type -> a) -> Type -> Maybe ([a], Type)
logicalFunctionDomains domain = go []
  where
    go rev_doms ty
      | Just (af, ma, mult, dom, res) <- splitFunTy_maybe ty
      , isFUNArg af
      , ma `eqType` unmatchableDataConTy
      , isManyTy mult
      , isNativeClosedIndexType dom
      = go (domain af dom : rev_doms) res
      | not (null rev_doms)
      , isNothing (splitFunTy_maybe ty)
      , isNativeClosedIndexType ty
      = Just (reverse rev_doms, ty)
      | otherwise = Nothing

-- | Recognize a compiler-generated coercion that only weakens function arrow
-- multiplicities from 'One' to 'Many' without changing arrow flags,
-- matchability, or types.
-- See Note [Published logical constructor functions].
isMultiplicityWeakeningCo :: Coercion -> Bool
isMultiplicityWeakeningCo co
  | isReflCo co = True
  | otherwise = case co of
      SubCo inner -> isMultiplicityWeakeningCo inner
      TransCo co1 co2 ->
        isMultiplicityWeakeningCo co1 && isMultiplicityWeakeningCo co2
      FunCo { fco_afl = afl, fco_afr = afr, fco_ma = ma, fco_mult = mult
            , fco_arg = arg, fco_res = res }
        -> afl == afr && isFUNArg afl
           && isReflCo ma && isReflCo mult && isReflCo arg
           && isMultiplicityWeakeningCo res
      UnivCo SubMultProv _ lhs rhs NoUnivCoDeps
        | Just (af, ma, mult, arg, res) <- splitFunTy_maybe lhs
        , Just (af', ma', mult', arg', res') <- splitFunTy_maybe rhs
        -> af == af' && isFUNArg af
           && isOneTy mult && isManyTy mult'
           && ma `eqType` ma' && arg `eqType` arg' && res `eqType` res'
      _ -> False

-- | Check that an imported function body is a closed, nonrecursive finite
-- constructor function for the given argument domains and result type.
-- See Note [Published logical constructor functions].
isFiniteLogicalFunctionBody :: [Type] -> Type -> CoreExpr -> Bool
isFiniteLogicalFunctionBody = isFiniteLogicalFunctionBodyWith (const False)

-- | Like 'isFiniteLogicalFunctionBody', allowing calls to already-certified
-- logical-result bindings recognized by @is_certified@.
-- See Note [Certified logical return values].
isFiniteLogicalFunctionBodyWith :: (Id -> Bool) -> [Type] -> Type -> CoreExpr -> Bool
isFiniteLogicalFunctionBodyWith is_certified domains =
    finiteLogicalFunctionBody Nothing declaredResult is_certified [(True, dom) | dom <- domains]

finiteLogicalFunctionBody :: Maybe (Type -> Bool)
                          -> (Id -> Bool) -- ^ Certified at the declared premises
                          -> (Id -> Bool) -- ^ Certified if all arguments are finite
                          -> [(Bool, Type)]
                          -> Type
                          -> CoreExpr
                          -> Bool
finiteLogicalFunctionBody domain_check is_declared is_certified domains res_ty body
  | null domains || not (all isNativeClosedIndexType (res_ty : map snd domains))
  = False
  | otherwise
  = go emptyVarEnv [] domains body
  where
    strip (Tick t e) | not (tickishCounts t)         = strip e
    strip (Cast e co) | isMultiplicityWeakeningCo co = strip e
    strip e                                          = e

    finite_in bound e =
      finiteLogicalArgument False domain_check is_declared is_certified (const Nothing)
        (fromMaybe False . lookupVarEnv bound) e

    go bound bound_list doms expr = case strip expr of
      -- A let after the last parameter belongs to the body. The check of the body knows that
      -- such a binding can be the shared fallback of a match, for example fail = \_ -> False.
      Let (NonRec v rhs) inner
        | not (null doms)
        , isNonCoVarId v
        , not (isJoinId v)
        -> let finite = finite_in bound rhs
           in (isNothing domain_check || finite)
              && go (extendVarEnv bound v finite) (v : bound_list) doms inner
      Lam b rhs
        | (logical, dom) : rest_doms <- doms
        , isNonCoVarId b
        , not (isJoinId b)
        , isManyTy (idMult b) || isOneTy (idMult b)
        , varType b `eqType` dom
        , isNativeClosedIndexType (varType b)
        -> go (extendVarEnv bound b logical) (b : bound_list) rest_doms rhs
      rest -> finish bound bound_list doms rest

    finish bound bound_list rem_doms rest =
      let in_scope0 = mkInScopeSet (exprFreeVars rest `unionVarSet` mkVarSet bound_list)
          mk_dummies _ [] = []
          mk_dummies in_scope ((i, (_, d)) : ds) =
            let raw = mkSysLocal (fsLit "logical_param") (mkUniqueGrimilyWithTag 'L' i) manyDataConTy d
                fresh = uniqAway in_scope raw
            in fresh : mk_dummies (extendInScopeSet in_scope fresh) ds
          dummies = mk_dummies in_scope0 (zip [1..] rem_doms)
          bound' = extendVarEnvList bound (zip dummies (map fst rem_doms))
          applied = mkApps rest (map Var dummies)
      in case applyTypeToArgs_maybe (exprType rest) (map Var dummies) of
           Just applied_ty -> applied_ty `eqType` res_ty
                              && finite_in bound' applied
           Nothing -> False

-- | A lifted nominal equality over the closed enumerations admitted here.
logicalProofEqualityKind_maybe :: Type -> Maybe Type
logicalProofEqualityKind_maybe ty
  | Just (tc, [kind, _, _]) <- splitTyConApp_maybe ty
  , let name = tyConName tc
  , nameModule_maybe name == Just gHC_INTERNAL_DATA_TYPE_EQUALITY
  , nameOccName name == mkTcOcc ":~:"
  , logicalProofEnumeration kind
  = Just kind
  | otherwise = Nothing

-- | A type that a logical proof can have: an equality, a pair of equalities or an indexed premise.
isLogicalProofType :: Type -> Bool
isLogicalProofType ty = isLogicalIndexedPremise ty || isLogicalProofResultType ty

-- | A nominal equality or two nominal equalities in a boxed pair.
isLogicalProofResultType :: Type -> Bool
isLogicalProofResultType = allProofResultKinds (const True)

allProofResultKinds :: (Type -> Bool) -> Type -> Bool
allProofResultKinds accept ty
  | Just (tc, [left, right]) <- splitTyConApp_maybe ty
  , tc == tupleTyCon Boxed 2
  = equality left && equality right
  | otherwise = equality ty
  where
    equality = maybe False accept . logicalProofEqualityKind_maybe

-- | A supported runtime proof premise and result.
isLogicalProofArrow :: Type -> Type -> Mult -> Type -> Bool
isLogicalProofArrow domain result mult ma =
  isJust (logicalProofEqualityKind_maybe domain)
  && isLogicalProofResultType result
  && isManyTy mult && ma `eqType` unmatchableDataConTy

logicalProofEnumeration :: Type -> Bool
logicalProofEnumeration ty =
  isNativeClosedIndexType ty
  && case splitTyConApp_maybe ty of
       Just (tc, []) -> isEnumerationTyCon tc
       _             -> False

-- | Recognize the signed equality premises that need dependent match lowering.
logicalProofSignature :: (Type -> Bool) -> Type -> Bool
logicalProofSignature = logicalProofSignatureWithResult False

-- | Also admit a single equality result without a proof premise.
logicalProofDeclarationSignature :: (Type -> Bool) -> Type -> Bool
logicalProofDeclarationSignature = logicalProofSignatureWithResult True

logicalProofSignatureWithResult :: Bool -> (Type -> Bool) -> Type -> Bool
logicalProofSignatureWithResult allow_result accept = go False
  where
    go has_index ty
      | DepFunTy vis b body <- coreFullView ty
      , checkedIndex vis b, accept (varType b) = go True body
      | allow_result
      , Just kind <- logicalProofEqualityKind_maybe ty = accept kind
      | has_index
      , Just (FTF_Logical, ma, w, dom, res) <- splitFunTy_maybe ty
      = isLogicalProofArrow dom res w ma
        && allProofResultKinds accept dom
        && allProofResultKinds accept res
      | otherwise = False

checkedIndex :: DepFunTyFlag -> Id -> Bool
checkedIndex (VisibleDepFun LogicalMode) b =
  isManyTy (idMult b) && logicalProofEnumeration (varType b)
checkedIndex _ _ = False

-- | An indexed datatype that can be the domain of a logical arrow.
-- The answer depends only on the declaration of the datatype, so it is stable
-- under substitution for the indices. See Note [Indexed logical premises].
isLogicalIndexedPremise :: Type -> Bool
isLogicalIndexedPremise ty
  | Just (tc, args) <- splitTyConApp_maybe ty
  = tyConArity tc == length args && isJust (indexedPremiseTyCon [] tc)
  | otherwise = False

{- Note [Casts of logical functions]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The optimizer can move a cast of the result to the outside of a function:

  send :: IsOpen s %L -> Conn s -> String -> IO ()
  send = send1 |> (<IsOpen s> %L -> <Conn s> -> <String> -> Sym (N:IO ()))

Such a cast is harmless. A cast of the argument is not, if the argument is a proof. The
type of an indexed premise is the proposition. With a coercion from Lt k n to Lt k' n' in
the cast, a proof of one proposition would count for the other, and nothing records the
evidence for this coercion.

So Core Lint and the interface reader apply one rule to each logical arrow of a cast:

* The argument coercion is reflexive. Or both sides are closed structural types: such a
  type states no proposition, and the cast keeps the value finite.
* The mode, the multiplicity and the matchability are the same on both sides.
-}

-- | Can the argument of a logical arrow change its type by this coercion?
-- See Note [Casts of logical functions].
isLogicalArgumentCo :: Coercion -> Bool
isLogicalArgumentCo co =
  isNativeClosedIndexType from && isNativeClosedIndexType to
  || isReflexiveCo co && (isLogicalIndexedPremise from || isJust (logicalProofEqualityKind_maybe from))
  where Pair from to = coercionKind co

-- | An indexed premise whose written indices need no reduction.
-- Only the source formation check uses the second condition.
-- See Note [Indexed logical premises].
isLogicalIndexedDomain :: Type -> Bool
isLogicalIndexedDomain ty =
  isLogicalIndexedPremise ty
  && maybe False (all simplePremiseIndex . snd) (splitTyConApp_maybe ty)

-- | Check a datatype and the datatypes of its fields. Return the checked
-- datatypes, or Nothing if one of them fails. A datatype that is already in the
-- list is in progress or checked.
-- See Note [Indexed logical premises].
indexedPremiseTyCon :: [TyCon] -> TyCon -> Maybe [TyCon]
indexedPremiseTyCon seen tc
  | tc `elem` seen = Just seen
  | isAlgDataTyCon tc, isVanillaAlgTyCon tc, isBoxedDataTyCon tc, not (isNewTyCon tc)
  , not (isAssumedTrustedTyCon tc), not (isCoinductiveTyCon tc)
  , tcIsLiftedTypeKind (tyConResKind tc)
  , not (null params), all (isNativeClosedIndexType . tyVarKind) params
  = foldM con (tc : seen) (tyConDataCons tc)
  | otherwise = Nothing
  where
    params = tyConTyVars tc

    con checked dc
      | null theta, null (dataConStupidTheta dc)
      , null (dataConRepArgBinders dc), null (dataConTeleBndrs dc)
      , all simplePremiseIndex indices
      , all fixed existentials
      = foldM field checked (map scaledThing fields)
      | otherwise = Nothing
      where
        (_, existentials, eqs, theta, fields, _) = dataConFullSig dc
        indices = map eqSpecType eqs
        fixed ex = isTyVar ex && ex `elemVarSet` tyCoVarsOfTypes indices
                   && isNativeClosedIndexType (tyVarKind ex)

    field checked ty
      | Just (field_tc, args) <- splitTyConApp_maybe ty
      , tyConArity field_tc == length args, all simplePremiseIndex args
      = indexedPremiseTyCon checked field_tc
      | otherwise = Nothing

-- | An index that contains only type variables and type constructors.
-- Such an index determines each of its type variables.
simplePremiseIndex :: Type -> Bool
simplePremiseIndex ty = case coreFullView ty of
  TyVarTy v       -> isTyVar v
  TyConApp tc args -> not (isFamilyTyCon tc) && all simplePremiseIndex args
  _               -> False

-- | Recognize the boxed data representation used by an indexed judgment.
-- This does not check formation or prove an expression of this type.
isLogicalIndexedBoxType :: Type -> Bool
isLogicalIndexedBoxType ty
  | Just (tc, args) <- splitTyConApp_maybe ty
  = isAlgDataTyCon tc && isBoxedDataTyCon tc && not (isNewTyCon tc)
    && tyConArity tc == length args
  | otherwise = False

-- | Check a visible retained index in a checked indexed signature.
indexedLogicalBinder :: DepFunTyFlag -> Id -> Bool
indexedLogicalBinder (VisibleDepFun LogicalMode) b =
  varTermMode b == LogicalMode && isManyTy (idMult b)
  && isNativeClosedIndexType (varType b)
indexedLogicalBinder _ _ = False

-- | Check the type of an indexed value in scope. This fragment permits
-- constructor indices. It does not evaluate arbitrary index calls.
indexedLogicalBox :: (Type -> Bool) -> (Var -> Bool) -> Type -> Bool
indexedLogicalBox accept known ty =
  isLogicalIndexedBoxType ty && simple ty && accept ty
  where
    simple arg = case coreFullView arg of
      TyConApp tc args -> not (isFamilyTyCon tc) && all simple args
      TyVarTy v -> isTyVar v && simple (tyVarKind v)
      TermVarTy v -> known v && isNativeClosedIndexType (varType v)
      _ -> False

-- | Recognize the checked telescope of an indexed declaration or call.
logicalIndexedSignature :: (Type -> Bool) -> Type -> Bool
logicalIndexedSignature accept = go emptyVarSet
  where
    go indices ty
      | DepFunTy vis index rest <- coreFullView ty
      = indexedLogicalBinder vis index && accept (varType index)
        && go (extendVarSet indices index) rest
      | otherwise = not (isEmptyVarSet indices)
                    && indexedLogicalBox accept (`elemVarSet` indices) ty

-- | Prove a logical operand in the lexical value environment.
-- Used by the interface reader at a lifted equality or indexed premise.
isLogicalProofArgument :: VarEnv Bool -> CoreExpr -> Bool
isLogicalProofArgument = logicalProofOperand False

-- | Check a proof operand under GHCi breakpoint instrumentation.
-- See Note [Logical declarations under breakpoints].
isLogicalProofArgumentForLint :: VarEnv Bool -> CoreExpr -> Bool
isLogicalProofArgumentForLint = logicalProofOperand True

-- | The type of the operand selects the form of the proposition.
-- The mandatory declaration checker is the only caller that can follow
-- imported proof certificates. It checks rules at the call's module.
logicalProofOperand :: Bool -> VarEnv Bool -> CoreExpr -> Bool
logicalProofOperand through_breakpoints values expr =
  check EqualityForm || check PremiseForm
  where check form = logicalProofValueWith form through_breakpoints (const False) values expr

-- | Check the original lambdas against the declared telescope before checking
-- the result. The application step substitutes each retained value in scope.
checkLogicalProofBody :: (Id -> Bool) -> Type -> CoreExpr -> Bool
checkLogicalProofBody certified ty0 body0 = go emptyVarEnv ty0 body0
  where
    go values ty expr
      | Just{} <- logicalProofEqualityKind_maybe ty
      = exprType expr `eqType` ty && logicalProofValue False certified values expr
      | Lam b body <- stripProofTicks expr
      , isNonCoVarId b, not (isJoinId b), varTermMode b == LogicalMode
      , Just body_ty <- applyTypeToArgs_maybe ty [Var b]
      = case coreFullView ty of
          DepFunTy vis index _
            | checkedIndex vis index, varType b `eqType` varType index ->
                go (extendVarEnv values b True) body_ty body
          FunTy FTF_Logical ma mult dom res
            | isLogicalProofArrow dom res mult ma
            , varType b `eqType` dom, exprType body `eqType` body_ty ->
                logicalProofValue False certified (extendVarEnv values b True) body
          _ -> False
      | otherwise = False

-- | Check the original retained lambdas and the instantiated indexed result.
-- See Note [Checked indexed decisions].
checkLogicalIndexedBody :: (Type -> Bool) -> (Id -> Bool) -> Type -> CoreExpr -> Bool
checkLogicalIndexedBody accept certified = go emptyVarEnv
  where
    go values ty expr
      | DepFunTy vis index _ <- coreFullView ty
      , indexedLogicalBinder vis index
      , Lam b body <- stripProofTicks expr
      , isNonCoVarId b, not (isJoinId b), varTermMode b == LogicalMode
      , varType b `eqType` varType index, isManyTy (idMult b)
      , Just body_ty <- applyTypeToArgs_maybe ty [Var b]
      = go (extendVarEnv values b True) body_ty body
      | otherwise = exprType expr `eqType` ty
                    && logicalProofValueWith (DeclaredForm accept) False certified values expr

-- | Check a proof value without changing the general structural-index grammar.
-- The finite premise and proof premise share a lexical environment. The type
-- of each entry determines the proposition it supplies.
logicalProofValue :: Bool -> (Id -> Bool) -> VarEnv Bool -> CoreExpr -> Bool
logicalProofValue = logicalProofValueWith EqualityForm

-- | The propositions that a proof check accepts.
data ProofForm
  = EqualityForm
    -- ^ A lifted equality or a pair. See Note [Logical equality premises].
  | DeclaredForm (Type -> Bool)
    -- ^ An indexed value or a refutation in a logical declaration. Only the
    -- mandatory declaration checker uses this form. The function checks the
    -- formation of a type. See Note [Checked indexed decisions].
  | PremiseForm
    -- ^ An operand of a logical arrow. See Note [Indexed logical premises].

logicalProofValueWith :: ProofForm -> Bool -> (Id -> Bool)
                      -> VarEnv Bool -> CoreExpr -> Bool
logicalProofValueWith form through_breakpoints certified values0 expr0 = prove values0 emptyVarSet expr0
  where
    known values v = fromMaybe False (lookupVarEnv values v)
    indexed = case form of
      EqualityForm -> False
      _            -> True
    box values ty = case form of
      EqualityForm        -> False
      DeclaredForm accept -> indexedLogicalBox accept (known values) ty
      PremiseForm         -> isLogicalIndexedPremise ty

    refutation values ty
      | DeclaredForm{} <- form
      , FunTy FTF_T_T ma mult dom res <- coreFullView ty
      , ma `eqType` unmatchableDataConTy, isManyTy mult
      , box values dom && box values res && isEmptyTy res
      = Just (dom, res)
      | otherwise = Nothing

    checked_type values ty
      | indexed   = box values ty || isJust (refutation values ty)
      | otherwise = isLogicalProofResultType ty

    prove values covars (Tick tick body)
      | skipLogicalTick through_breakpoints tick = prove values covars body
    prove values covars (Let (NonRec v (Coercion co)) body)
      | indexed, isCoVar v, coercionRole co == Nominal
      , coercionType co `eqType` varType v
      , proofCoercion (knownGiven values covars) co
      = prove values (extendVarSet covars v) body
    prove values covars (Let (NonRec v rhs) body)
      | isNonCoVarId v, not (isJoinId v), value values covars rhs
      = prove (extendVarEnv values v True) covars body
    prove values covars expr
      | isValArg expr
      , let ty = exprType expr
      , checked_type values ty
      = proof values covars ty expr
      | otherwise = False

    proof values _ _ (Var v)
      | Just valid <- lookupVarEnv values v = valid
    proof values covars ty (Lam b rhs)
      | Just (domain, result) <- refutation values ty
      , isNonCoVarId b, not (isJoinId b), isManyTy (idMult b)
      , varType b `eqType` domain, exprType rhs `eqType` result
      = prove (extendVarEnv values b True) covars rhs
    proof values covars ty (Cast e co) =
      (proofCast (knownGiven values covars) co || indexedCast values covars ty co)
      && prove values covars e
    proof values covars _ (Case scrut b _ alts)
      | isNonCoVarId b, not (isJoinId b), value values covars scrut
      = let ty = varType b
            in_scope = extendVarEnv values b True
        in case splitTyConApp_maybe ty of
          Just (tc, fields)
            | logicalProofEnumeration ty
            -> coversEnum tc alts && all (checkAlt in_scope covars []) alts
            | Just{} <- logicalProofEqualityKind_maybe ty
            -> case alts of
                 [] -> isEmptyTy ty
                 [alt@(Alt (DataAlt con) _ _)] -> dataConTyCon con == tc
                                              && checkAlt in_scope covars [] alt
                 _ -> False
            | tc == tupleTyCon Boxed 2, isLogicalProofResultType ty
            -> case alts of
                 [alt@(Alt (DataAlt con) _ _)] -> dataConTyCon con == tc
                                              && checkAlt in_scope covars fields alt
                 _ -> False
            | box values ty
            -> completeIndexed tc fields alts
               && all (checkIndexedAlt in_scope covars tc) alts
          _ -> False
    proof values covars ty expr = case collectArgs expr of
      (lam@Lam{}, args@(_ : _))
        | let (bs, body) = collectBinders lam
        , equalLength bs args
        , all (\b -> isNonCoVarId b && not (isJoinId b)) bs
        , provesApplication values covars ty (exprType lam) args
        -> prove (extendVarEnvList values [(b, True) | b <- bs]) covars body
      (Var fun, args)
        | Just con <- isDataConWorkId_maybe fun <|> isDataConWrapId_maybe fun
        , Just (tc, fields) <- splitTyConApp_maybe ty
        , dataConTyCon con == tc ->
            if tc == tupleTyCon Boxed 2 && isLogicalProofResultType ty
              then case dropWhile isTypeArg args of
                     [left, right] -> and (zipWith (\field e -> isValArg e && exprType e `eqType` field
                                                           && prove values covars e)
                                                   fields [left, right])
                     _ -> False
              else if indexed
                then flatIndexedCon con && all (indexedArg values covars) args
                else all (proofArg values covars) args
        | certified fun, logicalProofDeclarationSignature (const True) (varType fun) ->
            provesApplication values covars ty (varType fun) args
        | certified fun, DeclaredForm accept <- form, logicalIndexedSignature accept (varType fun) ->
            provesApplication values covars ty (varType fun) args
        | known values fun, Just (dom, result) <- refutation values (varType fun)
        , [arg] <- args, exprType arg `eqType` dom, ty `eqType` result ->
            value values covars arg
      _ -> False

    provesApplication values covars = go
      where
        go expected ty [] = expected `eqType` ty
        go expected ty (arg : args)
          | value values covars arg
          , Just domain <- argumentDomain ty
          , exprType arg `eqType` domain
          , Just rest_ty <- applyTypeToArgs_maybe ty [arg]
          = go expected rest_ty args
          | otherwise = False

        argumentDomain ty = case coreFullView ty of
          DepFunTy (VisibleDepFun _) b _ -> Just (varType b)
          FunTy af _ _ domain _ | isFUNArg af -> Just domain
          _ -> Nothing

    value values covars e
      | not (isValArg e) = False
      | checked_type values ty = prove values covars e
      | otherwise = logicalProofEnumeration ty && proofIndex values e
      where
        ty = exprType e

    proofIndex values =
      finiteLogicalArgument through_breakpoints Nothing declaredResult (const False) (const Nothing)
        (fromMaybe False . lookupVarEnv values)

    checkAlt values covars fields (Alt _ bs rhs) =
      let ids = filter isNonCoVarId bs
          co_scope = extendVarSetList covars (filter isCoVar bs)
      in map varType ids `eqTypes` fields
         && all (\v -> not (isJoinId v)) ids
         && prove (extendVarEnvList values [(v, True) | v <- ids]) co_scope rhs

    flatIndexedCon con = null (dataConRepArgBinders con) && null (dataConOtherTheta con)

    completeIndexed tc args alts = case alts of
      [] -> all (dataConCannotMatch args) (tyConDataCons tc)
      Alt DEFAULT [] _ : _ -> True
      _ -> let present = [con | Alt (DataAlt con) _ _ <- alts]
           in all (\con -> con `elem` present || dataConCannotMatch args con) (tyConDataCons tc)

    checkIndexedAlt values covars _ (Alt DEFAULT [] rhs) = prove values covars rhs
    checkIndexedAlt values covars tc (Alt (DataAlt con) fields rhs)
      | dataConTyCon con == tc, flatIndexedCon con
      , let ids = filter isNonCoVarId fields
      , all (not . isJoinId) ids
      = let co_scope = extendVarSetList covars (filter isCoVar fields)
            visible = extendVarEnvList values [(v, True) | v <- ids]
        in all (checked_type visible . varType) ids && prove visible co_scope rhs
    checkIndexedAlt _ _ _ _ = False

    indexedCast values covars ty co
      | coercionRole co == Representational
      , Pair source target <- coercionKind co
      , ty `eqType` target, box values source && box values target
      , Just (src, _) <- splitTyConApp_maybe source
      , Just (dst, _) <- splitTyConApp_maybe target, src == dst
      = proofCoercion (knownGiven values covars) co
    indexedCast _ _ _ _ = False

    -- Core lists DEFAULT first and constructor alternatives in tag order.
    -- TyCon stores constructors in that same order.
    -- See Note [Case expression invariants] in GHC.Core and
    -- Note [Constructor tag allocation] in GHC.Core.TyCon.
    coversEnum _ (Alt DEFAULT _ _ : _) = True
    coversEnum tc alts = map DataAlt (tyConDataCons tc) == [con | Alt con _ _ <- alts]

    proofArg _ _ Type{} = True
    proofArg values covars (Coercion co) = proofCoercion (knownGiven values covars) co
    proofArg _ _ _ = False

    -- A coercion is also a value argument, so test for it first. The
    -- optimizer exposes these arguments when it inlines a constructor wrapper.
    indexedArg values covars arg
      | Coercion co <- arg = proofCoercion (knownGiven values covars) co
      | isValArg arg = value values covars arg
      | otherwise = proofArg values covars arg

    knownGiven values covars v =
      v `elemVarSet` covars || fromMaybe False (lookupVarEnv values v)

-- | Can an equality field of this constructor be evidence for a logical proof?
-- See Note [Matched equalities as logical evidence].
isLogicalEqualityCon :: DataCon -> Bool
isLogicalEqualityCon con =
  isBoxedDataTyCon tc && not (isClassTyCon tc) && not (con `hasKey` unsafeReflDataConKey)
  where tc = dataConTyCon con

-- | Is this coercion variable a valid name for a coercion that uses only recorded
-- evidence? See Note [Matched equalities as logical evidence].
isLogicalEqualityAlias :: (CoVar -> Bool) -> CoVar -> Coercion -> Bool
isLogicalEqualityAlias recorded v co =
  coercionRole co == Nominal
  && coercionType co `eqType` varType v
  && allVarSet recorded (coVarsOfCo co)
  && proofCoercion recorded co
  && all plain [lhs, rhs]
  where
    Pair lhs rhs = coercionKind co

    -- A type can contain a coercion in a cast. Such an endpoint has no use here.
    plain ty = case coreFullView ty of
      TyConApp _ args -> all plain args
      AppTy fun arg   -> plain fun && plain arg
      TyVarTy{}       -> True
      TermVarTy{}     -> True
      LitTy{}         -> True
      _               -> False

{- Note [Matched equalities as logical evidence]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A proof can use an equality that a pattern match brings into scope:

  data IsTrue (b :: Bool) where IsTrue :: IsTrue True

  f :: foreach (a %L :: Bool) (q :: IsTrue a) -> a :~: True
  f a q = case q of IsTrue -> useP a Refl

In Core the constructor stores the equality, and the alternative binds it:

  case q of IsTrue (co :: a ~# True) -> useP a (Refl @a |> .. co ..)

The branch runs only after the case has evaluated q to IsTrue. GHC can build that
constructor only from a coercion of type a ~# True. So co is true in the branch, also
if q is a programmatic value. Core Lint records co while it checks the branch, and only
there. A fact about the same name outside ends at the binder.

A match also trusts a proof that GHC erases later. With -ferase-total-proofs, GHC replaces a
call that the totality checker proved total by a ready constructor. Nothing then evaluates the
proof, and nothing holds an operation behind the match. So if a TOTAL verdict is false, the
false equality also reaches an operation with a logical premise, as it reaches an ordinary cast.

isLogicalEqualityCon selects the constructors:

* The field must be an unlifted equality (~#) that the constructor stores itself. For
  P :: (a ~ True) => P a, Core stores a dictionary of type (a ~ True). A match on P does
  not evaluate this dictionary, so its equality is no evidence. The equality comes from
  a superclass selection or from a match on the dictionary.
* A class dictionary does not count, for example Eq# of the class (~). GHC assumes that
  a dictionary is never bottom, so it can drop the evaluation of one. See Note
  [NON-BOTTOM-DICTS invariant] in GHC.Core.
* UnsafeRefl does not count. unsafeEqualityProof makes it from nothing. The type checker
  records its equation as unsafe, see tcWithUnsafeEquations in GHC.Tc.Utils.Monad.

The type checker combines the equalities in scope and can name the result:

  case p of Refl (co1 :: b ~# a) -> case q of Refl (co2 :: True ~# b) ->
    let co3 :: True ~# a = co2 ; co1 in useP a (Refl @a |> .. co3 ..)

Lint runs on this program, before the simple optimizer replaces co3 by its definition. So Lint
records co3 too. isLogicalEqualityAlias requires that the coercion is nominal, that each of its
free coercion variables is recorded, and that proofCoercion accepts it. proofCoercion refuses
each UnivCo, and so an equality from a plugin or from erased proofs.
-}

-- | Select ticks that the current finite-value check can look through.
skipLogicalTick :: Bool -> CoreTickish -> Bool
skipLogicalTick through_breakpoints Breakpoint{} = through_breakpoints
skipLogicalTick _ tick = not (tickishCounts tick)

-- | Identify debugger instrumentation for the declaration checker.
isDebuggerTick :: CoreTickish -> Bool
isDebuggerTick Breakpoint{} = True
isDebuggerTick _ = False

stripProofTicks :: CoreExpr -> CoreExpr
stripProofTicks (Tick tick body) | not (tickishCounts tick) = stripProofTicks body
stripProofTicks expr = expr

proofCast :: (CoVar -> Bool) -> Coercion -> Bool
proofCast known_given co =
  let Pair lhs rhs = coercionKind co
  in coercionRole co == Representational
     && isLogicalProofResultType lhs && isLogicalProofResultType rhs
     && proofCoercion known_given co

-- A proof cast can carry nominal constructor Givens in scope and ordinary
-- closed-family reductions. Reject opaque coercions and source proofs that
-- depend on rules.
proofCoercion :: (CoVar -> Bool) -> Coercion -> Bool
proofCoercion known_given = go
  where
    go Refl{} = True
    go (GRefl _ _ MRefl) = True
    go (GRefl _ _ (MCo co)) = go co
    go (TyConAppCo _ _ cos) = all go cos
    go (AppCo fun arg) = go fun && go arg
    -- See Note [Projections in logical evidence].
    go c@(SelCo (SelTyCon _ Nominal) co) = isEvidenceKind (typeKind (coercionLKind c)) && go co
    go c@(CoVarCo v) = coercionRole c == Nominal && known_given v
    go (AxiomCo ax@BranchedAxiom{} cos) =
      null (sourceProofAxiomRules ax) && all go cos
    go (SymCo co) = go co
    go (TransCo co1 co2) = go co1 && go co2
    go (SubCo co) = go co
    go _ = False

    isEvidenceKind kind = isNativeClosedIndexType kind || isLiftedTypeKind (coreFullView kind)

{- Note [Projections in logical evidence]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The evidence for a logical proof can be one part of an equality:

  data P (b :: Bool) = P
  f b (q :: P b :~: P True) = case q of Refl -> reuse b Refl

Here b ~ True is the first component of P b ~ P True. But a projection can also give a type
constructor: from App t ~ App Maybe, we get t ~ Maybe. With such a step, a program can come back to
itself without recursion and without a negative datatype, and so it can make a false proof. A
logical proof must not depend on it.

So proofCoercion accepts a projection only if its component has one of these kinds:

* a closed structural kind, as Bool here;
* exactly the kind Type. From Q (P b) ~ Q (P True) we get P b ~ P True, and then b ~ True. The type
  checker can give each step a name, so the rule must accept the first step alone.

Each other kind is refused, also if it shows no arrow. A data kind can contain a type constructor,
and a family can take it out without a projection:

  data Box = B (Type -> Type)
  type family UnB (b :: Box) a where UnB (B f) a = f a

From D (B t) ~ D (B f) at kind Type we would get B t ~ B f at kind Box. Congruence of UnB and its
equation then give t a ~ f a. A kind variable is refused too, because it can stand for an arrow.

Equality premises and indexed premises use the same rule.
-}

{- Note [Logical equality premises]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A checked proof may take visible logical indices over closed enumerations,
then a logical lifted equality. The result is a lifted equality or a pair
of lifted equalities. Check both fields of the pair. A declaration with a
single lifted equality result may also omit the equality premise, including
when the telescope is empty. Check the residual expression against the
instantiated result type and prove it in the scope of the index premises.
The match-lowering predicate still requires the equality premise.

Matching on a proven equality gives its nominal coercion. An empty case
needs a logical scrutinee and a type with no matching constructor. The
latter check alone still permits a bottoming expression. GHC.HsToCore.Match
emits a strict empty case directly for this equality type. Dependent case
elaboration may also apply a local lambda to indices and transported
arguments. Check every actual operand and the instantiated result before
checking the body under those premises.

Check the body under its original lambda modes. The interface uses the
existing DeclaredPremisesResult status and the type gives its exact premises.
On a saturated call, substitute each index before checking the equality
operand. Lint and the interface reader record nominal constructor Givens in
the lexical environment after checking the pattern. The Given certifies the
nominal equality in the reached branch. Finiteness of the scrutinee and its
fields needs its own evidence.

An ordinary totality verdict and a legacy structural certificate
supply no proof premise. The programmatic proof and the one-index
funextAt projection have their own rules.
-}

{- Note [Indexed logical premises]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A logical arrow can take a proof of an indexed proposition:

  data Lt (k :: Nat) (n :: Nat) where
    LtZero :: forall (m :: Nat). Lt Zero (Succ m)
    LtSucc :: forall (k :: Nat) (m :: Nat). Lt k m -> Lt (Succ k) (Succ m)

  readAt :: forall k n a. Lt k n %L -> Idx k -> MArr n a %1 -> (Ur a, MArr n a)

The caller must supply a finite tree of constructors whose type is exactly the
instantiated domain. The existence of such a tree proves the proposition. The
callee can thus rely on it without evaluating the proof.

This form is separate from isNativeClosedIndexType. A closed index type is a
domain of runtime indices, and logical induction needs its properties. An
indexed premise is only a proposition. It is never the type of an index.

Formation. isLogicalIndexedPremise accepts a saturated datatype T if

* T is a boxed data declaration. It is not a newtype, a class, a data family
  instance, type data, or an abstract, TRUSTED or coinductive type.
* T has at least one parameter, and each parameter has a closed structural
  kind. Thus a premise has no field of a caller's choice of type.
* Each constructor has no context and no retained or late binder. A dictionary
  can be bottom, so it supplies no evidence.
* Each existential has a closed structural kind and occurs in an index of the
  result. An index of the result or of a field contains only type variables and
  type constructors, so it determines its variables. Transitivity,
  Lt a b -> Lt b c -> Lt a c, hides b and fails this rule.
* Each field is again an indexed premise. There are no functions, so T is
  strictly positive, and no field can hide a computation.

These conditions mention only the declaration of T. They say nothing about the
actual indices. Core applies a function to types without a new check of its
arrows, and the optimizer can substitute any type for an index, including a type
family application. A condition on the actual indices would not survive that.
The source formation check is stricter: isLogicalIndexedDomain also requires
each written index to be simple.

Operands. A proof is a variable bound by a logical arrow, or a saturated
constructor whose fields are proofs. GHC puts the definition of a named
constant in the place of its name, see Note [Named proofs] in GHC.Tc.Gen.App.
There are two independent checks:

* GHC.Tc.Gen.App.checkLogicalIndexedOperand checks the source expression. It
  unifies the type of each node with the type that its context requires. The
  proof can use an equation that an enclosing match gives. It cannot use an
  equation from a constraint, because nobody evaluates the dictionary.
* Core Lint checks the Core directly after the desugarer with
  logicalProofValueWith. It reads the instantiated type from the expression
  itself and uses no result of the source check. This Lint runs in each
  module that contains logical evidence, also without -dcore-lint.
  See Note [Always-on pre-erasure logical verification] in GHC.Driver.Config.Core.Lint.

A call is not a proof, even if its body is total. Its certificate would have to
name its indices.
-}

-- | The reason an indexed logical declaration could not be certified.
data LogicalIndexedFailure
  = LogicalIndexedSignature
  | LogicalIndexedBody
  | LogicalIndexedRecursive
  | LogicalIndexedRecursionLimit
  | LogicalIndexedRule

{- Note [Checked indexed decisions]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A declaration may return an indexed data value after visible, unrestricted
logical arguments. Each retained argument supplies a finite structural
value. Check the original lambdas against that telescope. Runtime index
expressions in the result are constructors and admitted lexical values.
Check formation, including strict positivity, at the instantiated types.

A checked constructor checks every value field, including a lazy field.
An ordinary p -> Void field is a refutation only if its body checks with
a checked p in scope and its result is a checked empty type. An ordinary
caller still sees an ordinary arrow and can apply it to bottom. Only
the indexed judgment can use the stronger property of that field, and
only at a checked argument. An arbitrary programmatic No value supplies
no such premise.

A case first checks its scrutinee. A reached data alternative gives
checked fields and the local nominal constructor equalities. To omit an
alternative, require the ordinary Core constructor-apartness check to
refute it. An explicit empty case must still demand its scrutinee. A cast
between applications of the same boxed datatype may use checked evidence,
including a nominal selection from a constructor equality. Desugaring
can bind this selection or its symmetry to a local coercion variable.
Check the nominal coercion against its declared type and the current
scope before adding the alias to that scope.

Calls to earlier checked declarations instantiate each retained argument
in order. The existing declaration status and the complete type are
required. Advisory totality, the legacy all-finite result status, and
visible user rules do not supply this judgment. The interface and Lint
rules for direct logical operands remain separate.

A recursive group needs both checks. Check every original body with the
other signatures as provisional premises. Then prove size-change
termination on the whole group. A variable first names one retained
argument. A direct alias keeps its size. Matching on a finite inductive
constructor gives smaller fields. A cast other than a reflexive cast
cannot supply a size relation. Neither a constructed argument nor a call
result supplies one. These relations compare constructor-tree sizes,
also when a list field and its elements have different types. Follow
calls within refutations, arguments and all case branches. A saturated
local lambda can introduce the variable for a written retained case.
Check each operand for calls in the outer scope. In the body, give each
bound variable only the size relation that its operand already has.
Reject a recursive head that occurs without all its retained arguments. Publish
the group only after both checks succeed. The group's provisional facts
are invisible to later declarations if either check fails.
-}

-- | Construct size-change graphs for saturated calls within a checked group.
-- See Note [Checked indexed decisions].
indexedSizeGraphs :: [(Id, CoreExpr)] -> Maybe [SctGraph]
indexedSizeGraphs group = foldM member [] numbered
  where
    numbered = zip [0..] group
    functions = mkVarEnv [(b, (i, indexArity (varType b))) | (i, (b, _)) <- numbered]

    indexArity :: Type -> Int
    indexArity ty = case coreFullView ty of
      DepFunTy vis index rest | indexedLogicalBinder vis index -> 1 + indexArity rest
      _ -> 0

    member edges (caller, (f, rhs)) = do
      let n = indexArity (varType f)
          binders 0 expr = Just ([], expr)
          binders k expr = case stripProofTicks expr of
            Lam b body -> do
              (bs, result) <- binders (k - 1) body
              Just (b : bs, result)
            _ -> Nothing
      (bs, body) <- binders n rhs
      let initial = mkVarEnv [(b, (i, SctEq)) | (i, b) <- zip [0..] bs]
      walk caller initial edges body

    relation env expr = case stripProofTicks expr of
      Var v -> lookupVarEnv env v
      Cast e co | isReflCo co -> relation env e
      _ -> Nothing

    assign env v Nothing = delVarEnv env v
    assign env v (Just edge) = extendVarEnv env v edge

    walk caller env edges expr = case collectArgs expr of
      (Var f, args) | Just (callee, n) <- lookupVarEnv functions f ->
        if length args == n && all isValArg args
          then let rels = [((i, j), rel) | (j, arg) <- zip [0..] args
                                         , Just (i, rel) <- [relation env arg]]
                   graph = callGraphWithSizeEdges basicSct caller [] callee [] rels []
               in foldM (walk caller env) (graph : edges) args
          else Nothing
      (lam@Lam{}, args@(_:_))
        | let (bs, body) = collectBinders lam
        , equalLength bs args
        , all (\b -> isNonCoVarId b && not (isJoinId b)) bs
        , all isValArg args
        -> do
          more <- foldM (walk caller env) edges args
          let inside = foldl' (\scope (b, arg) -> assign scope b (relation env arg))
                              env (zip bs args)
          walk caller inside more body
      (head_expr, args@(_:_)) ->
        walk caller env edges head_expr >>= \more -> foldM (walk caller env) more args
      (Lam b body, []) -> walk caller (delVarEnv env b) edges body
      (Let (NonRec b rhs) body, []) -> do
        more <- walk caller env edges rhs
        walk caller (assign env b (relation env rhs)) more body
      (Let (Rec defs) body, []) -> do
        let env' = delVarEnvList env (map fst defs)
        more <- foldM (walk caller env') edges (map snd defs)
        walk caller env' more body
      (Case scrut b _ alts, []) -> do
        more <- walk caller env edges scrut
        let rel = relation env scrut
            env' = assign env b rel
        foldM (walk_alt caller env' b rel) more alts
      (Cast body _, []) -> walk caller env edges body
      (Tick _ body, []) -> walk caller env edges body
      (Pack _ _ body, []) -> walk caller env edges body
      (Unpack ty v package body, []) -> do
        more <- walk caller env edges package
        walk caller (delVarEnvList env [ty, v]) more body
      _ -> Just edges

    walk_alt caller env b rel edges (Alt con fields rhs) =
      let clean = delVarEnvList env fields
          field_env | DataAlt dc <- con
                    , not (isCoinductiveTyCon (dataConTyCon dc))
                    , isNativeClosedIndexType (varType b)
                    , Just (i, _) <- rel
                    = extendVarEnvList clean [(v, (i, SctStrict)) | v <- fields
                                            , isNonCoVarId v
                                            , isNativeClosedIndexType (varType v)]
                    | otherwise = clean
      in walk caller field_env edges rhs

-- | Check the selected source definitions against their declared premises.
-- The result contains exactly the bindings for which this check found a proof.
-- See Note [Checking logical module definitions].
checkLogicalDefinitionBinds :: NameSet -- ^ Selected source definitions
                            -> NameSet -- ^ Unchecked datatype dependencies
                            -> (Id -> Bool) -- ^ Visible rule on this head
                            -> CoreProgram
                            -> VarSet
checkLogicalDefinitionBinds selected unchecked_tcs has_rule binds =
  fst (checkLogicalDefinitionBindsWithBreakpoints False selected unchecked_tcs has_rule binds)

-- | Check logical declarations when GHCi inserts breakpoints.
-- See Note [Logical declarations under breakpoints].
checkLogicalDefinitionBindsWithBreakpoints
  :: Bool -- ^ GHCi breakpoint instrumentation is enabled
  -> NameSet -- ^ Selected source definitions
  -> NameSet -- ^ Unchecked datatype dependencies
  -> (Id -> Bool) -- ^ Visible rule on this head
  -> CoreProgram
  -> (VarSet, NameEnv LogicalIndexedFailure)
checkLogicalDefinitionBindsWithBreakpoints through_breakpoints selected unchecked_tcs has_rule binds =
    foldl' check_component (emptyVarSet, emptyNameEnv) components
  where
    pairs = flattenBinds binds
    local_binders = mkVarSet (map fst pairs)
    domain_ok ty = case checkLogicalDomainType emptyFamInstEnvs unchecked_tcs ty of
      Right () -> True
      Left _   -> False
    components = stronglyConnCompFromEdgedVerticesUniq
      [ DigraphNode (b, rhs) b [v | v <- nonDetEltsUniqSet (exprFreeVars rhs),
                                   idName v `elemNameSet` selected]
      | (b, rhs) <- pairs, idName b `elemNameSet` selected
      ]

    certified known v
      | v `elemVarSet` local_binders = v `elemVarSet` known
      | otherwise = isGlobalId v && logicalResultInfo (idInfo v) && not (has_rule v)

    declared known v
      | v `elemVarSet` local_binders = v `elemVarSet` known
      | otherwise = declaredResult v

    certifiedProof known fun = declared known fun && not (has_rule fun)
      && not (totalityInfoAssumesPragmas (totalityInfo (idInfo fun)))

    check known (b, original_rhs)
      | has_rule b = False
      | logicalProofDeclarationSignature domain_ok (varType b)
      = checkLogicalProofBody (certifiedProof known) (varType b) rhs
      | Just (doms, res) <- logicalResultDomains True (varType b)
      = all domain_ok (res : map snd doms)
        && finiteLogicalFunctionBody (Just domain_ok) (declared known) (certified known) doms res rhs
      | let ty = varType b, isNativeClosedIndexType ty
      = domain_ok ty
        && finiteLogicalArgument False (Just domain_ok) (declared known) (certified known)
                                 (const Nothing) (const False) rhs
      | otherwise = False
      where
        rhs | through_breakpoints = stripTicksE isDebuggerTick original_rhs
            | otherwise = original_rhs

    check_component (known, failures) (AcyclicSCC pair@(b, original_rhs))
      | check known pair = (extendVarSet known b, failures)
      | indexed_candidate b
      = let failure reason = (known, extendNameEnv failures (idName b) reason)
        in if has_rule b then failure LogicalIndexedRule
           else if not (logicalIndexedSignature domain_ok (varType b))
             then failure LogicalIndexedSignature
           else let rhs | through_breakpoints = stripTicksE isDebuggerTick original_rhs
                        | otherwise = original_rhs
                in if checkLogicalIndexedBody domain_ok (certifiedProof known) (varType b) rhs
                   then (extendVarSet known b, failures)
                   else failure LogicalIndexedBody
    check_component state@(known, failures) (CyclicSCC group)
      | not (any (indexed_candidate . fst) group) = state
      | not (all (indexed_candidate . fst) group) = reject_group LogicalIndexedRecursive
      | any (has_rule . fst) group = reject_group LogicalIndexedRule
      | not (all (logicalIndexedSignature domain_ok . varType . fst) group) =
          reject_group LogicalIndexedSignature
      | not (all (\(b, rhs) -> checkLogicalIndexedBody domain_ok (certifiedProof provisional)
                                                       (varType b) rhs) original) =
          reject_group LogicalIndexedBody
      | Just graphs <- indexedSizeGraphs original = case sizeChange graphs of
          SctTerminates   -> (provisional, failures)
          SctNoDecrease{} -> reject_group LogicalIndexedRecursive
          SctTooLarge     -> reject_group LogicalIndexedRecursionLimit
      | otherwise = reject_group LogicalIndexedRecursive
      where
        provisional = extendVarSetList known (map fst group)
        original | through_breakpoints = [(b, stripTicksE isDebuggerTick rhs) | (b, rhs) <- group]
                 | otherwise = group
        reject_group reason =
          (known, extendNameEnvList failures [(idName b, reason) | (b, _) <- group, indexed_candidate b])
    check_component state _ = state

    indexed_candidate b
      | DepFunTy (VisibleDepFun _) _ _ <- coreFullView (varType b)
      = not (logicalProofDeclarationSignature domain_ok (varType b))
      | otherwise = False

{- Note [Checking logical module definitions]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The logical premise comes from a logical arrow. A programmatic arrow
supplies no finite-value premise for its argument. Check the original
desugared body and every local right-hand side, including fields and
branches that optimisations can discard.

This check implements the closed structural fragment. Local dependencies
need a derivation from this check. Imported calls need a logical-result
certificate and must have no visible user rule. Legacy certificates
require finite values for every argument. A checked declaration requires
finite values only for arguments of logical binders. Programmatic
operands can contain ordinary computations. The whole-body check
rejects bindings inside that operand because it has no derivation for
their right-hand sides. The certificate survives source body withholding
without exposing source equations. A programmatic declaration does not
receive this certificate.
-}

{- Note [Logical declarations under breakpoints]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
GHCi inserts breakpoints before the mandatory declaration check. Check
each selected RHS without its debugger ticks. Use the original Core for
the dependency graph, rule checks, and code generation. Keep profiler
and coverage ticks in the checked RHS.

Core Lint checks the body of a debugger tick and verifies the tick's
variables separately. The interface reader retains its existing check.
-}

-- | The names of the bindings of 'certifyLogicalResultBinds', for the program directly after
-- the desugarer. The predicate tells if a rule of another module rewrites a function. See
-- Note [Certificates of the checked Core].
certifiedResults :: (Id -> Bool) -> [CoreRule] -> NameSet -> NameSet -> CoreProgram -> NameSet
certifiedResults visible_rule rules trusted_tcs plugin_mutated =
  mkNameSet . map idName . nonDetEltsUniqSet
    . certifyLogicalResultBinds visible_rule rules trusted_tcs plugin_mutated
  -- A set does not depend on the order of its elements.

{- Note [Certificates of the checked Core]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
GHC judges logical evidence on the Core directly after the desugarer, see Note [Judging logical
evidence one time] in GHC.Core.Lint. It certifies results on this same Core:

1. The desugarer computes the names of the certified bindings, in mg_certified.
2. Tidy gives each of these bindings its certificate, by its name.

So a certificate does not depend on the optimisation level. Consider

  viaCall :: Nat %L -> Nat
  viaCall n = observe (Just n)        -- observe has no certificate

The optimiser can inline observe, and the rest is then simple enough for a certificate. But a user
cannot see when that happens. viaCall gets no certificate at any level.

* A binding that the optimiser makes (a worker, a specialised copy, a constant that floats to the top
  level) has no certificate. It needs none, because no source program can name it.
* The optimised body can be different from the checked body. It has the same value, so the certificate
  stays true.
* A Core plugin can change a body. Then GHC computes the names again, without each binding that the
  plugin changed and without each binding that depends on it.
-}

-- | Certify top-level bindings in a module whose results are guaranteed to be
-- hereditarily finite values over closed structural domains.
--
-- Two paths certify a binding:
--   1. Direct finite constructor functions and acyclic closed CAFs.
--   2. Bindings (including recursive SCCs and 0-ary CAFs) proven total by
--      GHC's built-in totality checker ('VerdictTotal' 'CoreTotalityProv')
--      whose bodies are predicatively stratified over logical types and free
--      of untrusted rules, plugin mutations, and uncertified external calls.
--
-- See Note [Certified logical return values] and
-- Note [Totality-certified logical return values].
certifyLogicalResultBinds :: (Id -> Bool) -> [CoreRule] -> NameSet -> NameSet -> CoreProgram -> VarSet
certifyLogicalResultBinds visible_rule extra_rules trusted_tcs plugin_mutated binds =
    let (rev_deps, init_bad, init_bad_wl) = inspect_all
        final_bad = propagate_bad rev_deps init_bad init_bad_wl
    in extendVarSetList base_certified
         [ v | (v, _) <- all_cands, not (v `elemVarSet` final_bad) ]
  where
    pairs = flattenBinds binds
    local_bind_env = mkVarEnv pairs

    -- Only Tidy copies the facts of a definition to each use of its name: the pragmas, the rules, and
    -- if it is exported. This check runs before Tidy, so read the facts from the definition.
    definitions = mkVarEnv [ (v, v) | (v, _) <- pairs ]
    definition u = fromMaybe u (lookupVarEnv definitions u)

    blocks_rule BuiltinRule{} = False
    blocks_rule r = not (isAutoRule r) && not (isNeverActive (ruleActivation r))

    rule_blocked_names = mkNameSet [ru_fn r | r <- extra_rules, blocks_rule r]

    has_active_rule v =
      visible_rule v
      || idName v `elemNameSet` rule_blocked_names
      || any blocks_rule (idCoreRules v)

    infer_ty_lvl :: LogicalCheckCache
                 -> Type
                 -> (Maybe LogicalLevel, LogicalCheckCache)
    infer_ty_lvl !st ty =
      case checkLogicalTypeWithState emptyFamInstEnvs trusted_tcs st ty of
        (Right lvl, !st') -> (Just lvl, st')
        (Left _,    !st') -> (Nothing, st')

    check_ty_lvl :: LogicalLevel
                 -> LogicalCheckCache
                 -> Type
                 -> (Bool, LogicalCheckCache)
    check_ty_lvl req !st ty =
      let (mb_lvl, !st') = infer_ty_lvl st ty
      in (maybe False (<= req) mb_lvl, st')

    domain_ok st ty = check_ty_lvl logicalLevel0 st ty

    all_domains_ok st [] = (True, st)
    all_domains_ok st (t : ts) =
      let (ok, st') = domain_ok st t
      in if ok then all_domains_ok st' ts else (False, st')

    eligible v =
      isNonCoVarId v
      && not (isJoinId v)
      && not (isDataConWorkId v)
      && not (isDataConWrapId v)
      && not (isWithheldBodyId v)
      && not (isOpaquePragma (idInlinePragma v))
      && not (totalityInfoAssumesPragmas (totalityInfo (idInfo v)))
      && not (has_active_rule v)
      && not (idName v `elemNameSet` plugin_mutated)

    -- Classify each binding once while sharing the verified TyCon and Type
    -- domain cache across the module.
    classify (!cafs, !fns, !st) (v, rhs)
      | not (eligible v) = (cafs, fns, st)
      | Just (doms, res) <- logicalConstructorFnSig_maybe (varType v) =
          let (ok, st') = all_domains_ok st (res : doms)
          in if ok
               then (cafs, (v, rhs, doms, res) : fns, st')
               else (cafs, fns, st')
      | isNativeClosedIndexType (varType v) =
          let (ok, st') = domain_ok st (varType v)
          in if ok
               then ((v, rhs) : cafs, fns, st')
               else (cafs, fns, st')
      | otherwise = (cafs, fns, st)

    (caf_candidates, fn_candidates, st1) =
      foldl' classify ([], [], emptyLogicalCheckCache) pairs

    -- Certify 0-ary closed finite CAFs bottom-up (for example compiler-floated
    -- constructor trees at -O2). Do not certify calls to other named functions
    -- inside a body without propagating their rewrite-rule dependencies.
    caf_fixpoint known =
      let newly_certified =
            [ v
            | (v, rhs) <- caf_candidates
            , not (v `elemVarSet` known)
            , let is_caf w = w /= v && w `elemVarSet` known
            , isFiniteLogicalArgumentCertified is_caf (const Nothing) (const False) rhs
            ]
      in if null newly_certified
           then known
           else caf_fixpoint (extendVarSetList known newly_certified)

    certified_cafs = caf_fixpoint emptyVarSet

    certified_fns =
      [ v
      | (v, rhs, doms, res) <- fn_candidates
      , let is_caf w = w /= v && w `elemVarSet` certified_cafs
      , isFiniteLogicalFunctionBodyWith is_caf doms res rhs
      ]

    base_certified = extendVarSetList certified_cafs certified_fns

    closed_logical_sig_ok st v
      | Just (doms, res) <- logicalConstructorFnSig_maybe (varType v) =
          all_domains_ok st (res : doms)
      | isNativeClosedIndexType (varType v) =
          domain_ok st (varType v)
      | otherwise = (False, st)

    collect_candidates st [] = ([], st)
    collect_candidates st ((v, rhs) : rest)
      | not (v `elemVarSet` base_certified)
      , eligible v && isExactCoreTotal v =
          let (ok, st') = closed_logical_sig_ok st v
              (more, st'') = collect_candidates st' rest
          in if ok then ((v, rhs) : more, st'') else (more, st'')
      | otherwise = collect_candidates st rest

    (all_cands, init_state) = collect_candidates st1 pairs
    cand_set = mkVarSet (map fst all_cands)

    can_follow_local u =
      u `elemVarSet` cand_set
        || (isJust (lookupVarEnv local_bind_env u)
            && not (isExportedId u)
            && not (has_active_rule u)
            && not (idName u `elemNameSet` plugin_mutated)
            && not (totalityInfoAssumesPragmas (totalityInfo (idInfo u))))

    -- Collect free variables occurring in the kinds of leading ForAllTy
    -- binders, identifying polymorphic kind parameters (such as @k@ in
    -- @Proxy :: forall k (a :: k). ...@ or @Refl :: forall {k} (a :: k). ...@).
    leading_forall_kind_fvs :: Type -> VarSet
    leading_forall_kind_fvs ty = case coreFullView ty of
      ForAllTy _ (Bndr tv _) body ->
        tyCoVarsOfType (tyVarKind tv) `unionVarSet` leading_forall_kind_fvs body
      _ -> emptyVarSet

    check_mco !st MRefl    = (True, st)
    check_mco !st (MCo co) = check_co st co

    check_co !st co = case co of
      TransCo c1 c2 ->
        let (ok1, st1) = check_co st c1
        in if ok1 then check_co st1 c2 else (False, st1)
      SymCo c -> check_co st c
      SubCo c -> check_co st c
      Refl ty -> check_ty_lvl logicalLevel1 st ty
      GRefl _ ty mco ->
        let (ok1, st1) = check_ty_lvl logicalLevel1 st ty
        in if ok1 then check_mco st1 mco else (False, st1)
      UnivCo { uco_lty = l, uco_rty = r } ->
        let (ok1, st1) = check_ty_lvl logicalLevel1 st l
        in if ok1 then check_ty_lvl logicalLevel1 st1 r else (False, st1)
      _ ->
        let Pair l r = coercionKind co
            (ok1, st1) = check_ty_lvl logicalLevel1 st l
        in if ok1 then check_ty_lvl logicalLevel1 st1 r else (False, st1)

    check_bndr st b
      | isTyVar b = check_ty_lvl logicalLevel1 st (tyVarKind b)
      | isCoVar b = check_ty_lvl logicalLevel1 st (varType b)
      | otherwise =
          let (ok1, st') = check_ty_lvl logicalLevel1 st (varType b)
          in if ok1 then check_ty_lvl logicalLevel0 st' (idMult b) else (False, st')

    check_bndrs st [] = (True, st)
    check_bndrs st (b : bs) =
      let (ok, st') = check_bndr st b
      in if ok then check_bndrs st' bs else (False, st')

    -- Trap 1: verify every binder type, Type argument, coercion, and free Id
    -- inside a totality-certified body stays strictly within the predicative
    -- logical fragment (blocking Type :: Type, impredicative instantiation,
    -- coinductive/TRUSTED types, open families, and uncertified callees).
    -- Collect referenced local candidates and non-exported local helpers as
    -- graph edges instead of recursing inline so every local binding is
    -- scanned at most once across the module.
    bodyLogicalPredicative self bound !deps_seen !deps_rev !st expr = case expr of
      Lit _ -> (True, deps_seen, deps_rev, st)
      Type ty ->
        let (ok, st') = check_ty_lvl logicalLevel0 st ty
        in (ok, deps_seen, deps_rev, st')
      Coercion co ->
        let (ok, st') = check_co st co
        in (ok, deps_seen, deps_rev, st')
      Var u
        | u `elemVarSet` bound -> (True, deps_seen, deps_rev, st)
        | otherwise -> check_free_id self deps_seen deps_rev st (definition u)
      Cast e co ->
        let (ok_co, st') = check_co st co
        in if ok_co
             then bodyLogicalPredicative self bound deps_seen deps_rev st' e
             else (False, deps_seen, deps_rev, st')
      Tick _ e -> bodyLogicalPredicative self bound deps_seen deps_rev st e
      Lam b body ->
        let (ok_b, st') = check_bndr st b
        in if ok_b
             then bodyLogicalPredicative self (extendVarSet bound b) deps_seen deps_rev st' body
             else (False, deps_seen, deps_rev, st')
      Let (NonRec b rhs) body ->
        let (ok_b, st_b) = check_bndr st b
        in if not ok_b
             then (False, deps_seen, deps_rev, st_b)
             else let (ok_r, ds_r, dr_r, st_r) = bodyLogicalPredicative self bound deps_seen deps_rev st_b rhs
                  in if ok_r
                       then bodyLogicalPredicative self (extendVarSet bound b) ds_r dr_r st_r body
                       else (False, ds_r, dr_r, st_r)
      Let (Rec prs) body ->
        let bound' = extendVarSetList bound (map fst prs)
            (ok_bs, st_b) = check_bndrs st (map fst prs)
        in if not ok_bs
             then (False, deps_seen, deps_rev, st_b)
             else let (ok_rs, ds_r, dr_r, st_r) = check_exprs self bound' deps_seen deps_rev st_b (map snd prs)
                  in if ok_rs
                       then bodyLogicalPredicative self bound' ds_r dr_r st_r body
                       else (False, ds_r, dr_r, st_r)
      Case scrut b res_ty alts ->
        let (ok_s, ds_s, dr_s, st_s) = bodyLogicalPredicative self bound deps_seen deps_rev st scrut
        in if not ok_s then (False, ds_s, dr_s, st_s) else
           let (ok_b, st_b) = check_bndr st_s b
           in if not ok_b then (False, ds_s, dr_s, st_b) else
              let (ok_r, st_r) = check_ty_lvl logicalLevel1 st_b res_ty
              in if ok_r
                   then check_alts self (extendVarSet bound b) ds_s dr_s st_r alts
                   else (False, ds_s, dr_s, st_r)
      Pack schema witness payload ->
        let (ok1, st_1) = check_ty_lvl logicalLevel1 st schema
        in if not ok1 then (False, deps_seen, deps_rev, st_1) else
           let (ok2, st_2) = check_ty_lvl logicalLevel0 st_1 witness
           in if ok2
                then bodyLogicalPredicative self bound deps_seen deps_rev st_2 payload
                else (False, deps_seen, deps_rev, st_2)
      Unpack tv x pkg body ->
        let (ok_p, ds_p, dr_p, st_p) = bodyLogicalPredicative self bound deps_seen deps_rev st pkg
        in if not ok_p then (False, ds_p, dr_p, st_p) else
           let (ok_bs, st_b) = check_bndrs st_p [tv, x]
           in if ok_bs
                then bodyLogicalPredicative self (extendVarSetList bound [tv, x]) ds_p dr_p st_b body
                else (False, ds_p, dr_p, st_b)
      App {} ->
        let (f, args) = collectArgs expr
            (ok_f, ds_f, dr_f, st_f) = bodyLogicalPredicative self bound deps_seen deps_rev st f
        in if ok_f
             then check_app_args self bound ds_f dr_f st_f (exprType f) args
             else (False, ds_f, dr_f, st_f)

    check_exprs _ _ !ds !dr !st [] = (True, ds, dr, st)
    check_exprs self bound !ds !dr !st (e : es) =
      let (ok, ds', dr', st') = bodyLogicalPredicative self bound ds dr st e
      in if ok then check_exprs self bound ds' dr' st' es else (False, ds', dr', st')

    check_alts _ _ !ds !dr !st [] = (True, ds, dr, st)
    check_alts self bound !ds !dr !st (Alt _ alt_bs rhs : alts) =
      let (ok_bs, st_b) = check_bndrs st alt_bs
      in if not ok_bs then (False, ds, dr, st_b) else
         let (ok_r, ds_r, dr_r, st_r) = bodyLogicalPredicative self (extendVarSetList bound alt_bs) ds dr st_b rhs
         in if ok_r then check_alts self bound ds_r dr_r st_r alts else (False, ds_r, dr_r, st_r)

    check_app_args _ _ !ds !dr !st _ [] = (True, ds, dr, st)
    check_app_args self bound !ds !dr !st cur_ty (arg : rest) = case arg of
      Type arg_ty -> case coreFullView cur_ty of
        ForAllTy _ (Bndr tv _) body ->
          let req = if tv `elemVarSet` leading_forall_kind_fvs body
                      then logicalLevel1
                      else logicalLevel0
              (ok_t, st') = check_ty_lvl req st arg_ty
          in if ok_t
               then check_app_args self bound ds dr st' (substTyWith [tv] [arg_ty] body) rest
               else (False, ds, dr, st')
        _ -> (False, ds, dr, st)
      Coercion co ->
        let (ok_co, st') = check_co st co
        in if not ok_co then (False, ds, dr, st') else
           case applyTypeToArgs_maybe cur_ty [arg] of
             Just next_ty -> check_app_args self bound ds dr st' next_ty rest
             Nothing      -> (False, ds, dr, st')
      _ ->
        let (ok_a, ds', dr', st') = bodyLogicalPredicative self bound ds dr st arg
        in if not ok_a then (False, ds', dr', st') else
           case applyTypeToArgs_maybe cur_ty [arg] of
             Just next_ty -> check_app_args self bound ds' dr' st' next_ty rest
             Nothing      -> (False, ds', dr', st')

    check_free_id self !ds !dr !st u
      | u == self = (True, ds, dr, st)
      | isDataConWorkId u || isDataConWrapId u =
          let (ok, st') = check_ty_lvl logicalLevel1 st (varType u)
          in (ok, ds, dr, st')
      | Just op <- isPrimOpId_maybe u =
          if isTotalPrimOp op
            then let (ok, st') = check_ty_lvl logicalLevel1 st (varType u)
                 in (ok, ds, dr, st')
            else (False, ds, dr, st)
      | (u `elemVarSet` base_certified || (isGlobalId u && logicalResultInfo (idInfo u)))
      , not (has_active_rule u)
      , not (idName u `elemNameSet` plugin_mutated)
      , not (isWithheldBodyId u)
      , not (isOpaquePragma (idInlinePragma u))
      , not (totalityInfoAssumesPragmas (totalityInfo (idInfo u))) =
          let (ok, st') = check_ty_lvl logicalLevel1 st (varType u)
          in (ok, ds, dr, st')
      | can_follow_local u =
          if u `elemVarSet` ds
            then (True, ds, dr, st)
            else let (ok_ty, st_ty) = check_ty_lvl logicalLevel1 st (varType u)
                 in if ok_ty
                      then (True, extendVarSet ds u, u : dr, st_ty)
                      else (False, ds, dr, st_ty)
      | otherwise = (False, ds, dr, st)

    -- Demand-driven linear scan of reachable candidates and non-exported local
    -- helpers. Each binding is scanned at most once, recording reverse
    -- dependency edges for greatest-fixpoint failure propagation.
    inspect_all = go emptyVarSet emptyVarEnv emptyVarSet [] init_state (map fst all_cands)
      where
        go !_ !rev_deps !bad_set !bad_wl !_ [] = (rev_deps, bad_set, bad_wl)
        go !seen !rev_deps !bad_set !bad_wl !st (v : wl)
          | v `elemVarSet` seen = go seen rev_deps bad_set bad_wl st wl
          | otherwise =
              let seen' = extendVarSet seen v
              in case lookupVarEnv local_bind_env v of
                   Nothing ->
                     go seen' rev_deps (extendVarSet bad_set v) (v : bad_wl) st wl
                   Just rhs ->
                     let (ok, _, deps, st') = bodyLogicalPredicative v emptyVarSet emptyVarSet [] st rhs
                     in if not ok
                          then go seen' rev_deps (extendVarSet bad_set v) (v : bad_wl) st' wl
                          else
                            let add_rev !m u =
                                  let old = fromMaybe [] (lookupVarEnv m u)
                                  in extendVarEnv m u (v : old)
                                rev_deps' = foldl' add_rev rev_deps deps
                                wl' = foldl' (\q u -> if u `elemVarSet` seen' then q else u : q) wl deps
                            in go seen' rev_deps' bad_set bad_wl st' wl'

    -- Propagate local failures backwards along reverse dependency edges to
    -- compute the exact greatest fixpoint over mutual cycles in linear time.
    propagate_bad _ !bad [] = bad
    propagate_bad rev_deps !bad (b : wl) =
      let callers = fromMaybe [] (lookupVarEnv rev_deps b)
          step (!bs, !q) p
            | p `elemVarSet` bs = (bs, q)
            | otherwise         = (extendVarSet bs p, p : q)
          (bad', wl') = foldl' step (bad, wl) callers
      in propagate_bad rev_deps bad' wl'

-- | Check a type-level operand at its expected closed structural kind.
-- The scope predicate identifies variables introduced with logical evidence.
-- See Note [Finite constructor arguments] and Note [Certified logical return values].
isFiniteLogicalIndex :: (Var -> Bool) -> Type -> Type -> Bool
isFiniteLogicalIndex in_scope domain index =
    isNativeClosedIndexType domain && check domain index
  where
    check expected arg | Just expanded <- coreView arg = check expected expanded
    check expected (TyVarTy v) = isTyVar v && variable expected v
    check expected (TermVarTy v)
      | isLocalId v = variable expected v
      | isGlobalId v
      , not (isWithheldBodyId v)
      , not (isOpaquePragma (idInlinePragma v))
      , not (totalityInfoAssumesPragmas (totalityInfo (idInfo v)))
      , logicalResultStatus (idInfo v) == FiniteArgumentsResult
      = varType v `eqType` expected
      | otherwise = False
    check expected (TyConApp tc args)
      | Just con <- isPromotedDataCon_maybe tc
      , Just (parent, actuals) <- splitTyConApp_maybe expected
      , dataConTyCon con == parent
      , let univs = dataConUnivTyVars con
            (parameters, fields) = splitAtList univs args
      , equalLength univs actuals, eqTypes parameters actuals
      = checkFields (if null univs then dataConOrigArgTys con
                                   else dataConInstOrigArgTys con actuals) fields
      | isLogicalResultTyCon tc
      , tyConArity tc == length args
      , let arg_kinds = map tyVarKind (tyConTyVars tc)
      , equalLength arg_kinds args
      , tyConResKind tc `eqType` expected
      , all isNativeClosedIndexType arg_kinds
      = and (zipWith check arg_kinds args)
    check _ _ = False

    variable expected v = in_scope v && varType v `eqType` expected

    checkFields [] [] = True
    checkFields (ty : tys) (field : fields) =
      check (scaledThing ty) field && checkFields tys fields
    checkFields _ _ = False

{- Note [Finite constructor arguments]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
An Int# or Word# literal or local value binder holds a machine integer.
Boxing that value with I# or W# produces a finite field. An ordinary
constructor may store that field in a nullary newtype. Check the actual
newtype worker and its field. A representational cast between fields with
the same primitive representation preserves finiteness. The logical
arrow still uses the closed data constructor domain.

An ordinary constructor can also use one lifted newtype field whose
representation is closed structural data. For Core casts, check its
actual newtype axiom at the instantiated type. Check the represented
value for finiteness before accepting the cast. The type and cast do
not supply the value premise.

This check also accepts a saturated GHC constructor wrapper for an
admitted closed domain. Check the wrapper's source fields and the worker's
representation fields. The wrapper only evaluates or unpacks fields
already checked as finite.

To admit a closed logical natural number, check each field of the
constructor tree. Seeing the outer successor is sufficient for a Haskell
case to select an alternative, but its tail can still be a suspended
computation. A type-correct tree built solely out of saturated constructor
workers of the closed structural domain supplies a finite value.
An open tree can also use a variable whose enclosing lambda binds a
logical argument, or whose value the caller has certified. Consult the
binding occurrence in the lexical context.
This judgment also applies when a function ignores its argument.

For a nonrecursive let inside the argument, check the RHS in the outer
scope and use the result only if the body refers to the binder. This
preserves sharing and replaces any outer fact for a shadowed name.
Look through non-counting ticks and syntactically reflexive casts. This
does not remove ticks or coercions from Core. The machine-field cast above
preserves the same checked representation. The desugarer can wrap a strict source binding
as `letrec v = rhs in v` even when the RHS has no recursive occurrence.
For that shape, check the RHS with the recursive binder unavailable. An
occurrence of the binder cannot establish finiteness of its own value.

Core Lint also checks the value under a GHCi breakpoint. The tick can
suspend evaluation in the debugger. Its body still needs a finite-value
derivation. Lint checks the tick's variables separately and keeps the
tick in Core. Keep the existing rules for certificates and inlining.

For a fully applied value lambda, check every argument in the outer scope.
Then check the body with its binders in scope. No binder supplies a premise
for any argument. This rule does not inspect an unfolding or give a logical
judgment to a function variable.

An exhaustive case on a closed structural type preserves
finiteness if the scrutinee and each branch have finite values. The finite
scrutinee supplies a premise for the case binder and for the fields of its
matched constructor. Match these field binders against the constructor's
representation types. Keep their premises in that branch only. The
alternatives must cover all constructors or start with a default. The
constructor alternatives must be distinct and in tag order. Compare
the scrutinee and branch types with the case binder and result types.
An empty case supplies no value. This check introduces no strictness in Core.

The match compiler can put a default branch in a local continuation.
See 'GHC.HsToCore.Utils.mkFailurePair'. Check its one-shot unboxed unit
lambda in its defining scope with the token unavailable. Its sole
argument must be the wired unit constructor. This also distinguishes
the checked default from a failure continuation that calls patError.
An unused failure continuation needs no finiteness proof.

At the type level, the input must have a promoted constructor at each
node or a logical variable from the context. Compare each constructor
with the declared field kind. This rules out ill-kinded subtrees when
reading an interface. Expand type synonyms so that a finite value can
have a name. The check never reduces a type family or reads a source
termination annotation.

A worker at an ordinary closed instantiation takes one type argument per
universal parameter, then all its representation fields. Check the
instantiated result type and compare the payload types with the instantiated
representation fields. The closed domain check excludes representation-changing
wrappers, function fields and existential constructors. In case alternatives,
instantiate the field types with the same arguments as the scrutinee.
Type-level operands still use monomorphic constructors. This rule does
not evaluate a Haskell expression or change its strictness.

The type constructor caches the closed domain check for nullary types.
For other types, check the exact result type each time. Check the constructor
worker, arity, fields, and lexical scope at every occurrence.
-}

{- Note [Facts of a logical certificate]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A certificate says that the result of a function is finite, or that it proves its type.
The module that declares the function checks this once. A client reads only the status.
Suppose f in package F calls the certified function g of package G. If somebody replaces
G by a version with a partial g, and does not compile F again, then the status of f is
false.

The rule: a certificate relies on each declaration of another module that its check can
read. These are

* each function that the body mentions: its type, its certificate, its inline and rule
  information, and whether its totality rests on TERMINATING or TRUSTED;
* each datatype of the type and of the body, with the datatypes that its fields reach:
  the constructors and fields, and whether it is TRUSTED, coinductive or positive;
* each type synonym of the type, with the synonyms of its right-hand side, because the
  type states what the certificate proves.

A pattern synonym counts through its matcher and builder, which the body calls.

logicalCertificateFacts collects the names. The interface gets a stamp for each of them, and
GHC compares the stamps when it reads the interface. A client refuses a module with a stamp
that differs with GHC-94237. See Note [Stored proofs] in GHC.Iface.StoredProof.

The facts come from the Core directly after the desugarer, because GHC certifies that Core. See
Note [Certificates of the checked Core]. The optimiser can inline a callee later. The certificate
of that callee was valid at that time, so the result stays true.

An interface from a compiler without this rule has no such entries. GHC accepts its
certificates as before. Only a change of hiVersion can refuse them.
-}

-- | The names of the declarations that the certificate of a definition relies on.
-- See Note [Facts of a logical certificate].
logicalCertificateFacts :: Id -> CoreExpr -> NameSet
logicalCertificateFacts v rhs =
  mkNameSet (map tyConName (synonyms (varType v)))
  `unionNameSet` orphNamesOfExprs [rhs]
  `unionNameSet` datatypes emptyNameSet (tyConsIn (varType v) ++ body_tycons)
  where
    tyConsIn = nonDetEltsUniqSet . tyConsOfType
    body_tycons = inBody rhs

    -- The datatypes in the body: of the constructors, the binders, the type arguments and the casts.
    -- The check of the body reads the fields of each of them.
    inBody expr = case expr of
      Var u | Just con <- isDataConWorkId_maybe u <|> isDataConWrapId_maybe u -> [dataConTyCon con]
      App fun arg -> inBody fun ++ inBody arg
      Lam b body -> inBinder b ++ inBody body
      Let bind body -> concat [inBinder b ++ inBody e | (b, e) <- flattenBinds [bind]] ++ inBody body
      Case scrut b ty alts -> inBody scrut ++ inBinder b ++ tyConsIn ty
                              ++ concat [concatMap inBinder bs ++ inBody e | Alt _ bs e <- alts]
      Cast body co -> inBody body ++ inCoercion co
      Tick _ body -> inBody body
      Pack schema witness body -> tyConsIn schema ++ tyConsIn witness ++ inBody body
      Unpack tv v package body -> inBinder tv ++ inBinder v ++ inBody package ++ inBody body
      Type ty -> tyConsIn ty
      Coercion co -> inCoercion co
      _ -> []
    inBinder b = tyConsIn (varType b)
    inCoercion co = let Pair from to = coercionKind co in tyConsIn from ++ tyConsIn to

    datatypes seen [] = seen
    datatypes seen (tc : tcs)
      | tyConName tc `elemNameSet` seen = datatypes seen tcs
      | otherwise = datatypes (extendNameSet seen (tyConName tc))
                      (concatMap (tyConsIn . dataConRepType) (fromMaybe [] (tyConDataCons_maybe tc)) ++ tcs)

    synonyms ty = case ty of
      TyConApp tc args | Just (_, body) <- synTyConDefn_maybe tc -> tc : synonyms body ++ concatMap synonyms args
                       | otherwise -> concatMap synonyms args
      AppTy fun arg -> synonyms fun ++ synonyms arg
      FunTy { ft_arg = arg, ft_res = res } -> synonyms arg ++ synonyms res
      DepFunTy _ b res -> synonyms (varType b) ++ synonyms res
      ForAllTy _ (Bndr tv _) body -> synonyms (tyVarKind tv) ++ synonyms body
      _ -> []

{- Note [Published logical constructor functions]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A logical function signature promises a finite argument, not a finite result.
To accept a saturated call to an imported function in an ordinary logical
argument, inspect its published Core body from its interface.

Require a monomorphic chain of unrestricted unmatchable value arrows over
closed structural domains and a closed structural result. Reject withheld and
OPAQUE definitions. Check every actual argument in the caller's outer scope.

Check the imported body in an empty outer scope with no function-body lookup.
This prevents binder capture from the caller and rejects recursion and calls
to other named functions. Peel explicit value lambdas against the declared
domains, look through compiler-generated multiplicity-weakening casts on
eta-reduced constructors, and apply fresh local placeholders for any
eta-reduced trailing parameters. Then check the resulting body and its type
with 'isFiniteLogicalArgumentIn'. This checks every constructor, field, let
binding, and case branch in the body.

When the provider optimizer floats a closed structural subexpression into a
top-level CAF, record the checked CAF body alongside the function body. If
inlining reduces a verified call to that CAF, Core Lint verifies the CAF body
directly in an empty outer scope.

The type checker records the body dependency for recompilation and rejects
active local or imported rewrite rules on the called function and its floated
CAFs. In 'RetainedCore' mode, CSE and worker/wrapper preserve the standalone
body of a nonrecursive published logical constructor function so optimization
does not replace its published body with an alias or an unboxed worker call.
Core Lint rechecks the same bodies independently across every Core pass
without changing the runtime call or its lazy demand.
-}

{- Note [Logical sorts and universe stratification]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Outside @-XLogicalTypes@, ordinary Haskell (%P) and @-XDependentTypes@ keep
@Type :: Type@ unchanged with no universe levels and no syntax changes.

Inside the logical fragment (%L) under @-XLogicalTypes@, type safety,
erasure, and termination alone do not establish logical consistency (that
@Void@ is uninhabited). Three static gates close the known paradoxes:

1. Strict positivity and guarded newtypes: every datatype and class used in %L
   must pass the shared SCC/family/GADT strict positivity check
   ('isStrictlyPositiveDatatype', see
   Note [Positivity through type families and indices] and
   Note [Class dictionaries in positivity] in GHC.Tc.Gen.Totality), including constructor
   fields, GADT equality specs, constraints ('theta'), universal and
   existential variable kinds (including existential 'CoVar's), and guarded
   recursive newtypes.
2. Unconditional totality and no TRUSTED assumptions: %L rejects any datatype
   marked @TRUSTED@ (either locally in @tcg_trusted_tcs@ or imported with
   @isAssumedTrustedTyCon@) and any binding whose totality relies on a
   @TERMINATING@ or @TRUSTED@ pragma or a non-core plugin verdict.
3. Variant A inferred predicative universe stratification: small strictly
   positive predicative datatypes (such as @Bool@, @Nat@, @Maybe@, @Tree@,
   @Vec@, and sized inductive types such as @SList@) live at level L0.
   Large sorts (@TYPE r@, @CONSTRAINT r@, @Size@, and @ExtSize@), Rank-1
   polymorphic signatures over L0 or @Size@, and type-classifying kinds over
   L0 (such as @forall (a :: Type). a -> a@, @Nat -> Type@, and @Size -> Type@)
   live at L1. Size variables and expressions (@Size0@, @SizeUp@, @SizeMax@,
   @Fin@, @Infty@) infer L0, and sized inductive constructors may bind
   existential bounded @Size@ indices (never @ExtSize@). Coinductive datatypes
   (including @Delayed@) are rejected in %L because %L assumes finite inductive
   values. The checker rejects @Type :: Type@ self-typing, @Size@/@ExtSize@ in
   L0 type arguments or %L value domains, impredicative datatype constructors
   (existential or higher-rank @forall (a :: Type)@, @Constraint@, or @ExtSize@
   in fields, GADT equalities, constraints, or binder kinds), impredicative
   instantiation of L0 parameters with L1+ types (closing Hurkens' paradox),
   unexpanded open/opaque type families, abstract datatypes, and fuel
   exhaustion.

   Future extension (inferred L1 datatypes and indexed Ln inside %L):
   'LogicalLevel' already stores an @Int@. If a %L program later needs
   user-defined L1 datatypes (for example, records storing @forall (a :: Type)@
   fields) or L2+ (quantifying over L1 universes), this checker can first infer
   each 'TyCon''s level (L0 vs L1) from its fields and existentials, and later
   generalize to a %L-only inferred universe constraint graph (Coq-style
   algebraic levels @u_i < u_j@ checked for acyclicity per SCC), without
   changing surface syntax, Core IR, or %P (@Type :: Type@).

Declarations imported from ordinary (non-@-XLogicalTypes@) modules are
level-checked and positivity-checked on demand when they cross into %L, so
@base@ and @dependent-base@ remain usable without edits while failing closed
on non-positive, coinductive, @TRUSTED@, open-family, or impredicative
declarations.
-}

{- Note [Certified logical return values]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A signature such as @copy :: Bool %L -> Maybe Bool@ constrains its input, not
its result: a function of that same type may still return @Just undefined@.
To accept @copy b@ in a %L argument or an erased @@(copy b) position across a
separately compiled, source-hidden interface, the producer certifies the body
in 'certifyLogicalResultBinds'. See Note [Certificates of the checked Core].

Certification runs a monotone bottom-up fixpoint over the module's tidied
bindings, verifying every constructor, lazy field, nonrecursive let, and
exhaustive case branch under the %L premises while rejecting recursion,
partial branches, @TERMINATING@/@TRUSTED@ assumptions, @OPAQUE@ or withheld
definitions, and active user @RULES@.

The certified verdict is stored in 'logicalResultInfo' on 'IdInfo' (serialized
as 'ifIdLogicalResult' on 'IfaceId') and mirrored to 'famTcLogicalResult' on
the binding's source-table 'FamilyTyCon' (serialized as 'ifFamLogicalResult'
on 'IfaceFamily'). Both booleans select distinct 'Binary' tags in
'GHC.Iface.Syntax' so changing a body from @Just b@ to @Just undefined@
changes the interface ABI fingerprint and forces client recompilation even
when the declared type is unchanged.
-}

{- Note [Totality-certified logical return values]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
GHC's built-in totality checker proves termination for recursive functions,
mutually recursive SCCs, @letrec@ helpers, and 0-ary CAFs over strictly
positive inductive types. 'certifyLogicalResultBinds' certifies a binding SCC
from its built-in verdict when every member carries
@TotalityFun (VerdictTotal CoreTotalityProv)@ and has a closed structural @L0@
signature, subject to four soundness invariants:

1. Predicative body stratification: 'bodyLogicalPredicative' scans each
   reachable candidate and non-exported local helper at most once, checking
   that every binder type and coercion stays within @L1@, every non-kind @Type@
   argument stays within @L0@ (preventing impredicative @Type :: Type@
   paradoxes inside a total body), and every free identifier is self, an
   already certified binding, a strictly positive predicative constructor, a
   total primitive operation ('isTotalPrimOp'), or an eligible local candidate
   or non-exported helper without active rewrite rules. Reverse-BFS failure
   propagation over the collected local-dependency graph computes the exact
   greatest fixpoint over mutual cycles in linear time, preventing exponential
   re-walks on dense local helper DAGs.
2. Optimizer stability across @-O2@: 'GHC.Core.Opt.WorkWrap' and
   'GHC.Core.Opt.CSE' preserve exported 'isCoreTotalLogicalFn' bindings even
   in 'OrdinaryCore' modules so worker/wrapper and CSE do not split or alias
   them before certification, and the fixpoint evaluates eligible candidates in
   each 'Rec' group independently of compiler-generated 'SpecConstr' helpers.
   In 'RetainedCore' clients, 'GHC.Core.Opt.Simplify.Iteration.tryInlining'
   keeps certified global calls un-inlined unless their unfolding passes
   'isFiniteLogicalUnfolding', and 'GHC.Core.Opt.Simplify.Iteration.tryRules'
   skips rewrite rules on certified global identifiers, so recursive bodies
   stay as @Var f@ for Core Lint and cannot rewrite into uncertified helpers
   or expose internal callees to client orphan rules.
3. Local @TRUSTED@ datatypes: the desugarer gives
   'tcg_trusted_tcs' to 'certifyLogicalResultBinds', so local @{-# TRUSTED T #-}@
   datatypes are rejected during both domain and body checks.
4. Core plugin mutations: 'withdrawMutatedCertificates' gives the names from
   'hscSimplifyWithPluginMutations' to 'certifyLogicalResultBinds', so any
   binding or local helper rewritten by a Core plugin after desugaring is
   never certified.
-}
