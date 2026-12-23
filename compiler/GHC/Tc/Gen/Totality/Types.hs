-- | Core data types, verdicts, coercion checks, and expression helpers for
-- totality analysis.
module GHC.Tc.Gen.Totality.Types
  ( TotalityStatus (..)
  , statusReason
  , TotalityReason (..)
  , reasonRank
  , pprReasonKind
  , reasonCulprit
  , TopBinding (..)
  , BindingCore (..)
  , LocalDFunSummary (..)
  , LocalScWrapper (..)
  , LocalDFun (..)
  , LocalDefault (..)
  , ClassifyCtx (..)
  , verdictOf
  , reasonKind
  , recordedCulprit
  , isTotalOrAssumingInfo
  , isTotalOrAssumingStatus
  , combineTwoVerdicts
  , dataConOf
  , stripTicksOnly
  , stripCasts
  , stripCastsAndTypeArgs
  , peelCasts
  , stripSafeCasts
  , substCoreAndCheckCos
  , varOccursFreeIn
  , nubSortNames
  , isLargeElim
  , isUnconditionalBottomExpr
  , isUncheckedDeadEndId
  , directCoinductiveTyCon
  , resultCoinductiveTyCon
  , splitNodeRhs
  , splitNodeParams
  , mkCastReason
  , mkCastAssumedTrusted
  , castReason
  , largeProjection
  , dfunContext
  , dfunHead
  , isEqualityEvidence
  , coreTyConsInto
  ) where

import GHC.Prelude

import GHC.Builtin.KnownKeys (patErrorIdKey, recConErrorIdKey, recSelErrorIdKey, typeErrorIdKey)
import GHC.Builtin.Modules (gHC_INTERNAL_ERR)
import GHC.Core
  ( Alt (..), AltCon (..), Bind (..), CoreArg, CoreExpr, Expr (..)
  , collectArgs )
import GHC.Core.Class (Class)
import GHC.Core.Coercion (coercionKind, coercionLKind)
import GHC.Core.Coercion.Axiom (CoAxiomRule (..), matchableProjectionDirection)
import GHC.Core.DataCon (DataCon, dataConTyCon)
import GHC.Core.FamInstEnv (FamInstEnvs)
import GHC.Core.FVs (exprFreeVars, exprsFreeVars)
import GHC.Core.Positivity
  ( FamReachCache
  , isAlgOrClassTyCon
  , isLargerKind
  , normaliseField
  , reachableFromTyConsWith
  , reachableTyConsWith
  )
import GHC.Core.Predicate (Pred (..), classifyPredType, isDictTy, isEqualityClass)
import GHC.Core.Subst (extendSubstList, mkEmptySubst, substCo, substExprSC)
import GHC.Core.TyCo.Compare (eqType)
import GHC.Core.TyCo.FVs (tyConsOfType, tyConsOfTypes)
import GHC.Core.TyCo.Rep (CoSel (..), Coercion (..), MCoercion (..), Type (..), UnivCoDeps (..))
import GHC.Core.TyCon
  ( TyCon
  , isCoinductiveTyCon
  , isFamilyTyCon
  , isOpenFamilyTyCon
  , isTypeSynonymTyCon
  , synTyConRhs_maybe
  , tyConName
  , isPromotedDataCon
  )
import GHC.Core.Type
  ( coreFullView
  , expandTypeSynonyms
  , splitAppTys
  , tcIsLiftedTypeKind
  , tyConAppTyCon_maybe
  , typeKind
  )
import GHC.Core.Utils (exprType)
import GHC.Data.FastString (fsLit)
import GHC.Data.Pair (Pair (..))
import GHC.Hs (GhcTc, LHsBind)
import GHC.Tc.Gen.SizeChange (maxSctGraphs)
import GHC.Types.Id
  ( Id, idInfo, idName, idType, isDataConWorkId_maybe, isDataConWrapId_maybe, isDeadEndId )
import GHC.Types.Id.Info (totalityInfo)
import GHC.Types.Name (Name, getOccName, isExternalName, nameModule_maybe, occNameFS, stableNameCmp)
import GHC.Types.Name.Env (NameEnv, lookupNameEnv, mkNameEnv)
import GHC.Types.Name.Set (NameSet)
import GHC.Types.SrcLoc (SrcSpan)
import GHC.Types.Totality
  ( DictParamFootprint
  , ReasonKind (..)
  , TotalityAssumptions
  , TotalityInfo (..)
  , TotalityProvenance (..)
  , TotalityVerdict (..)
  , filterTotalityAssumptions
  , mergeTotalityAssumptions
  , mergeTotalityProv
  , pprTotalityAssumptions
  )
import GHC.Types.Unique (hasKey)
import GHC.Types.Unique.Set (UniqSet, addOneToUniqSet, nonDetEltsUniqSet, unionUniqSets)
import GHC.Types.Var (Var, isCoVar, isInvisibleFunArg, isNonCoVarId, isTyVar, varType)
import GHC.Types.Var.Env (VarEnv, mkInScopeSet)
import GHC.Types.Var.Set (dVarSetElems, elemVarSet, emptyVarSet, extendVarSet, extendVarSetList, unionVarSet)
import GHC.Unit.Module (Module)
import GHC.Utils.Outputable

import Control.Monad (mfilter, mplus)
import Data.List (sortBy)
import Data.Maybe (fromMaybe, isJust, listToMaybe)

-- | Totality classification for one binding.
-- See Note [Advisory totality report] in GHC.Tc.Gen.Totality and
-- Note [Coinductive datatypes and future SizedTypes] in GHC.Tc.Gen.Totality.
data TotalityStatus
  = Total !TotalityProvenance
    -- ^ Proven total by GHC's built-in checker or a totality-checking plugin.
  | Productive !TotalityProvenance
    -- ^ Proven productive (sized corecursion on a coinductive datatype).
  | TotalAssuming !TotalityAssumptions
    -- ^ Total assuming the recorded TERMINATING or TRUSTED pragmas.
  | TotalPendingBoot !TotalityProvenance !TotalityAssumptions ![Name]
    -- ^ Verified total except for unresolved @{-# SOURCE #-}@-imported
    -- dependencies. Treated as unknown inside the defining module and
    -- discharged by downstream modules against real @.hi@ interfaces.
    -- See Note [Deferred boot-import totality verdicts] in GHC.Tc.Gen.Totality.
  | NotTotal !TotalityReason
    -- ^ Definitely partial or refuted (unconditional bottom, explicit
    -- PARTIAL pragma, or refuted by a totality-checking plugin).
  | UnknownTotality !TotalityReason
    -- ^ Could not verify totality.

-- | Extract the failure reason from a non-total, unknown, or pending-boot status.
statusReason :: TotalityStatus -> Maybe TotalityReason
statusReason (NotTotal r)                 = Just r
statusReason (UnknownTotality r)          = Just r
statusReason (TotalPendingBoot _ _ (n:_)) = Just (CallsSourceImport n)
statusReason (TotalPendingBoot _ _ [])    = Just UnsupportedBinding
statusReason _                            = Nothing

-- | Why a binding is not verified as total. See Note [Advisory totality report] in GHC.Tc.Gen.Totality.
data TotalityReason
  = MissingCases !SDoc
    -- ^ The coverage check found an uncovered case
  | PartialSelector !Name
    -- ^ A field selector that some constructors do not have
  | CallsBottom !Name
    -- ^ A call of a function that diverges or raises an exception
  | DeferredTypeError
  | MissingRecordField
  | NonPositiveType !Name
    -- ^ A match, construction or cast at a non-positive datatype or class
  | LargeProjection
    -- ^ A cast takes something large out of an equality of types.
    -- See Note [Taking something large out of a type] in GHC.Tc.Gen.Totality.
  | EscapingRecursion !Name
    -- ^ A recursive function occurs as a value inside its own recursion
  | NoDecrease ![Name]
    -- ^ The size-change test found a cycle of calls without a decrease
  | TooManyGraphs
  | CallsNotTotal !Name !TotalityReason
    -- ^ A binding of this module that is not total
  | CallsUnclassified !Name
    -- ^ A binding of this module that the checker did not classify
  | CallsImported !Name !ReasonKind !(Maybe Name)
    -- ^ An imported function whose recorded verdict is not total
  | CallsSourceImport !Name
    -- ^ An imported function from a {-# SOURCE #-} import
  | CallsUnchecked !Name
    -- ^ An imported function without a totality verdict
  | CallsInstanceMethod !Name
  | UsesInstance !Type
    -- ^ A dictionary of this class constraint from an instance
  | ForeignCall !Name
  | UnsafePrimOp !Name
  | UnsafeId !Name
  | RuleHead
    -- ^ A rewrite rule of the module can replace the calls of the binding
  | UncheckedLargeElim
  | UnsupportedBinding
  | DeclaredPartial
    -- ^ Explicit PARTIAL pragma on the binding.
  | PluginRefuted !String !SDoc
    -- ^ A totality-checking plugin refuted totality with a diagnostic reason.

-- | The precedence of the reasons: the lowest rank is reported.
-- See Note [Advisory totality report] in GHC.Tc.Gen.Totality.
reasonRank :: TotalityReason -> Int
reasonRank r = case r of
  PluginRefuted {}       -> 1
  MissingCases {}        -> 1
  PartialSelector {}     -> 1
  CallsBottom {}         -> 2
  DeferredTypeError      -> 2
  MissingRecordField     -> 2
  NonPositiveType {}     -> 3
  LargeProjection        -> 3
  EscapingRecursion {}   -> 4
  NoDecrease {}          -> 5
  TooManyGraphs          -> 6
  CallsNotTotal {}       -> 7
  CallsUnclassified {}   -> 7
  CallsImported {}       -> 7
  CallsSourceImport {}   -> 8
  CallsUnchecked {}      -> 8
  CallsInstanceMethod {} -> 8
  UsesInstance {}        -> 8
  ForeignCall {}         -> 9
  UnsafePrimOp {}        -> 9
  UnsafeId {}            -> 9
  RuleHead               -> 6
  UncheckedLargeElim     -> 10
  UnsupportedBinding     -> 10
  DeclaredPartial        -> 10

instance Outputable TotalityStatus where
  ppr (Total CoreTotalityProv)        = text "total"
  ppr (Total (PluginTotalityProv ps)) =
    text "total" <+> parens (text "plugin" <+> brackets (pprWithCommas text ps))
  ppr (Productive CoreTotalityProv)        = text "productive"
  ppr (Productive (PluginTotalityProv ps)) =
    text "productive" <+> parens (text "plugin" <+> brackets (pprWithCommas text ps))
  ppr (TotalAssuming ta) = text "total assuming" <+> pprTotalityAssumptions (quotes . ppr) ta
  ppr (TotalPendingBoot _ _ (n : _)) = text "unknown" <+> parens (ppr (CallsSourceImport n))
  ppr (TotalPendingBoot _ _ [])      = text "unknown" <+> parens (ppr UnsupportedBinding)
  ppr (NotTotal r)       = text "not total" <+> parens (ppr r)
  ppr (UnknownTotality r) = text "unknown" <+> parens (ppr r)

instance Outputable TotalityReason where
  ppr r = case r of
    MissingCases d        -> text "missing cases:" <+> d
    PartialSelector n     -> text "uses the partial field selector" <+> quotes (ppr n)
    CallsBottom n         -> text "calls" <+> quotes (ppr n)
    DeferredTypeError     -> text "deferred type error"
    MissingRecordField    -> text "a record construction leaves a field undefined"
    NonPositiveType n     -> text "uses the non-positive type" <+> quotes (ppr n)
    LargeProjection       -> text "takes a type constructor out of an equality of types"
    EscapingRecursion n   -> text "recursive function" <+> quotes (ppr n) <+> text "is used as a value"
    NoDecrease ns         -> text "recursion does not decrease:"
                               <+> hsep (punctuate (text " ->") (map (quotes . ppr) ns))
    TooManyGraphs         -> text "the size-change test exceeded" <+> int maxSctGraphs <+> text "call graphs"
    CallsNotTotal n inner -> text "calls" <+> quotes (ppr n) <> comma
                               <+> text "which is not total" <+> parens (nested inner)
    CallsUnclassified n   -> text "calls" <+> quotes (ppr n) <> comma <+> text "which is not checked"
    CallsImported n k c   -> text "calls" <+> quotes (ppr n) <> comma
                               <+> text "which is not total" <+> parens (pprReasonKind k c)
    CallsSourceImport n   -> text "calls" <+> quotes (ppr n)
                               <+> text "through a {-# SOURCE #-} import;"
                               <+> text "recursion across modules is not checked"
    CallsUnchecked n      -> text "calls" <+> quotes (ppr n)
                               <+> parens (pprModuleOf n <+> text "has no totality information")
    CallsInstanceMethod n -> text "calls the method" <+> quotes (ppr n)
                               <+> text "of an unchecked instance"
    UsesInstance ty       -> text "uses the unchecked instance" <+> quotes (ppr ty)
    ForeignCall n         -> text "calls the foreign function" <+> quotes (ppr n)
    UnsafePrimOp n        -> text "uses the primitive operation" <+> quotes (ppr n)
                               <+> text "which can fail"
    UnsafeId n            -> text "uses" <+> quotes (ppr n)
    RuleHead              -> text "a rewrite rule can replace its calls"
    UncheckedLargeElim    -> text "the type-level equations are not certified"
    UnsupportedBinding    -> text "the binding could not be desugared"
    DeclaredPartial       -> text "carries a PARTIAL pragma"
    PluginRefuted p msg   -> text "refuted by plugin" <+> quotes (text p) <> colon <+> msg
    where
      -- One level of a chain of reasons. See Note [Advisory totality report] in GHC.Tc.Gen.Totality.
      nested (CallsNotTotal m _) = text "calls" <+> quotes (ppr m) <> comma <+> text "which is not total"
      nested inner             = ppr inner
      pprModuleOf n = case nameModule_maybe n of
        Just m  -> text "module" <+> quotes (ppr m)
        Nothing -> text "its module"

-- | The recorded reason of an imported function, one level deep.
-- See Note [Totality of imported functions] in GHC.Tc.Gen.Totality.
pprReasonKind :: ReasonKind -> Maybe Name -> SDoc
pprReasonKind k culprit = case k of
  ReasonMissingCases       -> text "missing cases"
  ReasonPartialSelector    -> text "uses a partial field selector"
  ReasonCallsBottom        -> text "calls" <+> named
  ReasonDeferredTypeError  -> text "deferred type error"
  ReasonMissingRecordField -> text "a record construction leaves a field undefined"
  ReasonNonPositiveType    -> case culprit of
    Just n  -> text "uses the non-positive type" <+> quotes (ppr n)
    Nothing -> text "uses a non-positive type"
  ReasonLargeProjection    -> text "takes a type constructor out of an equality of types"
  ReasonEscapingRecursion  -> text "a recursive function is used as a value"
  ReasonNoDecrease         -> text "recursion does not decrease"
  ReasonTooManyGraphs      -> text "the size-change test exceeded" <+> int maxSctGraphs <+> text "call graphs"
  ReasonRuleHead           -> text "a rewrite rule can replace its calls"
  ReasonCallsNotTotal      -> text "calls" <+> named <> comma <+> text "which is not total"
  ReasonCallsUnchecked     -> text "calls" <+> named <> comma <+> text "which has no totality information"
  ReasonInstance           -> text "uses an unchecked or non-total instance"
  ReasonForeignCall        -> text "calls a foreign function"
  ReasonUnsafe             -> text "uses an unsafe operation"
  ReasonLargeElim          -> text "the type-level equations are not certified"
  ReasonUnsupported        -> text "the binding could not be checked"
  ReasonSourceImport       -> text "calls" <+> named <+> text "through a {-# SOURCE #-} import"
  ReasonPluginRefuted      -> text "refuted by a totality plugin"
  where
    named = maybe (text "a function") (quotes . ppr) culprit

-- | The name in a reason whose first source occurrence locates it.
reasonCulprit :: TotalityReason -> Maybe Name
reasonCulprit r = case r of
  PartialSelector n     -> Just n
  CallsBottom n         -> Just n
  NonPositiveType _     -> Nothing
  EscapingRecursion n   -> Just n
  NoDecrease (_ : n : _) -> Just n
  CallsNotTotal n _     -> Just n
  CallsUnclassified n   -> Just n
  CallsImported n _ _   -> Just n
  CallsSourceImport n   -> Just n
  CallsUnchecked n      -> Just n
  CallsInstanceMethod n -> Just n
  ForeignCall n         -> Just n
  UnsafePrimOp n        -> Just n
  UnsafeId n            -> Just n
  _                     -> Nothing

-- | Metadata for one top-level binding of the module.
data TopBinding = TopBinding
  { tbPolyId     :: !Id
  , tbName       :: !Name
  , tbSpan       :: !SrcSpan
  , tbOuterBind  :: !(Maybe (LHsBind GhcTc))
  , tbUser       :: !Bool
    -- ^ The user wrote it, so the report includes it
  }

-- | The private desugaring of one top-level binding.
-- See Note [Advisory totality report] in GHC.Tc.Gen.Totality.
data BindingCore = BindingCore
  { bc_coverage :: !(Maybe TotalityReason)
  , bc_checked  :: Bool
    -- ^ The coverage check covered every match, so @patError@ is unreachable.
    -- Lazy: only a call of @patError@ needs it.
  , bc_pairs    :: ![(Id, CoreExpr)]
  , bc_large_step :: Bool
    -- ^ The binding uses a coercion that takes something large out of an equality
    -- ('usesLargeProjection'), before the simple optimiser runs. Lazy.
    -- See Note [Taking something large out of a type] in GHC.Tc.Gen.Totality.
  }

-- | Convert one classification status into a serializable interface verdict.
verdictOf :: TotalityStatus -> TotalityVerdict
verdictOf (Total p)          = VerdictTotal p
verdictOf (Productive p)     = VerdictProductive p
verdictOf (TotalAssuming ta) =
  VerdictTotalAssuming (filterTotalityAssumptions isExternalName ta)
verdictOf (TotalPendingBoot p ta bs) =
  case filter isExternalName bs of
    []  -> VerdictUnknown ReasonSourceImport Nothing
    bs' -> VerdictTotalPendingBoot p (filterTotalityAssumptions isExternalName ta) bs'
verdictOf (NotTotal r)       =
  VerdictNotTotal (reasonKind r) (mfilter isExternalName (recordedCulprit r))
verdictOf (UnknownTotality r) =
  VerdictUnknown (reasonKind r) (mfilter isExternalName (recordedCulprit r))

-- | Precomputed per-field summary of a local dictionary function, built
-- immediately after its SCC is classified so later SCCs in the same module
-- can check per-method dictionary footprints without losing internal culprit
-- names in diagnostics.
data LocalDFunSummary = LocalDFunSummary
  { lds_info          :: !TotalityInfo
  , lds_own_reason    :: !(Maybe TotalityReason)
  , lds_field_reasons :: ![Maybe TotalityReason]
  }

-- | Non-recursive local superclass helper ($cp...) whose body builds or
-- projects a superclass dictionary without unsafe coercions.
data LocalScWrapper = LocalScWrapper
  { lsw_bndrs :: ![Var]
  , lsw_body  :: !CoreExpr
  , lsw_cos   :: ![Coercion]
  }

-- | Strip outer source ticks without stripping casts.
stripTicksOnly :: CoreExpr -> CoreExpr
stripTicksOnly (Tick _ inner) = stripTicksOnly inner
stripTicksOnly e              = e

isTotalOrAssumingInfo :: TotalityInfo -> Bool
isTotalOrAssumingInfo (TotalityFun (VerdictTotal _))         = True
isTotalOrAssumingInfo (TotalityFun (VerdictProductive _))    = True
isTotalOrAssumingInfo (TotalityFun (VerdictTotalAssuming _)) = True
isTotalOrAssumingInfo _                                      = False

isTotalOrAssumingStatus :: TotalityStatus -> Bool
isTotalOrAssumingStatus (Total _)         = True
isTotalOrAssumingStatus (Productive _)    = True
isTotalOrAssumingStatus (TotalAssuming _) = True
isTotalOrAssumingStatus _                 = False

-- | Combine two verdicts conservatively.
combineTwoVerdicts :: TotalityVerdict -> TotalityVerdict -> TotalityVerdict
combineTwoVerdicts (VerdictTotal p1) (VerdictTotal p2) =
  VerdictTotal (mergeTotalityProv p1 p2)
combineTwoVerdicts (VerdictTotal p1) (VerdictProductive p2) =
  VerdictProductive (mergeTotalityProv p1 p2)
combineTwoVerdicts (VerdictProductive p1) (VerdictTotal p2) =
  VerdictProductive (mergeTotalityProv p1 p2)
combineTwoVerdicts (VerdictProductive p1) (VerdictProductive p2) =
  VerdictProductive (mergeTotalityProv p1 p2)
combineTwoVerdicts (VerdictTotal _) (VerdictTotalAssuming ta) =
  VerdictTotalAssuming ta
combineTwoVerdicts (VerdictTotalAssuming ta) (VerdictTotal _) =
  VerdictTotalAssuming ta
combineTwoVerdicts (VerdictProductive _) (VerdictTotalAssuming ta) =
  VerdictTotalAssuming ta
combineTwoVerdicts (VerdictTotalAssuming ta) (VerdictProductive _) =
  VerdictTotalAssuming ta
combineTwoVerdicts (VerdictTotalAssuming ta1) (VerdictTotalAssuming ta2) =
  VerdictTotalAssuming (mergeTotalityAssumptions ta1 ta2)
combineTwoVerdicts (VerdictTotal p1) (VerdictTotalPendingBoot p2 ta2 bs2) =
  VerdictTotalPendingBoot (mergeTotalityProv p1 p2) ta2 bs2
combineTwoVerdicts (VerdictTotalPendingBoot p1 ta1 bs1) (VerdictTotal p2) =
  VerdictTotalPendingBoot (mergeTotalityProv p1 p2) ta1 bs1
combineTwoVerdicts (VerdictProductive p1) (VerdictTotalPendingBoot p2 ta2 bs2) =
  VerdictTotalPendingBoot (mergeTotalityProv p1 p2) ta2 bs2
combineTwoVerdicts (VerdictTotalPendingBoot p1 ta1 bs1) (VerdictProductive p2) =
  VerdictTotalPendingBoot (mergeTotalityProv p1 p2) ta1 bs1
combineTwoVerdicts (VerdictTotalAssuming ta1) (VerdictTotalPendingBoot p2 ta2 bs2) =
  VerdictTotalPendingBoot p2 (mergeTotalityAssumptions ta1 ta2) bs2
combineTwoVerdicts (VerdictTotalPendingBoot p1 ta1 bs1) (VerdictTotalAssuming ta2) =
  VerdictTotalPendingBoot p1 (mergeTotalityAssumptions ta1 ta2) bs1
combineTwoVerdicts (VerdictTotalPendingBoot p1 ta1 bs1) (VerdictTotalPendingBoot p2 ta2 bs2) =
  VerdictTotalPendingBoot (mergeTotalityProv p1 p2)
                          (mergeTotalityAssumptions ta1 ta2)
                          (nubSortNames (bs1 ++ bs2))
combineTwoVerdicts v1@(VerdictNotTotal _ _) _ = v1
combineTwoVerdicts _ v2@(VerdictNotTotal _ _) = v2
combineTwoVerdicts v1@(VerdictUnknown _ _) _  = v1
combineTwoVerdicts _ v2@(VerdictUnknown _ _)  = v2

-- | The kind of a reason, for the interface.
reasonKind :: TotalityReason -> ReasonKind
reasonKind r = case r of
  MissingCases {}        -> ReasonMissingCases
  PartialSelector {}     -> ReasonPartialSelector
  CallsBottom {}         -> ReasonCallsBottom
  DeferredTypeError      -> ReasonDeferredTypeError
  MissingRecordField     -> ReasonMissingRecordField
  NonPositiveType {}     -> ReasonNonPositiveType
  LargeProjection        -> ReasonLargeProjection
  EscapingRecursion {}   -> ReasonEscapingRecursion
  NoDecrease {}          -> ReasonNoDecrease
  TooManyGraphs          -> ReasonTooManyGraphs
  RuleHead               -> ReasonRuleHead
  CallsNotTotal {}       -> ReasonCallsNotTotal
  CallsUnclassified {}   -> ReasonCallsNotTotal
  CallsImported {}       -> ReasonCallsNotTotal
  CallsSourceImport {}   -> ReasonSourceImport
  CallsUnchecked {}      -> ReasonCallsUnchecked
  CallsInstanceMethod {} -> ReasonInstance
  UsesInstance {}        -> ReasonInstance
  ForeignCall {}         -> ReasonForeignCall
  UnsafePrimOp {}        -> ReasonUnsafe
  UnsafeId {}            -> ReasonUnsafe
  UncheckedLargeElim     -> ReasonLargeElim
  UnsupportedBinding     -> ReasonUnsupported
  DeclaredPartial        -> ReasonUnsupported
  PluginRefuted {}       -> ReasonPluginRefuted

-- | The name that a recorded reason keeps.
recordedCulprit :: TotalityReason -> Maybe Name
recordedCulprit r = case r of
  NonPositiveType n -> Just n
  UsesInstance ty   -> tyConName <$> tyConAppTyCon_maybe ty
  _                 -> reasonCulprit r

-- | Structural view of a local dictionary function binding.
-- See Note [Totality of class instances and methods] in GHC.Tc.Gen.Totality.Dict.
data LocalDFun = LocalDFun
  { ldf_id     :: !Id
  , ldf_cls    :: !Class
  , ldf_bndrs  :: ![Var]
  , ldf_fields :: ![CoreExpr]
  , ldf_cos    :: ![Coercion]
  }

-- | Structural view of a local default method binding.
-- See Note [Totality of class instances and methods] in GHC.Tc.Gen.Totality.Dict.
data LocalDefault = LocalDefault
  { ldm_bndrs :: ![Var]
  , ldm_body  :: !CoreExpr
  , ldm_cos   :: ![Coercion]
  }

-- | Data constructor of a constructor worker or wrapper identifier.
dataConOf :: Id -> Maybe DataCon
dataConOf v = case isDataConWorkId_maybe v of
  Just dc -> Just dc
  Nothing -> isDataConWrapId_maybe v

-- | Strip outer casts and ticks from a Core expression.
stripCasts :: CoreExpr -> CoreExpr
stripCasts e = case e of
  Cast inner _ -> stripCasts inner
  Tick _ inner -> stripCasts inner
  _            -> e

-- | Strip outer casts, ticks, and erased type applications (@App e (Type _)@).
-- Value and coercion arguments are never stripped.
-- See Note [Erased type applications in structural subterms] in
-- GHC.Tc.Gen.Totality.Walk.
stripCastsAndTypeArgs :: CoreExpr -> CoreExpr
stripCastsAndTypeArgs e = case e of
  Cast inner _      -> stripCastsAndTypeArgs inner
  Tick _ inner      -> stripCastsAndTypeArgs inner
  App inner Type {} -> stripCastsAndTypeArgs inner
  _                 -> e

-- | Peel outer casts and ticks from a Core expression, returning the
-- accumulated coercions together with the inner expression.
peelCasts :: CoreExpr -> ([Coercion], CoreExpr)
peelCasts e = case e of
  Cast inner co -> let (cos, h) = peelCasts inner in (co : cos, h)
  Tick _ inner  -> peelCasts inner
  _             -> ([], e)

-- | Strip outer casts and ticks only when every stripped coercion is safe
-- (does not touch a non-positive datatype).
stripSafeCasts :: (Coercion -> Bool) -> CoreExpr -> Maybe CoreExpr
stripSafeCasts is_bad_co e =
  let (cos, inner) = peelCasts e
  in if any is_bad_co cos then Nothing else Just inner

-- | Capture-safe Core substitution for a list of binder/argument pairs, also
-- verifying that every substituted outer coercion stays free of non-positive
-- datatypes. Returns 'Nothing' if any pair has a mismatched kind or any
-- substituted coercion is unsafe.
substCoreAndCheckCos
  :: (Coercion -> Bool) -> [(Var, CoreArg)] -> [Coercion] -> CoreExpr -> Maybe CoreExpr
substCoreAndCheckCos is_bad_co pairs cos body
  | null pairs = if any is_bad_co cos then Nothing else Just body
  | all validPair pairs =
      let in_scope = mkInScopeSet (exprFreeVars body `unionVarSet` exprsFreeVars (map snd pairs))
          subst    = extendSubstList (mkEmptySubst in_scope) pairs
      in if any (is_bad_co . substCo subst) cos
           then Nothing
           else Just (substExprSC subst body)
  | otherwise = Nothing
  where
    validPair (v, Type _)     = isTyVar v
    validPair (v, Coercion _) = isCoVar v
    validPair (v, _)          = isNonCoVarId v

-- | Context for the classification of the units of a module.
data ClassifyCtx = ClassifyCtx
  { cc_this_mod :: !Module
  , cc_word_bits :: !Int
    -- ^ Target machine word size in bits for unchecked shift range checks.
  , cc_fam_envs :: !FamInstEnvs
  , cc_non_pos  :: !(TyCon -> Bool)
  , cc_dfun_reason :: !(Id -> Maybe TotalityReason)
    -- ^ Why the dictionaries of a local dictionary function are not positive, if so.
    -- See Note [Instances of classes with open families] in GHC.Tc.Gen.Totality.
  , cc_assumed_trusted_deps :: !(TyCon -> [Name])
    -- ^ Cached @TRUSTED@-assumed datatype dependencies of each 'TyCon'.
  , cc_same_scc :: !(TyCon -> TyCon -> Bool)
    -- ^ Cached check that two datatypes belong to the same strictly positive
    -- inductive SCC.
  , cc_cast_reason :: !(Coercion -> Maybe TotalityReason)
    -- ^ Memoised non-positive coercion check for this module.
  , cc_cast_assumed_trusted :: !(Coercion -> [Name])
    -- ^ Memoised @TRUSTED@-assumed coercion dependency check for this module.
  , cc_rule_heads :: !NameSet
    -- ^ The heads of the rewrite rules of the module that GHC does not trust
  , cc_asserted :: !NameSet
    -- ^ The functions of the module with a TERMINATING pragma
  , cc_trusted :: !NameSet
    -- ^ The functions or foreign imports of the module with a TRUSTED pragma
  , cc_declared_partial :: !NameSet
    -- ^ The functions of the module with a PARTIAL pragma
  , cc_certified :: Name -> Bool
    -- ^ Does the function have a certified source table?
  , cc_source_import :: Name -> Bool
    -- ^ Does the name come from a {-# SOURCE #-} import?
  , cc_imported_totality :: !(Id -> TotalityInfo)
    -- ^ Totality information for an imported identifier after discharging any
    -- resolved pending boot dependencies.
  , cc_rewritten :: Id -> Bool
    -- ^ Can a visible rewrite rule that GHC does not trust replace a call
    -- of this imported function?
  , cc_ev_env :: !(VarEnv CoreExpr)
    -- ^ Acyclic top-level dictionary evidence bindings.
  , cc_local_dfuns :: !(NameEnv LocalDFun)
    -- ^ Local dictionary functions of this module.
  , cc_local_sc_wrappers :: !(NameEnv LocalScWrapper)
    -- ^ Non-recursive local superclass helper bindings ($cp...).
  , cc_dict_footprints :: !(NameEnv DictParamFootprint)
    -- ^ Precomputed per-parameter dictionary footprints for local bindings.
  , cc_funext_proofs :: !NameSet
    -- ^ The local proof Ids of funext calls. 'analyseUnit' also returns
    -- their statuses. See Note [Function extensionality] in GHC.Tc.Gen.App.
  }

-- | Short-circuiting test for whether @target@ occurs free as a value variable
-- in @expr@, avoiding building a full 'VarSet' for large nested @let@ bodies.
varOccursFreeIn :: Id -> CoreExpr -> Bool
varOccursFreeIn target = go
  where
    go (Var v)           = v == target
    go (Lit _)           = False
    go (Type _)          = False
    go (Coercion _)      = False
    go (App f a)         = go f || go a
    go (Lam b body)      = b /= target && go body
    go (Let (NonRec b r) body) = go r || (b /= target && go body)
    go (Let (Rec prs) body)
      | any ((== target) . fst) prs = False
      | otherwise                   = any (go . snd) prs || go body
    go (Case scrut b _ alts) =
      go scrut || (b /= target && any goAlt alts)
    go (Cast e _)        = go e
    go (Tick _ e)        = go e
    go (Pack _ _ e)      = go e
    go (Unpack _ x p b)  = go p || (x /= target && go b)

    goAlt (Alt _ bs rhs) = notElem target bs && go rhs

-- | Sort and deduplicate names deterministically by 'stableNameCmp'.
nubSortNames :: [Name] -> [Name]
nubSortNames = dedup . sortBy stableNameCmp
  where
    dedup []       = []
    dedup [x]      = [x]
    dedup (x:y:xs)
      | x == y     = dedup (y:xs)
      | otherwise  = x : dedup (y:xs)

-- | Is this the type of a type-valued function (large elimination)?
isLargeElim :: Type -> Bool
isLargeElim ty = tcIsLiftedTypeKind (resultType ty)
  where
    resultType t = case coreFullView t of
      ForAllTy _ _ body  -> resultType body
      FunTy _ _ _ _ body -> resultType body
      DepFunTy _ _ body  -> resultType body
      DepDictTy _ body   -> resultType body
      other              -> other

-- | Test whether a Core expression unconditionally evaluates to bottom
-- without branching on any argument (peeling outer lambdas, casts, ticks,
-- non-recursive let wrappers, and inspecting either the scrutinee or all
-- alternatives of a non-empty case). Branch-local bottoms inside multi-branch
-- cases return 'False' so refinement plugins can prove unreachable branches.
isUnconditionalBottomExpr :: Bool -> CoreExpr -> Bool
isUnconditionalBottomExpr allow_type_error = go emptyVarSet
  where
    go bl (Lam _ body)         = go bl body
    go bl (Cast inner _)       = go bl inner
    go bl (Tick _ inner)       = go bl inner
    go bl (Let (NonRec b r) bdy) =
      let bl' = if go bl r then extendVarSet bl b else bl
      in go bl' bdy
    go bl (Let (Rec _) bdy)    = go bl bdy
    go bl (Case scrut _ _ alts) =
      go bl scrut || (not (null alts) && all (\(Alt _ _ rhs) -> go bl rhs) alts)
    go bl expr                 = case collectArgs expr of
      (f, _) -> case peelHeadVar f of
        Just v -> v `elemVarSet` bl || isUnconditionalBottomId allow_type_error v
        Nothing -> False

    peelHeadVar (Var v)      = Just v
    peelHeadVar (Cast e _)   = peelHeadVar e
    peelHeadVar (Tick _ e)   = peelHeadVar e
    peelHeadVar _            = Nothing

    isUnconditionalBottomId allow_te v
      | v `hasKey` typeErrorIdKey = not allow_te
      | v `hasKey` patErrorIdKey
        || v `hasKey` recConErrorIdKey
        || v `hasKey` recSelErrorIdKey = True
      | isKnownErrBottomName (idName v) = True
      | isRecordedNotTotal v = True
      | isUncheckedDeadEndId v = True
      | otherwise = False

    -- Recognise GHC.Internal.Err bottoming functions even at -O0 where
    -- -fignore-interface-pragmas drops their strictness signatures.
    isKnownErrBottomName nm =
      nameModule_maybe nm == Just gHC_INTERNAL_ERR
      && occNameFS (getOccName nm) `elem`
           [ fsLit "error"
           , fsLit "errorWithoutStackTrace"
           , fsLit "undefined"
           , fsLit "absentErr"
           ]

    isRecordedNotTotal v = case totalityInfo (idInfo v) of
      TotalityFun (VerdictNotTotal _ _) -> True
      _                                 -> False

{- Note [Recorded verdicts take precedence over demand signatures]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
At @-O0@, @-fignore-interface-pragmas@ drops imported strictness signatures,
so 'isDeadEndId' returns False for imported bindings such as
@GHC.Internal.STM.retry@. At @-O1@, 'isDeadEndId' returns True for both empty-
case eliminators (such as @absurd :: Void -> a@) and imported bindings whose
recorded verdict is @VerdictUnknown@ (such as @retry@) or @VerdictNotTotal@.

Consult 'isDeadEndId' only when 'totalityInfo' is 'TotalityUnchecked' (for
example primitive operations such as @raise#@ and @retry#@, whose built-in
demand signatures do not depend on @-O0@ vs @-O1@, and imports compiled without
@-fwrite-totality@). Any identifier with a recorded verdict uses that verdict
directly, keeping totality classification consistent across @-O0@ and @-O1@.
-}

{- Note [Totality of Unsatisfiable]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
@GHC.Internal.TypeError.unsatisfiable :: Unsatisfiable msg => a@ is the
constraint-level counterpart of @absurd :: Void -> a@. GHC forbids user
instances of @Unsatisfiable@, so no total expression can construct an
@Unsatisfiable@ dictionary. Treating @unsatisfiable@ as total in 'idOut'
allows methods of @instance Unsatisfiable msg => C T@ declarations to verify
as total, while any caller that attempts to pass a forged dictionary (using
@error@, @unsafeCoerce@, or @withDict@) is still rejected when 'walkHead'
checks the argument.
-}

-- | Is @v@ a bottoming identifier with no recorded totality verdict?
-- See Note [Recorded verdicts take precedence over demand signatures].
isUncheckedDeadEndId :: Id -> Bool
isUncheckedDeadEndId v = case totalityInfo (idInfo v) of
  TotalityUnchecked -> isDeadEndId v
  _                 -> False

-- | Return the outer 'CoinductiveData' 'TyCon' of a non-function type,
-- normalizing an outer type family application if present.
directCoinductiveTyCon :: FamInstEnvs -> Type -> Maybe TyCon
directCoinductiveTyCon fam_envs = go False
  where
    go normed ty = case coreFullView ty of
      CastTy inner _ -> go normed inner
      TyConApp tc _
        | not normed, isFamilyTyCon tc -> go True (normaliseField fam_envs ty)
        | isCoinductiveTyCon tc        -> Just tc
      app@(AppTy {})
        | not normed
        , Just hd <- tyConAppTyCon_maybe (coreFullView (fst (splitAppTys app)))
        , isFamilyTyCon hd             -> go True (normaliseField fam_envs ty)
      _ -> Nothing

-- | Return the final 'CoinductiveData' return 'TyCon' of a possibly
-- polymorphic or function-typed expression.
resultCoinductiveTyCon :: FamInstEnvs -> Type -> Maybe TyCon
resultCoinductiveTyCon fam_envs = go
  where
    go ty = case coreFullView ty of
      ForAllTy _ _ body  -> go body
      FunTy _ _ _ _ body -> go body
      DepFunTy _ _ body  -> go body
      DepDictTy _ body   -> go body
      CastTy inner _     -> go inner
      other              -> directCoinductiveTyCon fam_envs other

{- Note [Equality-evidence fields in size-change patterns]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A GADT constructor can carry unlifted equality fields (@a ~# b@, @a ~R# b@)
or boxed equality-class fields (@a ~ b@, @a ~~ b@, @Coercible a b@). When a
recursive function matches a GADT node and rebuilds it at a new index with
fresh equality evidence, the pattern binds the old evidence while the call
constructs new evidence (such as @Eq# co@ or @Coercion co@).

Both 'walkAlt' (when calling 'refine') and 'sizeArgOf' omit equality-evidence
fields from 'SizeCon', 'we_known', and 'ArgCon'.

Soundness:
  * Equality evidence carries only an erased coercion and has no recursive
    value subterms. It adds a constant size to every node of that constructor,
    so omitting it preserves the structural order of 'sizeRel'.
  * Omitting an equality field never turns an equal node into a strictly
    smaller one: a rebuilt node still requires all remaining fields to relate
    and at least one argument to decrease strictly.
  * 'walkExpr' still walks all constructor arguments, including equality
    evidence, so non-total or unsafe evidence expressions remain rejected.
-}

{- Note [Peeling equality evidence from node parameters]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
When a function carries an equality constraint such as @(a ~ Bool) => Tree -> a@,
the desugarer emits an equality-evidence @let@ and a @case@ on @eq_sel $d~@
before the lambda that binds the remaining value parameters:

  \ @a ($d~ :: a ~ Bool) ->
    let $d~1 = Eq# ... in
    case eq_sel $d~ of co { __DEFAULT ->
    \ (ds :: Tree) -> ... }

'splitNodeRhs' stops at the @let@ or @case@, so size-change termination does
not see @ds@ as a node parameter and rejects structural recursion on @ds@.

'splitNodeParams' peels lambdas through casts, ticks, non-recursive equality
or dictionary @let@ bindings, and single-alternative @case@ expressions on
equality evidence, and wraps the peeled bindings back around the node body.
It peels a @let@ or @case@ wrapper only when at least one value lambda follows
it and no peeled lambda shadows a wrapper binder.

Soundness:
  * Every peeled @let@ right-hand side and @case@ scrutinee stays in the
    reconstructed node body, so 'walkNode' checks all of its obligations
    (bottom calls, unsafe casts, non-positive datatypes, and recursive calls).
  * Because the inner value parameters are not in scope in the peeled prefix
    and no earlier parameter has been scrutinised yet, a recursive call inside
    the prefix cannot pass a strict subterm of any parameter.
  * Equality evidence has no computational content beyond forcing the coercion
    dictionary, so floating the lambda across it preserves the call-argument
    relations that size-change termination checks.
-}

-- | The lambdas of a node, also under casts and ticks: the casts, the
-- binders and the body. A call of the node passes its arguments to the
-- lambdas.
splitNodeRhs :: CoreExpr -> ([Coercion], [Var], CoreExpr)
splitNodeRhs e = case e of
  Cast inner co -> let (cs, bs, body) = splitNodeRhs inner in (co : cs, bs, body)
  Tick _ inner  -> splitNodeRhs inner
  Lam b inner   -> let (cs, bs, body) = splitNodeRhs inner in (cs, b : bs, body)
  _             -> ([], [], e)

-- | Like 'splitNodeRhs', but also peels value lambdas across equality-evidence
-- @let@/@case@ wrappers and dictionary @let@ bindings, keeping the wrappers
-- in the returned body so all obligations remain checked.
-- See Note [Peeling equality evidence from node parameters].
splitNodeParams :: CoreExpr -> ([Coercion], [Var], CoreExpr)
splitNodeParams = go emptyVarSet
  where
    go !wb e = case e of
      Cast inner co ->
        let (cs, bs, body) = go wb inner
        in (co : cs, bs, body)
      Tick _ inner -> go wb inner
      Lam b inner
        | not (b `elemVarSet` wb) ->
            let (cs, bs, body) = go wb inner
            in (cs, b : bs, body)
      Let (NonRec d rhs) inner
        | isEqualityEvidence (idType d) || isDictTy (idType d)
        , let (cs, bs, body) = go (extendVarSet wb d) inner
        , any isNonCoVarId bs ->
            (cs, bs, Let (NonRec d rhs) body)
      Case scrut b ty [Alt con alt_bs inner]
        | isEqualityEvidence (exprType scrut)
        , isEqAlt con
        , let wb' = extendVarSetList wb (b : alt_bs)
        , let (cs, bs, body) = go wb' inner
        , any isNonCoVarId bs ->
            (cs, bs, Case scrut b ty [Alt con alt_bs body])
      _ -> ([], [], e)

    isEqAlt DEFAULT     = True
    isEqAlt (DataAlt _) = True
    isEqAlt (LitAlt _)  = False

{- Note [Memoised non-positive coercion reachability]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Checking a cast for non-positive datatypes ('mkCastReason') can run on
hundreds of coercions in a single dependent module. Each coercion often
mentions promoted source-table closed type families whose equations refer to
many other closed families.

Normalising every coercion endpoint and every reachable closed-family equation
for every cast is redundant when no non-positive datatype and no open type
family is reachable:

  1. Build a lazy per-module table @risky_memo@ mapping each 'TyCon' in the
     module universe to whether it is non-positive, an open family, a type
     synonym, or a closed family whose un-normalised transitive branch closure
     reaches a non-positive datatype or an open family.
  2. For each coercion endpoint (after synonym expansion) and for the coercion
     itself, check @risky_memo@ on its immediate 'TyCon's first. If none is
     risky, normalisation cannot introduce a non-positive datatype, so skip
     'normaliseField' completely.
  3. Only when an immediate 'TyCon' is risky (for example a closed family with
     one non-positive branch and one positive branch, or an open family) fall
     back to the exact normalised 'reachableTyCons' check.
-}

-- | Does the coercion take something large out of an equality of types?
-- See Note [Taking something large out of a type] in GHC.Tc.Gen.Totality.
largeProjection :: Coercion -> Bool
largeProjection co = here || any largeProjection (coercionParts co)
  where
    here = case co of
      SelCo (SelTyCon {}) whole -> not (is_promoted whole) && larger_than whole
      LRCo _ whole              -> larger_than whole
      AxiomCo (BuiltInRule name _ _ _) (whole : _)
        | isJust (matchableProjectionDirection name) -> larger_than whole
      _                         -> False

    larger_than whole = isLargerKind (typeKind (coercionLKind co)) (typeKind (coercionLKind whole))

    -- Data does not store something of a higher order than its own kind.
    is_promoted whole =
      maybe False isPromotedDataCon (tyConAppTyCon_maybe (coreFullView (coercionLKind whole)))

-- | The types where a step with an equation of a type family can be: the end
-- types of each axiom and 'UnivCo' in the coercion, and the types of the coercion
-- variables that a 'UnivCo' depends on. If one of these variables is an equality of
-- the two end types, the 'UnivCo' has no such step.
-- See Note [Non-positive equations of type families] in GHC.Tc.Gen.Totality.
familyStepTypes :: Coercion -> [Type]
familyStepTypes co = here ++ concatMap familyStepTypes (coercionParts co)
  where
    here = case co of
      AxiomCo {} -> ends
      UnivCo { uco_deps = deps }
        | any is_this_equality given -> []
        | otherwise                  -> ends ++ map varType given
        where
          given = case deps of
            NoUnivCoDeps                 -> []
            UnivCoDeps { ucd_cvs = cvs } -> dVarSetElems cvs
      _ -> []
    Pair left right = coercionKind co
    ends            = [left, right]

    is_this_equality cv =
      let Pair l r = coercionKind (CoVarCo cv)
      in (l `eqType` left && r `eqType` right) || (l `eqType` right && r `eqType` left)

-- | The coercions directly inside a coercion.
coercionParts :: Coercion -> [Coercion]
coercionParts co = case co of
  Refl {}                 -> []
  GRefl _ _ mco           -> in_mco mco
  TyConAppCo _ _ cos      -> cos
  AppCo f a               -> [f, a]
  TermAppCo _ a           -> [a]
  ForAllCo { fco_ma = ma, fco_kind = kind_co, fco_body = body } -> ma : in_mco kind_co ++ [body]
  DepFunCo _ _ _ dom body -> in_mco dom ++ [body]
  FunCo { fco_ma = ma, fco_mult = w, fco_arg = a, fco_res = r } -> [ma, w, a, r]
  CoVarCo {}              -> []
  HoleCo {}               -> []
  AxiomCo _ cos           -> cos
  UnivCo {}               -> []
  SymCo c                 -> [c]
  TransCo c d             -> [c, d]
  SelCo _ c               -> [c]
  LRCo _ c                -> [c]
  InstCo c d              -> [c, d]
  KindCo c                -> [c]
  SubCo c                 -> [c]
  where
    in_mco MRefl   = []
    in_mco (MCo c) = [c]

-- | Build a memoised check that reports the first non-positive 'TyCon'
-- reachable from a coercion (its left and right endpoint kinds after family
-- normalisation, plus every intermediate axiom and 'TyCon' inside the
-- coercion itself), or the first family whose non-positive equation a step can use;
-- see Note [Non-positive equations of type families] in GHC.Tc.Gen.Totality.
-- See Note [Memoised non-positive coercion reachability].
mkCastReason :: FamReachCache -> FamInstEnvs -> (TyCon -> Bool) -> ([Type] -> [Name]) -> [TyCon]
             -> Coercion -> Maybe TotalityReason
mkCastReason fam_cache fam_envs non_pos bad_equation universe = \co ->
  if largeProjection co then Just LargeProjection
  else checkCo co `mplus` badEquation co
  where
    risky_memo = mkNameEnv [ (tyConName tc, computeRisky tc) | tc <- universe ]
    isRisky tc = fromMaybe (computeRisky tc) (lookupNameEnv risky_memo (tyConName tc))

    computeRisky tc
      | isAlgOrClassTyCon tc = non_pos tc
      | isOpenFamilyTyCon tc = True
      | isTypeSynonymTyCon tc = case synTyConRhs_maybe tc of
          Just rhs ->
            let rhs' = expandTypeSynonyms rhs
            in any computeRisky (nonDetEltsUniqSet (tyConsOfType rhs'))
          Nothing  -> True
      | isFamilyTyCon tc =
          any (\t -> non_pos t || isOpenFamilyTyCon t)
              (nonDetEltsUniqSet (fam_cache tc))
      | otherwise = False

    badInType ty =
      let raw0 = nonDetEltsUniqSet (tyConsOfType ty)
      in if not (any isRisky raw0)
           then Nothing
           else
             let ty' = expandTypeSynonyms ty
                 raw = nonDetEltsUniqSet (tyConsOfType ty')
             in if not (any isRisky raw)
                  then Nothing
                  else firstNonPositive (reachableTyConsWith fam_cache fam_envs ty')

    badInCo co =
      let raw = nonDetEltsUniqSet (tyConsOfType (CoercionTy co))
      in if not (any isRisky raw)
           then Nothing
           else firstNonPositive (reachableFromTyConsWith fam_cache fam_envs raw)

    badEquation co =
      listToMaybe (map NonPositiveType (nubSortNames (bad_equation (familyStepTypes co))))

    -- An interface stores the reason, so the choice must not depend on uniques.
    firstNonPositive tcs =
      listToMaybe (map NonPositiveType (nubSortNames [tyConName tc | tc <- tcs, non_pos tc]))

    checkCo (Refl ty)          = badInType ty
    checkCo (GRefl _ ty MRefl) = badInType ty
    checkCo co =
      let Pair l r = coercionKind co
      in case badInType l of
           Just rsn -> Just rsn
           Nothing
             | l `eqType` r -> badInCo co
             | otherwise -> case badInType r of
                 Just rsn -> Just rsn
                 Nothing  -> badInCo co

-- | Collect @TRUSTED@-assumed datatype names reached through a coercion.
-- Uses a fast empty-universe check so modules without @TRUSTED@ datatypes
-- pay zero traversal cost. See Note [The TRUSTED pragma] in GHC.Tc.Gen.Totality.
mkCastAssumedTrusted :: FamReachCache -> FamInstEnvs -> (TyCon -> [Name]) -> [TyCon] -> Coercion -> [Name]
mkCastAssumedTrusted fam_cache fam_envs assumed_deps universe
  | not (any (not . null . assumed_deps) universe) = const []
  | otherwise = checkCo
  where
    isRisky tc
      | not (null (assumed_deps tc)) = True
      | isFamilyTyCon tc =
          isOpenFamilyTyCon tc
            || any (not . null . assumed_deps) (nonDetEltsUniqSet (fam_cache tc))
      | otherwise = False

    inType ty =
      let ty' = expandTypeSynonyms ty
          raw = nonDetEltsUniqSet (tyConsOfType ty')
      in if not (any isRisky raw)
           then []
           else concatMap assumed_deps (reachableTyConsWith fam_cache fam_envs ty')

    inCo co =
      let raw = nonDetEltsUniqSet (tyConsOfType (CoercionTy co))
      in if not (any isRisky raw)
           then []
           else concatMap assumed_deps (reachableFromTyConsWith fam_cache fam_envs raw)

    checkCo (Refl ty)          = inType ty
    checkCo (GRefl _ ty MRefl) = inType ty
    checkCo co =
      let Pair l r = coercionKind co
          ns = inType l ++ (if l `eqType` r then [] else inType r) ++ inCo co
      in if null ns then [] else nubSortNames ns

-- | A cast through a non-positive datatype is a positivity obligation.
-- See Note [Totality of desugared Core] in GHC.Tc.Gen.Totality.Walk and
-- Note [Memoised non-positive coercion reachability].
castReason :: ClassifyCtx -> Coercion -> Maybe TotalityReason
castReason = cc_cast_reason

-- | The class constraint that a dictionary function gives.
dfunHead :: Type -> Type
dfunHead ty = case coreFullView ty of
  ForAllTy _ _ body                          -> dfunHead body
  FunTy { ft_af = af, ft_res = body }
    | isInvisibleFunArg af                   -> dfunHead body
  DepDictTy _ body                           -> dfunHead body
  _                                          -> ty

-- | The constraints of the context of a dictionary function.
dfunContext :: Type -> [Type]
dfunContext ty = case coreFullView ty of
  ForAllTy _ _ body                          -> dfunContext body
  FunTy { ft_af = af, ft_arg = arg, ft_res = body }
    | isInvisibleFunArg af                   -> arg : dfunContext body
  DepDictTy d body                           -> varType d : dfunContext body
  _                                          -> []

-- | Is this the type of equality evidence? Such evidence is a coercion, so
-- it is total.
isEqualityEvidence :: Type -> Bool
isEqualityEvidence ty = case classifyPredType ty of
  EqPred {}       -> True
  ClassPred cls _ -> isEqualityClass cls
  _               -> False

-- | Accumulate the 'TyCon's whose positivity a binding's Core can need into a
-- deduplicated set.
coreTyConsInto :: UniqSet TyCon -> CoreExpr -> UniqSet TyCon
coreTyConsInto !acc expr = case expr of
  Var v | Just dc <- isDataConWorkId_maybe v -> addOneToUniqSet acc (dataConTyCon dc)
        | Just dc <- isDataConWrapId_maybe v -> addOneToUniqSet acc (dataConTyCon dc)
        | otherwise -> acc
  Lit _ -> acc
  App f a -> coreTyConsInto (coreTyConsInto acc f) a
  Lam _ b -> coreTyConsInto acc b
  Let (NonRec _ r) b -> coreTyConsInto (coreTyConsInto acc r) b
  Let (Rec ps) b -> coreTyConsInto (foldl' (\a (_, r) -> coreTyConsInto a r) acc ps) b
  Case s _ _ alts ->
    foldl' (\a (Alt con _ r) -> coreTyConsInto (addAltTc a con) r) (coreTyConsInto acc s) alts
  Cast e co -> addCoTyCons (coreTyConsInto acc e) co
  Tick _ e -> coreTyConsInto acc e
  Type _ -> acc
  Coercion co -> addCoTyCons acc co
  Pack _ _ e -> coreTyConsInto acc e
  Unpack _ _ p b -> coreTyConsInto (coreTyConsInto acc p) b
  where
    addAltTc !a (DataAlt dc) = addOneToUniqSet a (dataConTyCon dc)
    addAltTc !a _            = a
    addCoTyCons !a (Refl ty)          = a `unionUniqSets` tyConsOfType ty
    addCoTyCons !a (GRefl _ ty MRefl) = a `unionUniqSets` tyConsOfType ty
    addCoTyCons !a co =
      let Pair l r = coercionKind co
      in a `unionUniqSets` tyConsOfTypes [l, r, CoercionTy co]
