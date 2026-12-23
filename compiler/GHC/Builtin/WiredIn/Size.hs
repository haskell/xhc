-- | Wired-in type constructors, data constructors, and evidence combinators
-- for @-XSizedTypes@.
-- See Note [Wired-in sized type primitives].
module GHC.Builtin.WiredIn.Size
  ( -- * Wired-in lists
    sizeWiredInTyCons
  , sizeWiredInIds
  , sizeUserWiredInIds
  , sizeEvidenceWiredInIds

    -- * Kinds and type constructors
  , zeroBitConstraintKind
  , sizeTyCon, sizeTyConName, sizeTy
  , extSizeTyCon, extSizeTyConName, extSizeTy
  , finTyCon, finTyConName, mkFinTy
  , inftyTyCon, inftyTyConName, inftyTy
  , size0TyCon, size0TyConName, size0Ty
  , sizeUpTyCon, sizeUpTyConName, mkSizeUpTy
  , sizeMaxTyCon, sizeMaxTyConName, mkSizeMaxTy
  , sizeLtTyCon, sizeLtTyConName, mkSizeLtPred
  , sizeLeTyCon, sizeLeTyConName, mkSizeLePred
  , sizeSubTyCon, sizeSubTyConName, mkSizeSubPred
  , delayedTyCon, delayedTyConName, mkDelayedTy
  , mkDelayedDataCon, mkDelayedDataConName

    -- * User-facing wired-in Ids
  , coerceSizePrimId, coerceSizePrimName
  , coerceSizeId, coerceSizeName
  , delayPrimId, delayPrimName
  , delayId, delayName
  , forcePrimId, forcePrimName
  , forceId, forceName
  , closeCoPrimId, closeCoPrimName
  , closeCoId, closeCoName

    -- * Internal zero-bit size evidence Ids
  , sizeTokenId, sizeTokenName
  , sizeReflLeId, sizeZeroLeId, sizeUpLtId
  , sizeTransLeId, sizeTransLtId, sizeTransLtLeId, sizeTransLeLtId
  , sizeLtToLeId, sizeUpMonoLeId, sizeUpMonoLtId
  , sizeLtUpId, sizeUpLeId
  , sizeMaxLId, sizeMaxRId, sizeMaxLubLeId, sizeMaxLubLtId
  , sizeSubReflId, sizeSubTransId, sizeSubFunId, sizeSubDelayId
  , sizeSubCovId, sizeSubContraId
  , sizeFinInfId, sizeLeInfId, sizeExtZeroLeId
  , sizeFinMonoLeId, sizeFinUnpackLeId, sizeFinLtId, sizeFinUnpackLtId
  , sizeExtLtToLeId, sizeExtUpLeId, sizeExtLtToUpLeId, sizeExtMaxLubLeId

    -- * Classification helpers
  , SizeOrdRel(..)
  , isSizeKind
  , isExtSizeKind
  , isAnySizeKind
  , splitFinTy_maybe
  , isInftyTy
  , isSizePrimTyCon
  , isDelayedTyCon
  , isSizeOrdPredTy
  , isSizeSubPredTy
  , isSizePredTy
  , isSizeEvidencePredTy
  , isSizeEvidenceId
  , isSizeLoweredPrimId
  , isCloseCoId
  , splitSizeOrdPred_maybe
  , splitSizeOrdPredWithKind_maybe
  , splitSizeSubPred_maybe
  ) where

import GHC.Prelude

import GHC.Builtin.KnownKeys
import GHC.Builtin.Modules (gHC_INTERNAL_SIZE, gHC_PRIM)
import GHC.Builtin.WiredIn.Ids (mkRepPolyIdConcreteTyVars, pcRepPolyId)
import GHC.Builtin.WiredIn.Prim
  ( cONSTRAINTTyCon
  , mkTemplateKiTyVar
  , mkTemplateKiTyVars
  , mkTemplateTyConBinders
  , mkTemplateTyVars
  )
import GHC.Builtin.WiredIn.Types
  ( anyTypeOfKind
  , liftedRepTy
  , liftedTypeKind
  , mkWiredInDataConName
  , mkWiredInIdName
  , mkWiredInTyConName
  , multiplicityTy
  , pcDataCon
  , runtimeRepTy
  , unmatchableDataConTy
  , zeroBitRepTy
  )

import GHC.Core (Expr(..), evaldUnfolding, mkLams, mkTyApps)
import GHC.Core.Coercion.Axiom (ClosedTyFam(..))
import GHC.Core.DataCon (DataCon)
import GHC.Core.TyCon
  ( AlgTyConFlav(..)
  , DataFixpoint(..)
  , FamTyConFlav(..)
  , Injectivity(..)
  , Role(..)
  , SizeVariance(..)
  , TyCon
  , mkAlgTyConWithSizeInfo
  , mkAnonTyConBinders
  , mkDataTyConRhs
  , mkFamilyTyCon
  , mkPrelTyConRepName
  , mkPrimTyCon
  , mkTyConKind
  , mkTyConKindWithMatchability
  )
import GHC.Core.TyCo.Rep ( Type (ForAllTy, FunTy, TyConApp, ft_af, ft_arg, ft_res) )
import GHC.Core.Type
  ( Kind
  , PredType
  , Type
  , coreFullView
  , mkAppTy
  , mkInvisForAllTys
  , mkInvisFunTy
  , mkSpecForAllTy
  , mkSpecForAllTys
  , mkTYPEapp
  , mkTyConApp
  , mkTyConTy
  , mkTyVarTy
  , mkTyVarTys
  , mkVisFunTy
  , mkVisFunTyManyU
  , splitForAllTyCoVar_maybe
  , splitFunTy_maybe
  , splitTyConApp_maybe
  )
import GHC.Core.Unfold.Make (mkCompulsoryUnfolding)
import GHC.Data.FastString (FastString, fsLit)
import GHC.Tc.Types.Origin (Position(..), mkArgPos)
import GHC.Types.Basic (Arity)
import GHC.Types.Id (Id, mkTemplateLocals, mkVanillaGlobalWithInfo)
import GHC.Types.Id.Info (IdInfo, noCafIdInfo, setArityInfo, setInlinePragInfo, setUnfoldingInfo)
import GHC.Types.InlinePragma (alwaysInlinePragma)
import GHC.Types.Name (BuiltInSyntax(..), Name)
import GHC.Types.Unique (Unique)
import GHC.Types.Var (Specificity(..), VarBndr(..), isInvisibleFunArg)

import Data.Maybe (isJust)

{- Note [Wired-in sized type primitives]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
@-XSizedTypes@ wires its abstract @Size@ and @ExtSize@ kinds, unboxed zero-bit
constraint constructors (@<#@, @<=#@, @SizeSub#@), @Delayed@ container,
@closeCo@ coinductive limit introducer, and zero-bit evidence combinators into
the compiler so Core, Core Lint, interface files, and STG need zero new AST
constructors.

* @Size@, @ExtSize@, @Fin@, @Infty@, @Size0@, and @SizeUp@ are injective
  'PrimTyCon's owned by @GHC.Internal.Size@.
* @SizeMax@ is a non-injective abstract closed type family so equality
  decomposition never unsoundly decomposes @SizeMax a b ~ SizeMax c d@.
* @(<#) :: forall {k}. Size -> k -> CONSTRAINT ZeroBitRep@ keeps its left-hand
  side monomorphic at bounded @Size@, so @Infty <# Infty@ and @SizeUp Infty@
  are kind errors by construction. @(<=#)@ and @Delayed@ are kind-polymorphic
  over @{k}@ restricted to @{Size, ExtSize}@ by GHC.Tc.Validity and Core Lint.
* @Delayed s f@ is a lifted algebraic 'TyCon' in @GHC.Internal.Size@ with
  an unexported constructor @MkDelayed (Any @Type)@. GHC.CoreToStg lowers
  @delay#@ to @let thunk = g sizeToken# in MkDelayed thunk@ (an updatable
  thunk) and @force#@ to @case d of MkDelayed thunk -> thunk@.
* @closeCo#@ introduces @c Infty@ from @forall (i :: Size). c (Fin i)@ for
  strictly positive contravariant coinductive targets verified in both
  GHC.Tc.Module and Core Lint, and lowers to the identity in GHC.CoreToStg.
* The unexposed @size*#@ evidence combinators and @sizeToken#@ live in
  @GHC.Prim@ without appearing in @ghcPrimExports@, so user code cannot call
  them directly. Only the constraint solver constructs them, and Core Lint
  verifies @sizeSubCov#@ and @sizeSubContra#@ against 'tyConSizeVariances'.
-}

-- | Ordering relation between two size expressions.
data SizeOrdRel
  = SizeLt  -- ^ Strict ordering @(<#)@
  | SizeLe  -- ^ Non-strict ordering @(<=#)@
  deriving (Eq, Ord, Show)

-- | All wired-in 'TyCon's for @-XSizedTypes@.
sizeWiredInTyCons :: [TyCon]
sizeWiredInTyCons =
  [ sizeTyCon
  , extSizeTyCon
  , finTyCon
  , inftyTyCon
  , size0TyCon
  , sizeUpTyCon
  , sizeMaxTyCon
  , sizeLtTyCon
  , sizeLeTyCon
  , sizeSubTyCon
  , delayedTyCon
  ]

-- | User-facing wired-in 'Id's owned by @GHC.Internal.Size@.
sizeUserWiredInIds :: [Id]
sizeUserWiredInIds =
  [ coerceSizePrimId
  , coerceSizeId
  , delayPrimId
  , delayId
  , forcePrimId
  , forceId
  , closeCoPrimId
  , closeCoId
  ]

-- | Unexposed compiler-internal zero-bit evidence 'Id's.
sizeEvidenceWiredInIds :: [Id]
sizeEvidenceWiredInIds =
  [ sizeTokenId
  , sizeReflLeId
  , sizeZeroLeId
  , sizeUpLtId
  , sizeTransLeId
  , sizeTransLtId
  , sizeTransLtLeId
  , sizeTransLeLtId
  , sizeLtToLeId
  , sizeUpMonoLeId
  , sizeUpMonoLtId
  , sizeLtUpId
  , sizeUpLeId
  , sizeMaxLId
  , sizeMaxRId
  , sizeMaxLubLeId
  , sizeMaxLubLtId
  , sizeSubReflId
  , sizeSubTransId
  , sizeSubFunId
  , sizeSubDelayId
  , sizeSubCovId
  , sizeSubContraId
  , sizeFinInfId
  , sizeLeInfId
  , sizeExtZeroLeId
  , sizeFinMonoLeId
  , sizeFinUnpackLeId
  , sizeFinLtId
  , sizeFinUnpackLtId
  , sizeExtLtToLeId
  , sizeExtUpLeId
  , sizeExtLtToUpLeId
  , sizeExtMaxLubLeId
  ]

-- | All wired-in 'Id's for @-XSizedTypes@.
sizeWiredInIds :: [Id]
sizeWiredInIds = sizeUserWiredInIds ++ sizeEvidenceWiredInIds

-- | The unboxed zero-bit constraint kind @CONSTRAINT ZeroBitRep@.
zeroBitConstraintKind :: Kind
zeroBitConstraintKind = mkTyConApp cONSTRAINTTyCon [zeroBitRepTy]

-- ---------------------------------------------------------------------------
-- Type constructors
-- ---------------------------------------------------------------------------

sizeTyConName, extSizeTyConName, finTyConName, inftyTyConName,
  size0TyConName, sizeUpTyConName, sizeMaxTyConName,
  sizeLtTyConName, sizeLeTyConName, sizeSubTyConName,
  delayedTyConName, mkDelayedDataConName :: Name
sizeTyConName        = mkWiredInTyConName UserSyntax gHC_INTERNAL_SIZE (fsLit "Size")      sizeTyConKey        sizeTyCon
extSizeTyConName     = mkWiredInTyConName UserSyntax gHC_INTERNAL_SIZE (fsLit "ExtSize")   extSizeTyConKey     extSizeTyCon
finTyConName         = mkWiredInTyConName UserSyntax gHC_INTERNAL_SIZE (fsLit "Fin")       finTyConKey         finTyCon
inftyTyConName       = mkWiredInTyConName UserSyntax gHC_INTERNAL_SIZE (fsLit "Infty")     inftyTyConKey       inftyTyCon
size0TyConName       = mkWiredInTyConName UserSyntax gHC_INTERNAL_SIZE (fsLit "Size0")     size0TyConKey       size0TyCon
sizeUpTyConName      = mkWiredInTyConName UserSyntax gHC_INTERNAL_SIZE (fsLit "SizeUp")    sizeUpTyConKey      sizeUpTyCon
sizeMaxTyConName     = mkWiredInTyConName UserSyntax gHC_INTERNAL_SIZE (fsLit "SizeMax")   sizeMaxTyConKey     sizeMaxTyCon
sizeLtTyConName      = mkWiredInTyConName UserSyntax gHC_INTERNAL_SIZE (fsLit "<#")        sizeLtTyConKey      sizeLtTyCon
sizeLeTyConName      = mkWiredInTyConName UserSyntax gHC_INTERNAL_SIZE (fsLit "<=#")       sizeLeTyConKey      sizeLeTyCon
sizeSubTyConName     = mkWiredInTyConName UserSyntax gHC_INTERNAL_SIZE (fsLit "SizeSub#")  sizeSubTyConKey     sizeSubTyCon
delayedTyConName     = mkWiredInTyConName UserSyntax gHC_INTERNAL_SIZE (fsLit "Delayed")   delayedTyConKey     delayedTyCon
mkDelayedDataConName = mkWiredInDataConName UserSyntax gHC_INTERNAL_SIZE (fsLit "MkDelayed") mkDelayedDataConKey mkDelayedDataCon

sizeTyCon :: TyCon
sizeTyCon = mkPrimTyCon sizeTyConName [] liftedTypeKind []

sizeTy :: Type
sizeTy = mkTyConTy sizeTyCon

extSizeTyCon :: TyCon
extSizeTyCon = mkPrimTyCon extSizeTyConName [] liftedTypeKind []

extSizeTy :: Type
extSizeTy = mkTyConTy extSizeTyCon

finTyCon :: TyCon
finTyCon = mkPrimTyCon finTyConName binders extSizeTy [Nominal]
  where
    binders = mkAnonTyConBinders (mkTemplateTyVars [sizeTy])

mkFinTy :: Type -> Type
mkFinTy s = mkTyConApp finTyCon [s]

inftyTyCon :: TyCon
inftyTyCon = mkPrimTyCon inftyTyConName [] extSizeTy []

inftyTy :: Type
inftyTy = mkTyConTy inftyTyCon

size0TyCon :: TyCon
size0TyCon = mkPrimTyCon size0TyConName [] sizeTy []

size0Ty :: Type
size0Ty = mkTyConTy size0TyCon

sizeUpTyCon :: TyCon
sizeUpTyCon = mkPrimTyCon sizeUpTyConName binders sizeTy [Nominal]
  where
    binders = mkAnonTyConBinders (mkTemplateTyVars [sizeTy])

mkSizeUpTy :: Type -> Type
mkSizeUpTy s = mkTyConApp sizeUpTyCon [s]

sizeMaxTyCon :: TyCon
sizeMaxTyCon =
  mkFamilyTyCon sizeMaxTyConName kind binders 0 sizeTy Nothing
    (ClosedTypeFamilyTyCon CTF_Abstract) Nothing NotInjective
  where
    binders = mkAnonTyConBinders (mkTemplateTyVars [sizeTy, sizeTy])
    kind    = mkTyConKindWithMatchability unmatchableDataConTy binders sizeTy

mkSizeMaxTy :: Type -> Type -> Type
mkSizeMaxTy a b = mkTyConApp sizeMaxTyCon [a, b]

sizeLtTyCon :: TyCon
sizeLtTyCon = mkPrimTyCon sizeLtTyConName binders zeroBitConstraintKind [Nominal, Nominal, Nominal]
  where
    -- Kind: forall {k :: Type}. Size -> k -> CONSTRAINT ZeroBitRep
    binders = mkTemplateTyConBinders [liftedTypeKind] (\[k] -> [sizeTy, k])

mkSizeLtPred :: Kind -> Type -> Type -> PredType
mkSizeLtPred k a b = mkTyConApp sizeLtTyCon [k, a, b]

sizeLeTyCon :: TyCon
sizeLeTyCon = mkPrimTyCon sizeLeTyConName binders zeroBitConstraintKind [Nominal, Nominal, Nominal]
  where
    -- Kind: forall {k :: Type}. k -> k -> CONSTRAINT ZeroBitRep
    binders = mkTemplateTyConBinders [liftedTypeKind] (\[k] -> [k, k])

mkSizeLePred :: Kind -> Type -> Type -> PredType
mkSizeLePred k a b = mkTyConApp sizeLeTyCon [k, a, b]

sizeSubTyCon :: TyCon
sizeSubTyCon = mkPrimTyCon sizeSubTyConName binders zeroBitConstraintKind [Nominal, Nominal, Nominal]
  where
    -- Kind: forall {r :: RuntimeRep}. TYPE r -> TYPE r -> CONSTRAINT ZeroBitRep
    binders = mkTemplateTyConBinders [runtimeRepTy] (\[r] -> [mkTYPEapp r, mkTYPEapp r])

mkSizeSubPred :: Type -> Type -> Type -> PredType
mkSizeSubPred r a b = mkTyConApp sizeSubTyCon [r, a, b]

sizeFunKind :: Kind
sizeFunKind = mkVisFunTyManyU sizeTy liftedTypeKind

extSizeFunKind :: Kind
extSizeFunKind = mkVisFunTyManyU extSizeTy liftedTypeKind

delayedTyCon :: TyCon
delayedTyCon =
  mkAlgTyConWithSizeInfo
    delayedTyConName
    (mkTyConKind bndrs liftedTypeKind)
    bndrs
    0
    liftedTypeKind
    [Nominal, Nominal, Nominal]
    Nothing
    []
    (mkDataTyConRhs [mkDelayedDataCon])
    (VanillaAlgTyCon (mkPrelTyConRepName delayedTyConName))
    False
    CoinductiveData
    [SizeIrrelevant, SizeContravariant, SizeIrrelevant]
  where
    bndrs = mkTemplateTyConBinders [liftedTypeKind] (\[k] -> [k, sizeFunKind])

mkDelayedDataCon :: DataCon
mkDelayedDataCon =
  pcDataCon mkDelayedDataConName tvs [anyTypeOfKind liftedTypeKind] delayedTyCon
  where
    tvs = mkTemplateKiTyVar liftedTypeKind (\k -> [k, sizeFunKind])

mkDelayedTy :: Kind -> Type -> Type -> Type
mkDelayedTy k s f = mkTyConApp delayedTyCon [k, s, f]

-- ---------------------------------------------------------------------------
-- User-facing Ids (GHC.Internal.Size)
-- ---------------------------------------------------------------------------

coerceSizePrimName, coerceSizeName,
  delayPrimName, delayName,
  forcePrimName, forceName,
  closeCoPrimName, closeCoName :: Name
coerceSizePrimName = mkWiredInIdName gHC_INTERNAL_SIZE (fsLit "coerceSize#") coerceSizePrimIdKey coerceSizePrimId
coerceSizeName     = mkWiredInIdName gHC_INTERNAL_SIZE (fsLit "coerceSize")  coerceSizeIdKey     coerceSizeId
delayPrimName      = mkWiredInIdName gHC_INTERNAL_SIZE (fsLit "delay#")      delayPrimIdKey      delayPrimId
delayName          = mkWiredInIdName gHC_INTERNAL_SIZE (fsLit "delay")       delayIdKey          delayId
forcePrimName      = mkWiredInIdName gHC_INTERNAL_SIZE (fsLit "force#")      forcePrimIdKey      forcePrimId
forceName          = mkWiredInIdName gHC_INTERNAL_SIZE (fsLit "force")       forceIdKey          forceId
closeCoPrimName    = mkWiredInIdName gHC_INTERNAL_SIZE (fsLit "closeCo#")    closeCoPrimIdKey    closeCoPrimId
closeCoName        = mkWiredInIdName gHC_INTERNAL_SIZE (fsLit "closeCo")     closeCoIdKey        closeCoId

mkSizeId :: Name -> Type -> IdInfo -> Id
mkSizeId = mkVanillaGlobalWithInfo

coerceSizePrimId :: Id
coerceSizePrimId = pcRepPolyId coerceSizePrimName ty concs info
  where
    bndrs@[rv, av, bv] = mkTemplateKiTyVar runtimeRepTy (\r -> [mkTYPEapp r, mkTYPEapp r])
    [r, a, b] = mkTyVarTys bndrs
    ty = mkInvisForAllTys
           [ (unmatchableDataConTy, Bndr rv InferredSpec)
           , (unmatchableDataConTy, Bndr av SpecifiedSpec)
           , (unmatchableDataConTy, Bndr bv SpecifiedSpec)
           ] $
         mkInvisFunTy (mkSizeSubPred r a b) $
         mkVisFunTyManyU a b
    concs = mkRepPolyIdConcreteTyVars [((a, mkArgPos 1 Top), rv)]
    info  = noCafIdInfo `setArityInfo` 2

coerceSizeId :: Id
coerceSizeId = pcRepPolyId coerceSizeName ty concs info
  where
    bndrs@[rv, av, bv] = mkTemplateKiTyVar runtimeRepTy (\r -> [mkTYPEapp r, mkTYPEapp r])
    [r, a, b] = mkTyVarTys bndrs
    sub_ty = mkSizeSubPred r a b
    ty = mkInvisForAllTys
           [ (unmatchableDataConTy, Bndr rv InferredSpec)
           , (unmatchableDataConTy, Bndr av SpecifiedSpec)
           , (unmatchableDataConTy, Bndr bv SpecifiedSpec)
           ] $
         mkInvisFunTy sub_ty $
         mkVisFunTyManyU a b
    [ev, x] = mkTemplateLocals [sub_ty, a]
    rhs = mkLams [rv, av, bv, ev, x] $
            Var coerceSizePrimId `mkTyApps` [r, a, b] `App` Var ev `App` Var x
    concs = mkRepPolyIdConcreteTyVars [((a, mkArgPos 1 Top), rv)]
    info  = noCafIdInfo `setInlinePragInfo` alwaysInlinePragma
                        `setUnfoldingInfo`  mkCompulsoryUnfolding rhs
                        `setArityInfo`      2

delayPrimId :: Id
delayPrimId = mkSizeId delayPrimName ty info
  where
    [kv, iv, fv, jv] = mkTemplateKiTyVar liftedTypeKind (\k -> [k, sizeFunKind, sizeTy])
    [k, i, f, j]     = mkTyVarTys [kv, iv, fv, jv]
    arg_ty = mkSpecForAllTy unmatchableDataConTy jv $
               mkInvisFunTy (mkSizeLtPred k j i) (mkAppTy f j)
    ty = mkInvisForAllTys
           [ (unmatchableDataConTy, Bndr kv InferredSpec)
           , (unmatchableDataConTy, Bndr iv SpecifiedSpec)
           , (unmatchableDataConTy, Bndr fv SpecifiedSpec)
           ] $
           mkVisFunTyManyU arg_ty (mkDelayedTy k i f)
    -- Keep nopSig (lazy, opaque) so demand analysis never forces the delayed tail.
    info = noCafIdInfo `setArityInfo` 1

delayId :: Id
delayId = mkSizeId delayName ty info
  where
    [kv, iv, fv, jv] = mkTemplateKiTyVar liftedTypeKind (\k -> [k, sizeFunKind, sizeTy])
    [k, i, f, j]     = mkTyVarTys [kv, iv, fv, jv]
    arg_ty = mkSpecForAllTy unmatchableDataConTy jv $
               mkInvisFunTy (mkSizeLtPred k j i) (mkAppTy f j)
    ty = mkInvisForAllTys
           [ (unmatchableDataConTy, Bndr kv InferredSpec)
           , (unmatchableDataConTy, Bndr iv SpecifiedSpec)
           , (unmatchableDataConTy, Bndr fv SpecifiedSpec)
           ] $
           mkVisFunTyManyU arg_ty (mkDelayedTy k i f)
    [g] = mkTemplateLocals [arg_ty]
    rhs = mkLams [kv, iv, fv, g] $
            Var delayPrimId `mkTyApps` [k, i, f] `App` Var g
    info = noCafIdInfo `setInlinePragInfo` alwaysInlinePragma
                       `setUnfoldingInfo`  mkCompulsoryUnfolding rhs
                       `setArityInfo`      1

forcePrimId :: Id
forcePrimId = mkSizeId forcePrimName ty info
  where
    [kv, iv, jv, fv] = mkTemplateKiTyVar liftedTypeKind (\k -> [k, sizeTy, sizeFunKind])
    [k, i, j, f]     = mkTyVarTys [kv, iv, jv, fv]
    ty = mkInvisForAllTys
           [ (unmatchableDataConTy, Bndr kv InferredSpec)
           , (unmatchableDataConTy, Bndr iv SpecifiedSpec)
           , (unmatchableDataConTy, Bndr jv SpecifiedSpec)
           , (unmatchableDataConTy, Bndr fv SpecifiedSpec)
           ] $
         mkInvisFunTy (mkSizeLtPred k j i) $
         mkVisFunTyManyU (mkDelayedTy k i f) (mkAppTy f j)
    info = noCafIdInfo `setArityInfo` 2

forceId :: Id
forceId = mkSizeId forceName ty info
  where
    [kv, iv, jv, fv] = mkTemplateKiTyVar liftedTypeKind (\k -> [k, sizeTy, sizeFunKind])
    [k, i, j, f]     = mkTyVarTys [kv, iv, jv, fv]
    lt_ty  = mkSizeLtPred k j i
    del_ty = mkDelayedTy k i f
    ty = mkInvisForAllTys
           [ (unmatchableDataConTy, Bndr kv InferredSpec)
           , (unmatchableDataConTy, Bndr iv SpecifiedSpec)
           , (unmatchableDataConTy, Bndr jv SpecifiedSpec)
           , (unmatchableDataConTy, Bndr fv SpecifiedSpec)
           ] $
         mkInvisFunTy lt_ty $
         mkVisFunTyManyU del_ty (mkAppTy f j)
    [ev, d] = mkTemplateLocals [lt_ty, del_ty]
    rhs = mkLams [kv, iv, jv, fv, ev, d] $
            Var forcePrimId `mkTyApps` [k, i, j, f] `App` Var ev `App` Var d
    info = noCafIdInfo `setInlinePragInfo` alwaysInlinePragma
                       `setUnfoldingInfo`  mkCompulsoryUnfolding rhs
                       `setArityInfo`      2

closeCoPrimId :: Id
closeCoPrimId = mkSizeId closeCoPrimName ty info
  where
    [cv, iv] = mkTemplateTyVars [extSizeFunKind, sizeTy]
    [c, i]   = mkTyVarTys [cv, iv]
    arg_ty   = mkSpecForAllTy unmatchableDataConTy iv (mkAppTy c (mkFinTy i))
    ty       = mkSpecForAllTy unmatchableDataConTy cv (mkVisFunTyManyU arg_ty (mkAppTy c inftyTy))
    info     = noCafIdInfo `setArityInfo` 1

closeCoId :: Id
closeCoId = mkSizeId closeCoName ty info
  where
    [cv, iv] = mkTemplateTyVars [extSizeFunKind, sizeTy]
    [c, i]   = mkTyVarTys [cv, iv]
    arg_ty   = mkSpecForAllTy unmatchableDataConTy iv (mkAppTy c (mkFinTy i))
    ty       = mkSpecForAllTy unmatchableDataConTy cv (mkVisFunTyManyU arg_ty (mkAppTy c inftyTy))
    [f]      = mkTemplateLocals [arg_ty]
    rhs      = mkLams [cv, f] $ Var closeCoPrimId `mkTyApps` [c] `App` Var f
    info     = noCafIdInfo `setInlinePragInfo` alwaysInlinePragma
                           `setUnfoldingInfo`  mkCompulsoryUnfolding rhs
                           `setArityInfo`      1

-- ---------------------------------------------------------------------------
-- Unexposed internal zero-bit evidence Ids (GHC.Prim, not in ghcPrimExports)
-- ---------------------------------------------------------------------------

mkEvId :: FastString -> Unique -> Arity -> Type -> Id
mkEvId fs uniq arity ty =
  let id_val = mkSizeId nm ty info
      nm     = mkWiredInIdName gHC_PRIM fs uniq id_val
      info   = noCafIdInfo `setArityInfo` arity
                           `setUnfoldingInfo` evaldUnfolding
  in id_val

sizeTokenName :: Name
sizeTokenName = mkWiredInIdName gHC_PRIM (fsLit "sizeToken#") sizeTokenIdKey sizeTokenId

-- | Zero-bit placeholder used after STG lowering of size evidence.
sizeTokenId :: Id
sizeTokenId = mkSizeId sizeTokenName (mkSizeLePred sizeTy size0Ty size0Ty)
                (noCafIdInfo `setUnfoldingInfo` evaldUnfolding)

sizeReflLeId, sizeZeroLeId, sizeUpLtId,
  sizeTransLeId, sizeTransLtId, sizeTransLtLeId, sizeTransLeLtId,
  sizeLtToLeId, sizeUpMonoLeId, sizeUpMonoLtId,
  sizeLtUpId, sizeUpLeId,
  sizeMaxLId, sizeMaxRId, sizeMaxLubLeId, sizeMaxLubLtId,
  sizeSubReflId, sizeSubTransId, sizeSubFunId, sizeSubDelayId,
  sizeSubCovId, sizeSubContraId,
  sizeFinInfId, sizeLeInfId, sizeExtZeroLeId,
  sizeFinMonoLeId, sizeFinUnpackLeId, sizeFinLtId, sizeFinUnpackLtId,
  sizeExtLtToLeId, sizeExtUpLeId, sizeExtLtToUpLeId, sizeExtMaxLubLeId :: Id

sizeReflLeId = mkEvId (fsLit "sizeReflLe#") sizeReflLeIdKey 0 $
  let [kv, iv] = mkTemplateKiTyVar liftedTypeKind (\k -> [k])
      [k, i]   = mkTyVarTys [kv, iv]
  in mkInvisForAllTys
       [ (unmatchableDataConTy, Bndr kv InferredSpec)
       , (unmatchableDataConTy, Bndr iv SpecifiedSpec)
       ] $
     mkSizeLePred k i i

sizeZeroLeId = mkEvId (fsLit "sizeZeroLe#") sizeZeroLeIdKey 0 $
  let [iv] = mkTemplateTyVars [sizeTy]
      i    = mkTyVarTy iv
  in mkSpecForAllTy unmatchableDataConTy iv (mkSizeLePred sizeTy size0Ty i)

sizeUpLtId = mkEvId (fsLit "sizeUpLt#") sizeUpLtIdKey 0 $
  let [iv] = mkTemplateTyVars [sizeTy]
      i    = mkTyVarTy iv
  in mkSpecForAllTy unmatchableDataConTy iv (mkSizeLtPred sizeTy i (mkSizeUpTy i))

sizeTransLeId = mkEvId (fsLit "sizeTransLe#") sizeTransLeIdKey 2 $
  let [kv, iv, jv, mv] = mkTemplateKiTyVar liftedTypeKind (\k -> [k, k, k])
      [k, i, j, m]     = mkTyVarTys [kv, iv, jv, mv]
  in mkInvisForAllTys
       [ (unmatchableDataConTy, Bndr kv InferredSpec)
       , (unmatchableDataConTy, Bndr iv SpecifiedSpec)
       , (unmatchableDataConTy, Bndr jv SpecifiedSpec)
       , (unmatchableDataConTy, Bndr mv SpecifiedSpec)
       ] $
     mkInvisFunTy (mkSizeLePred k i j) $
     mkInvisFunTy (mkSizeLePred k j m) $
     mkSizeLePred k i m

sizeTransLtId = mkEvId (fsLit "sizeTransLt#") sizeTransLtIdKey 2 $
  let [kv, iv, jv, mv] = mkTemplateKiTyVar liftedTypeKind (\k -> [sizeTy, sizeTy, k])
      [k, i, j, m]     = mkTyVarTys [kv, iv, jv, mv]
  in mkInvisForAllTys
       [ (unmatchableDataConTy, Bndr kv InferredSpec)
       , (unmatchableDataConTy, Bndr iv SpecifiedSpec)
       , (unmatchableDataConTy, Bndr jv SpecifiedSpec)
       , (unmatchableDataConTy, Bndr mv SpecifiedSpec)
       ] $
     mkInvisFunTy (mkSizeLtPred sizeTy i j) $
     mkInvisFunTy (mkSizeLtPred k j m) $
     mkSizeLtPred k i m

sizeTransLtLeId = mkEvId (fsLit "sizeTransLtLe#") sizeTransLtLeIdKey 2 $
  let [kv, iv, jv, mv] = mkTemplateKiTyVar liftedTypeKind (\k -> [sizeTy, k, k])
      [k, i, j, m]     = mkTyVarTys [kv, iv, jv, mv]
  in mkInvisForAllTys
       [ (unmatchableDataConTy, Bndr kv InferredSpec)
       , (unmatchableDataConTy, Bndr iv SpecifiedSpec)
       , (unmatchableDataConTy, Bndr jv SpecifiedSpec)
       , (unmatchableDataConTy, Bndr mv SpecifiedSpec)
       ] $
     mkInvisFunTy (mkSizeLtPred k i j) $
     mkInvisFunTy (mkSizeLePred k j m) $
     mkSizeLtPred k i m

sizeTransLeLtId = mkEvId (fsLit "sizeTransLeLt#") sizeTransLeLtIdKey 2 $
  let [kv, iv, jv, mv] = mkTemplateKiTyVar liftedTypeKind (\k -> [sizeTy, sizeTy, k])
      [k, i, j, m]     = mkTyVarTys [kv, iv, jv, mv]
  in mkInvisForAllTys
       [ (unmatchableDataConTy, Bndr kv InferredSpec)
       , (unmatchableDataConTy, Bndr iv SpecifiedSpec)
       , (unmatchableDataConTy, Bndr jv SpecifiedSpec)
       , (unmatchableDataConTy, Bndr mv SpecifiedSpec)
       ] $
     mkInvisFunTy (mkSizeLePred sizeTy i j) $
     mkInvisFunTy (mkSizeLtPred k j m) $
     mkSizeLtPred k i m

sizeLtToLeId = mkEvId (fsLit "sizeLtToLe#") sizeLtToLeIdKey 1 $
  let [iv, jv] = mkTemplateTyVars [sizeTy, sizeTy]
      [i, j]   = mkTyVarTys [iv, jv]
  in mkSpecForAllTys [(unmatchableDataConTy, iv), (unmatchableDataConTy, jv)] $
     mkInvisFunTy (mkSizeLtPred sizeTy i j) (mkSizeLePred sizeTy i j)

sizeUpMonoLeId = mkEvId (fsLit "sizeUpMonoLe#") sizeUpMonoLeIdKey 1 $
  let [iv, jv] = mkTemplateTyVars [sizeTy, sizeTy]
      [i, j]   = mkTyVarTys [iv, jv]
  in mkSpecForAllTys [(unmatchableDataConTy, iv), (unmatchableDataConTy, jv)] $
     mkInvisFunTy (mkSizeLePred sizeTy i j) (mkSizeLePred sizeTy (mkSizeUpTy i) (mkSizeUpTy j))

sizeUpMonoLtId = mkEvId (fsLit "sizeUpMonoLt#") sizeUpMonoLtIdKey 1 $
  let [iv, jv] = mkTemplateTyVars [sizeTy, sizeTy]
      [i, j]   = mkTyVarTys [iv, jv]
  in mkSpecForAllTys [(unmatchableDataConTy, iv), (unmatchableDataConTy, jv)] $
     mkInvisFunTy (mkSizeLtPred sizeTy i j) (mkSizeLtPred sizeTy (mkSizeUpTy i) (mkSizeUpTy j))

sizeLtUpId = mkEvId (fsLit "sizeLtUp#") sizeLtUpIdKey 1 $
  let [iv, jv] = mkTemplateTyVars [sizeTy, sizeTy]
      [i, j]   = mkTyVarTys [iv, jv]
  in mkSpecForAllTys [(unmatchableDataConTy, iv), (unmatchableDataConTy, jv)] $
     mkInvisFunTy (mkSizeLtPred sizeTy i (mkSizeUpTy j)) (mkSizeLePred sizeTy i j)

sizeUpLeId = mkEvId (fsLit "sizeUpLe#") sizeUpLeIdKey 1 $
  let [iv, jv] = mkTemplateTyVars [sizeTy, sizeTy]
      [i, j]   = mkTyVarTys [iv, jv]
  in mkSpecForAllTys [(unmatchableDataConTy, iv), (unmatchableDataConTy, jv)] $
     mkInvisFunTy (mkSizeLePred sizeTy (mkSizeUpTy i) j) (mkSizeLtPred sizeTy i j)

sizeMaxLId = mkEvId (fsLit "sizeMaxL#") sizeMaxLIdKey 0 $
  let [iv, jv] = mkTemplateTyVars [sizeTy, sizeTy]
      [i, j]   = mkTyVarTys [iv, jv]
  in mkSpecForAllTys [(unmatchableDataConTy, iv), (unmatchableDataConTy, jv)] $
     mkSizeLePred sizeTy i (mkSizeMaxTy i j)

sizeMaxRId = mkEvId (fsLit "sizeMaxR#") sizeMaxRIdKey 0 $
  let [iv, jv] = mkTemplateTyVars [sizeTy, sizeTy]
      [i, j]   = mkTyVarTys [iv, jv]
  in mkSpecForAllTys [(unmatchableDataConTy, iv), (unmatchableDataConTy, jv)] $
     mkSizeLePred sizeTy j (mkSizeMaxTy i j)

sizeMaxLubLeId = mkEvId (fsLit "sizeMaxLubLe#") sizeMaxLubLeIdKey 2 $
  let [iv, jv, kv] = mkTemplateTyVars [sizeTy, sizeTy, sizeTy]
      [i, j, k]    = mkTyVarTys [iv, jv, kv]
  in mkSpecForAllTys [(unmatchableDataConTy, tv) | tv <- [iv, jv, kv]] $
     mkInvisFunTy (mkSizeLePred sizeTy i k) $
     mkInvisFunTy (mkSizeLePred sizeTy j k) $
     mkSizeLePred sizeTy (mkSizeMaxTy i j) k

sizeMaxLubLtId = mkEvId (fsLit "sizeMaxLubLt#") sizeMaxLubLtIdKey 2 $
  let [kv, iv, jv, mv] = mkTemplateKiTyVar liftedTypeKind (\k -> [sizeTy, sizeTy, k])
      [k, i, j, m]     = mkTyVarTys [kv, iv, jv, mv]
  in mkInvisForAllTys
       [ (unmatchableDataConTy, Bndr kv InferredSpec)
       , (unmatchableDataConTy, Bndr iv SpecifiedSpec)
       , (unmatchableDataConTy, Bndr jv SpecifiedSpec)
       , (unmatchableDataConTy, Bndr mv SpecifiedSpec)
       ] $
     mkInvisFunTy (mkSizeLtPred k i m) $
     mkInvisFunTy (mkSizeLtPred k j m) $
     mkSizeLtPred k (mkSizeMaxTy i j) m

sizeSubReflId = mkEvId (fsLit "sizeSubRefl#") sizeSubReflIdKey 0 $
  let [rv, av] = mkTemplateKiTyVar runtimeRepTy (\r -> [mkTYPEapp r])
      [r, a]   = mkTyVarTys [rv, av]
  in mkInvisForAllTys
       [ (unmatchableDataConTy, Bndr rv InferredSpec)
       , (unmatchableDataConTy, Bndr av SpecifiedSpec)
       ] $
     mkSizeSubPred r a a

sizeSubTransId = mkEvId (fsLit "sizeSubTrans#") sizeSubTransIdKey 2 $
  let [rv, av, bv, cv] = mkTemplateKiTyVar runtimeRepTy (\r -> [mkTYPEapp r, mkTYPEapp r, mkTYPEapp r])
      [r, a, b, c]     = mkTyVarTys [rv, av, bv, cv]
  in mkInvisForAllTys
       [ (unmatchableDataConTy, Bndr rv InferredSpec)
       , (unmatchableDataConTy, Bndr av SpecifiedSpec)
       , (unmatchableDataConTy, Bndr bv SpecifiedSpec)
       , (unmatchableDataConTy, Bndr cv SpecifiedSpec)
       ] $
     mkInvisFunTy (mkSizeSubPred r a b) $
     mkInvisFunTy (mkSizeSubPred r b c) $
     mkSizeSubPred r a c

sizeSubFunId = mkEvId (fsLit "sizeSubFun#") sizeSubFunIdKey 2 $
  let [rv1, rv2, mv, a1v, a2v, b1v, b2v] =
        mkTemplateKiTyVars [runtimeRepTy, runtimeRepTy, multiplicityTy] $
          \[r1, r2, _m] -> [mkTYPEapp r1, mkTYPEapp r1, mkTYPEapp r2, mkTYPEapp r2]
      [r1, r2, m, a1, a2, b1, b2] = mkTyVarTys [rv1, rv2, mv, a1v, a2v, b1v, b2v]
      fun1 = mkVisFunTy unmatchableDataConTy m a1 b1
      fun2 = mkVisFunTy unmatchableDataConTy m a2 b2
  in mkInvisForAllTys
       [ (unmatchableDataConTy, Bndr rv1 InferredSpec)
       , (unmatchableDataConTy, Bndr rv2 InferredSpec)
       , (unmatchableDataConTy, Bndr mv  InferredSpec)
       , (unmatchableDataConTy, Bndr a1v SpecifiedSpec)
       , (unmatchableDataConTy, Bndr a2v SpecifiedSpec)
       , (unmatchableDataConTy, Bndr b1v SpecifiedSpec)
       , (unmatchableDataConTy, Bndr b2v SpecifiedSpec)
       ] $
     mkInvisFunTy (mkSizeSubPred r1 a2 a1) $
     mkInvisFunTy (mkSizeSubPred r2 b1 b2) $
     mkSizeSubPred liftedRepTy fun1 fun2

sizeSubDelayId = mkEvId (fsLit "sizeSubDelay#") sizeSubDelayIdKey 2 $
  let [kv, iv, jv, fv, gv, mv] =
        mkTemplateKiTyVar liftedTypeKind (\k -> [k, k, sizeFunKind, sizeFunKind, sizeTy])
      [k, i, j, f, g, m] = mkTyVarTys [kv, iv, jv, fv, gv, mv]
      pointwise = mkSpecForAllTy unmatchableDataConTy mv $
                    mkInvisFunTy (mkSizeLtPred k m j) $
                      mkSizeSubPred liftedRepTy (mkAppTy f m) (mkAppTy g m)
  in mkInvisForAllTys
       [ (unmatchableDataConTy, Bndr kv InferredSpec)
       , (unmatchableDataConTy, Bndr iv SpecifiedSpec)
       , (unmatchableDataConTy, Bndr jv SpecifiedSpec)
       , (unmatchableDataConTy, Bndr fv SpecifiedSpec)
       , (unmatchableDataConTy, Bndr gv SpecifiedSpec)
       ] $
     mkInvisFunTy (mkSizeLePred k j i) $
     mkInvisFunTy pointwise $
     mkSizeSubPred liftedRepTy (mkDelayedTy k i f) (mkDelayedTy k j g)

sizeSubCovId = mkEvId (fsLit "sizeSubCov#") sizeSubCovIdKey 1 $
  let [rv, kv, av, bv, iv, jv] =
        mkTemplateKiTyVars [runtimeRepTy, liftedTypeKind] $
          \[r, k] -> [mkTYPEapp r, mkTYPEapp r, k, k]
      [r, k, a, b, i, j] = mkTyVarTys [rv, kv, av, bv, iv, jv]
  in mkInvisForAllTys
       [ (unmatchableDataConTy, Bndr rv InferredSpec)
       , (unmatchableDataConTy, Bndr kv InferredSpec)
       , (unmatchableDataConTy, Bndr av SpecifiedSpec)
       , (unmatchableDataConTy, Bndr bv SpecifiedSpec)
       , (unmatchableDataConTy, Bndr iv SpecifiedSpec)
       , (unmatchableDataConTy, Bndr jv SpecifiedSpec)
       ] $
     mkInvisFunTy (mkSizeLePred k i j) $
     mkSizeSubPred r a b

sizeSubContraId = mkEvId (fsLit "sizeSubContra#") sizeSubContraIdKey 1 $
  let [rv, kv, av, bv, iv, jv] =
        mkTemplateKiTyVars [runtimeRepTy, liftedTypeKind] $
          \[r, k] -> [mkTYPEapp r, mkTYPEapp r, k, k]
      [r, k, a, b, i, j] = mkTyVarTys [rv, kv, av, bv, iv, jv]
  in mkInvisForAllTys
       [ (unmatchableDataConTy, Bndr rv InferredSpec)
       , (unmatchableDataConTy, Bndr kv InferredSpec)
       , (unmatchableDataConTy, Bndr av SpecifiedSpec)
       , (unmatchableDataConTy, Bndr bv SpecifiedSpec)
       , (unmatchableDataConTy, Bndr iv SpecifiedSpec)
       , (unmatchableDataConTy, Bndr jv SpecifiedSpec)
       ] $
     mkInvisFunTy (mkSizeLePred k j i) $
     mkSizeSubPred r a b

sizeFinInfId = mkEvId (fsLit "sizeFinInf#") sizeFinInfIdKey 0 $
  let [iv] = mkTemplateTyVars [sizeTy]
      i    = mkTyVarTy iv
  in mkSpecForAllTy unmatchableDataConTy iv (mkSizeLtPred extSizeTy i inftyTy)

sizeLeInfId = mkEvId (fsLit "sizeLeInf#") sizeLeInfIdKey 0 $
  let [sv] = mkTemplateTyVars [extSizeTy]
      s    = mkTyVarTy sv
  in mkSpecForAllTy unmatchableDataConTy sv (mkSizeLePred extSizeTy s inftyTy)

sizeExtZeroLeId = mkEvId (fsLit "sizeExtZeroLe#") sizeExtZeroLeIdKey 0 $
  let [sv] = mkTemplateTyVars [extSizeTy]
      s    = mkTyVarTy sv
  in mkSpecForAllTy unmatchableDataConTy sv (mkSizeLePred extSizeTy (mkFinTy size0Ty) s)

sizeFinMonoLeId = mkEvId (fsLit "sizeFinMonoLe#") sizeFinMonoLeIdKey 1 $
  let [iv, jv] = mkTemplateTyVars [sizeTy, sizeTy]
      [i, j]   = mkTyVarTys [iv, jv]
  in mkSpecForAllTys [(unmatchableDataConTy, iv), (unmatchableDataConTy, jv)] $
     mkInvisFunTy (mkSizeLePred sizeTy i j) (mkSizeLePred extSizeTy (mkFinTy i) (mkFinTy j))

sizeFinUnpackLeId = mkEvId (fsLit "sizeFinUnpackLe#") sizeFinUnpackLeIdKey 1 $
  let [iv, jv] = mkTemplateTyVars [sizeTy, sizeTy]
      [i, j]   = mkTyVarTys [iv, jv]
  in mkSpecForAllTys [(unmatchableDataConTy, iv), (unmatchableDataConTy, jv)] $
     mkInvisFunTy (mkSizeLePred extSizeTy (mkFinTy i) (mkFinTy j)) (mkSizeLePred sizeTy i j)

sizeFinLtId = mkEvId (fsLit "sizeFinLt#") sizeFinLtIdKey 1 $
  let [iv, jv] = mkTemplateTyVars [sizeTy, sizeTy]
      [i, j]   = mkTyVarTys [iv, jv]
  in mkSpecForAllTys [(unmatchableDataConTy, iv), (unmatchableDataConTy, jv)] $
     mkInvisFunTy (mkSizeLtPred sizeTy i j) (mkSizeLtPred extSizeTy i (mkFinTy j))

sizeFinUnpackLtId = mkEvId (fsLit "sizeFinUnpackLt#") sizeFinUnpackLtIdKey 1 $
  let [iv, jv] = mkTemplateTyVars [sizeTy, sizeTy]
      [i, j]   = mkTyVarTys [iv, jv]
  in mkSpecForAllTys [(unmatchableDataConTy, iv), (unmatchableDataConTy, jv)] $
     mkInvisFunTy (mkSizeLtPred extSizeTy i (mkFinTy j)) (mkSizeLtPred sizeTy i j)

sizeExtLtToLeId = mkEvId (fsLit "sizeExtLtToLe#") sizeExtLtToLeIdKey 1 $
  let [iv, sv] = mkTemplateTyVars [sizeTy, extSizeTy]
      [i, s]   = mkTyVarTys [iv, sv]
  in mkSpecForAllTys [(unmatchableDataConTy, iv), (unmatchableDataConTy, sv)] $
     mkInvisFunTy (mkSizeLtPred extSizeTy i s) (mkSizeLePred extSizeTy (mkFinTy i) s)

sizeExtUpLeId = mkEvId (fsLit "sizeExtUpLe#") sizeExtUpLeIdKey 1 $
  let [iv, sv] = mkTemplateTyVars [sizeTy, extSizeTy]
      [i, s]   = mkTyVarTys [iv, sv]
  in mkSpecForAllTys [(unmatchableDataConTy, iv), (unmatchableDataConTy, sv)] $
     mkInvisFunTy (mkSizeLePred extSizeTy (mkFinTy (mkSizeUpTy i)) s) (mkSizeLtPred extSizeTy i s)

sizeExtLtToUpLeId = mkEvId (fsLit "sizeExtLtToUpLe#") sizeExtLtToUpLeIdKey 1 $
  let [iv, sv] = mkTemplateTyVars [sizeTy, extSizeTy]
      [i, s]   = mkTyVarTys [iv, sv]
  in mkSpecForAllTys [(unmatchableDataConTy, iv), (unmatchableDataConTy, sv)] $
     mkInvisFunTy (mkSizeLtPred extSizeTy i s) (mkSizeLePred extSizeTy (mkFinTy (mkSizeUpTy i)) s)

sizeExtMaxLubLeId = mkEvId (fsLit "sizeExtMaxLubLe#") sizeExtMaxLubLeIdKey 2 $
  let [iv, jv, sv] = mkTemplateTyVars [sizeTy, sizeTy, extSizeTy]
      [i, j, s]    = mkTyVarTys [iv, jv, sv]
  in mkSpecForAllTys [(unmatchableDataConTy, tv) | tv <- [iv, jv, sv]] $
     mkInvisFunTy (mkSizeLePred extSizeTy (mkFinTy i) s) $
     mkInvisFunTy (mkSizeLePred extSizeTy (mkFinTy j) s) $
     mkSizeLePred extSizeTy (mkFinTy (mkSizeMaxTy i j)) s

-- ---------------------------------------------------------------------------
-- Classification helpers
-- ---------------------------------------------------------------------------

-- | Return 'True' when @k@ is the abstract bounded @Size@ kind.
isSizeKind :: Kind -> Bool
isSizeKind k = case splitTyConApp_maybe (coreFullView k) of
  Just (tc, []) -> tc `hasKey` sizeTyConKey
  _             -> False

-- | Return 'True' when @k@ is the extended @ExtSize@ kind.
isExtSizeKind :: Kind -> Bool
isExtSizeKind k = case splitTyConApp_maybe (coreFullView k) of
  Just (tc, []) -> tc `hasKey` extSizeTyConKey
  _             -> False

-- | Return 'True' when @k@ is either @Size@ or @ExtSize@.
isAnySizeKind :: Kind -> Bool
isAnySizeKind k = isSizeKind k || isExtSizeKind k

-- | Unpack @Fin s@ into @Just s@.
splitFinTy_maybe :: Type -> Maybe Type
splitFinTy_maybe ty = case splitTyConApp_maybe (coreFullView ty) of
  Just (tc, [s]) | tc `hasKey` finTyConKey -> Just s
  _ -> Nothing

-- | Return 'True' when @ty@ is the limit ordinal @Infty@.
isInftyTy :: Type -> Bool
isInftyTy ty = case splitTyConApp_maybe (coreFullView ty) of
  Just (tc, []) -> tc `hasKey` inftyTyConKey
  _             -> False

-- | Return 'True' when @tc@ is one of the wired-in @GHC.Internal.Size@ 'TyCon's.
isSizePrimTyCon :: TyCon -> Bool
isSizePrimTyCon tc = isSizePrimTyConKey (getUnique tc)

-- | Return 'True' when @tc@ is 'delayedTyCon'.
isDelayedTyCon :: TyCon -> Bool
isDelayedTyCon tc = tc `hasKey` delayedTyConKey

-- | Split @(s1 <# s2)@ or @(s1 <=# s2)@, returning the kind argument @k@.
splitSizeOrdPredWithKind_maybe :: Type -> Maybe (SizeOrdRel, Kind, Type, Type)
splitSizeOrdPredWithKind_maybe ty = case splitTyConApp_maybe (coreFullView ty) of
  Just (tc, [k, a, b])
    | tc `hasKey` sizeLtTyConKey -> Just (SizeLt, k, a, b)
    | tc `hasKey` sizeLeTyConKey -> Just (SizeLe, k, a, b)
  _ -> Nothing

-- | Split @(s1 <# s2)@ or @(s1 <=# s2)@.
splitSizeOrdPred_maybe :: Type -> Maybe (SizeOrdRel, Type, Type)
splitSizeOrdPred_maybe ty = case splitSizeOrdPredWithKind_maybe ty of
  Just (rel, _, a, b) -> Just (rel, a, b)
  Nothing             -> Nothing

-- | Split @SizeSub# @r a b@.
splitSizeSubPred_maybe :: Type -> Maybe (Type, Type, Type)
splitSizeSubPred_maybe ty = case splitTyConApp_maybe (coreFullView ty) of
  Just (tc, [r, a, b])
    | tc `hasKey` sizeSubTyConKey -> Just (r, a, b)
  _ -> Nothing

-- | Return 'True' for @(a <# b)@ or @(a <=# b)@.
isSizeOrdPredTy :: Type -> Bool
isSizeOrdPredTy = isJust . splitSizeOrdPred_maybe

-- | Return 'True' for @SizeSub# a b@.
isSizeSubPredTy :: Type -> Bool
isSizeSubPredTy = isJust . splitSizeSubPred_maybe

-- | Return 'True' for @(<#)@, @(<=#)@, or @SizeSub#@ predicates.
isSizePredTy :: Type -> Bool
isSizePredTy ty = case coreFullView ty of
  TyConApp tc [_, _, _] ->
    tc `hasKey` sizeLtTyConKey
    || tc `hasKey` sizeLeTyConKey
    || tc `hasKey` sizeSubTyConKey
  _ -> False

-- | Return 'True' for any zero-bit size evidence type, including a universally
-- quantified or size-guarded size predicate such as
-- @forall k. (k <# j) => SizeSub# (f k) (g k)@.
isSizeEvidencePredTy :: Type -> Bool
isSizeEvidencePredTy = go
  where
    go ty = case coreFullView ty of
      ForAllTy _ _ body -> go body
      FunTy { ft_af = af, ft_arg = arg, ft_res = res }
        | isInvisibleFunArg af
        , isSizePredTy arg -> go res
      TyConApp tc [_, _, _] ->
        tc `hasKey` sizeLtTyConKey
        || tc `hasKey` sizeLeTyConKey
        || tc `hasKey` sizeSubTyConKey
      _ -> False

-- | Return 'True' when @v@ is one of the unexposed @size*#@ evidence 'Id's
-- or @sizeToken#@.
isSizeEvidenceId :: Id -> Bool
isSizeEvidenceId v = isSizeEvidenceIdKey (getUnique v)

-- | Return 'True' when @v@ is @coerceSize#@, @delay#@, @force#@, or @closeCo#@.
isSizeLoweredPrimId :: Id -> Bool
isSizeLoweredPrimId v = isSizeLoweredPrimIdKey (getUnique v)

-- | Return 'True' when @v@ is @closeCo@ or @closeCo#@.
isCloseCoId :: Id -> Bool
isCloseCoId v = v `hasKey` closeCoIdKey || v `hasKey` closeCoPrimIdKey
