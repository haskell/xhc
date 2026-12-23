{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE ViewPatterns #-}
{-# LANGUAGE UndecidableInstances #-} -- Wrinkle in Note [Trees That Grow]
                                       -- in module Language.Haskell.Syntax.Extension

{-# OPTIONS_GHC -Wno-orphans #-} -- NamedThing, Outputable, OutputableBndrId

{-
(c) The University of Glasgow 2006
(c) The GRASP/AQUA Project, Glasgow University, 1992-1998


GHC.Hs.Type: Abstract syntax: user-defined types
-}

module GHC.Hs.Type (
        Mult,
        HsFunArr(..), HsModifiedFunArr, HsModifiedFunArrOf(..),
        EpArrowOrColon(..),
        pprHsModifiedFunArr, pprHsModifier, pprLHsModifiers,

        HsType(..), HsCoreTy, LHsType, HsKind, LHsKind,
        HsTypeGhcPsExt(..), HsTypeQualifier(..), HsTypeCaseAlt(..), HsTypeLamCaseAlt(..),
        HsTypeLetBind(..), HsTypeLetPair(..), HsTypeLetPat(..),
        HsTypeGhcRnExt(..), HsTypeLetSource, HsAppTypeSource(..), hsExistsTyFlag,
        mkHsSingleTypeLet, splitHsTypeLet, isTypeLetPairOcc, typeLetProductCheckPrefix,
        typeLetQuoteOcc_maybe, typeLetSource, preserveTypeLetSource,
        HsForAllTelescope(..), EpAnnForallVis, EpAnnForallInvis,
        HsTyVarBndr(..), LHsTyVarBndr, AnnTyVarBndr(..),
        HsBndrKind(..),
        HsBndrVar(..),
        HsBndrVis(..), isHsBndrInvisible,
        LHsQTyVars(..),
        HsOuterTyVarBndrs(..), HsOuterFamEqnTyVarBndrs, HsOuterSigTyVarBndrs,
        HsWildCardBndrs(..),
        HsPatSigType(..), HsPSRn(..),
        HsTyPat(..), HsTyPatRn(..),
        HsTyPatRnBuilder(..), tpBuilderExplicitTV, tpBuilderPatSig, buildHsTyPatRn, builderFromHsTyPatRn,
        HsSigType(..), LHsSigType, LHsSigWcType, LHsWcType,
        HsTupleSort(..),
        HsContext, LHsContext, HsContextDetails(..), fromMaybeContext, emptyContext,
        HsModifierOf(..), HsModifier, ModifierPrintsAs(..),
        HsLit(..),
        HsIPName(..), hsIPNameFS,
        HsArg(..), numVisibleArgs, pprHsArgsApp,
        HsGadtTelescope(..), LHsGadtTelescope,
        LHsTypeArg, lhsTypeArgSrcSpan,
        OutputableBndrFlag,

        HsSrcBang(..), HsImplBang(..),
        SrcStrictness(..), SrcUnpackedness(..),

        HsConDeclRecField(..), LHsConDeclRecField, pprHsConDeclRecFields,

        HsConDetails(..),
        HsConDeclField(..), pprHsConDeclFieldWith, pprHsConDeclFieldNoMult,
        hsPlainTypeField, mkConDeclField,
        FieldOcc(..), LFieldOcc, mkFieldOcc,
        fieldOccRdrName, fieldOccLRdrName,

        OpName(..),

        pprAnonWildCard,

        hsOuterTyVarNames, hsOuterExplicitBndrs, mapHsOuterImplicit,
        mkHsOuterImplicit, mkHsOuterExplicit, hsOuterMatchability,
        mkHsImplicitSigType, mkHsExplicitSigType,
        mkHsWildCardBndrs, mkHsPatSigType, mkHsTyPat,
        mkEmptyWildCardBndrs,
        mkHsForAllVisTele, mkHsForAllInvisTele,
        mkHsQTvs, hsQTvExplicit, emptyLHsQTvs,
        isHsKindedTyVar, hsBndrVar, hsBndrKind, hsTvbAllKinded,
        hsScopedTvs, hsScopedKvs, hsWcScopedTvs, dropWildCards,
        hsTyVarLName, hsTyVarName,
        hsAllLTyVarNames, hsLTyVarLocNames,
        hsLTyVarName, hsLTyVarNames,
        hsForAllTelescopeBndrs,
        hsForAllTelescopeNames,
        gadtArgTelescopes, gadtTelescopeBndrs, gadtTelescopeContexts,
        mkHsGadtForAlls, mkHsGadtContext,
        hsLTyVarLocName, hsExplicitLTyVarNames,
        splitLHsInstDeclTy, getLHsInstDeclHead, getLHsInstDeclClass_maybe,
        splitLHsPatSynTy, splitLHsPatSynSigTy,
        HsPatSynLateItem(..), patSynLateItems, patSynLateItemsUnconditional,
        splitLHsForAllTyInvis, splitLHsForAllTyInvis_KP, splitLHsQualTy,
        splitLHsSigmaTyInvis, splitLHsGadtTy,
        splitHsFunType, hsTyGetAppHead_maybe,
        mkHsOpTy, mkHsAppTy, mkHsAppTys, mkHsAppKindTy,
        ignoreParens, isOpenTypeOperandWith, hsHasForEachTy, hsForEachVisibility, hsSigWcType, hsPatSigType,
        mkHsForEachBndr, isInferredForEachAnn, isInferredForEachBndr, splitForEachBndrModifiers,
        hsTypeHasNoAnonWildcards, hsTyVarBndrHasNoAnonWildcards,
        hsTyKindSig,
        setHsTyVarBndrFlag, hsTyVarBndrFlag, updateHsTyVarBndrFlag,

        -- Printing
        pprHsType, pprHsForAll, pprHsForAllTelescope,
        pprHsOuterFamEqnTyVarBndrs, pprHsOuterSigTyVarBndrs,
        pprLHsContext,
        hsTypeNeedsParens, parenthesizeHsType, parenthesizeHsContext
    ) where

import GHC.Prelude

import Language.Haskell.Syntax.Type

import {-# SOURCE #-} GHC.Hs.Expr ( pprUntypedSplice, HsUntypedSpliceResult(..), HoleKind )

import Language.Haskell.Syntax.Extension
import GHC.Core.DataCon ( SrcStrictness(..), SrcUnpackedness(..)
                        , HsSrcBang(..), HsImplBang(..)
                        )
import GHC.Hs.Extension
import GHC.Hs.Lit ()
import GHC.Parser.Annotation

import GHC.Base ( Multiplicity(..) )

import GHC.Types.Fixity ( LexicalFixity(..) )
import GHC.Types.SourceText
import GHC.Types.Name
import GHC.Types.Name.Reader ( RdrName, WithUserRdr(..), getRdrName, mkOrig, mkRdrUnqual )
import GHC.Types.Var ( ExistsTyFlag(..), VarBndr, visArgTypeLike, pprExistsTy
                    , forAllTermMode, isVisibleForAllTyFlag, isInferredForAllTyFlag
                    , pprTerminationMode, TerminationMode(..) )
import GHC.Core.TyCo.Rep ( Type(..) )
import GHC.Builtin.Modules ( mkGhcInternalModule )
import GHC.Builtin.WiredIn.Types( anyTyCon, mkTupleStr )
import GHC.Core.Ppr ( pprOccWithTick)
import GHC.Core.Type
import GHC.Core.Multiplicity( pprArrowWithModifiers )
import GHC.Hs.Doc
import GHC.Types.Basic
import GHC.Types.SrcLoc
import GHC.Data.FastString
import GHC.Utils.Outputable
import GHC.Utils.Misc (abstractConstr, count, mkNoRepType)

import Data.Maybe
import Data.List (isPrefixOf)
import Data.List.NonEmpty (NonEmpty(..))
import qualified Data.List.NonEmpty as NE
import Data.Data (Data(..))
import Data.Foldable ( toList )

import qualified Data.Semigroup as S
import GHC.Data.Bag

{-
************************************************************************
*                                                                      *
\subsection{Data types}
*                                                                      *
************************************************************************
-}

fromMaybeContext :: Maybe (LHsContext (GhcPass p)) -> HsContext (GhcPass p)
fromMaybeContext mctxt = unLoc $ fromMaybe (noLocA (HsContext noAnn [])) mctxt

emptyContext :: HsContext (GhcPass p)
emptyContext = HsContext noAnn []

type instance XHsContext  (GhcPass _) = ([EpToken "("], [EpToken ")"])
type instance XXHsContextDetails (GhcPass _) = DataConCantHappen

type instance XHsForAllVis   (GhcPass _) = EpAnn (TokForall, TokRarrow, Maybe (EpToken "@"))
                                           -- Location of 'forall' and '->'
type instance XHsForAllInvis (GhcPass _) = EpAnn (TokForall, EpToken ".", Maybe (EpToken "@"))
                                           -- Location of 'forall' and '.'

type instance XXHsForAllTelescope (GhcPass _) = DataConCantHappen

type EpAnnForallVis   = EpAnn (TokForall, TokRarrow, Maybe (EpToken "@"))
type EpAnnForallInvis = EpAnn (TokForall, EpToken ".", Maybe (EpToken "@"))

{- Note [Source forall matchability]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A forall annotation follows the group separator:

  forall a b. @ma body
  forall a b -> @ma body

The annotation is a type of kind Matchability. Its scope is outside the
whole binder group. Rename and check it before binding a or b. Use its
value for each semantic binder in the group. Keep groups separate when an
annotation refers to a binder from an earlier group.

An omitted annotation uses the enclosing type-or-kind context. Type-level
foralls use U. Kind-level foralls use M. Checked declaration kinds defer
omitted metadata until the actual declaration prefix supplies constraints.
Explicit metadata is never replaced by these defaults. Names used only in
an annotation do not introduce implicit binders. They must be in lexical
scope before the group. Renamed free-name sets still include them.

Runtime constructor,
pattern-synonym and foreign declaration prefixes require U. Check an explicit
annotation by ordinary equality, so a computed annotation can reduce to U.

Keep the annotation in source split views and in signature outer binders.
TH wrappers freeze an annotation before reuse in another context. The @
token belongs to the telescope annotation, after its separator token.
-}

type HsQTvsRn = [Name]  -- Implicit variables
  -- For example, in   data T (a :: k1 -> k2) = ...
  -- the 'a' is explicit while 'k1', 'k2' are implicit

type instance XHsQTvs GhcPs = NoExtField
type instance XHsQTvs GhcRn = HsQTvsRn
type instance XHsQTvs GhcTc = HsQTvsRn

type instance XXLHsQTyVars  (GhcPass _) = DataConCantHappen

mkHsForAllVisTele ::EpAnnForallVis ->
  [LHsTyVarBndr () (GhcPass p)] -> HsForAllTelescope (GhcPass p)
mkHsForAllVisTele an vis_bndrs =
  HsForAllVis { hsf_xvis = an, hsf_matchability = Nothing, hsf_vis_bndrs = vis_bndrs }

mkHsForAllInvisTele :: EpAnnForallInvis
  -> [LHsTyVarBndr Specificity (GhcPass p)] -> HsForAllTelescope (GhcPass p)
mkHsForAllInvisTele an invis_bndrs =
  HsForAllInvis { hsf_xinvis = an, hsf_matchability = Nothing, hsf_invis_bndrs = invis_bndrs }

mkHsQTvs :: [LHsTyVarBndr (HsBndrVis GhcPs) GhcPs] -> LHsQTyVars GhcPs
mkHsQTvs tvs = HsQTvs { hsq_ext = noExtField, hsq_explicit = tvs }

emptyLHsQTvs :: LHsQTyVars GhcRn
emptyLHsQTvs = HsQTvs { hsq_ext = [], hsq_explicit = [] }

------------------------------------------------
--            HsOuterTyVarBndrs

type instance XHsOuterImplicit GhcPs = NoExtField
type instance XHsOuterImplicit GhcRn = [Name]
type instance XHsOuterImplicit GhcTc = [TyVar]

type instance XHsOuterExplicit GhcPs _    = EpAnnForallInvis
type instance XHsOuterExplicit GhcRn _    = NoExtField
type instance XHsOuterExplicit GhcTc flag = [VarBndr TyVar flag]

type instance XXHsOuterTyVarBndrs (GhcPass _) = DataConCantHappen

type instance XHsWC              GhcPs b = NoExtField
type instance XHsWC              GhcRn b = [Name]
type instance XHsWC              GhcTc b = [Name]

type instance XXHsWildCardBndrs (GhcPass _) _ = DataConCantHappen

type instance XHsPS GhcPs = EpAnnCO
type instance XHsPS GhcRn = HsPSRn
type instance XHsPS GhcTc = HsPSRn

type instance XHsTP GhcPs = NoExtField
type instance XHsTP GhcRn = HsTyPatRn
type instance XHsTP GhcTc = DataConCantHappen

-- | The extension field for 'HsPatSigType', which is only used in the
-- renamer onwards. See @Note [Pattern signature binders and scoping]@.
data HsPSRn = HsPSRn
  { hsps_nwcs    :: [Name] -- ^ Wildcard names
  , hsps_imp_tvs :: [Name] -- ^ Implicitly bound variable names
  }
  deriving Data

-- HsTyPatRn is the extension field for `HsTyPat`, after renaming
-- E.g. pattern K @(Maybe (_x, a, b::Proxy k)
-- In the type pattern @(Maybe ...):
--    '_x' is a named wildcard
--    'a'  is explicitly bound
--    'k'  is implicitly bound
-- See Note [Implicit and explicit type variable binders] in GHC.Rename.Pat
data HsTyPatRn = HsTPRn
  { hstp_nwcs    :: [Name] -- ^ Wildcard names
  , hstp_imp_tvs :: [Name] -- ^ Implicitly bound variable names
  , hstp_exp_tvs :: [Name] -- ^ Explicitly bound variable names
  }
  deriving Data

-- | A variant of HsTyPatRn that uses Bags for efficient concatenation.
-- See Note [Implicit and explicit type variable binders]  in GHC.Rename.Pat
data HsTyPatRnBuilder =
  HsTPRnB {
    hstpb_nwcs :: Bag Name,
    hstpb_imp_tvs :: Bag Name,
    hstpb_exp_tvs :: Bag Name
  }

tpBuilderExplicitTV :: Name -> HsTyPatRnBuilder
tpBuilderExplicitTV name = mempty {hstpb_exp_tvs = unitBag name}

tpBuilderPatSig :: HsPSRn -> HsTyPatRnBuilder
tpBuilderPatSig HsPSRn {hsps_nwcs, hsps_imp_tvs} =
  mempty {
    hstpb_nwcs = listToBag hsps_nwcs,
    hstpb_imp_tvs = listToBag hsps_imp_tvs
  }

instance Semigroup HsTyPatRnBuilder where
  HsTPRnB nwcs1 imp_tvs1 exptvs1 <> HsTPRnB nwcs2 imp_tvs2 exptvs2 =
    HsTPRnB
      (nwcs1    `unionBags` nwcs2)
      (imp_tvs1 `unionBags` imp_tvs2)
      (exptvs1  `unionBags` exptvs2)

instance Monoid HsTyPatRnBuilder where
  mempty = HsTPRnB emptyBag emptyBag emptyBag

buildHsTyPatRn :: HsTyPatRnBuilder -> HsTyPatRn
buildHsTyPatRn HsTPRnB {hstpb_nwcs, hstpb_imp_tvs, hstpb_exp_tvs} =
  HsTPRn {
    hstp_nwcs =    bagToList hstpb_nwcs,
    hstp_imp_tvs = bagToList hstpb_imp_tvs,
    hstp_exp_tvs = bagToList hstpb_exp_tvs
  }

builderFromHsTyPatRn :: HsTyPatRn -> HsTyPatRnBuilder
builderFromHsTyPatRn HsTPRn{hstp_nwcs, hstp_imp_tvs, hstp_exp_tvs} =
  HsTPRnB {
    hstpb_nwcs =    listToBag hstp_nwcs,
    hstpb_imp_tvs = listToBag hstp_imp_tvs,
    hstpb_exp_tvs = listToBag hstp_exp_tvs
  }

type instance XXHsPatSigType (GhcPass _) = DataConCantHappen
type instance XXHsTyPat      (GhcPass _) = DataConCantHappen

type instance XHsSig (GhcPass _) = NoExtField
type instance XXHsSigType (GhcPass _) = DataConCantHappen


hsPatSigType :: HsPatSigType (GhcPass p) -> LHsType (GhcPass p)
hsPatSigType (HsPS { hsps_body = ty }) = ty

hsSigWcType :: LHsSigWcType (GhcPass p) -> LHsType (GhcPass p)
hsSigWcType = sig_body . unLoc . hswc_body

dropWildCards :: LHsSigWcType (GhcPass p) -> LHsSigType (GhcPass p)
-- Drop the wildcard part of a LHsSigWcType
dropWildCards sig_ty = hswc_body sig_ty

hsOuterTyVarNames :: HsOuterTyVarBndrs flag GhcRn -> [Name]
hsOuterTyVarNames (HsOuterImplicit{hso_ximplicit = imp_tvs}) = imp_tvs
hsOuterTyVarNames (HsOuterExplicit{hso_bndrs = bndrs})       = hsLTyVarNames bndrs

hsOuterExplicitBndrs :: HsOuterTyVarBndrs flag (GhcPass p)
                     -> [LHsTyVarBndr flag (NoGhcTc (GhcPass p))]
hsOuterExplicitBndrs (HsOuterExplicit{hso_bndrs = bndrs}) = bndrs
hsOuterExplicitBndrs (HsOuterImplicit{})                  = []

mkHsOuterImplicit :: HsOuterTyVarBndrs flag GhcPs
mkHsOuterImplicit = HsOuterImplicit{hso_ximplicit = noExtField}

-- | Read the annotation on an explicit outer forall group.
hsOuterMatchability :: HsOuterTyVarBndrs flag (GhcPass p)
                   -> Maybe (LHsType (GhcPass (NoGhcTcPass p)))
hsOuterMatchability HsOuterImplicit{} = Nothing
hsOuterMatchability HsOuterExplicit{hso_matchability = ma} = ma

mkHsOuterExplicit :: EpAnnForallInvis -> [LHsTyVarBndr flag GhcPs]
                  -> HsOuterTyVarBndrs flag GhcPs
mkHsOuterExplicit an bndrs = HsOuterExplicit { hso_xexplicit = an
                                             , hso_matchability = Nothing
                                             , hso_bndrs     = bndrs }

mkHsImplicitSigType :: LHsType GhcPs -> HsSigType GhcPs
mkHsImplicitSigType body =
  HsSig { sig_ext   = noExtField
        , sig_bndrs = mkHsOuterImplicit, sig_body = body }

mkHsExplicitSigType :: EpAnnForallInvis
                    -> [LHsTyVarBndr Specificity GhcPs] -> LHsType GhcPs
                    -> HsSigType GhcPs
mkHsExplicitSigType an bndrs body =
  HsSig { sig_ext = noExtField
        , sig_bndrs = mkHsOuterExplicit an bndrs, sig_body = body }

mkHsWildCardBndrs :: thing -> HsWildCardBndrs GhcPs thing
mkHsWildCardBndrs x = HsWC { hswc_body = x
                           , hswc_ext  = noExtField }

mkHsPatSigType :: EpAnnCO -> LHsType GhcPs -> HsPatSigType GhcPs
mkHsPatSigType ann x = HsPS { hsps_ext  = ann
                            , hsps_body = x }

mkHsTyPat :: LHsType GhcPs -> HsTyPat GhcPs
mkHsTyPat x = HsTP { hstp_ext  = noExtField
                   , hstp_body = x }

mkEmptyWildCardBndrs :: thing -> HsWildCardBndrs GhcRn thing
mkEmptyWildCardBndrs x = HsWC { hswc_body = x
                              , hswc_ext  = [] }

hsIPNameFS :: HsIPName -> FastString
hsIPNameFS (HsIPName n) = mkFastStringShortText n

--------------------------------------------------

type instance XTyVarBndr    (GhcPass p) = AnnTyVarBndr p
type instance XXTyVarBndr   (GhcPass _) = DataConCantHappen

type instance XBndrKind   (GhcPass p) = NoExtField
type instance XBndrNoKind (GhcPass p) = NoExtField
type instance XXBndrKind  (GhcPass p) = DataConCantHappen

type instance XBndrVar (GhcPass p) = NoExtField

type instance XBndrWildCard GhcPs = HoleKind
type instance XBndrWildCard GhcRn = HoleKind
type instance XBndrWildCard GhcTc = NoExtField

type instance XXBndrVar (GhcPass p) = DataConCantHappen

{- Note [Erased forall binder modifiers]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The annotation on a source @forall (a %P :: k)@ binder contains the actual
modifier nodes. Keep them on the binder because an outer signature can move
its binders out of the original telescope. The binder kind stays separate.
The renamer resolves modifier names before the binder enters scope, as for
its kind annotation. The type checker validates the modifier and uses the
standard programmatic binder in Core. ExactPrint visits the nodes between
the binder name and its kind signature token.
-}

data AnnTyVarBndr p
  = AnnTyVarBndr {
    atv_opens  :: [EpaLocation], -- all "(" or all "{"
    atv_closes :: [EpaLocation], -- all ")" or all "}"
    atv_tv     :: EpToken "'",
    atv_dcolon :: TokDcolon,
    atv_modifiers :: [LHsModifier (GhcPass p)]
  }

instance NoAnn (AnnTyVarBndr p) where
  noAnn = AnnTyVarBndr noAnn noAnn noAnn noAnn []

-- | Return the attached flag
hsTyVarBndrFlag :: HsTyVarBndr flag (GhcPass pass) -> flag
hsTyVarBndrFlag = tvb_flag
-- By specialising to (GhcPass p) we know that XXTyVarBndr is DataConCantHappen
-- so the equation is exhaustive: extension construction can't happen

-- | Set the attached flag
setHsTyVarBndrFlag :: flag -> HsTyVarBndr flag' (GhcPass pass)
  -> HsTyVarBndr flag (GhcPass pass)
setHsTyVarBndrFlag fl tvb = tvb { tvb_flag = fl }

-- | Update the attached flag
updateHsTyVarBndrFlag
  :: (flag -> flag')
  -> HsTyVarBndr flag  (GhcPass pass)
  -> HsTyVarBndr flag' (GhcPass pass)
updateHsTyVarBndrFlag f tvb = tvb { tvb_flag = f (tvb_flag tvb) }

-- | Get the variable of the type variable binder
hsBndrVar :: HsTyVarBndr flag (GhcPass pass) -> HsBndrVar (GhcPass pass)
hsBndrVar = tvb_var

-- | Get the kind of the type variable binder
hsBndrKind :: HsTyVarBndr flag (GhcPass pass) -> HsBndrKind (GhcPass pass)
hsBndrKind = tvb_kind

-- | Do all type variables in this 'LHsQTyVars' come with kind annotations?
hsTvbAllKinded :: LHsQTyVars (GhcPass p) -> Bool
hsTvbAllKinded = all (isHsKindedTyVar . unLoc) . hsQTvExplicit

type instance XBndrRequired (GhcPass _) = NoExtField

type instance XBndrInvisible GhcPs = EpToken "@"
type instance XBndrInvisible GhcRn = NoExtField
type instance XBndrInvisible GhcTc = NoExtField

type instance XXBndrVis (GhcPass _) = DataConCantHappen

{- Note [Wildcard binders in disallowed contexts]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
In contexts where a type variable binder is expected (HsTyVarBndr), we usually
allow both named binders and wildcards, e.g.

  type Const1 a b = a     -- ok
  type Const2 a _ = a     -- ok, too

This applies to LHSs of data, newtype, type, class, type family and data family
declarations. However, we choose to reject wildcards in forall telescopes and
type family result variables (the latter being part of TypeFamilyDependencies):

  type family Fd a = _    -- disallowed  (WildcardBndrInTyFamResultVar)
  fn :: forall _. Int     -- disallowed  (WildcardBndrInForallTelescope)

This restriction is placed solely because such binders have not been proposed
and there is no known use case for them. If we see user demand for wildcard
binders in these contexts, adding support for them would be as easy as dropping
the checks that reject them. The rest of the compiler can handle all wildcard
binders regardless of context by generating a fresh name (see `tcHsBndrVarName`
in GHC.Tc.Gen.HsType and `repHsBndrVar` in GHC.HsToCore.Quote).

That is, in type declarations we have:

  type F _  = ...  -- equivalent to ...
  type F _a = ...  -- where _a is fresh

and the same principle could be applied to foralls:

  fn :: forall _.  Int   -- equivalent to ...
  fn :: forall _a. Int   -- where _a is fresh

except the `forall _.` example is rejected by checkForAllTelescopeWildcardBndrs.
-}

-- | The modifier %1 is (with -XLinearTypes) renamed to %One, but we still want
-- it to print as %1 if that's what it was written as.
data ModifierPrintsAs = ModifierPrintsAs1
                      | ModifierPrintsAsSelf
                      | ModifierPrintsAsGenerated
                        -- ^ No source percent token. Print as written by the generator.

type instance XModifier GhcPs = EpToken "%"
type instance XModifier GhcRn = ModifierPrintsAs
type instance XModifier GhcTc = ModifierPrintsAs

type instance XForAllTy        (GhcPass _) = NoExtField
type instance XForEachTy       (GhcPass _) = (EpToken "foreach", Either TokRarrow (EpToken "."))
type instance XQualTy          (GhcPass _) = NoExtField
type instance XTyVar           (GhcPass _) = EpToken "'"
type instance XAppTy           (GhcPass _) = NoExtField
type instance XFunTy           (GhcPass _) = NoExtField
type instance XListTy          (GhcPass _) = (EpToken "[", EpToken "]")
type instance XTupleTy         (GhcPass _) = AnnParen
type instance XSumTy           (GhcPass _) = AnnParen
type instance XOpTy            (GhcPass _) = NoExtField
type instance XParTy           (GhcPass _) = (EpToken "(", EpToken ")")
type instance XIParamTy        (GhcPass _) = TokDcolon
type instance XStarTy          (GhcPass _) = TokStar
type instance XKindSig         (GhcPass _) = TokDcolon

type instance XAppKindTy       GhcPs = EpToken "@"
type instance XAppKindTy       GhcRn = NoExtField
type instance XAppKindTy       GhcTc = NoExtField

type instance XSpliceTy        GhcPs = NoExtField
type instance XSpliceTy        GhcRn = HsUntypedSpliceResult (LHsType GhcRn)
type instance XSpliceTy        GhcTc = Kind

type instance XDocTy           (GhcPass _) = NoExtField
type instance XConDeclField    (GhcPass _) = ((EpaLocation, EpToken "#-}", EpaLocation), SourceText)
type instance XXConDeclRecField   (GhcPass _) = DataConCantHappen

type instance XExplicitListTy  GhcPs = (EpToken "'", EpToken "[", EpToken "]")
type instance XExplicitListTy  GhcRn = NoExtField
type instance XExplicitListTy  GhcTc = Kind

type instance XExplicitTupleTy GhcPs = (EpToken "'", AnnParen)
type instance XExplicitTupleTy GhcRn = NoExtField
type instance XExplicitTupleTy GhcTc = [Kind]

type instance XTyLit           (GhcPass _) = NoExtField

type instance XWildCardTy      GhcPs = HoleKind
type instance XWildCardTy      GhcRn = HoleKind
type instance XWildCardTy      GhcTc = NoExtField

type instance XXType           GhcPs = HsTypeGhcPsExt
type instance XXType           GhcRn = HsTypeGhcRnExt
type instance XXType           GhcTc = DataConCantHappen

type HsCoreTy = Type

-- | Renamed type extensions that need kind checking.
data HsTypeGhcRnExt
  = HsCoreTyRn HsCoreTy
  | HsGadtFieldRn (HsConDeclField GhcRn)
    -- See Note [Late GADT field annotations] in GHC.Rename.HsType.
  | HsTypeExistsRn !ExistsTyFlag (LHsTyVarBndr Specificity GhcRn) (LHsType GhcRn)
  | HsTypeLetRn (Maybe HsTypeLetSource) (LocatedN Name) (LHsType GhcRn) (LHsType GhcRn)
  | HsTypeCaseAliasRn (Name, Int, Maybe (LocatedN Name)) (LHsType GhcRn)
  | HsTypeCaseRn (LHsType GhcRn) [([Name], LHsType GhcRn, LHsType GhcRn)]
    -- Quoted case. Each row carries its pattern binders, pattern and result.
  | HsTypeLetProductCheckRn (LocatedN Name) !Int (LHsType GhcRn)
  | HsTypeLambdaQuoteRn [LHsTyVarBndr () GhcRn] (LHsType GhcRn)
  | HsTypeLambdaCheckRn [LHsTyVarBndr () GhcRn] (LHsType GhcRn) (LHsType GhcRn)
    -- Original body and lowered application. See Note [Checking local lambda captures]
    -- in GHC.Tc.Gen.HsType.

-- Extension of HsType during parsing.
-- see Note [Trees That Grow] in Language.Haskell.Syntax.Extension
data HsTypeGhcPsExt
  = HsCoreTy    HsCoreTy
    -- An escape hatch for tunnelling a Core 'Type' through 'HsType'.
    -- For more details on how this works, see:
    --
    -- @Note [Renaming HsCoreTys]@ in "GHC.Rename.HsType"
    --
    -- @Note [Typechecking HsCoreTys]@ in "GHC.Tc.Gen.HsType"

  | HsBangTy    (EpaLocation, EpToken "#-}", EpaLocation)
                HsSrcBang
                (LHsType GhcPs)
    -- See Note [Parsing data type declarations]

  | HsTypeLambda (EpToken "\\", EpUniToken "->" "→")
                 [LHsTyVarBndr () GhcPs] (LHsType GhcPs)

  | HsTypeLambdaCheck [LHsTyVarBndr () GhcPs] (LHsType GhcPs) (LHsType GhcPs)

  | HsTypeExists (EpToken "exists", Either (EpToken "|") (EpToken "."))
      (LHsTyVarBndr Specificity GhcPs) (LHsType GhcPs)
  | HsTypeLet (EpToken "let", EpToken "in") (Maybe (EpToken "{", EpToken "}"))
              (Maybe HsTypeLetSource) (NonEmpty (LocatedA HsTypeLetBind)) (LHsType GhcPs)

  | HsTypeCase (EpToken "case", EpToken "of")
               (Maybe (EpToken "{", EpToken "}"))
               (LHsType GhcPs) [LocatedA HsTypeCaseAlt]

  | HsTypeIf ((EpToken "if", EpToken "then", EpToken "else"),
             (Maybe (EpToken ";"), Maybe (EpToken ";")))
             (LHsType GhcPs) (LHsType GhcPs) (LHsType GhcPs)
  | HsTypeSectionL (EpToken "(", EpToken ")") (LHsType GhcPs) (LHsType GhcPs)
  | HsTypeSectionR (EpToken "(", EpToken ")") (LHsType GhcPs) (LHsType GhcPs)
  | HsTypeLamCase (EpToken "\\", Either (EpToken "case") (EpToken "cases"))
                  AnnList [LocatedA HsTypeLamCaseAlt]

  | HsTypeRange (EpToken "[", EpToken "..", EpToken "]") (LHsType GhcPs)
                (Maybe (EpToken ",", LHsType GhcPs)) (LHsType GhcPs)
  | HsTypeListComp (EpToken "[", EpToken "|", EpToken "]") (LHsType GhcPs)
                   (NonEmpty (LocatedA HsTypeQualifier))

  | HsRecTy     (EpToken "{", EpToken "}")
                (Located [LHsConDeclRecField GhcPs])
    -- See Note [Parsing data type declarations]

  | HsTypeCaseAlias [RdrName] (LocatedN RdrName, Int, Maybe (LocatedN RdrName)) (LHsType GhcPs)

  -- An unquoted constructor head in a lifted type-case equation.
  | HsTypeCaseHead (LocatedN RdrName)

  | HsTypeSome (EpToken "some", EpToken "(", EpUniToken "::" "∷", EpToken ")", EpToken "|")
               (LocatedN RdrName) (LHsType GhcPs) (LHsType GhcPs)
  | HsTypeLetProductCheck (LocatedN RdrName) !Int (LHsType GhcPs)

  | HsTypeSumArm AnnParen [EpToken "|"] (LHsType GhcPs) [EpToken "|"]

-- | One abbreviation in a source type let.
data HsTypeLetBind
  = HsTypeLetBind
      (Maybe (LocatedN RdrName, TokDcolon, LHsKind GhcPs, EpToken ";"))
      (LocatedN RdrName) (EpToken "=") (LHsType GhcPs)
  | HsTypeLetPairBind HsTypeLetPair (EpToken "=") (LHsType GhcPs)
  | HsTypeLetSynBind (LocatedN RdrName) [LHsTyVarBndr () GhcPs] (EpToken "=") (LHsType GhcPs)
    -- ^ A synonym with parameters. See Note [Upper-case type let binders].
  | HsTypeLetProductBind (EpToken "(", EpToken ")") (LocatedN RdrName) (NonEmpty HsTypeLetPat)
                        (EpToken "=") (LHsType GhcPs)

-- | One boxed pair in a type let pattern.
data HsTypeLetPair = HsTypeLetPair (EpToken "(", EpToken ",", EpToken ")")
  HsTypeLetPat HsTypeLetPat

-- | One field in a type let pattern.
data HsTypeLetPat
  = HsTypeLetPatVar (LocatedN RdrName)
  | HsTypeLetPatWild (EpToken "_")
  | HsTypeLetPatPair (Located HsTypeLetPair)

-- | Construct one binding during renaming or TH conversion.
mkHsSingleTypeLet :: (EpToken "let", EpToken "in") -> LocatedN RdrName
                  -> LHsType GhcPs -> LHsType GhcPs -> HsTypeGhcPsExt
mkHsSingleTypeLet ann name rhs body =
  HsTypeLet ann Nothing Nothing (noLocA (HsTypeLetBind Nothing name noAnn rhs) :| []) body

-- | Written type let used for display. Generic traversals skip this copy.
newtype HsTypeLetSource = HsTypeLetSource (HsType GhcPs)

instance Data HsTypeLetSource where
  toConstr _ = abstractConstr "HsTypeLetSource"
  gunfold _ _ = error "gunfold:HsTypeLetSource"
  dataTypeOf _ = mkNoRepType "HsTypeLetSource"

-- | The visible type argument before lifting. Generic traversals skip this copy.
newtype HsAppTypeSource = HsAppTypeSource (LHsWcType GhcPs)

instance Data HsAppTypeSource where
  toConstr _ = abstractConstr "HsAppTypeSource"
  gunfold _ _ = error "gunfold:HsAppTypeSource"
  dataTypeOf _ = mkNoRepType "HsAppTypeSource"

instance Outputable HsAppTypeSource where
  ppr (HsAppTypeSource written) =
    updSDocContext (\ctx -> ctx { sdocSuppressUniques = True }) (ppr written)

-- | Find the written pair let for display. See Note [Ordered type let bindings].
typeLetSource :: HsTypeGhcPsExt -> Maybe HsTypeLetSource
typeLetSource (HsTypeLet _ _ source@(Just _) _ _) = source
typeLetSource source@(HsTypeLet (let_kw, _) _ Nothing binds _)
  | isGoodSrcSpan (getEpTokenSrcSpan let_kw)
  , any is_pattern binds = Just (HsTypeLetSource (XHsType source))
  where
    is_pattern (L _ HsTypeLetPairBind{}) = True
    is_pattern (L _ HsTypeLetProductBind{}) = True
    is_pattern (L _ HsTypeLetSynBind{}) = True
    is_pattern _ = False
typeLetSource _ = Nothing

-- | Preserve the source when lifting a type case or lambda through a pair let.
preserveTypeLetSource :: HsTypeGhcPsExt -> LHsType GhcPs -> LHsType GhcPs
preserveTypeLetSource original (L loc (XHsType (HsTypeLet ann braces _ binds body)))
  | Just source <- typeLetSource original =
      L loc (XHsType (HsTypeLet ann braces (Just source) binds body))
preserveTypeLetSource _ result = result

typeLetPairPrefix :: String
typeLetPairPrefix = "$type-let-pair:"

typeLetProductPrefix :: String
typeLetProductPrefix = "$type-let-product"

typeLetWitnessPrefix :: String
typeLetWitnessPrefix = "$type-let-witness:"

typeLetSplitPrefix :: String
typeLetSplitPrefix = "$type-let-split:"

-- | Private 'TH.LetT' binder prefix that encodes 'HsTypeLetProductCheck' in
-- Template Haskell quotations without extending the TH AST.
-- See Note [Quoting product patterns in type lets] in GHC.HsToCore.Quote.
typeLetProductCheckPrefix :: String
typeLetProductCheckPrefix = "$type-let-product-check:"

-- | Is this a private scrutinee binder for a type let pair?
isTypeLetPairOcc :: OccName -> Bool
isTypeLetPairOcc occ = isTvOcc occ && typeLetPairPrefix `isPrefixOf` occNameString occ

-- | Map a private type-let binder occurrence to a valid TH base spelling.
-- Leaves 'typeLetProductCheckPrefix' intact so 'GHC.ThToHs' recognizes it.
typeLetQuoteOcc_maybe :: OccName -> Maybe OccName
typeLetQuoteOcc_maybe occ
  | not (isTvOcc occ) = Nothing
  | typeLetPairPrefix `isPrefixOf` s    = Just (mkTyVarOcc "pair")
  | s == typeLetProductPrefix           = Just (mkTyVarOcc "product")
  | typeLetWitnessPrefix `isPrefixOf` s = Just (mkTyVarOcc "witness")
  | typeLetSplitPrefix `isPrefixOf` s   = Just (mkTyVarOcc "split")
  | otherwise                           = Nothing
  where
    s = occNameString occ

-- | Expose the first binding and its scope. See Note [Ordered type let bindings].
splitHsTypeLet :: NonEmpty (LocatedA HsTypeLetBind) -> LHsType GhcPs
               -> (LocatedN RdrName, LHsType GhcPs, LHsType GhcPs)
splitHsTypeLet (first :| binds) body = case unLoc first of
  HsTypeLetBind signature name _ rhs ->
    (name, ascribe signature rhs, rest)
  HsTypeLetSynBind name params _ rhs ->
    (name, L (getLoc rhs) (XHsType (HsTypeLambda noAnn params rhs)), rest)
  HsTypeLetProductBind _ con fields _ rhs ->
    (product_name, checked_rhs, foldr bind rest bindings)
    where
      loc = getLoc rhs
      product_name = L (l2l loc) (mkRdrUnqual (mkTyVarOcc typeLetProductPrefix))
      arity = NE.length fields
      checked_rhs = L loc (XHsType (HsTypeLetProductCheck con arity rhs))

      bindings
        | null field_binds = []
        | otherwise = witness_binds ++ split_binds ++ field_binds
      field_binds =
        [ (name, project "ProductField"
            [type_var (witness 0), first_split 0, project "PairSecond" [type_var (split i)]])
        | (i, HsTypeLetPatVar name) <- zip [0 ..] (NE.toList fields) ]
      witness_binds =
        (witness 0, L loc (HsTyVar noAnn IsPromoted con)) :
        [ (witness i, app (type_var (witness (i - 1))) any_argument)
        | i <- [1 .. arity - 1] ]
      split_binds =
        [ (split i, project "ProductUnapply" [type_var (witness i), receiver i])
        | i <- [arity - 1, arity - 2 .. 0] ]
      receiver i
        | i == arity - 1 = type_var product_name
        | otherwise = first_split (i + 1)
      first_split i = project "PairFirst" [type_var (split i)]
      any_argument = type_var (L (l2l loc) (getRdrName anyTyCon))
      witness = private typeLetWitnessPrefix
      split = private typeLetSplitPrefix
      private prefix i = L (l2l loc) (mkRdrUnqual (mkTyVarOcc (prefix ++ show i)))
      project selector = foldl app (type_var (L (l2l loc) (mkOrig projection_module (mkTcOcc selector))))
      app f x = L loc (HsAppTy noExtField f x)
      type_var name = L loc (HsTyVar noAnn NotPromoted name)
      bind (name, rhs') result = L loc (XHsType (mkHsSingleTypeLet noAnn name rhs' result))
  HsTypeLetPairBind pair_pat _ rhs ->
    (pair, rhs, bind_fields rest)
    where
      loc = getLoc rhs
      pair = pairName 0 loc
      (bind_fields, _) = bindPair pair 1 loc pair_pat

      first_field = mkOrig projection_module (mkTcOcc "PairFirst")
      second_field = mkOrig projection_module (mkTcOcc "PairSecond")

      pairName :: Int -> SrcSpanAnnA -> LocatedN RdrName
      pairName i field_loc =
        L (l2l field_loc) (mkRdrUnqual (mkTyVarOcc (typeLetPairPrefix ++ show i)))

      bindPair saved i pair_loc (HsTypeLetPair _ left right)
        | HsTypeLetPatWild{} <- left
        , HsTypeLetPatWild{} <- right =
            let discard = L (l2l pair_loc) (mkRdrUnqual (mkTyVarOcc "_"))
            in (bindProjection pair_loc discard saved first_field, i)
        | otherwise =
            let (bind_left, j) = bindField saved i pair_loc first_field left
                (bind_right, k) = bindField saved j pair_loc second_field right
            in (bind_left . bind_right, k)

      bindField saved i pair_loc selector field = case field of
        HsTypeLetPatVar name -> (bindProjection pair_loc name saved selector, i)
        HsTypeLetPatWild{} -> (id, i)
        HsTypeLetPatPair (L nested_span nested) ->
          let field_loc = noAnnSrcSpan nested_span
              child = pairName i field_loc
              (bind_children, j) = bindPair child (i + 1) field_loc nested
          in (bindProjection field_loc child saved selector . bind_children, j)

      bindProjection field_loc name saved selector result =
        let tyvar :: LocatedN RdrName -> LHsType GhcPs
            tyvar n = L field_loc (HsTyVar noAnn NotPromoted n)
            projected = L field_loc (HsAppTy noExtField (tyvar (L (l2l field_loc) selector)) (tyvar saved))
        in L field_loc (XHsType (mkHsSingleTypeLet noAnn name projected result))
  where
    projection_module = mkGhcInternalModule (fsLit "GHC.Internal.TupleProjection")
    rest = case binds of
      [] -> body
      b : bs -> L (noAnnSrcSpan (getLocA b `combineSrcSpans` getLocA body))
                  (XHsType (HsTypeLet noAnn Nothing Nothing (b :| bs) body))
    ascribe signature rhs = case signature of
      Nothing -> rhs
      Just (_, colon, kind, _) -> L (getLoc rhs) (HsKindSig colon rhs kind)

{- Note [Upper-case type let binders]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Draft proposal #523 (PR 523, head f7861dfa72, section "let in types",
item 1) has the grammar

  tdecl -> simpletype '=' type
        |  tyvar '=' type

The proposal is not accepted and can change. A simpletype without parameters,
for example `let F = Int in F -> F`, binds an upper-case synonym. The parser
gives the binder the tcClsName name space and makes an ordinary HsTypeLetBind.
Renaming and kind checking then use the rules for a lower-case binder.

A simpletype with parameters, for example `let Pr a = Tuple2 a a in Pr Int`,
is the draft's parameterised synonym (HsTypeLetSynBind). splitHsTypeLet
lowers it to a nullary binding of a type lambda, `let Pr = \a -> Tuple2 a a`.
Its uses then follow the rules of type lambdas and reduce on application.
Unlike a top-level synonym, a use with fewer arguments is accepted where the
kind of a type lambda (an unmatchable arrow) is expected. The written form is
kept for display. See Note [Parenthesised product patterns in type lets] for
the named product pattern, which needs parentheses.
-}

{- Note [Parenthesised product patterns in type lets]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A named product pattern matches the RHS against the sole constructor of a
regular data type and binds its fields:

  type GridTotal (g :: Grid) = let (Grid rows cols) = g in rows + cols

This form is an extension of this compiler. It is written in parentheses.
Without the parentheses, `let Grid rows cols = g in ...` has the text of
`tdecl -> simpletype '=' type` in draft proposal #523 (PR 523, head
f7861dfa72, section "let in types", item 1), where it defines a synonym
Grid with parameters rows and cols. The proposal is not accepted and can
change.

The draft's simpletype is `tycon tyvar1 ... tyvark` and has no parentheses,
so the parenthesised pattern does not overlap with the draft. It also has
the shape of a constructor pattern in a term-level let. The parser keeps
the parentheses for exact printing, and the pretty-printer shows them.
A pair pattern `(a, b) = ty` is a different form with a comma.
-}

{- Note [Ordered type let bindings]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The parser keeps the binding group, braces and separators for exact printing.
In a braced group, the pretty-printer puts the separator before the next
binding. Dedenting first closes any layout case in the preceding RHS.
Each RHS sees the enclosing scope and the preceding binders. A later binder
can shadow an earlier one. For example,

  let { x = a; x = Maybe x } in x

has the scope of `let x = a in let x = Maybe x in x`. Expose one binding
at a time to free-variable collection, declaration lifting and renaming.
This gives each of them the same scope, including in signatures with
implicit quantification. The renamed tree already represents nested lets,
so kind checking and Template Haskell use their existing single-binder rules.

The parser keeps an adjacent signature with its binding. When splitting the
group, put the signature on the RHS as an HsKindSig. The kind and RHS then
use the same scope and checks as a written RHS kind ascription.

For a pair pattern, bind the RHS to one private name before binding its
fields. Give each nested pair a separate name. A later projection from
the parent must still refer to the parent after binding the nested pair.
The internal closed families select fields only when they see the promoted
pair constructor. An unknown pair can remain in the type. With two
wildcards, keep a private projection. It checks the pair kind when
Template Haskell splices the ordinary LetT binders.

For a named product pattern, written `(Con a b) = ty`, keep the constructor
and field count on the RHS until kind checking. Check the datatype and the scrutinee kind even
when all fields are wildcards. Split the scrutinee application from right
to left with ProductUnapply and the pair selectors. Each partial constructor
supplies the input and field kinds of one split. Any supplies the kinds of
its already applied arguments and is never selected as a field. ProductField
checks that the actual head is the written constructor. This needs no product
eta rule or equality for a stuck selector. Template Haskell quotations encode
the constructor check inside 'TH.LetT' using 'typeLetProductCheckPrefix'; see
Note [Quoting product patterns in type lets] in GHC.HsToCore.Quote.

Keep the written group when lifting a type case or lambda through a pair
let. These passes can replace the pattern with private bindings before
renaming. The renamed let displays the source in error contexts. Kind
checking, scoping and quotation still use the lowered bindings. Check
for a pair only at a source let token. The generated single binds and
the tails of binding groups need no search for the written group. Keep
this copy out of generic traversals so they see only the lowered syntax.
-}

-- | A generator or guard in a type-level list comprehension.
data HsTypeQualifier
  = HsTypeGenerator (LHsType GhcPs) (EpUniToken "<-" "←") (LHsType GhcPs)
  | HsTypeGuard (LHsType GhcPs)

instance Outputable HsTypeQualifier where
  ppr (HsTypeGenerator pat _ xs) = ppr pat <+> larrow <+> ppr xs
  ppr (HsTypeGuard guard) = ppr guard

-- | A parsed constructor alternative in a type case.
data HsTypeCaseAlt
  = HsTypeCaseAlt (LHsType GhcPs) (EpUniToken "->" "→") (LHsType GhcPs)

-- | A parsed alternative in a type-level @\case@ or @\cases@.
data HsTypeLamCaseAlt
  = HsTypeLamCaseAlt [LHsType GhcPs] (EpUniToken "->" "→") (LHsType GhcPs)

{- Note [Parsing data type declarations]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
When parsing it is not always clear if we're parsing a constructor field type
or not. So during parsing we extend the type syntax to support bang annotations
and record braces. We do this through the extension constructor of (HsType GhcPs),
namely `HsTypeGhcPsExt`, adding data constructors for `HsBangTy` and `HsRecTy`.
Once parsing is done (i.e. (HsType GhcRn) and (HsType GhcTc)) these constructors
are not needed; instead the data is stored in `HsConDeclField`. It is an error
if it turns out the extensions were used outside of a constructor field type.
-}

type instance XHsModifiedFunArr _ _ = NoExtField

data EpArrowOrColon
  = EpArrow !TokRarrow
  | EpColon !TokDcolon
  deriving Data

type instance XHsStandardArr GhcPs = EpArrowOrColon
type instance XHsStandardArr GhcRn = NoExtField
type instance XHsStandardArr GhcTc = NoExtField

type instance XHsLinearArr GhcPs = EpToken "⊸"
type instance XHsLinearArr GhcRn = NoExtField
type instance XHsLinearArr GhcTc = NoExtField

pprHsModifiedFunArr :: (Outputable mult, OutputableBndrId pass)
                    => HsModifiedFunArrOf mult (GhcPass pass)
                    -> SDoc
pprHsModifiedFunArr (HsModifiedFunArr _ mods arr) =
  -- `pprArrowWithModifiers` prepends % to the modifiers it's passed, and
  -- `pprLHsModifiers` does the same. So we can't pass the modifiers in to it.
  pprLHsModifiers mods <+> pprArrowWithModifiers [] visArgTypeLike mult
 where
  mult = case arr of
    HsStandardArr _ -> Many
    HsLinearArr _ -> One

type instance XConDeclRecField  (GhcPass _) = NoExtField
type instance XXConDeclRecField (GhcPass _) = DataConCantHappen

instance OutputableBndrId p
       => Outputable (HsConDeclRecField (GhcPass p)) where
  ppr (HsConDeclRecField _ fld_n cfs) = pprMaybeWithDoc (cdf_doc cfs) (ppr_names fld_n <+> pprHsConDeclFieldWith ppr_mult cfs { cdf_doc = Nothing })
    where
      ppr_names :: [LFieldOcc (GhcPass p)] -> SDoc
      ppr_names [n] = pprPrefixOcc n
      ppr_names ns = sep (punctuate comma (map pprPrefixOcc ns))

      ppr_mult :: HsModifiedFunArr (GhcPass p) -> SDoc -> SDoc
      ppr_mult (HsModifiedFunArr _ mods _) tyDoc =
        pprLHsModifiers mods <+> dcolon <+> tyDoc

---------------------
hsWcScopedTvs :: LHsSigWcType GhcRn -> [Name]
-- Get the lexically-scoped type variables of an LHsSigWcType:
--  - the explicitly-given forall'd type variables;
--    see Note [Lexically scoped type variables]
--  - the named wildcards; see Note [Scoping of named wildcards]
-- because they scope in the same way
hsWcScopedTvs sig_wc_ty
  | HsWC { hswc_ext = nwcs, hswc_body = sig_ty }  <- sig_wc_ty
  , L _ (HsSig{sig_bndrs = outer_bndrs}) <- sig_ty
  = nwcs ++ hsLTyVarNames (hsOuterExplicitBndrs outer_bndrs)
    -- See Note [hsScopedTvs and visible foralls]

hsScopedTvs :: LHsSigType GhcRn -> [Name]
-- Same as hsWcScopedTvs, but for a LHsSigType
hsScopedTvs (L _ (HsSig{sig_bndrs = outer_bndrs}))
  = hsLTyVarNames (hsOuterExplicitBndrs outer_bndrs)
    -- See Note [hsScopedTvs and visible foralls]

hsScopedKvs :: LHsKind GhcRn -> [Name]
-- Same as hsScopedTvs, but for a LHsKind
hsScopedKvs  (L _ HsForAllTy { hst_tele = HsForAllInvis { hsf_invis_bndrs = bndrs }})
  = hsLTyVarNames bndrs
    -- See Note [hsScopedTvs and visible foralls]
hsScopedKvs _ = []

---------------------
hsTyVarLName :: HsTyVarBndr flag (GhcPass p) -> Maybe (LIdP (GhcPass p))
hsTyVarLName tvb =
  case hsBndrVar tvb of
    HsBndrVar      _ n -> Just n
    HsBndrWildCard _   -> Nothing

hsTyVarName :: HsTyVarBndr flag (GhcPass p) -> Maybe (IdP (GhcPass p))
hsTyVarName = fmap unLoc . hsTyVarLName

hsLTyVarName :: LHsTyVarBndr flag (GhcPass p) -> Maybe (IdP (GhcPass p))
hsLTyVarName = hsTyVarName . unLoc

hsLTyVarNames :: [LHsTyVarBndr flag (GhcPass p)] -> [IdP (GhcPass p)]
hsLTyVarNames = mapMaybe hsLTyVarName

hsQTvExplicit :: LHsQTyVars (GhcPass p) -> [LHsTyVarBndr (HsBndrVis (GhcPass p)) (GhcPass p)]
hsQTvExplicit = hsq_explicit

hsForAllTelescopeBndrs :: HsForAllTelescope (GhcPass p) -> [LHsTyVarBndr ForAllTyFlag (GhcPass p)]
hsForAllTelescopeBndrs (HsForAllVis   _ _ bndrs) = map (fmap (setHsTyVarBndrFlag Required)) bndrs
hsForAllTelescopeBndrs (HsForAllInvis _ _ bndrs) = map (fmap (updateHsTyVarBndrFlag Invisible)) bndrs

hsForAllTelescopeNames :: HsForAllTelescope (GhcPass p) -> [IdP (GhcPass p)]
hsForAllTelescopeNames (HsForAllVis _ _ bndrs) = hsLTyVarNames bndrs
hsForAllTelescopeNames (HsForAllInvis _ _ bndrs) = hsLTyVarNames bndrs

gadtArgTelescopes :: [LHsGadtTelescope (GhcPass p)] -> [HsForAllTelescope (GhcPass p)]
gadtArgTelescopes args = [ tele | L _ (HsGadtForAll _ tele) <- args ]

gadtTelescopeBndrs :: [LHsGadtTelescope (GhcPass p)] -> [LHsTyVarBndr ForAllTyFlag (GhcPass p)]
gadtTelescopeBndrs = concatMap hsForAllTelescopeBndrs . gadtArgTelescopes

-- | Observe all constructor contexts without changing their scopes.
gadtTelescopeContexts :: [LHsGadtTelescope (GhcPass p)] -> [LHsContext (GhcPass p)]
gadtTelescopeContexts args = [ctxt | L _ (HsGadtContext ctxt) <- args]

-- | Put the arrow token and comments on the context child only.
mkHsGadtContext :: LHsContext (GhcPass p) -> LHsGadtTelescope (GhcPass p)
mkHsGadtContext ctxt = L (noAnnSrcSpan (getLocA ctxt)) (HsGadtContext ctxt)

mkHsGadtForAlls :: [HsForAllTelescope (GhcPass p)] -> [HsGadtTelescope (GhcPass p)]
mkHsGadtForAlls = map (HsGadtForAll noExtField)

hsExplicitLTyVarNames :: LHsQTyVars (GhcPass p) -> [IdP (GhcPass p)]
-- Explicit variables only
hsExplicitLTyVarNames qtvs = hsLTyVarNames (hsQTvExplicit qtvs)

hsAllLTyVarNames :: LHsQTyVars GhcRn -> [Name]
-- All variables
hsAllLTyVarNames (HsQTvs { hsq_ext = kvs
                         , hsq_explicit = tvs })
  = kvs ++ hsLTyVarNames tvs

hsLTyVarLocName :: Anno (IdGhcP p) ~ SrcSpanAnnN
                => LHsTyVarBndr flag (GhcPass p) -> Maybe (LocatedN (IdP (GhcPass p)))
hsLTyVarLocName (L _ a) = hsTyVarLName a

hsLTyVarLocNames :: Anno (IdGhcP p) ~ SrcSpanAnnN
                 => LHsQTyVars (GhcPass p) -> [LocatedN (IdP (GhcPass p))]
hsLTyVarLocNames qtvs = mapMaybe hsLTyVarLocName (hsQTvExplicit qtvs)

-- | Get the kind signature of a type, ignoring parentheses:
--
--   hsTyKindSig   `Maybe                    `   =   Nothing
--   hsTyKindSig   `Maybe ::   Type -> Type  `   =   Just  `Type -> Type`
--   hsTyKindSig   `Maybe :: ((Type -> Type))`   =   Just  `Type -> Type`
--
-- This is used to extract the result kind of type synonyms with a CUSK:
--
--  type S = (F :: res_kind)
--                 ^^^^^^^^
--
hsTyKindSig :: LHsType (GhcPass p) -> Maybe (LHsKind (GhcPass p))
hsTyKindSig lty =
  case unLoc lty of
    HsParTy _ lty'    -> hsTyKindSig lty'
    HsKindSig _ _ k   -> Just k
    _                 -> Nothing

---------------------
-- | Recognize a symbolic operand. A constructor spine must contain at least
-- one variable. Leave fully closed constructor operands on the closed path.
-- The caller identifies constructors from the Names available in its phase.
isOpenTypeOperandWith :: (IdOccP (GhcPass p) -> Bool) -> (IdOccP (GhcPass p) -> Bool)
                      -> LHsType (GhcPass p) -> Bool
isOpenTypeOperandWith variable constructor = (== Just True) . symbolic
  where
    symbolic ty = case unLoc (ignoreParens ty) of
      HsKindSig _ operand _ -> symbolic operand
      HsTyVar _ NotPromoted (L _ name) | variable name -> Just True
      HsExplicitTupleTy _ _ elems -> or <$> traverse symbolic elems
      HsTupleTy _ _ elems -> or <$> traverse symbolic elems
      HsExplicitListTy _ _ elems -> or <$> traverse symbolic elems
      HsListTy _ elem_ty -> symbolic elem_ty
      HsOpTy _ lhs op rhs
        | HsTyVar _ _ (L _ name) <- unLoc (ignoreParens op) ->
            if constructor name
              then or <$> traverse symbolic [lhs, rhs]
              else if variable name && any (== Just True) [symbolic lhs, symbolic rhs]
                then Just True
                else Nothing
        | otherwise -> Nothing
      _ -> case spine ty [] of
        (HsTyVar _ _ (L _ name), fields)
          | constructor name -> or <$> traverse symbolic fields
          | variable name, not (null fields), any (== Just True) (map symbolic fields) -> Just True
        _ -> Nothing

    spine ty fields = case unLoc (ignoreParens ty) of
      HsAppTy _ fun field -> spine fun (field : fields)
      head_ty -> (head_ty, fields)

ignoreParens :: LHsType (GhcPass p) -> LHsType (GhcPass p)
ignoreParens (L _ (HsParTy _ ty)) = ignoreParens ty
ignoreParens ty                   = ty

-- | Find retained binders through parentheses, contexts and function arrows.
-- See Note [Source retained signatures] in GHC.Tc.Gen.HsType.
hsHasForEachTy :: HsType (GhcPass p) -> Bool
hsHasForEachTy HsForEachTy{} = True
hsHasForEachTy (HsParTy _ ty) = hsHasForEachTy (unLoc ty)
hsHasForEachTy (HsQualTy _ _ ty) = hsHasForEachTy (unLoc ty)
hsHasForEachTy (HsFunTy _ _ arg res)
  = hsHasForEachTy (unLoc arg) || hsHasForEachTy (unLoc res)
hsHasForEachTy _ = False

-- | Read a retained telescope's visibility from its delimiter.
hsForEachVisibility :: XForEachTy (GhcPass p) -> DepFunTyFlag
hsForEachVisibility (_, Left {}) = DepFunVisible
hsForEachVisibility (_, Right {}) = DepFunInvisible

-- | Construct a retained binder with its specificity and multiplicity.
-- See Note [Multiplicity annotations on retained foreach binders] in GHC.Rename.HsType.
mkHsForEachBndr :: XHsStandardArr (GhcPass p) -> SrcSpanAnnA -> AnnTyVarBndr p -> Specificity
                -> HsBndrVar (GhcPass p) -> [LHsModifier (GhcPass p)]
                -> HsBndrKind (GhcPass p) -> HsTyVarBndr () (GhcPass p)
mkHsForEachBndr _ _ ann SpecifiedSpec var [] kind = HsTvb ann () var kind
mkHsForEachBndr _ _ ann InferredSpec var [] kind =
  HsTvb (ann { atv_tv = forEachBndrTag 1 }) () var kind
mkHsForEachBndr sep loc ann spec var mods kind =
  HsTvb (ann { atv_tv = forEachBndrTag tag }) () var (HsBndrKind noExtField payload)
  where
    unit_ty = noLocA (HsTupleTy noAnn HsBoxedOrConstraintTuple [])
    arr = HsModifiedFunArr noExtField mods (HsStandardArr sep)
    (tag, domain) = case kind of
      HsBndrKind _ ty -> (if spec == InferredSpec then 3 else 2, ty)
      HsBndrNoKind _  -> (if spec == InferredSpec then 5 else 4, unit_ty)
    payload = L loc (HsFunTy noExtField arr domain unit_ty)

forEachBndrTag :: Int -> EpToken "'"
forEachBndrTag tag = EpTok (EpaDelta noSrcSpan (SameLine tag) [])

-- | Test whether an invisible @foreach@ binder annotation represents braces @{...}@.
isInferredForEachAnn :: AnnTyVarBndr p -> Bool
isInferredForEachAnn xb = case atv_tv xb of
  EpTok (EpaDelta _ (SameLine n) _) -> n == 1 || n == 3 || n == 5
  _                                 -> False

-- | Test whether an invisible @foreach@ binder was written in braces @{...}@.
isInferredForEachBndr :: HsTyVarBndr () (GhcPass p) -> Bool
isInferredForEachBndr = isInferredForEachAnn . tvb_ext

-- | Extract optional multiplicity modifiers and the domain kind from a @foreach@ binder.
-- See Note [Multiplicity annotations on retained foreach binders] in GHC.Rename.HsType.
splitForEachBndrModifiers
  :: HsTyVarBndr () (GhcPass p)
  -> ([LHsModifier (GhcPass p)], HsBndrKind (GhcPass p))
splitForEachBndrModifiers b = case atv_tv (tvb_ext b) of
  EpTok (EpaDelta _ (SameLine n) _)
    | n == 2 || n == 3
    , HsBndrKind _ (L _ (HsFunTy _ (HsModifiedFunArr _ mods _) dom _)) <- tvb_kind b
    -> (mods, HsBndrKind noExtField dom)
    | n == 4 || n == 5
    , HsBndrKind _ (L _ (HsFunTy _ (HsModifiedFunArr _ mods _) _ _)) <- tvb_kind b
    -> (mods, HsBndrNoKind noExtField)
  _ -> ([], tvb_kind b)

-- | Check anonymous-wildcard absence throughout a renamed type.
-- See Note [Anonymous wildcards in complete types].
hsTypeHasNoAnonWildcards :: LHsType GhcRn -> Bool
hsTypeHasNoAnonWildcards lty = go lty
  where
    go (L _ ty) = case ty of
      HsWildCardTy _                 -> False
      HsAppTy _ ty1 ty2              -> go ty1 && go ty2
      HsAppKindTy _ ty ki            -> go ty && go ki
      HsFunTy _ w ty1 ty2            -> go ty1 && go ty2 && go_mult w
        where
          go_mult (HsModifiedFunArr _ mods _) = all go_mod mods
          go_mod (L _ (HsModifier _ ty)) = go ty
      HsListTy _ ty                  -> go ty
      HsTupleTy _ _ tys              -> gos tys
      HsSumTy _ tys                  -> gos tys
      HsOpTy _ ty1 tyop ty2          -> go tyop && go ty1 && go ty2
      HsParTy _ ty                   -> go ty
      HsIParamTy _ _ ty              -> go ty
      HsKindSig _ ty kind            -> go ty && go kind
      HsDocTy _ ty _                 -> go ty
      HsExplicitListTy _ _ tys       -> gos tys
      HsExplicitTupleTy _ _ tys      -> gos tys
      HsForAllTy { hst_tele = tele
                 , hst_body = ty } -> no_anon_wc_tele tele && go ty
      HsForEachTy { hst_bndrs = bndrs
                  , hst_body = ty } -> all hsTyVarBndrHasNoAnonWildcards bndrs && go ty
      HsQualTy { hst_ctxt = ctxt
               , hst_body = ty }  -> gos (hsc_ctxt $ unLoc ctxt) && go ty
      HsSpliceTy (HsUntypedSpliceTop _ ty) _ -> go ty
      HsSpliceTy (HsUntypedSpliceNested _) _ -> True
      HsTyLit{} -> True
      HsTyVar{} -> True
      HsStarTy{} -> True
      XHsType (HsTypeExistsRn _ binder body) -> hsTyVarBndrHasNoAnonWildcards binder && go body
      XHsType{} -> True

    gos = all go

    no_anon_wc_tele (HsForAllVis { hsf_matchability = ma, hsf_vis_bndrs = bndrs })
      = maybe True hsTypeHasNoAnonWildcards ma && all hsTyVarBndrHasNoAnonWildcards bndrs
    no_anon_wc_tele (HsForAllInvis { hsf_matchability = ma, hsf_invis_bndrs = bndrs })
      = maybe True hsTypeHasNoAnonWildcards ma && all hsTyVarBndrHasNoAnonWildcards bndrs

-- | Check anonymous-wildcard absence in a renamed binder's kind.
-- See Note [Anonymous wildcards in complete types].
hsTyVarBndrHasNoAnonWildcards :: LHsTyVarBndr flag GhcRn -> Bool
hsTyVarBndrHasNoAnonWildcards (L _ tvb) =
  all (\(L _ (HsModifier _ ty)) -> hsTypeHasNoAnonWildcards ty)
      (atv_modifiers (tvb_ext tvb)) && case hsBndrKind tvb of
    HsBndrNoKind _  -> True
    HsBndrKind _ ki -> hsTypeHasNoAnonWildcards ki

{- Note [Anonymous wildcards in complete types]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Complete signatures and retained-function type arguments use the same syntax
check. Inspect the whole type, including binder kinds, multiplicities and
constraints. A wildcard outside a retained telescope still makes that type
argument incomplete. Named wildcards are recorded separately by the renamer;
the caller must also check that list. HsCoreTy contains no syntax wildcard.
See Note [Source retained signatures] in GHC.Tc.Gen.HsType.
-}

{-
************************************************************************
*                                                                      *
                Building types
*                                                                      *
************************************************************************
-}

mkHsOpTy :: (Anno (IdOccGhcP p) ~ EpAnn a)
         => PromotionFlag
         -> LHsType (GhcPass p) -> LIdOccP (GhcPass p)
         -> LHsType (GhcPass p) -> HsType (GhcPass p)
mkHsOpTy prom ty1 op ty2 = HsOpTy noExtField ty1 tyop ty2
  where tyop = L (l2l op) $ HsTyVar noAnn prom op

mkHsAppTy :: LHsType (GhcPass p) -> LHsType (GhcPass p) -> LHsType (GhcPass p)
mkHsAppTy t1 t2 = addCLocA t1 t2 (HsAppTy noExtField t1 t2)

mkHsAppTys :: LHsType (GhcPass p) -> [LHsType (GhcPass p)]
           -> LHsType (GhcPass p)
mkHsAppTys = foldl' mkHsAppTy

mkHsAppKindTy :: XAppKindTy (GhcPass p)
              -> LHsType (GhcPass p) -> LHsType (GhcPass p)
              -> LHsType (GhcPass p)
mkHsAppKindTy at ty k = addCLocA ty k (HsAppKindTy at ty k)

{-
************************************************************************
*                                                                      *
                Decomposing HsTypes
*                                                                      *
************************************************************************
-}

---------------------------------
-- splitHsFunType decomposes a type (t1 -> t2 ... -> tn)
-- Breaks up any parens in the result type:
--      splitHsFunType (a -> (b -> c)) = ([a,b], c)
-- It returns API Annotations for any parens removed
splitHsFunType ::
     LHsType GhcPs
  -> ( ([EpToken "("], [EpToken ")"]) , EpAnnComments -- The locations of any parens and
                                  -- comments discarded
     , [HsConDeclField GhcPs], LHsType GhcPs)
splitHsFunType ty = go ty
  where
    go (L l (HsParTy (op,cp) ty))
      = let
          ((ops, cps), cs, args, res) = splitHsFunType ty
          cs' = cs S.<> epAnnComments l
        in ((ops++[op], cps ++ [cp]), cs', args, res)

    go (L ll (HsFunTy _ mult x y))
      | (anns, csy, args, res) <- splitHsFunType y
      = (anns, csy S.<> epAnnComments ll, mkConDeclField mult x:args, res)

    go other = (noAnn, emptyComments, [], other)

-- | Retrieve the name of the \"head\" of a nested type application.
-- This is somewhat like @GHC.Tc.Gen.HsType.splitHsAppTys@, but a little more
-- thorough. The purpose of this function is to examine instance heads, so it
-- doesn't handle *all* cases (like lists, tuples, @(~)@, etc.).
hsTyGetAppHead_maybe :: (Anno (IdOccGhcP p) ~ SrcSpanAnnN)
                     => LHsType (GhcPass p)
                     -> Maybe (LocatedN (IdOccP (GhcPass p)))
hsTyGetAppHead_maybe = go
  where
    go (L _ (HsTyVar _ _ ln))    = Just ln
    go (L _ (HsAppTy _ l _))     = go l
    go (L _ (HsAppKindTy _ t _)) = go t
    go (L _ (HsOpTy _ _ op _))   = go op
    go (L _ (HsParTy _ t))       = go t
    go (L _ (HsKindSig _ t _))   = go t
    go _                         = Nothing

------------------------------------------------------------

type instance XValArg (GhcPass _) = NoExtField

type instance XTypeArg GhcPs = EpToken "@"
type instance XTypeArg GhcRn = NoExtField
type instance XTypeArg GhcTc = NoExtField

type instance XArgPar (GhcPass _) = SrcSpan

type instance XXArg (GhcPass _) = DataConCantHappen

type instance XGadtForAll (GhcPass _) = NoExtField

type instance XGadtPar GhcPs = (EpToken "(", EpToken ")")
type instance XGadtPar GhcRn = NoExtField
type instance XGadtPar GhcTc = NoExtField

type instance XXGadtArg (GhcPass _) = DataConCantHappen

type instance XPrefixCon      (GhcPass p) = NoExtField
type instance XInfixCon       (GhcPass p) = NoExtField
type instance XRecCon         (GhcPass p) = (EpToken "{", EpToken "}")
type instance XXHsConDetails  (GhcPass p) = DataConCantHappen

-- | Compute the 'SrcSpan' associated with an 'LHsTypeArg'.
lhsTypeArgSrcSpan :: LHsTypeArg GhcPs -> SrcSpan
lhsTypeArgSrcSpan arg = case arg of
  HsValArg  _  tm -> getLocA tm
  HsTypeArg at ty -> getEpTokenSrcSpan at `combineSrcSpans` getLocA ty
  HsArgPar  sp    -> sp

--------------------------------

numVisibleArgs :: [HsArg p tm ty] -> Arity
numVisibleArgs = count is_vis
  where is_vis (HsValArg _ _) = True
        is_vis _              = False

--------------------------------

-- | @'pprHsArgsApp' id fixity args@ pretty-prints an application of @id@
-- to @args@, using the @fixity@ to tell whether @id@ should be printed prefix
-- or infix. Examples:
--
-- @
-- pprHsArgsApp T Prefix [HsTypeArg Bool, HsValArg Int]                        = T \@Bool Int
-- pprHsArgsApp T Prefix [HsTypeArg Bool, HsArgPar, HsValArg Int]              = (T \@Bool) Int
-- pprHsArgsApp (++) Infix [HsValArg Char, HsValArg Double]                    = Char ++ Double
-- pprHsArgsApp (++) Infix [HsValArg Char, HsValArg Double, HsVarArg Ordering] = (Char ++ Double) Ordering
-- @
pprHsArgsApp :: (OutputableBndr id, Outputable tm, Outputable ty)
             => id -> LexicalFixity -> [HsArg (GhcPass p) tm ty] -> SDoc
pprHsArgsApp thing fixity (argl:argr:args)
  | Infix <- fixity
  = let pp_op_app = hsep [ ppr_single_hs_arg argl
                         , pprInfixOcc thing
                         , ppr_single_hs_arg argr ] in
    case args of
      [] -> pp_op_app
      _  -> ppr_hs_args_prefix_app (parens pp_op_app) args

pprHsArgsApp thing _fixity args
  = ppr_hs_args_prefix_app (pprPrefixOcc thing) args

-- | Pretty-print a prefix identifier to a list of 'HsArg's.
ppr_hs_args_prefix_app :: (Outputable tm, Outputable ty)
                        => SDoc -> [HsArg (GhcPass p) tm ty] -> SDoc
ppr_hs_args_prefix_app acc []         = acc
ppr_hs_args_prefix_app acc (arg:args) =
  case arg of
    HsValArg{}  -> ppr_hs_args_prefix_app (acc <+> ppr_single_hs_arg arg) args
    HsTypeArg{} -> ppr_hs_args_prefix_app (acc <+> ppr_single_hs_arg arg) args
    HsArgPar{}  -> ppr_hs_args_prefix_app (parens acc) args

-- | Pretty-print an 'HsArg' in isolation.
ppr_single_hs_arg :: (Outputable tm, Outputable ty)
                  => HsArg (GhcPass p) tm ty -> SDoc
ppr_single_hs_arg (HsValArg _ tm)  = ppr tm
ppr_single_hs_arg (HsTypeArg _ ty) = char '@' <> ppr ty
-- GHC shouldn't be constructing ASTs such that this case is ever reached.
-- Still, it's possible some wily user might construct their own AST that
-- allows this to be reachable, so don't fail here.
ppr_single_hs_arg (HsArgPar{})     = empty

-- | This instance is meant for debug-printing purposes. If you wish to
-- pretty-print an application of 'HsArg's, use 'pprHsArgsApp' instead.
instance (Outputable tm, Outputable ty) => Outputable (HsArg (GhcPass p) tm ty) where
  ppr (HsValArg _ tm)   = text "HsValArg"  <+> ppr tm
  ppr (HsTypeArg _ ty)  = text "HsTypeArg" <+> ppr ty
  ppr (HsArgPar sp)     = text "HsArgPar"  <+> ppr sp

--------------------------------

-- | Decompose a pattern synonym type signature into its constituent parts.
--
-- Note that this function looks through parentheses, so it will work on types
-- such as @(forall a. <...>)@. The downside to this is that it is not
-- generally possible to take the returned types and reconstruct the original
-- type (parentheses and all) from them.
splitLHsPatSynTy ::
     LHsSigType (GhcPass p)
  -> ( (Maybe (LHsType (GhcPass (NoGhcTcPass p))), [LHsTyVarBndr Specificity (GhcPass (NoGhcTcPass p))]) -- universals
     , Maybe (LHsContext (GhcPass p))                       -- required constraints
     , [HsForAllTelescope (GhcPass p)]                     -- existentials
     , Maybe (LHsContext (GhcPass p))                       -- provided constraints
     , LHsType (GhcPass p))                                 -- body type
splitLHsPatSynTy ty = (univs, reqs, exis, provs, ty4)
  where
    split_sig_ty (L _ HsSig{sig_bndrs = outer_bndrs, sig_body = body}) =
      case outer_bndrs of
        -- NB: Use ignoreParens here in order to be consistent with the use of
        -- splitLHsForAllTyInvis below, which also looks through parentheses.
        HsOuterImplicit{}                      -> ((Nothing, []), ignoreParens body)
        HsOuterExplicit{hso_matchability = ma, hso_bndrs = exp_bndrs} -> ((ma, exp_bndrs), body)

    (univs, ty1) = split_sig_ty ty
    (reqs,  ty2) = splitLHsQualTy ty1
    (exis, provs, ty4) = splitLHsSigmaTyInvis ty2

{- Note [Splitting pattern synonym signatures with visible foralls]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A pattern synonym signature has two quantifier groups: universals before the
required context, and existentials before the provided context. Each group can
mix invisible binders (`forall a.`) and visible binders (`forall a ->`).

Because `HsOuterExplicit` stores only a leading invisible quantifier, visible
universal binders appear inside `sig_body` as `HsForAllVis` telescopes.
When `sig_bndrs` is `HsOuterExplicit` and no context separates two telescopes:
- if a second quantifier or context follows, or any leading telescope is
  visible, the leading telescopes belong to the universal group
  (e.g. `forall a. forall b -> (a, b) -> U a b`);
- otherwise all leading telescopes are invisible and remain existential,
  preserving `pattern P :: forall d. forall c. c -> d -> T d`.
-}

-- | Decompose a pattern synonym signature into outer universal binders,
-- inner universal telescopes, required context, existential telescopes,
-- provided context, and body type.
-- See Note [Splitting pattern synonym signatures with visible foralls].
splitLHsPatSynSigTy ::
     LHsSigType (GhcPass p)
  -> ( HsOuterSigTyVarBndrs (GhcPass p)
     , [HsForAllTelescope (GhcPass p)]
     , Maybe (LHsContext (GhcPass p))
     , [HsForAllTelescope (GhcPass p)]
     , Maybe (LHsContext (GhcPass p))
     , LHsType (GhcPass p) )
splitLHsPatSynSigTy (L _ HsSig{ sig_bndrs = outer_bndrs, sig_body = body }) =
  case outer_bndrs of
    HsOuterImplicit{} ->
      let (univ_teles, ty0)        = split_foralls body
          (reqs, ty1)              = splitLHsQualTy ty0
          (ex_teles, provs, body') = split_sigma ty1
      in (outer_bndrs, univ_teles, reqs, ex_teles, provs, body')
    HsOuterExplicit{} ->
      case splitLHsQualTy body of
        (Just req, ty1) ->
          let (ex_teles, provs, body') = split_sigma ty1
          in (outer_bndrs, [], Just req, ex_teles, provs, body')
        (Nothing, ty0) ->
          let (teles1, ty1)           = split_foralls ty0
              (mb_ctxt1, ty2)         = splitLHsQualTy ty1
              (teles2, mb_ctxt2, ty3) = split_sigma ty2
          in if not (null teles2) || isJust mb_ctxt2 || any is_vis_tele teles1
             then (outer_bndrs, teles1, mb_ctxt1, teles2, mb_ctxt2, ty3)
             else (outer_bndrs, [], Nothing, teles1, mb_ctxt1, ty2)
  where
    split_foralls ty = case unLoc (ignoreParens ty) of
      HsForAllTy { hst_tele = tele, hst_body = rest } ->
        let (teles, body') = split_foralls rest
        in (tele : teles, body')
      _ -> ([], ty)

    split_sigma ty =
      let (teles, ty1)  = split_foralls ty
          (ctxt, body') = splitLHsQualTy ty1
      in (teles, ctxt, body')

    is_vis_tele HsForAllVis{} = True
    is_vis_tele _             = False

-- | One syntactic item after a value arrow in a pattern synonym signature body.
data HsPatSynLateItem p
  = HsPatSynLateForAll (HsForAllTelescope p)
  | HsPatSynLateContext (LHsContext p)

-- | Find interleaved forall telescopes and contexts after value arrows when
-- the body contains an unparenthesized visible forall after a value arrow.
-- Returns the items paired with their cumulative preceding value-arrow count
-- and the remaining syntactic result type.
patSynLateItems :: LHsType (GhcPass p) -> ([(Int, HsPatSynLateItem (GhcPass p))], LHsType (GhcPass p))
patSynLateItems body
  | any (is_visible . snd) items = (items, res)
  | otherwise = ([], body)
  where
    (items, res) = patSynLateItemsUnconditional body
    is_visible (HsPatSynLateForAll (HsForAllVis { hsf_vis_bndrs = _ : _ })) = True
    is_visible _                                                            = False

-- | Collect all unparenthesized forall telescopes and contexts after value
-- arrows together with the trailing syntactic result type.
-- A parenthesized type after an arrow stops the walk and stays the result type.
patSynLateItemsUnconditional :: LHsType (GhcPass p) -> ([(Int, HsPatSynLateItem (GhcPass p))], LHsType (GhcPass p))
patSynLateItemsUnconditional = go 0
  where
    go n lty@(L _ ty) = case ty of
      HsFunTy _ _ _ rest -> go (n + 1) rest
      HsForAllTy { hst_tele = tele, hst_body = rest }
        | n > 0 -> let (later, res) = go n rest
                   in ((n, HsPatSynLateForAll tele) : later, res)
      HsQualTy { hst_ctxt = ctxt, hst_body = rest }
        | n > 0 -> let (later, res) = go n rest
                   in ((n, HsPatSynLateContext ctxt) : later, res)
      HsParTy _ rest | n == 0 -> go n rest
      _ -> ([], lty)

-- | Decompose a sigma type (of the form @forall <tvs>. context => body@)
-- into its constituent parts.
-- Only splits type variable binders that were
-- quantified invisibly (e.g., @forall a.@, with a dot).
--
-- This function is used to split apart certain types, such as instance
-- declaration types, which disallow visible @forall@s. For instance, if GHC
-- split apart the @forall@ in @instance forall a -> Show (Blah a)@, then that
-- declaration would mistakenly be accepted!
--
-- Note that this function looks through parentheses, so it will work on types
-- such as @(forall a. <...>)@. The downside to this is that it is not
-- generally possible to take the returned types and reconstruct the original
-- type (parentheses and all) from them.
splitLHsSigmaTyInvis :: LHsType (GhcPass p)
                     -> ([HsForAllTelescope (GhcPass p)]
                        , Maybe (LHsContext (GhcPass p)), LHsType (GhcPass p))
splitLHsSigmaTyInvis ty
  | (Just tele, body) <- splitLHsForAllTyInvis ty
  , (teles, ctxt, tau) <- splitLHsSigmaTyInvis body
  = (tele : teles, ctxt, tau)
  | (ctxt, tau) <- splitLHsQualTy ty
  = ([], ctxt, tau)

-- | Decompose a GADT type into its constituent parts.
-- Returns @(outer_bndrs, telescope, body)@, where:
--
-- * @outer_bndrs@ are 'HsOuterExplicit' if the type has explicit, outermost
--   type variable binders. Otherwise, they are 'HsOuterImplicit'.
--
-- * @inner_bndrs@ are the remaining @forall@ telescopes, interleaved with the
--   parentheses that enclose them.
--
-- * Each consecutive context is a telescope node. Record constructors
--   allow one context. See Note [Constructor telescope contexts] in "GHC.Hs.Decls".
--
-- * @body@ is the body of the type after the optional @forall@s and contexts.
--
-- This function does look through parentheses, but it does not discard them:
-- they are syntactically significant, so they are recorded in @inner_bndrs@.
-- See @Note [GADT abstract syntax] (Wrinkle: No nested foralls or contexts)@
-- in "GHC.Hs.Decls" for why this is important.
splitLHsGadtTy ::
     LHsSigType GhcPs
  -> (HsOuterSigTyVarBndrs GhcPs, [LHsGadtTelescope GhcPs], LHsType GhcPs)
splitLHsGadtTy (L _ sig_ty)
  | (outer_bndrs, sigma_ty) <- split_outer_bndrs sig_ty
  , (inner_bndrs, phi_ty)   <- split_inner_bndrs sigma_ty
  , (mb_ctxt, rho_ty)       <- splitLHsQualTy_KP phi_ty
  = if is_gadt_rec_ty rho_ty && not (null inner_bndrs)
        -- Bad! Record GADTs are not allowed to have inner_bndrs,
        -- undo the split to get a proper error message later
      then (outer_bndrs, [], sigma_ty)
      else let prefix = inner_bndrs ++ maybe [] (pure . mkHsGadtContext) mb_ctxt
           in case split_contexts rho_ty of
                (_, body)
                  | Just _ <- mb_ctxt
                  , HsForAllTy{} <- unLoc (ignoreParens body)
                  -- See Note [GADT contexts before nested foralls].
                  -> (outer_bndrs, inner_bndrs, phi_ty)
                (contexts, body)
                  | not (null contexts)
                  , not (is_gadt_rec_ty (ignoreParens body))
                  -> (outer_bndrs, prefix ++ contexts, body)
                _ -> (outer_bndrs, prefix, rho_ty)
  where
    split_outer_bndrs :: HsSigType GhcPs -> (HsOuterSigTyVarBndrs GhcPs, LHsType GhcPs)
    split_outer_bndrs (HsSig{sig_bndrs = outer_bndrs, sig_body = body_ty}) =
      (outer_bndrs, body_ty)

    split_inner_bndrs ::
      LHsType GhcPs -> ([LHsGadtTelescope GhcPs], LHsType GhcPs)
    split_inner_bndrs (L l HsForAllTy { hst_tele = tele
                                      , hst_body = body })
      = let ~(args, t) = split_inner_bndrs body
        in (L l (HsGadtForAll noExtField tele) : args, t)
    split_inner_bndrs (L l (HsParTy toks ty))
      = let ~(args, t) = split_inner_bndrs ty
        in (L l (HsGadtPar toks) : args, t)
    split_inner_bndrs t = ([], t)

    split_contexts :: LHsType GhcPs -> ([LHsGadtTelescope GhcPs], LHsType GhcPs)
    split_contexts (L _ HsQualTy { hst_ctxt = ctxt, hst_body = body })
      = let ~(contexts, t) = split_contexts body
        in (mkHsGadtContext ctxt : contexts, t)
    split_contexts (L l (HsParTy toks body))
      | (context : contexts, t) <- split_contexts body
      = (L l (HsGadtPar toks) : context : contexts, t)
    split_contexts t = ([], t)

    -- type of form {fld :: ty, ...} -> ResTy
    is_gadt_rec_ty (L _ (HsFunTy _ _ (L _ (XHsType HsRecTy{})) _)) = True
    is_gadt_rec_ty _ = False

{- Note [GADT contexts before nested foralls]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
In a prefix constructor such as

  K :: forall a. Eq a => forall b. a -> forall c. b -> c -> Box a

the outer forall binds a before the context. Keep the context and the
remaining quantifiers and fields together in the ordered suffix.
Otherwise the suffix starts at forall b. with no preceding fields.
splitGadtInterior in GHC.Hs.Decls then cannot recover the source order.
The same rule applies to visible and invisible leading binders.
-}

-- | Split one invisible forall group. Look through outer parentheses.
-- Keep the complete telescope, including its matchability annotation.
splitLHsForAllTyInvis ::
  LHsType (GhcPass pass) -> (Maybe (HsForAllTelescope (GhcPass pass)), LHsType (GhcPass pass))
splitLHsForAllTyInvis = splitLHsForAllTyInvis_KP . ignoreParens

-- | Split one invisible forall group. Retain its annotation and parentheses.
splitLHsForAllTyInvis_KP ::
  LHsType (GhcPass pass) -> (Maybe (HsForAllTelescope (GhcPass pass)), LHsType (GhcPass pass))
splitLHsForAllTyInvis_KP lty@(L _ ty) =
  case ty of
    HsForAllTy { hst_tele = tele@HsForAllInvis{}, hst_body = body }
      -> (Just tele, body)
    _ -> (Nothing, lty)

-- | Decompose a type of the form @context => body@ into its constituent parts.
--
-- Note that this function looks through parentheses, so it will work on types
-- such as @(context => <...>)@. The downside to this is that it is not
-- generally possible to take the returned types and reconstruct the original
-- type (parentheses and all) from them.
splitLHsQualTy :: LHsType (GhcPass pass)
               -> (Maybe (LHsContext (GhcPass pass)), LHsType (GhcPass pass))
splitLHsQualTy ty
  | (mb_ctxt, body) <- splitLHsQualTy_KP (ignoreParens ty)
  = (mb_ctxt, body)

-- | Decompose a type of the form @context => body@ into its constituent parts.
--
-- Unlike 'splitLHsQualTy', this function does not look through
-- parentheses, hence the suffix @_KP@ (short for \"Keep Parentheses\").
splitLHsQualTy_KP :: LHsType (GhcPass pass) -> (Maybe (LHsContext (GhcPass pass)), LHsType (GhcPass pass))
splitLHsQualTy_KP (L _ (HsQualTy { hst_ctxt = ctxt, hst_body = body }))
                       = (Just ctxt, body)
splitLHsQualTy_KP body = (Nothing, body)

-- | Decompose a type class instance type (of the form
-- @forall <tvs>. context => instance_head@) into its constituent parts.
-- Note that the @[Name]@s returned correspond to either:
--
-- * The implicitly bound type variables (if the type lacks an outermost
--   @forall@), or
--
-- * The explicitly bound type variables (if the type has an outermost
--   @forall@).
--
-- This function is careful not to look through parentheses.
-- See @Note [No nested foralls or contexts in instance types]@
-- for why this is important.
splitLHsInstDeclTy :: LHsSigType GhcRn
                   -> ([Name], Maybe (LHsContext GhcRn), LHsType GhcRn)
splitLHsInstDeclTy (L _ (HsSig{sig_bndrs = outer_bndrs, sig_body = inst_ty})) =
  (hsOuterTyVarNames outer_bndrs, mb_cxt, body_ty)
  where
    (mb_cxt, body_ty) = splitLHsQualTy_KP inst_ty

-- | Decompose a type class instance type (of the form
-- @forall <tvs>. context => instance_head@) into the @instance_head@.
getLHsInstDeclHead :: LHsSigType (GhcPass p) -> LHsType (GhcPass p)
getLHsInstDeclHead (L _ (HsSig{sig_body = qual_ty}))
  | (_mb_cxt, body_ty) <- splitLHsQualTy_KP qual_ty
  = body_ty

-- | Decompose a type class instance type (of the form
-- @forall <tvs>. context => instance_head@) into the @instance_head@ and
-- retrieve the underlying class type constructor (if it exists).
getLHsInstDeclClass_maybe :: (Anno (IdOccGhcP p) ~ SrcSpanAnnN)
                          => LHsSigType (GhcPass p)
                          -> Maybe (LocatedN (IdOccP (GhcPass p)))
-- Works on (LHsSigType GhcPs)
getLHsInstDeclClass_maybe inst_ty
  = do { let head_ty = getLHsInstDeclHead inst_ty
       ; hsTyGetAppHead_maybe head_ty
       }

{-
Note [No nested foralls or contexts in instance types]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The type at the top of an instance declaration is one of the few places in GHC
where nested `forall`s or contexts are not permitted, even with RankNTypes
enabled. For example, the following will be rejected:

  instance forall a. forall b. Show (Either a b) where ...
  instance Eq a => Eq b => Show (Either a b) where ...
  instance (forall a. Show (Maybe a)) where ...
  instance (Eq a => Show (Maybe a)) where ...

This restriction is partly motivated by an unusual quirk of instance
declarations. Namely, if ScopedTypeVariables is enabled, then the type
variables from the top of an instance will scope over the bodies of the
instance methods, /even if the type variables are implicitly quantified/.
For example, GHC will accept the following:

  instance Monoid a => Monoid (Identity a) where
    mempty = Identity (mempty @a)

Moreover, the type in the top of an instance declaration must obey the
forall-or-nothing rule (see Note [forall-or-nothing rule]).
If instance types allowed nested `forall`s, this could
result in some strange interactions. For example, consider the following:

  class C a where
    m :: Proxy a
  instance (forall a. C (Either a b)) where
    m = Proxy @(Either a b)

Somewhat surprisingly, old versions of GHC would accept the instance above.
Even though the `forall` only quantifies `a`, the outermost parentheses mean
that the `forall` is nested, and per the forall-or-nothing rule, this means
that implicit quantification would occur. Therefore, the `a` is explicitly
bound and the `b` is implicitly bound. Moreover, ScopedTypeVariables would
bring /both/ sorts of type variables into scope over the body of `m`.
How utterly confusing!

To avoid this sort of confusion, we simply disallow nested `forall`s in
instance types, which makes things like the instance above become illegal.
For the sake of consistency, we also disallow nested contexts, even though they
don't have the same strange interaction with ScopedTypeVariables.

Just as we forbid nested `forall`s and contexts in normal instance
declarations, we also forbid them in SPECIALISE instance pragmas (#18455).
Unlike normal instance declarations, ScopedTypeVariables don't have any impact
on SPECIALISE instance pragmas, but we use the same validity checks for
SPECIALISE instance pragmas anyway to be consistent.

-----
-- Wrinkle: Derived instances
-----

`deriving` clauses and standalone `deriving` declarations also permit bringing
type variables into scope, either through explicit or implicit quantification.
Unlike in the tops of instance declarations, however, one does not need to
enable ScopedTypeVariables for this to take effect.

Just as GHC forbids nested `forall`s in the top of instance declarations, it
also forbids them in types involved with `deriving`:

1. In the `via` types in DerivingVia. For example, this is rejected:

     deriving via (forall x. V x) instance C (S x)

   Just like the types in instance declarations, `via` types can also bring
   both implicitly and explicitly bound type variables into scope. As a result,
   we adopt the same no-nested-`forall`s rule in `via` types to avoid confusing
   behavior like in the example below:

     deriving via (forall x. T x y) instance W x y (Foo a b)
     -- Both x and y are brought into scope???
2. In the classes in `deriving` clauses. For example, this is rejected:

     data T = MkT deriving (C1, (forall x. C2 x y))

   This is because the generated instance would look like:

     instance forall x y. C2 x y T where ...

   So really, the same concerns as instance declarations apply here as well.
-}

{-
************************************************************************
*                                                                      *
                FieldOcc
*                                                                      *
************************************************************************

Note [Ambiguous FieldOcc in record updates]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
When renaming a "record field update" (`some_record{ field = expr }`), the field
occurrence may be ambiguous if there are multiple record types with that same
field label in scope. Instead of failing, we may attempt to do type-directed
disambiguation: if we typecheck the record field update, we can disambiguate
the `field` based on the record and field type.

In practice, this means an identifier of a field occurrence
(`FieldOcc`) may have to go straight from `RdrName` to `Id`, since field
ambiguity makes it impossible to construct a `Name` for the field.

Since type-directed disambiguation is a GHC property rather than a property of
the GHC-Haskell AST, we still parameterise a `FieldOcc` occurrence by `IdP p`,
but in the case of the ambiguity we do the unthinkable and insert a mkUnboundName
in the name. Very bad, yes, but since type-directed disambiguation is on the way
out (see proposal https://github.com/ghc-proposals/ghc-proposals/pull/366),
we consider this acceptable for now.

see also Wrinkle [Disambiguating fields] and note [Type-directed record disambiguation]

NB: FieldOcc preserves the RdrName throughout its lifecycle for
exact printing purposes.
-}

type instance XCFieldOcc GhcPs = NoExtField -- RdrName is stored in the proper IdP field
type instance XCFieldOcc GhcRn = RdrName
type instance XCFieldOcc GhcTc = RdrName

type instance XXFieldOcc (GhcPass p) = DataConCantHappen

--------------------------------------------------------------------------------

mkFieldOcc :: LocatedN RdrName -> FieldOcc GhcPs
mkFieldOcc rdr = FieldOcc noExtField rdr

fieldOccRdrName :: forall p. IsPass p => FieldOcc (GhcPass p) -> RdrName
fieldOccRdrName fo = case ghcPass @p of
  GhcPs -> unLoc $ foLabel fo
  GhcRn -> foExt fo
  GhcTc -> foExt fo

-- ToDo SPJ: remove
--fieldOccExt :: FieldOcc (GhcPass p) -> XCFieldOcc (GhcPass p)
--fieldOccExt (FieldOcc { foExt = ext }) = ext

fieldOccLRdrName :: forall p. IsPass p => FieldOcc (GhcPass p) -> LocatedN RdrName
fieldOccLRdrName fo = case ghcPass @p of
  GhcPs -> foLabel fo
  GhcRn -> case fo of
    FieldOcc rdr sel ->
      let (L l _) = sel
       in L l rdr
  GhcTc ->
    let (L l _) = foLabel fo
     in L l (foExt fo)


{-
************************************************************************
*                                                                      *
                OpName
*                                                                      *
************************************************************************
-}

-- | Name of an operator in an operator application or section
data OpName = NormalOp (WithUserRdr Name) -- ^ A normal identifier
            | NegateOp                    -- ^ Prefix negation
            | UnboundOp RdrName           -- ^ An unbound identifier
            | RecFldOp (FieldOcc GhcRn)   -- ^ A record field occurrence

instance Outputable OpName where
  ppr (NormalOp n)   = ppr n
  ppr NegateOp       = text "negate"
  ppr (UnboundOp uv) = ppr uv
  ppr (RecFldOp fld) = ppr fld

{-
************************************************************************
*                                                                      *
\subsection{Pretty printing}
*                                                                      *
************************************************************************
-}

-- | There's no 'Outputable' instance for 'HsModifierOf', because it's rare to
-- want to ppr just one of them. For a list, 'pprLHsModifiers' gives the expected
-- output: @%a %b@ rather than @[%a, %b]@.
pprHsModifier :: forall p ty . (OutputableBndrId p, Outputable ty) => HsModifierOf ty (GhcPass p) -> SDoc
pprHsModifier (HsModifier x ty) = char '%' <> case ghcPass @p of
  GhcPs -> ppr ty
  GhcRn -> maybe_as_1 x ty
  GhcTc -> maybe_as_1 x ty
  where
    maybe_as_1 ModifierPrintsAs1 _ = char '1'
    maybe_as_1 _ ty = ppr ty

pprLHsModifiers :: (OutputableBndrId p, Outputable ty) => [LHsModifierOf ty (GhcPass p)] -> SDoc
pprLHsModifiers mods = hsep $ pprHsModifier <$> fmap unLoc mods

instance OutputableBndrId p => Outputable (HsBndrVar (GhcPass p)) where
  ppr (HsBndrVar _ name) = ppr name
  ppr (HsBndrWildCard _) = char '_'

class OutputableBndrFlag flag p where
  pprTyVarBndr :: OutputableBndrId p => HsTyVarBndr flag (GhcPass p) -> SDoc

instance OutputableBndrFlag () p where
  pprTyVarBndr (HsTvb ann _ bvar bkind) = decorate (ppr_hs_tvb ann bvar bkind)
    where decorate :: SDoc -> SDoc
          decorate d = parens_if_kind bkind d

instance OutputableBndrFlag Specificity p where
  pprTyVarBndr (HsTvb ann spec bvar bkind) = decorate (ppr_hs_tvb ann bvar bkind)
    where decorate :: SDoc -> SDoc
          decorate d = case spec of
            InferredSpec  -> braces d
            SpecifiedSpec -> parens_if_kind bkind d

instance OutputableBndrFlag (HsBndrVis (GhcPass p')) p where
  pprTyVarBndr (HsTvb ann bvis bvar bkind) = decorate (ppr_hs_tvb ann bvar bkind)
    where decorate :: SDoc -> SDoc
          decorate d = case bvis of
            HsBndrRequired  _ -> parens_if_kind bkind d
            HsBndrInvisible _ -> char '@' <> parens_if_kind bkind d

instance OutputableBndrFlag ForAllTyFlag p where
  pprTyVarBndr (HsTvb ann spec bvar bkind) =
      text "forall" <+> decorate
    where
      mode = forAllTermMode spec
      bndr = case mode of
        ProgrammaticMode -> ppr_hs_tvb ann bvar bkind
        LogicalMode -> ppr bvar <+> pprTerminationMode mode <+> case bkind of
          HsBndrNoKind _ -> empty
          HsBndrKind _ k -> dcolon <+> ppr k
      parens_bndr = case mode of
        ProgrammaticMode -> parens_if_kind bkind bndr
        LogicalMode -> parens bndr
      decorate
        | isInferredForAllTyFlag spec = braces bndr <> dot
        | isVisibleForAllTyFlag spec = parens_bndr <+> text "->"
        | otherwise = parens_bndr <> dot

ppr_hs_tvb :: OutputableBndrId p
           => AnnTyVarBndr p -> HsBndrVar (GhcPass p) -> HsBndrKind (GhcPass p) -> SDoc
ppr_hs_tvb _   bvar (HsBndrNoKind _) = ppr bvar
ppr_hs_tvb ann bvar (HsBndrKind _ k) =
  hsep [ppr bvar, pprLHsModifiers (atv_modifiers ann), dcolon, ppr k]

parens_if_kind :: HsBndrKind (GhcPass p) -> SDoc -> SDoc
parens_if_kind (HsBndrNoKind _) d = d
parens_if_kind (HsBndrKind _ _) d = parens d

instance OutputableBndrId p => Outputable (HsSigType (GhcPass p)) where
    ppr (HsSig { sig_bndrs = outer_bndrs, sig_body = body }) =
      pprHsOuterSigTyVarBndrs outer_bndrs <+> ppr body

instance OutputableBndrId p => Outputable (HsType (GhcPass p)) where
    ppr ty = pprHsType ty

instance OutputableBndrId p
       => Outputable (LHsQTyVars (GhcPass p)) where
    ppr (HsQTvs { hsq_explicit = tvs }) = interppSP tvs

instance (OutputableBndrFlag flag p,
          OutputableBndrFlag flag (NoGhcTcPass p),
          OutputableBndrId p)
       => Outputable (HsOuterTyVarBndrs flag (GhcPass p)) where
    ppr (HsOuterImplicit{hso_ximplicit = imp_tvs}) =
      text "HsOuterImplicit:" <+> case ghcPass @p of
        GhcPs -> ppr imp_tvs
        GhcRn -> ppr imp_tvs
        GhcTc -> ppr imp_tvs
    ppr (HsOuterExplicit{hso_matchability = ma, hso_bndrs = exp_tvs}) =
      text "HsOuterExplicit:" <+> ppr exp_tvs <+> ppr ma

instance OutputableBndrId p
       => Outputable (HsForAllTelescope (GhcPass p)) where
    ppr (HsForAllVis { hsf_matchability = ma, hsf_vis_bndrs = bndrs }) =
      text "HsForAllVis:" <+> ppr bndrs <+> ppr ma
    ppr (HsForAllInvis { hsf_matchability = ma, hsf_invis_bndrs = bndrs }) =
      text "HsForAllInvis:" <+> ppr bndrs <+> ppr ma

instance OutputableBndrId p
       => Outputable (HsGadtTelescope (GhcPass p)) where
    ppr (HsGadtForAll _ tele) = text "HsGadtForAll" <+> ppr tele
    ppr (HsGadtContext ctxt) = text "HsGadtContext" <+> ppr ctxt
    ppr (HsGadtPar _)         = text "HsGadtPar"

instance (OutputableBndrId p, OutputableBndrFlag flag p)
       => Outputable (HsTyVarBndr flag (GhcPass p)) where
    ppr = pprTyVarBndr

instance Outputable thing
       => Outputable (HsWildCardBndrs (GhcPass p) thing) where
    ppr (HsWC { hswc_body = ty }) = ppr ty

instance (OutputableBndrId p)
       => Outputable (HsPatSigType (GhcPass p)) where
    ppr (HsPS { hsps_body = ty }) = ppr ty


instance (OutputableBndrId p)
       => Outputable (HsTyPat (GhcPass p)) where
    ppr (HsTP { hstp_body = ty }) = ppr ty

instance Outputable HsIPName where
    ppr (HsIPName n) = char '?' <> ppr n -- Ordinary implicit parameters

instance OutputableBndr HsIPName where
    pprBndr _ n   = ppr n         -- Simple for now
    pprInfixOcc  n = ppr n
    pprPrefixOcc n = ppr n

instance (Outputable arg, Outputable rec)
         => Outputable (HsConDetails (GhcPass p) arg rec) where
  ppr (PrefixCon _ args) = text "PrefixCon:" <+> ppr args
  ppr (RecCon _ rec)     = text "RecCon:" <+> ppr rec
  ppr (InfixCon _ l r)   = text "InfixCon:" <+> ppr [l, r]

instance Outputable arg
          => Outputable (HsContextDetails (GhcPass p) arg) where
  ppr (HsContext _ ctxt) = ppr ctxt

pprHsConDeclFieldWith :: (OutputableBndrId p)
                      => (HsModifiedFunArr (GhcPass p) -> SDoc -> SDoc)
                      -> HsConDeclField (GhcPass p) -> SDoc
pprHsConDeclFieldWith ppr_mult (CDF _ prag mark mult ty doc) =
  pprMaybeWithDoc doc (ppr_mult mult (ppr prag <+> ppr mark <> ppr ty))

pprHsConDeclFieldNoMult :: (OutputableBndrId p) => HsConDeclField (GhcPass p) -> SDoc
pprHsConDeclFieldNoMult = pprHsConDeclFieldWith (\_ d -> d)

hsPlainTypeField :: LHsType GhcPs -> HsConDeclField GhcPs
hsPlainTypeField = mkConDeclField $ HsModifiedFunArr noExtField [] $ HsStandardArr $ EpColon noAnn

mkConDeclField :: HsModifiedFunArr GhcPs -> LHsType GhcPs -> HsConDeclField GhcPs
mkConDeclField mult (L _ (HsDocTy _ ty lds)) = (mkConDeclField mult ty) { cdf_doc = Just lds }
mkConDeclField mult (L _ (XHsType (HsBangTy ann (HsSrcBang srcTxt unp str) t))) = CDF (ann, srcTxt) unp str mult t Nothing
mkConDeclField mult t = CDF noAnn NoSrcUnpack NoSrcStrict mult t Nothing

instance Outputable (XRecGhc (IdGhcP p)) =>
       Outputable (FieldOcc (GhcPass p)) where
  ppr = ppr . foLabel

instance (OutputableBndrId pass) => OutputableBndr (FieldOcc (GhcPass pass)) where
  pprInfixOcc  = pprInfixOcc . unXRec @(GhcPass pass) . foLabel
  pprPrefixOcc = pprPrefixOcc . unXRec @(GhcPass pass) . foLabel

instance (OutputableBndrId pass) => OutputableBndr (GenLocated SrcSpan (FieldOcc (GhcPass pass))) where
  pprInfixOcc  = pprInfixOcc . unLoc
  pprPrefixOcc = pprPrefixOcc . unLoc

pprAnonWildCard :: SDoc
pprAnonWildCard = char '_'

-- | Prints the explicit @forall@ in a type family equation if one is written.
-- If there is no explicit @forall@, nothing is printed.
pprHsOuterFamEqnTyVarBndrs :: OutputableBndrId p
                           => HsOuterFamEqnTyVarBndrs (GhcPass p) -> SDoc
pprHsOuterFamEqnTyVarBndrs (HsOuterImplicit{}) = empty
pprHsOuterFamEqnTyVarBndrs (HsOuterExplicit{hso_matchability = ma, hso_bndrs = qtvs}) =
  forAllLit <+> interppSP qtvs <> dot <+> pprForAllMatchability ma

-- | Prints the outermost @forall@ in a type signature if one is written.
-- If there is no outermost @forall@, nothing is printed.
pprHsOuterSigTyVarBndrs :: OutputableBndrId p
                        => HsOuterSigTyVarBndrs (GhcPass p) -> SDoc
pprHsOuterSigTyVarBndrs (HsOuterImplicit{}) = empty
pprHsOuterSigTyVarBndrs (HsOuterExplicit{hso_matchability = ma, hso_bndrs = bndrs}) =
  pprHsForAllTelescope ((mkHsForAllInvisTele noAnn bndrs) { hsf_matchability = ma })

-- | Prints a forall; When passed an empty list, prints @forall .@/@forall ->@
-- only when @-dppr-debug@ is enabled.
pprHsForAll :: forall p. OutputableBndrId p
            => HsForAllTelescope (GhcPass p)
            -> Maybe (LHsContext (GhcPass p)) -> SDoc
pprHsForAll tele cxt
  = pprHsForAllTelescope tele <+> pprLHsContext cxt

pprHsForAllTelescope :: forall p. OutputableBndrId p
                     => HsForAllTelescope (GhcPass p)
                     -> SDoc
pprHsForAllTelescope tele =
  case tele of
      HsForAllVis   { hsf_vis_bndrs   = qtvs } -> pp_forall (space <> arrow) qtvs
      HsForAllInvis { hsf_invis_bndrs = qtvs } -> pp_forall dot qtvs
  where
    pp_forall :: forall flag p. (OutputableBndrId p, OutputableBndrFlag flag p)
              => SDoc -> [LHsTyVarBndr flag (GhcPass p)] -> SDoc
    pp_forall separator qtvs
      | null qtvs, Nothing <- hsf_matchability tele = whenPprDebug (forAllLit <> separator)
  -- Note: to fix the PprRecordDotSyntax1 ppr roundtrip test, the <>
  -- below needs to be <+>. But it means 94 other test results need to
  -- be updated to match.
      | otherwise = forAllLit <+> interppSP qtvs <> separator <+> pprForAllMatchability (hsf_matchability tele)

-- | Print an annotation after the forall separator.
pprForAllMatchability :: OutputableBndrId p => Maybe (LHsType (GhcPass p)) -> SDoc
pprForAllMatchability = maybe empty (\ma -> char '@' <> ppr (parenthesizeHsType appPrec ma))

pprLHsContext :: (Foldable t, OutputableBndrId p)
              => t (LHsContext (GhcPass p)) -> SDoc
pprLHsContext = sep . map pprLHsContextAlways . toList

-- For use in a HsQualTy, which always gets printed if it exists.
pprLHsContextAlways :: (OutputableBndrId p)
                    => LHsContext (GhcPass p) -> SDoc
pprLHsContextAlways (L _ ctxt)
  = case hsc_ctxt ctxt of
      []       -> parens empty            <+> darrow
      [L _ ty] -> ppr_mono_ty ty          <+> darrow
      cs        -> parens (interpp'SP cs) <+> darrow

pprHsConDeclRecFields :: forall p. OutputableBndrId p
                 => [LHsConDeclRecField (GhcPass p)] -> SDoc
pprHsConDeclRecFields fields = braces (sep (punctuate comma (map ppr fields)))

-- Printing works more-or-less as for Types

pprHsType :: (OutputableBndrId p) => HsType (GhcPass p) -> SDoc
pprHsType ty = ppr_mono_ty ty

ppr_mono_lty :: OutputableBndrId p
             => LHsType (GhcPass p) -> SDoc
ppr_mono_lty ty = ppr_mono_ty (unLoc ty)

-- | Print a type section operator in its written infix position.
pprTypeSectionOp :: LHsType GhcPs -> SDoc
pprTypeSectionOp op = fromMaybe (ppr_mono_lty op) (ppr_infix_ty op)

ppr_mono_ty :: forall p. (OutputableBndrId p) => HsType (GhcPass p) -> SDoc
ppr_mono_ty (HsForAllTy { hst_tele = tele, hst_body = ty })
  = sep [pprHsForAll tele Nothing, ppr_mono_lty ty]

ppr_mono_ty (HsForEachTy { hst_xforeach = ann, hst_bndrs = bndrs, hst_body = ty })
  = sep [prefix, ppr_mono_lty ty]
  where
    binders = text "foreach" <+> sep (map (ppr_foreach_bndr . unLoc) bndrs)
    ppr_foreach_bndr bndr = case splitForEachBndrModifiers bndr of
      ([], _) -> ppr bndr
      (mods, HsBndrKind _ kind) ->
        wrap (ppr (tvb_var bndr) <+> pprLHsModifiers mods <+> dcolon <+> ppr kind)
      (mods, HsBndrNoKind _) ->
        wrap (ppr (tvb_var bndr) <+> pprLHsModifiers mods)
      where
        wrap | isInferredForEachBndr bndr = braces
             | otherwise                  = parens
    prefix = case hsForEachVisibility ann of
      VisibleDepFun _     -> binders <+> arrow
      InvisibleDepFun _ _ -> binders <> dot

ppr_mono_ty (HsQualTy { hst_ctxt = ctxt, hst_body = ty })
  = sep [pprLHsContextAlways ctxt, ppr_mono_lty ty]

ppr_mono_ty (HsTyVar _ prom (L _ name)) = pprOccWithTick Prefix prom name
ppr_mono_ty (HsFunTy _ mult ty1 ty2)    = ppr_fun_ty mult ty1 ty2
ppr_mono_ty (HsTupleTy _ con tys)
    -- Special-case unary boxed tuples so that they are pretty-printed as
    -- `Solo x`, not `(x)`
  | [ty] <- tys
  , BoxedTuple <- std_con
  = sep [text (mkTupleStr Boxed tcName 1), ppr_mono_lty ty]
  | otherwise
  = tupleParens std_con (pprWithCommas ppr tys)
  where std_con = case con of
                    HsUnboxedTuple -> UnboxedTuple
                    _              -> BoxedTuple
ppr_mono_ty (HsSumTy _ tys)
  = tupleParens UnboxedTuple (pprWithBars ppr tys)
ppr_mono_ty (HsKindSig _ ty kind)
  = ppr_mono_lty ty <+> dcolon <+> ppr kind
ppr_mono_ty (HsListTy _ ty)       = brackets (ppr_mono_lty ty)
ppr_mono_ty (HsIParamTy _ n ty)   = (ppr n <+> dcolon <+> ppr_mono_lty ty)
ppr_mono_ty (HsSpliceTy ext s)    =
    case ghcPass @p of
      GhcPs -> pprUntypedSplice True Nothing s
      GhcRn | HsUntypedSpliceNested n <- ext -> pprUntypedSplice True (Just n) s
      GhcRn | HsUntypedSpliceTop _ t  <- ext -> ppr t
      GhcTc -> pprUntypedSplice True Nothing s
ppr_mono_ty (HsExplicitListTy _ prom tys)
  | isPromoted prom = quote $ brackets (spaceIfSingleQuote $ interpp'SP tys)
  | otherwise       = brackets (interpp'SP tys)
ppr_mono_ty (HsExplicitTupleTy _ prom tys)
    -- Special-case unary boxed tuples so that they are pretty-printed as
    -- `'MkSolo x`, not `'(x)`
  | [ty] <- tys
  = quote_tuple prom $ sep [text (mkTupleStr Boxed dataName 1), ppr_mono_lty ty]
  | otherwise
  = quote_tuple prom $ parens (spaceIfSingleQuote $ interpp'SP tys)
ppr_mono_ty (HsTyLit _ t)       = ppr t
ppr_mono_ty (HsWildCardTy {})   = char '_'

ppr_mono_ty (HsStarTy _)        = starLit

ppr_mono_ty (HsAppTy _ fun_ty arg_ty)
  = hsep [ppr_mono_lty fun_ty, ppr_mono_lty arg_ty]
ppr_mono_ty (HsAppKindTy _ ty k)
  = ppr_mono_lty ty <+> char '@' <> ppr_mono_lty k
ppr_mono_ty (HsOpTy _ ty1 tyop ty2)
  | Just pp_op <- ppr_infix_ty tyop
  = sep [pp_ty1, sep [pp_op, pp_ty2]]
  | otherwise  -- This shouldn't happen unless the user constructs weird ASTs via the GHC API
  = hang (ppr tyop) 2 (sep [pp_ty1, pp_ty2])
  where
    pp_ty1 = ppr_mono_lty ty1
    pp_ty2 = ppr_mono_lty ty2
ppr_mono_ty (HsParTy _ ty)
  = parens (ppr_mono_lty ty)
  -- Put the parens in where the user did
  -- But we still use the precedence stuff to add parens because
  --    toHsType doesn't put in any HsParTys, so we may still need them

ppr_mono_ty (HsDocTy _ ty doc)
  = pprWithDoc doc $ ppr_mono_lty ty

ppr_mono_ty (XHsType t) = case ghcPass @p of
  GhcPs -> case t of
    HsCoreTy ty     -> ppr ty
    HsBangTy _ b ty -> ppr b <> ppr_mono_lty ty
    HsRecTy _ flds  -> pprHsConDeclRecFields (unLoc flds)
    HsTypeLambda _ vars body -> char '\\' <> hsep (map ppr vars) <+> arrow <+> ppr_mono_lty body
    HsTypeCase _ _ scrutinee alts ->
      text "case" <+> ppr_mono_lty scrutinee <+> text "of"
        $$ nest 2 (vcat [ppr_mono_lty pat <+> arrow <+> ppr_mono_lty rhs
                       | L _ (HsTypeCaseAlt pat _ rhs) <- alts])
    HsTypeIf (_, (beforeThen, beforeElse)) cond yes no ->
      let endSemi tok = if isJust tok then semi else empty
      in sep [ text "if" <+> ppr_mono_lty cond <> endSemi beforeThen
             , text "then" <+> ppr_mono_lty yes <> endSemi beforeElse
             , text "else" <+> ppr_mono_lty no ]
    HsTypeSectionL _ lhs op -> parens (ppr_mono_lty lhs <+> pprTypeSectionOp op)
    HsTypeSectionR _ op rhs -> parens (pprTypeSectionOp op <+> ppr_mono_lty rhs)
    HsTypeLamCase (_, keyword) _ alts ->
      let lam = text (either (const "\\case") (const "\\cases") keyword)
      in case alts of
        [] -> lam <+> braces empty
        _  -> lam $$ nest 2 (vcat [hsep (map ppr_mono_lty pats) <+> arrow <+> ppr_mono_lty rhs
                                   | L _ (HsTypeLamCaseAlt pats _ rhs) <- alts])
    HsTypeRange _ first next end ->
      brackets (ppr first <> maybe empty (\(_, n) -> comma <> ppr n) next <+> text ".." <+> ppr end)
    HsTypeListComp _ body qs ->
      brackets (ppr body <+> vbar <+> pprWithCommas ppr (NE.toList qs))
    HsTypeSumArm _ before payload after ->
      text "(#" <+> hsep (map (const vbar) before ++ [ppr_mono_lty payload]
                           ++ map (const vbar) after) <+> text "#)"
    HsTypeCaseHead name -> ppr name
    HsTypeSome _ binder domain body ->
      text "some" <+> parens (ppr binder <+> dcolon <+> ppr_mono_lty domain)
        <+> char '|' <+> ppr_mono_lty body
    HsTypeCaseAlias _ _ body -> ppr_mono_lty body
    HsTypeLambdaCheck vars body _ -> char '\\' <> hsep (map ppr vars) <+> arrow <+> ppr_mono_lty body
    HsTypeLetProductCheck _ _ body -> ppr_mono_lty body
    HsTypeExists (_, sep_tok) b body -> pprExistsTy (hsExistsTyFlag sep_tok) (ppr b) (ppr_mono_lty body)
    HsTypeLet _ brackets _ binds body ->
      let binding (L _ (HsTypeLetBind signature v _ rhs)) =
            [ppr sig <+> dcolon <+> ppr_mono_lty kind | (sig, _, kind, _) <- maybeToList signature]
              ++ [ppr v <+> equals <+> ppr_typelet_rhs rhs]
          binding (L _ (HsTypeLetPairBind pair_pat _ rhs)) =
            [pair pair_pat <+> equals <+> ppr_typelet_rhs rhs]
          binding (L _ (HsTypeLetSynBind name params _ rhs)) =
            [hsep (ppr name : map ppr params) <+> equals <+> ppr_typelet_rhs rhs]
          binding (L _ (HsTypeLetProductBind _ con fields _ rhs)) =
            [parens (hsep (ppr con : map field (NE.toList fields))) <+> equals <+> ppr_typelet_rhs rhs]
          pair (HsTypeLetPair _ left right) = parens (pprWithCommas field [left, right])
          field (HsTypeLetPatVar name) = ppr name
          field HsTypeLetPatWild{} = char '_'
          field (HsTypeLetPatPair nested) = pair (unLoc nested)
          bindings = concatMap binding (NE.toList binds)
          group = case brackets of
            Nothing -> vcat bindings
            Just _  -> vcat (zipWith (<+>) (lbrace : repeat semi) bindings ++ [rbrace])
      in sep [hang (text "let") 2 group, hang (text "in") 2 (ppr_mono_lty body)]
  GhcRn -> case t of
    HsCoreTyRn ty -> ppr ty
    HsGadtFieldRn field -> pprHsConDeclFieldNoMult field
    HsTypeCaseAliasRn _ body -> ppr_mono_lty body
    HsTypeLambdaQuoteRn vars body -> char '\\' <> hsep (map ppr vars) <+> arrow <+> ppr_mono_lty body
    HsTypeLambdaCheckRn vars body _ -> char '\\' <> hsep (map ppr vars) <+> arrow <+> ppr_mono_lty body
    HsTypeLetProductCheckRn _ _ body -> ppr_mono_lty body
    HsTypeCaseRn scrutinee rows ->
      text "case" <+> ppr_mono_lty scrutinee <+> text "of"
        <+> braces (sep (punctuate semi [ppr_mono_lty pat <+> arrow <+> ppr_mono_lty rhs
                                       | (_, pat, rhs) <- rows]))
    HsTypeExistsRn flag b body -> pprExistsTy flag (ppr b) (ppr_mono_lty body)
    HsTypeLetRn source v rhs body ->
      let lowered = text "let" <+> ppr v <+> equals <+> ppr_typelet_rhs rhs
                      <+> text "in" <+> ppr_mono_lty body
      in case source of
           Just (HsTypeLetSource original) -> ifPprDebug lowered (ppr_mono_ty original)
           Nothing -> lowered

-- | Parenthesize a lowered kind signature on a type let RHS.
ppr_typelet_rhs :: OutputableBndrId p => LHsType (GhcPass p) -> SDoc
ppr_typelet_rhs rhs@(L _ HsKindSig{}) = parens (ppr_mono_lty rhs)
ppr_typelet_rhs rhs = ppr_mono_lty rhs

-- | Classify the parsed existential separator.
hsExistsTyFlag :: Either (EpToken "|") (EpToken ".") -> ExistsTyFlag
hsExistsTyFlag (Left _) = ExplicitExists
hsExistsTyFlag (Right _) = ImplicitExists

ppr_infix_ty :: (OutputableBndrId p) => LHsType (GhcPass p) -> Maybe SDoc
ppr_infix_ty (L _ (HsTyVar _ prom (L _ op))) = Just (pprOccWithTick Infix prom op)
ppr_infix_ty (L _ (HsWildCardTy _)) = Just (text "`_`")
ppr_infix_ty _ = Nothing

--------------------------
ppr_fun_ty :: (OutputableBndrId p)
           => HsModifiedFunArr (GhcPass p) -> LHsType (GhcPass p) -> LHsType (GhcPass p) -> SDoc
ppr_fun_ty mult ty1 ty2
  = let p1 = ppr_mono_lty ty1
        p2 = ppr_mono_lty ty2
        arr = pprHsModifiedFunArr mult
    in
    sep [p1, arr <+> p2]

quote_tuple :: PromotionFlag -> SDoc -> SDoc
quote_tuple IsPromoted  doc = quote doc
quote_tuple NotPromoted doc = doc

--------------------------
-- | @'hsTypeNeedsParens' p t@ returns 'True' if the type @t@ needs parentheses
-- under precedence @p@.
hsTypeNeedsParens :: forall p. IsPass p => PprPrec -> HsType (GhcPass p) -> Bool
hsTypeNeedsParens p = go_hs_ty
  where
    go_hs_ty (HsForAllTy{})           = p >= funPrec
    go_hs_ty (HsForEachTy{})          = p >= funPrec
    go_hs_ty (HsQualTy{})             = p >= funPrec
    go_hs_ty (HsTyVar{})              = False
    go_hs_ty (HsFunTy{})              = p >= funPrec
    -- Special-case unary boxed tuple applications so that they are
    -- parenthesized as `Identity (Solo x)`, not `Identity Solo x` (#18612)
    -- See Note [One-tuples] in GHC.Builtin.WiredIn.Types
    go_hs_ty (HsTupleTy _ con [_])
      = case con of
          HsBoxedOrConstraintTuple   -> p >= appPrec
          HsUnboxedTuple             -> False
    go_hs_ty (HsTupleTy{})            = False
    go_hs_ty (HsSumTy{})              = False
    go_hs_ty (HsKindSig{})            = p >= sigPrec
    go_hs_ty (HsListTy{})             = False
    go_hs_ty (HsIParamTy{})           = p > topPrec
    go_hs_ty (HsSpliceTy{})           = False
    go_hs_ty (HsExplicitListTy{})     = False
    -- Special-case unary boxed tuple applications so that they are
    -- parenthesized as `Proxy ('MkSolo x)`, not `Proxy 'MkSolo x` (#18612)
    -- See Note [One-tuples] in GHC.Builtin.WiredIn.Types
    go_hs_ty (HsExplicitTupleTy _ _ [_])
                                      = p >= appPrec
    go_hs_ty (HsExplicitTupleTy{})    = False
    go_hs_ty (HsTyLit{})              = False
    go_hs_ty (HsWildCardTy{})         = False
    go_hs_ty (HsStarTy{})             = p >= starPrec
    go_hs_ty (HsAppTy{})              = p >= appPrec
    go_hs_ty (HsAppKindTy{})          = p >= appPrec
    go_hs_ty (HsOpTy{})               = p >= opPrec
    go_hs_ty (HsParTy{})              = False
    go_hs_ty (HsDocTy _ (L _ t) _)    = go_hs_ty t
    go_hs_ty (XHsType t)             = case ghcPass @p of
      GhcPs -> case t of
        HsCoreTy ty -> go_core_ty ty
        HsBangTy{}  -> p > topPrec
        HsRecTy{}   -> False
        HsTypeLambda{} -> p >= topPrec
        HsTypeLambdaCheck{} -> p >= topPrec
        HsTypeRange{} -> False
        HsTypeListComp{} -> False
        HsTypeSumArm{} -> False
        HsTypeCaseHead{} -> False
        HsTypeSome{} -> p >= topPrec
        HsTypeCaseAlias{} -> p >= topPrec
        HsTypeLetProductCheck _ _ body -> hsTypeNeedsParens p (unLoc body)
        HsTypeExists{} -> p >= funPrec
        HsTypeLet{} -> p >= topPrec
        HsTypeCase{} -> p >= topPrec
        HsTypeIf{} -> p >= topPrec
        HsTypeSectionL{} -> False
        HsTypeSectionR{} -> False
        HsTypeLamCase{} -> p >= topPrec
      GhcRn -> case t of
        HsCoreTyRn ty -> go_core_ty ty
        HsGadtFieldRn{} -> False
        HsTypeCaseAliasRn{} -> p >= topPrec
        HsTypeLambdaQuoteRn{} -> p >= topPrec
        HsTypeLambdaCheckRn{} -> p >= topPrec
        HsTypeLetProductCheckRn _ _ body -> hsTypeNeedsParens p (unLoc body)
        HsTypeCaseRn{} -> p >= topPrec
        HsTypeExistsRn{} -> p >= funPrec
        HsTypeLetRn{} -> p >= topPrec

    go_core_ty (TyVarTy{})    = False
    go_core_ty (TermVarTy{})  = False
    go_core_ty (TermAppTy{})  = p >= appPrec
    go_core_ty (ClassAppTy{}) = p >= appPrec
    go_core_ty (DepFunTy{})   = p >= funPrec
    go_core_ty (DepDictTy{})  = p >= funPrec
    go_core_ty (AppTy{})      = p >= appPrec
    go_core_ty (TyConApp _ args)
      | null args             = False
      | otherwise             = p >= appPrec
    go_core_ty (ExistsTy{})   = p >= funPrec
    go_core_ty (ForAllTy{})   = p >= funPrec
    go_core_ty (FunTy{})      = p >= funPrec
    go_core_ty (LitTy{})      = False
    go_core_ty (CastTy t _)   = go_core_ty t
    go_core_ty (CoercionTy{}) = False

-- | @'parenthesizeHsType' p ty@ checks if @'hsTypeNeedsParens' p ty@ is
-- true, and if so, surrounds @ty@ with an 'HsParTy'. Otherwise, it simply
-- returns @ty@.
parenthesizeHsType :: IsPass p => PprPrec -> LHsType (GhcPass p) -> LHsType (GhcPass p)
parenthesizeHsType p lty@(L loc ty)
  | hsTypeNeedsParens p ty = L loc (HsParTy noAnn lty)
  | otherwise              = lty

-- | @'parenthesizeHsContext' p ctxt@ checks if @ctxt@ is a single constraint
-- @c@ such that @'hsTypeNeedsParens' p c@ is true, and if so, surrounds @c@
-- with an 'HsParTy' to form a parenthesized @ctxt@. Otherwise, it simply
-- returns @ctxt@ unchanged.
parenthesizeHsContext :: IsPass p => PprPrec -> LHsContext (GhcPass p) -> LHsContext (GhcPass p)
parenthesizeHsContext p lctxt@(L loc (HsContext x ctxt)) =
  case ctxt of
    [c] -> L loc (HsContext x [parenthesizeHsType p c])
    _   -> lctxt -- Other contexts are already "parenthesized" by virtue of
                 -- being tuples.
{-
************************************************************************
*                                                                      *
\subsection{Anno instances}
*                                                                      *
************************************************************************
-}

type instance Anno (HsContextDetails (GhcPass p) a) = SrcSpanAnnA
type instance Anno (HsType (GhcPass p)) = SrcSpanAnnA
type instance Anno (HsSigType (GhcPass p)) = SrcSpanAnnA
type instance Anno (HsKind (GhcPass p)) = SrcSpanAnnA

type instance Anno (HsTyVarBndr _flag (GhcPass _)) = SrcSpanAnnA
  -- Explicit pass Anno instances needed because of the NoGhcTc field
type instance Anno (HsTyVarBndr _flag GhcPs) = SrcSpanAnnA
type instance Anno (HsTyVarBndr _flag GhcRn) = SrcSpanAnnA
type instance Anno (HsTyVarBndr _flag GhcTc) = SrcSpanAnnA

type instance Anno (HsOuterTyVarBndrs _ (GhcPass _)) = SrcSpanAnnA
type instance Anno HsIPName = EpAnnCO
type instance Anno (HsConDeclRecField (GhcPass p)) = SrcSpanAnnA

type instance Anno (FieldOcc (GhcPass p)) = SrcSpanAnnA
type instance Anno (HsModifierOf ty (GhcPass p)) = SrcSpanAnnA

type instance Anno (HsGadtTelescope (GhcPass p)) = SrcSpanAnnA
