{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE PatternSynonyms #-}

-- | The totality verdicts that a module records for its bindings, so that
-- importing modules can use them.
-- See Note [Totality verdicts in interfaces] in GHC.Tc.Gen.Totality.
module GHC.Types.Totality
  ( TotalityInfo
      ( TotalityUnchecked
      , TotalityFun
      , TotalityFunInfo
      , TotalityDFunInfo
      , TotalityDefault
      )
  , SizeBoundRel (..)
  , ProjBound (..)
  , CallbackArgBound (..)
  , SizeSummary (..)
  , maxSizeSummaryEntries
  , validSizeSummary
  , DictUsage (..)
  , DictParamFootprint
  , DFunFieldTotality (..)
  , maxDictUsageDepth
  , mergeDictUsage
  , nestPathUsage
  , lookupDictUsage
  , mergeDictFootprints
  , totalitySizeSummary
  , totalityDictFootprint
  , totalityInfoHasPendingBoot
  , totalityFunWithSummaries
  , dfunFieldWholeVerdict
  , pprDictParamFootprint
  , TotalityProvenance (..)
  , mkPluginTotalityProv
  , mergeTotalityProv
  , isPluginTotalityProv
  , TotalityAssumptions (..)
  , emptyTotalityAssumptions
  , isEmptyTotalityAssumptions
  , terminatingAssumptions
  , trustedAssumptions
  , mergeTotalityAssumptions
  , filterTotalityAssumptions
  , fillStrippedAssumptions
  , assumptionNames
  , pprTotalityAssumptions
  , TotalityVerdict (..)
  , ReasonKind (..)
  ) where

import GHC.Prelude

import GHC.Types.Name (Name, stableNameCmp)
import GHC.Utils.Binary
import GHC.Utils.Outputable

import Control.DeepSeq (NFData (..))
import Data.List (sort, sortBy)
import Data.Maybe (catMaybes, fromMaybe)
import qualified Data.Semigroup as Semi

-- | The recorded totality of one binding.
data TotalityInfo
  = TotalityUnchecked
    -- ^ The module did not record a verdict
  | TotalityFunInfo !TotalityVerdict !(Maybe SizeSummary) !DictParamFootprint
  | TotalityDFunInfo !TotalityVerdict ![DFunFieldTotality]
    -- ^ A dictionary function: its own verdict (checking own obligations such
    -- as recursion, positivity, or rewrite rules) and one summary per field of
    -- the dictionary, the superclasses and then the methods
  | TotalityDefault !TotalityVerdict !(Maybe [Int])
    -- ^ A default method: its verdict, and the methods that it selects from
    -- its dictionary ('Nothing' when the dictionary escapes)
  deriving Eq

-- | The verdict of a function, a value or a record selector.
-- Construction records the verdict alone. Matching also accepts entries with
-- a size summary or dictionary parameter footprints.
pattern TotalityFun :: TotalityVerdict -> TotalityInfo
pattern TotalityFun verdict <- TotalityFunInfo verdict _ _ where
  TotalityFun verdict = TotalityFunInfo verdict Nothing []

{-# COMPLETE TotalityUnchecked, TotalityFun, TotalityDFunInfo, TotalityDefault :: TotalityInfo #-}

-- | Whether a value-size bound is non-increasing (@<=@) or strictly
-- decreasing (@<@).
data SizeBoundRel = SizeLe | SizeLt
  deriving (Eq, Ord, Enum, Bounded)

-- | Size bound on one field of a single-constructor product result relative
-- to one Core value-argument slot.
data ProjBound = ProjBound
  { pbFieldIdx :: !Int
    -- ^ Zero-based non-coercion representation field index.
  , pbArgSlot  :: !Int
    -- ^ Zero-based Core value-argument slot.
  , pbRel      :: !SizeBoundRel
  }
  deriving (Eq, Ord)

-- | Size bound on one argument passed to a callback parameter relative to
-- one Core value-argument slot.
data CallbackArgBound = CallbackArgBound
  { cabCallbackSlot :: !Int
    -- ^ Zero-based Core value-argument slot of the callback.
  , cabParamIdx     :: !Int
    -- ^ Zero-based value-argument index passed to the callback.
  , cabRootSlot     :: !Int
    -- ^ Zero-based Core value-argument slot bounding that argument.
  , cabRel          :: !SizeBoundRel
  }
  deriving (Eq, Ord)

-- | Internal value-size summary for a binding verified total by the built-in
-- checker. Slots are zero-based Core value-argument positions that include
-- dictionaries and coercions and omit type arguments.
-- See Note [Internal size summaries] in GHC.Tc.Gen.Totality.SizeSummary.
data SizeSummary = SizeSummary
  { ssArity     :: !Int
  , ssResult    :: ![(Int, SizeBoundRel)]
    -- ^ Bounds @|res| rel |arg_i|@, sorted by slot with distinct keys.
  , ssProjs     :: ![ProjBound]
    -- ^ Bounds @|proj_k(res)| rel |arg_i|@, sorted with distinct @(k, i)@ keys.
  , ssCallbacks :: ![CallbackArgBound]
    -- ^ Bounds @|cb_arg_k| rel |arg_i|@, sorted and deduplicated.
  }
  deriving Eq

-- | Maximum total number of bound entries permitted in one 'SizeSummary'.
maxSizeSummaryEntries :: Int
maxSizeSummaryEntries = 64

-- | How a binding or dictionary-function field uses one class dictionary
-- parameter. 'DictWhole' requires every field of the dictionary.
-- 'DictFields' records a sorted, deduplicated list of projected field indices
-- (in 'classAllSelIds' order: superclasses, then methods) together with the
-- nested usage of each projected field. An empty list means the dictionary
-- parameter is unused.
data DictUsage
  = DictWhole
  | DictFields ![(Int, DictUsage)]
  deriving (Eq, Ord)

-- | Dictionary parameter footprints keyed by zero-based Core value-argument
-- slot (including dictionaries and coercions, omitting type arguments).
-- Entries are sorted by slot with distinct keys, and omit 'DictWhole' slots.
type DictParamFootprint = [(Int, DictUsage)]

-- | Recorded totality summary for one field of a dictionary function.
data DFunFieldTotality
  = DFunField !TotalityVerdict !DictParamFootprint
    -- ^ A method or opaque superclass field: its verdict and how it uses the
    -- enclosing dictionary function's dictionary parameters.
  | DFunSuperField !TotalityVerdict ![DFunFieldTotality] !DictParamFootprint
    -- ^ A superclass dictionary field backed by a known dictionary function:
    -- its whole-dictionary verdict, per-field summaries, and whole-dictionary
    -- parameter footprint.
  | DFunParamField !Int ![Int]
    -- ^ A superclass dictionary field that directly projects a path (possibly
    -- empty) from parameter slot @Int@ of the enclosing dictionary function.
  deriving Eq

-- | Maximum nesting depth for superclass projections in 'DictUsage' and
-- 'DFunFieldTotality'. Deeper accesses collapse conservatively to 'DictWhole'.
maxDictUsageDepth :: Int
maxDictUsageDepth = 8

-- | Combine two dictionary usages conservatively (lattice join).
mergeDictUsage :: DictUsage -> DictUsage -> DictUsage
mergeDictUsage = go 0
  where
    go :: Int -> DictUsage -> DictUsage -> DictUsage
    go _ DictWhole _ = DictWhole
    go _ _ DictWhole = DictWhole
    go d (DictFields xs) (DictFields ys)
      | d >= maxDictUsageDepth = DictWhole
      | otherwise              = DictFields (merge_list (d + 1) xs ys)

    merge_list _ [] bs = bs
    merge_list _ as [] = as
    merge_list d a@((i, u) : as) b@((j, v) : bs) = case compare i j of
      LT -> (i, trimDepth d u) : merge_list d as b
      GT -> (j, trimDepth d v) : merge_list d a bs
      EQ -> (i, go d u v)      : merge_list d as bs

    trimDepth :: Int -> DictUsage -> DictUsage
    trimDepth _ DictWhole = DictWhole
    trimDepth d (DictFields fs)
      | d >= maxDictUsageDepth = DictWhole
      | otherwise              = DictFields [ (k, trimDepth (d + 1) u) | (k, u) <- fs ]

-- | Wrap a dictionary usage under a superclass projection path.
-- Collapses conservatively to 'DictWhole' if the path exceeds 'maxDictUsageDepth'.
nestPathUsage :: [Int] -> DictUsage -> DictUsage
nestPathUsage path u0 = go 0 path
  where
    go _ [] = trim_at 0 u0
    go d (k : ks)
      | d >= maxDictUsageDepth = DictWhole
      | otherwise              = DictFields [(k, go (d + 1) ks)]

    trim_at d DictWhole = d `seq` DictWhole
    trim_at d (DictFields fs)
      | length path + d >= maxDictUsageDepth = DictWhole
      | otherwise = DictFields [ (k, trim_at (d + 1) u) | (k, u) <- fs ]

-- | Look up the usage of value-argument slot @slot@. Omitted slots default
-- conservatively to 'DictWhole'.
lookupDictUsage :: DictParamFootprint -> Int -> DictUsage
lookupDictUsage [] _ = DictWhole
lookupDictUsage ((k, u) : rest) slot = case compare k slot of
  LT -> lookupDictUsage rest slot
  EQ -> u
  GT -> DictWhole

-- | Combine two parameter footprints conservatively. Because omitted slots
-- mean 'DictWhole', a slot survives only when both footprints bound it.
mergeDictFootprints :: DictParamFootprint -> DictParamFootprint -> DictParamFootprint
mergeDictFootprints [] _ = []
mergeDictFootprints _ [] = []
mergeDictFootprints a@((i, u) : as) b@((j, v) : bs) = case compare i j of
  LT -> mergeDictFootprints as b
  GT -> mergeDictFootprints a bs
  EQ -> case mergeDictUsage u v of
    DictWhole -> mergeDictFootprints as bs
    u'        -> (i, u') : mergeDictFootprints as bs

-- | Get the internal value-size summary of a binding, if present.
totalitySizeSummary :: TotalityInfo -> Maybe SizeSummary
totalitySizeSummary (TotalityFunInfo _ summary _) = summary
totalitySizeSummary _                             = Nothing

-- | Get the dictionary parameter footprint of a binding, if present.
totalityDictFootprint :: TotalityInfo -> DictParamFootprint
totalityDictFootprint (TotalityFunInfo _ _ fp) = fp
totalityDictFootprint _                        = []

-- | Return 'True' when a 'TotalityInfo' contains any 'VerdictTotalPendingBoot'.
totalityInfoHasPendingBoot :: TotalityInfo -> Bool
totalityInfoHasPendingBoot = \case
  TotalityUnchecked       -> False
  TotalityFun v           -> verdictHasPending v
  TotalityDefault v _     -> verdictHasPending v
  TotalityDFunInfo own fs -> verdictHasPending own || any fieldHasPending fs
  where
    verdictHasPending VerdictTotalPendingBoot{} = True
    verdictHasPending _                         = False
    fieldHasPending (DFunField v _)         = verdictHasPending v
    fieldHasPending (DFunSuperField v fs _) = verdictHasPending v || any fieldHasPending fs
    fieldHasPending (DFunParamField _ _)    = False

-- | Record optional value-size and dictionary-parameter summaries alongside a
-- function verdict. Invalid or empty summaries are dropped conservatively.
totalityFunWithSummaries
  :: TotalityVerdict -> Maybe SizeSummary -> DictParamFootprint -> TotalityInfo
totalityFunWithSummaries verdict mb_summary fp =
  let summary' = case mb_summary of
        Just s | validSizeSummary verdict s -> Just s
        _                                   -> Nothing
      fp' = case verdict of
        VerdictTotal _               | validDictParamFootprint fp -> fp
        VerdictProductive _          | validDictParamFootprint fp -> fp
        VerdictTotalAssuming _       | validDictParamFootprint fp -> fp
        VerdictTotalPendingBoot {}   | validDictParamFootprint fp -> fp
        _                                                         -> []
  in TotalityFunInfo verdict summary' fp'

-- | Whole-field verdict of one dictionary-function field entry.
dfunFieldWholeVerdict :: DFunFieldTotality -> TotalityVerdict
dfunFieldWholeVerdict (DFunField v _)        = v
dfunFieldWholeVerdict (DFunSuperField v _ _) = v
dfunFieldWholeVerdict (DFunParamField _ _)   = VerdictTotal CoreTotalityProv

-- | Check that a 'SizeSummary' satisfies its structural invariants and belongs
-- to an unconditional built-in total verdict.
validSizeSummary :: TotalityVerdict -> SizeSummary -> Bool
validSizeSummary (VerdictTotal CoreTotalityProv) (SizeSummary arity res projs cbs) =
  arity > 0
  && total_entries > 0
  && total_entries <= maxSizeSummaryEntries
  && validRes (-1) res
  && validProjs Nothing projs
  && validCbs Nothing cbs
  where
    total_entries = length res + length projs + length cbs
    inBounds slot = slot >= 0 && slot < arity

    validRes _ [] = True
    validRes prev ((slot, _) : rest) =
      slot > prev && inBounds slot && validRes slot rest

    validProjs _ [] = True
    validProjs mb_prev (ProjBound k slot _ : rest) =
      k >= 0 && inBounds slot
      && maybe True (< (k, slot)) mb_prev
      && validProjs (Just (k, slot)) rest

    validCbs _ [] = True
    validCbs mb_prev (CallbackArgBound cb k root _ : rest) =
      inBounds cb && inBounds root && cb /= root && k >= 0
      && maybe True (< (cb, k, root)) mb_prev
      && validCbs (Just (cb, k, root)) rest
validSizeSummary _ _ = False

validDictUsage :: Int -> DictUsage -> Bool
validDictUsage _ DictWhole = True
validDictUsage d (DictFields fs) =
  d <= maxDictUsageDepth && go (-1) fs
  where
    go _ [] = True
    go prev ((k, u) : rest) =
      k > prev && validDictUsage (d + 1) u && go k rest

validDictParamFootprint :: DictParamFootprint -> Bool
validDictParamFootprint = go (-1)
  where
    go _ [] = True
    go prev ((slot, u) : rest) =
      slot > prev && u /= DictWhole && validDictUsage 0 u && go slot rest

validDFunFieldTotality :: Int -> DFunFieldTotality -> Bool
validDFunFieldTotality _ (DFunField _ fp) = validDictParamFootprint fp
validDFunFieldTotality d (DFunSuperField _ fs fp) =
  d < maxDictUsageDepth
  && validDictParamFootprint fp
  && all (validDFunFieldTotality (d + 1)) fs
validDFunFieldTotality _ (DFunParamField slot path) =
  slot >= 0 && length path <= maxDictUsageDepth && all (>= 0) path

-- | How a total verdict was established.
data TotalityProvenance
  = CoreTotalityProv
    -- ^ Verified by GHC's built-in totality checker.
  | PluginTotalityProv ![String]
    -- ^ Certified directly or transitively by one or more totality plugins.
    -- Non-empty, deduplicated, sorted lexicographically.
  deriving (Eq, Ord)

-- | Construct plugin provenance for one non-empty plugin identifier.
mkPluginTotalityProv :: String -> TotalityProvenance
mkPluginTotalityProv p = PluginTotalityProv [p]

-- | Merge two totality provenances. 'CoreTotalityProv' is the identity.
mergeTotalityProv :: TotalityProvenance -> TotalityProvenance -> TotalityProvenance
mergeTotalityProv CoreTotalityProv p = p
mergeTotalityProv p CoreTotalityProv = p
mergeTotalityProv a@(PluginTotalityProv [p]) (PluginTotalityProv [q])
  | p == q = a
mergeTotalityProv (PluginTotalityProv ps) (PluginTotalityProv qs) =
  PluginTotalityProv (dedupSorted (sort (ps ++ qs)))
  where
    dedupSorted [] = []
    dedupSorted [x] = [x]
    dedupSorted (x : y : xs)
      | x == y    = dedupSorted (y : xs)
      | otherwise = x : dedupSorted (y : xs)

-- | Return 'True' when a provenance records at least one totality plugin.
isPluginTotalityProv :: TotalityProvenance -> Bool
isPluginTotalityProv CoreTotalityProv       = False
isPluginTotalityProv (PluginTotalityProv _) = True

instance Semi.Semigroup TotalityProvenance where
  (<>) = mergeTotalityProv

instance Monoid TotalityProvenance where
  mempty = CoreTotalityProv

-- | Pragmas assumed to establish a conditional total verdict.
-- Each field is 'Nothing' when no assumption of that kind was used, and
-- 'Just ns' when at least one assumption of that kind was used (@ns@ is
-- sorted by 'stableNameCmp' and deduplicated; @Just []@ occurs when all
-- local names of that kind were stripped from an interface).
data TotalityAssumptions = TotalityAssumptions
  { taTerminating :: !(Maybe [Name])
  , taTrusted     :: !(Maybe [Name])
  }
  deriving Eq

emptyTotalityAssumptions :: TotalityAssumptions
emptyTotalityAssumptions = TotalityAssumptions Nothing Nothing

isEmptyTotalityAssumptions :: TotalityAssumptions -> Bool
isEmptyTotalityAssumptions (TotalityAssumptions Nothing Nothing) = True
isEmptyTotalityAssumptions _                                   = False

terminatingAssumptions :: [Name] -> TotalityAssumptions
terminatingAssumptions ns = TotalityAssumptions (Just (nubSortAssumpNames ns)) Nothing

trustedAssumptions :: [Name] -> TotalityAssumptions
trustedAssumptions ns = TotalityAssumptions Nothing (Just (nubSortAssumpNames ns))

-- | Merge two assumption records conservatively.
mergeTotalityAssumptions :: TotalityAssumptions -> TotalityAssumptions -> TotalityAssumptions
mergeTotalityAssumptions (TotalityAssumptions a1 b1) (TotalityAssumptions a2 b2) =
  TotalityAssumptions (mergeField a1 a2) (mergeField b1 b2)
  where
    mergeField Nothing y           = y
    mergeField x Nothing           = x
    mergeField (Just xs) (Just ys) = Just (nubSortAssumpNames (xs ++ ys))

-- | Filter assumption names while preserving whether each pragma kind was used.
filterTotalityAssumptions :: (Name -> Bool) -> TotalityAssumptions -> TotalityAssumptions
filterTotalityAssumptions keep (TotalityAssumptions a b) =
  TotalityAssumptions (fmap (filter keep) a) (fmap (filter keep) b)

-- | Replace any stripped empty name list with a fallback external name.
fillStrippedAssumptions :: Name -> TotalityAssumptions -> TotalityAssumptions
fillStrippedAssumptions fallback (TotalityAssumptions a b) =
  TotalityAssumptions (fill a) (fill b)
  where
    fill (Just []) = Just [fallback]
    fill other     = other

-- | Collect every external name referenced by a 'TotalityAssumptions'.
assumptionNames :: TotalityAssumptions -> [Name]
assumptionNames (TotalityAssumptions a b) =
  fromMaybe [] a ++ fromMaybe [] b

-- | Pretty-print assumption kinds and names.
pprTotalityAssumptions :: (Name -> SDoc) -> TotalityAssumptions -> SDoc
pprTotalityAssumptions ppr_nm (TotalityAssumptions m_term m_trust) =
  hsep (punctuate comma (catMaybes
    [ one "TERMINATING" m_term
    , one "TRUSTED" m_trust
    ]))
  where
    one label (Just []) = Just (text label)
    one label (Just ns) = Just (text label <+> parens (pprWithCommas ppr_nm ns))
    one _     Nothing   = Nothing

nubSortAssumpNames :: [Name] -> [Name]
nubSortAssumpNames = dedup . sortBy stableNameCmp
  where
    dedup []       = []
    dedup [x]      = [x]
    dedup (x:y:xs)
      | x == y     = dedup (y:xs)
      | otherwise  = x : dedup (y:xs)

instance Semi.Semigroup TotalityAssumptions where
  (<>) = mergeTotalityAssumptions

instance Monoid TotalityAssumptions where
  mempty = emptyTotalityAssumptions

-- | Whether a binding is total, productive (guarded coinductive), total
-- assuming pragmas, definitely partial (not total), or unverified (unknown).
data TotalityVerdict
  = VerdictTotal !TotalityProvenance
    -- ^ Proven total by GHC's built-in checker or a totality plugin.
  | VerdictProductive !TotalityProvenance
    -- ^ Proven productive (guarded corecursion on a coinductive datatype).
  | VerdictTotalAssuming !TotalityAssumptions
    -- ^ Total assuming the recorded TERMINATING or TRUSTED pragmas.
  | VerdictTotalPendingBoot !TotalityProvenance !TotalityAssumptions ![Name]
    -- ^ Verified total (with the given provenance and pragma assumptions)
    -- except for the non-empty, sorted, deduplicated list of external
    -- @{-# SOURCE #-}@-imported (or transitive pending-boot) dependencies.
    -- Downstream modules discharge these against the real @.hi@ interfaces
    -- with an acyclic DFS.
    -- See Note [Deferred boot-import totality verdicts] in GHC.Tc.Gen.Totality.
  | VerdictNotTotal !ReasonKind !(Maybe Name)
    -- ^ Definitely partial or refuted (unconditional bottom, explicit
    -- PARTIAL pragma, or refuted by a totality-checking plugin).
  | VerdictUnknown !ReasonKind !(Maybe Name)
    -- ^ Could not verify totality (for example SCT no-decrease, branch-local
    -- bottom or missing cases, unchecked import, FFI, or plugin unknown).
  deriving Eq

-- | The kinds of reason why a binding is not verified as total.
data ReasonKind
  = ReasonMissingCases
  | ReasonPartialSelector
  | ReasonCallsBottom
  | ReasonDeferredTypeError
  | ReasonMissingRecordField
  | ReasonNonPositiveType
  | ReasonEscapingRecursion
  | ReasonNoDecrease
  | ReasonTooManyGraphs
  | ReasonRuleHead
  | ReasonCallsNotTotal
  | ReasonCallsUnchecked
  | ReasonInstance
  | ReasonForeignCall
  | ReasonUnsafe
  | ReasonLargeElim
  | ReasonUnsupported
  | ReasonSourceImport
  | ReasonPluginRefuted
  | ReasonLargeProjection
  deriving (Eq, Enum, Bounded)

instance Outputable TotalityInfo where
  ppr TotalityUnchecked       = text "unchecked"
  ppr (TotalityFun v)         = ppr v
  ppr (TotalityDFunInfo own fs)
    | VerdictTotal CoreTotalityProv <- own
    = text "dfun" <+> brackets (pprWithCommas ppr fs)
    | otherwise
    = text "dfun" <+> ppr own <+> brackets (pprWithCommas ppr fs)
  ppr (TotalityDefault v sel) = text "default" <+> ppr v <+> maybe (text "escapes") ppr sel

instance Outputable DictUsage where
  ppr DictWhole       = char '*'
  ppr (DictFields fs) = brackets (pprWithCommas ppr_entry fs)
    where
      ppr_entry (k, DictWhole) = int k
      ppr_entry (k, u)         = int k <> colon <> ppr u

-- | Pretty-print a dictionary parameter footprint.
pprDictParamFootprint :: DictParamFootprint -> SDoc
pprDictParamFootprint fp =
  braces (pprWithCommas (\(slot, u) -> int slot <+> text "->" <+> ppr u) fp)

instance Outputable DFunFieldTotality where
  ppr (DFunField v []) = ppr v
  ppr (DFunField v fp) = ppr v <+> pprDictParamFootprint fp
  ppr (DFunSuperField v fs fp) =
    text "super" <+> parens (ppr v) <+> brackets (pprWithCommas ppr fs)
      <> if null fp then empty else space <> pprDictParamFootprint fp
  ppr (DFunParamField slot [])   = text "param" <+> int slot
  ppr (DFunParamField slot path) = text "param" <+> int slot <> ppr path

instance Outputable SizeBoundRel where
  ppr SizeLe = text "<="
  ppr SizeLt = text "<"

instance Outputable ProjBound where
  ppr (ProjBound k slot rel) =
    text "proj" <> int k <+> ppr rel <+> char '#' <> int slot

instance Outputable CallbackArgBound where
  ppr (CallbackArgBound cb k root rel) =
    text "cb" <> int cb <> parens (int k) <+> ppr rel <+> char '#' <> int root

instance Outputable SizeSummary where
  ppr (SizeSummary arity res projs cbs) =
    braces (pprWithCommas id $
      (text "arity" <+> equals <+> int arity)
      : [ text "res" <+> brackets (pprWithCommas ppr_res res) | not (null res) ]
      ++ [ text "projs" <+> brackets (pprWithCommas ppr projs) | not (null projs) ]
      ++ [ text "callbacks" <+> brackets (pprWithCommas ppr cbs) | not (null cbs) ])
    where
      ppr_res (slot, rel) = ppr rel <+> char '#' <> int slot

instance Outputable TotalityProvenance where
  ppr CoreTotalityProv        = text "core"
  ppr (PluginTotalityProv ps) = parens (text "plugin" <+> brackets (pprWithCommas text ps))

instance Outputable TotalityVerdict where
  ppr (VerdictTotal CoreTotalityProv)        = text "total"
  ppr (VerdictTotal (PluginTotalityProv ps)) =
    text "total" <+> parens (text "plugin" <+> brackets (pprWithCommas text ps))
  ppr (VerdictProductive CoreTotalityProv)        = text "productive"
  ppr (VerdictProductive (PluginTotalityProv ps)) =
    text "productive" <+> parens (text "plugin" <+> brackets (pprWithCommas text ps))
  ppr (VerdictTotalAssuming ta)   = text "total assuming" <+> pprTotalityAssumptions ppr ta
  ppr (VerdictTotalPendingBoot prov ta bs) =
    text "total pending boot"
      <+> brackets (pprWithCommas ppr bs)
      <> (case prov of
            CoreTotalityProv      -> empty
            PluginTotalityProv ps -> space <> parens (text "plugin" <+> brackets (pprWithCommas text ps)))
      <> (if isEmptyTotalityAssumptions ta
            then empty
            else space <> text "assuming" <+> pprTotalityAssumptions ppr ta)
  ppr (VerdictNotTotal k culprit) = text "not total" <+> parens (ppr k <> maybe empty ((space <>) . ppr) culprit)
  ppr (VerdictUnknown k culprit)  = text "unknown" <+> parens (ppr k <> maybe empty ((space <>) . ppr) culprit)

instance Outputable ReasonKind where
  ppr k = text $ case k of
    ReasonMissingCases       -> "missing-cases"
    ReasonPartialSelector    -> "partial-selector"
    ReasonCallsBottom        -> "calls-bottom"
    ReasonDeferredTypeError  -> "deferred-type-error"
    ReasonMissingRecordField -> "missing-record-field"
    ReasonNonPositiveType    -> "non-positive-type"
    ReasonLargeProjection    -> "large-projection"
    ReasonEscapingRecursion  -> "escaping-recursion"
    ReasonNoDecrease         -> "no-decrease"
    ReasonTooManyGraphs      -> "too-many-graphs"
    ReasonRuleHead           -> "rule-head"
    ReasonCallsNotTotal      -> "calls-not-total"
    ReasonCallsUnchecked     -> "calls-unchecked"
    ReasonInstance           -> "instance"
    ReasonForeignCall        -> "foreign-call"
    ReasonUnsafe             -> "unsafe"
    ReasonLargeElim          -> "large-elimination"
    ReasonUnsupported        -> "unsupported"
    ReasonSourceImport       -> "source-import"
    ReasonPluginRefuted      -> "plugin-refuted"

instance NFData TotalityInfo where
  rnf TotalityUnchecked              = ()
  rnf (TotalityFunInfo v summary fp) = rnf v `seq` rnf summary `seq` rnf fp
  rnf (TotalityDFunInfo own fs)      = rnf own `seq` rnf fs
  rnf (TotalityDefault v sel)        = rnf v `seq` rnf sel

instance NFData SizeBoundRel where
  rnf r = r `seq` ()

instance NFData ProjBound where
  rnf pb = pb `seq` ()

instance NFData CallbackArgBound where
  rnf cab = cab `seq` ()

instance NFData SizeSummary where
  rnf (SizeSummary arity res projs cbs) =
    arity `seq` rnf res `seq` rnf projs `seq` rnf cbs

instance NFData DictUsage where
  rnf DictWhole       = ()
  rnf (DictFields fs) = rnf fs

instance NFData DFunFieldTotality where
  rnf (DFunField v fp)          = rnf v `seq` rnf fp
  rnf (DFunSuperField v fs fp)  = rnf v `seq` rnf fs `seq` rnf fp
  rnf (DFunParamField slot p)   = slot `seq` rnf p

instance NFData TotalityProvenance where
  rnf CoreTotalityProv        = ()
  rnf (PluginTotalityProv ps) = rnf ps

instance NFData TotalityAssumptions where
  rnf (TotalityAssumptions a b) = rnf a `seq` rnf b

instance NFData TotalityVerdict where
  rnf (VerdictTotal p)                   = rnf p
  rnf (VerdictProductive p)              = rnf p
  rnf (VerdictTotalAssuming ta)          = rnf ta
  rnf (VerdictTotalPendingBoot p ta bs)  = rnf p `seq` rnf ta `seq` rnf bs
  rnf (VerdictNotTotal k culprit)        = k `seq` rnf culprit
  rnf (VerdictUnknown k culprit)         = k `seq` rnf culprit

instance Binary DictUsage where
  put_ bh DictWhole       = putByte bh 0
  put_ bh (DictFields fs) = putByte bh 1 >> put_ bh fs
  get bh = getByte bh >>= \case
    0 -> pure DictWhole
    1 -> DictFields <$> get bh
    _ -> fail "Invalid dictionary usage tag"

instance Binary DFunFieldTotality where
  put_ bh (DFunField v fp)         = putByte bh 0 >> put_ bh v >> put_ bh fp
  put_ bh (DFunSuperField v fs fp) = putByte bh 1 >> put_ bh v >> put_ bh fs >> put_ bh fp
  put_ bh (DFunParamField slot p)  = putByte bh 2 >> put_ bh slot >> put_ bh p
  get bh = getByte bh >>= \case
    0 -> DFunField <$> get bh <*> get bh
    1 -> DFunSuperField <$> get bh <*> get bh <*> get bh
    2 -> DFunParamField <$> get bh <*> get bh
    _ -> fail "Invalid DFun field totality tag"

instance Binary SizeBoundRel where
  put_ bh SizeLe = putByte bh 0
  put_ bh SizeLt = putByte bh 1
  get bh = getByte bh >>= \case
    0 -> pure SizeLe
    1 -> pure SizeLt
    _ -> fail "Invalid size bound relation tag"

instance Binary ProjBound where
  put_ bh (ProjBound k slot rel) = put_ bh k >> put_ bh slot >> put_ bh rel
  get bh = ProjBound <$> get bh <*> get bh <*> get bh

instance Binary CallbackArgBound where
  put_ bh (CallbackArgBound cb k root rel) =
    put_ bh cb >> put_ bh k >> put_ bh root >> put_ bh rel
  get bh = CallbackArgBound <$> get bh <*> get bh <*> get bh <*> get bh

instance Binary SizeSummary where
  put_ bh (SizeSummary arity res projs cbs) =
    put_ bh arity >> put_ bh res >> put_ bh projs >> put_ bh cbs
  get bh = SizeSummary <$> get bh <*> get bh <*> get bh <*> get bh

instance Binary TotalityInfo where
  -- Keep compact tags when optional summaries are absent.
  put_ bh TotalityUnchecked              = putByte bh 0
  put_ bh (TotalityFunInfo v Nothing []) = putByte bh 1 >> put_ bh v
  put_ bh (TotalityDFunInfo own fs)      = putByte bh 2 >> put_ bh own >> put_ bh fs
  put_ bh (TotalityDefault v sel)        = putByte bh 3 >> put_ bh v >> put_ bh sel
  put_ bh (TotalityFunInfo v (Just summary) []) = do
    putByte bh 4
    put_ bh v
    put_ bh summary
  put_ bh (TotalityFunInfo v Nothing fp) = do
    putByte bh 5
    put_ bh v
    put_ bh fp
  put_ bh (TotalityFunInfo v (Just summary) fp) = do
    putByte bh 6
    put_ bh v
    put_ bh summary
    put_ bh fp
  get bh = getByte bh >>= \case
    0 -> pure TotalityUnchecked
    1 -> TotalityFun <$> get bh
    2 -> do
      own <- get bh
      fs  <- get bh
      if all (validDFunFieldTotality 0) fs
        then pure (TotalityDFunInfo own fs)
        else fail "Invalid dictionary function totality summary"
    3 -> TotalityDefault <$> get bh <*> get bh
    4 -> do
      verdict <- get bh
      summary <- get bh
      if validSizeSummary verdict summary
        then pure (TotalityFunInfo verdict (Just summary) [])
        else fail "Invalid totality size summary"
    5 -> do
      verdict <- get bh
      fp      <- get bh
      if not (null fp) && validDictParamFootprint fp
        then pure (TotalityFunInfo verdict Nothing fp)
        else fail "Invalid totality dictionary footprint"
    6 -> do
      verdict <- get bh
      summary <- get bh
      fp      <- get bh
      if validSizeSummary verdict summary && not (null fp) && validDictParamFootprint fp
        then pure (TotalityFunInfo verdict (Just summary) fp)
        else fail "Invalid totality size and dictionary summaries"
    _ -> fail "Invalid totality information tag"

instance Binary TotalityAssumptions where
  put_ bh (TotalityAssumptions a b) = put_ bh a >> put_ bh b
  get bh = TotalityAssumptions <$> get bh <*> get bh

instance Binary TotalityVerdict where
  put_ bh (VerdictTotal CoreTotalityProv)        = putByte bh 0
  put_ bh (VerdictNotTotal k culprit)            = putByte bh 1 >> put_ bh k >> put_ bh culprit
  put_ bh (VerdictTotalAssuming ta)              = putByte bh 2 >> put_ bh ta
  put_ bh (VerdictTotal (PluginTotalityProv ps)) = putByte bh 3 >> put_ bh ps
  put_ bh (VerdictUnknown k culprit)             = putByte bh 4 >> put_ bh k >> put_ bh culprit
  put_ bh (VerdictTotalPendingBoot prov ta bs)   =
    putByte bh 5 >> put_ bh prov >> put_ bh ta >> put_ bh bs
  put_ bh (VerdictProductive prov)               = putByte bh 6 >> put_ bh prov
  get bh = getByte bh >>= \case
    0 -> pure (VerdictTotal CoreTotalityProv)
    1 -> VerdictNotTotal <$> get bh <*> get bh
    2 -> VerdictTotalAssuming <$> get bh
    3 -> VerdictTotal . PluginTotalityProv <$> get bh
    4 -> VerdictUnknown <$> get bh <*> get bh
    5 -> do
      prov <- get bh
      ta   <- get bh
      bs   <- get bh
      if null bs
        then fail "Invalid empty pending boot totality verdict"
        else pure (VerdictTotalPendingBoot prov ta bs)
    6 -> VerdictProductive <$> get bh
    _ -> fail "Invalid totality verdict tag"

instance Binary TotalityProvenance where
  put_ bh CoreTotalityProv        = putByte bh 0
  put_ bh (PluginTotalityProv ps) = putByte bh 1 >> put_ bh ps
  get bh = getByte bh >>= \case
    0 -> pure CoreTotalityProv
    1 -> PluginTotalityProv <$> get bh
    _ -> fail "Invalid totality provenance tag"

instance Binary ReasonKind where
  put_ bh k = putByte bh (fromIntegral (fromEnum k))
  get bh = toEnum . fromIntegral <$> getByte bh
