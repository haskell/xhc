-- | Utility module for the pattern-match coverage checker.
module GHC.HsToCore.Pmc.Utils (

        tracePm, traceWhenFailPm, mkPmId,
        allPmCheckWarnings, overlapping, exhaustive, redundantBang,
        exhaustiveWarningFlag,
        isMatchContextPmChecked, isMatchContextPmChecked_SinglePat,
        needToRunPmCheck,
        retainedAbsurdForcedVars

    ) where

import GHC.Prelude

import GHC.Types.Basic (Origin(..), requiresPMC)
import GHC.Driver.DynFlags
import GHC.Hs
import GHC.Core.Type
import GHC.Data.FastString
import GHC.Data.IOEnv
import GHC.Data.Maybe
import GHC.Types.Id
import GHC.Types.Name
import GHC.Types.Unique.Supply
import GHC.Types.SrcLoc
import GHC.Utils.Outputable
import GHC.Utils.Logger
import GHC.HsToCore.Monad
import GHC.Core.Predicate (getEqPredTys_maybe, isPredTy)
import GHC.Core.TyCo.Rep (Type (TermVarTy))

import Control.Monad
import Data.List (transpose)

tracePm :: String -> SDoc -> DsM ()
tracePm herald doc = do
  logger  <- getLogger
  name_ppr_ctx <- mkNamePprCtxDs
  liftIO $ putDumpFileMaybe' logger name_ppr_ctx
            Opt_D_dump_ec_trace "" FormatText (text herald $$ (nest 2 doc))
{-# INLINE tracePm #-}  -- see Note [INLINE conditional tracing utilities]

traceWhenFailPm :: String -> SDoc -> MaybeT DsM a -> MaybeT DsM a
traceWhenFailPm herald doc act = MaybeT $ do
  mb_a <- runMaybeT act
  when (isNothing mb_a) $ tracePm herald doc
  pure mb_a
{-# INLINE traceWhenFailPm #-}  -- see Note [INLINE conditional tracing utilities]

-- | Generate a fresh `Id` of a given type
mkPmId :: Type -> DsM Id
mkPmId ty = getUniqueM >>= \unique ->
  let occname = mkVarOccFS $ fsLit "pm"
  in  return (mkUserLocalOrCoVar occname unique ManyTy ty noSrcSpan)
{-# NOINLINE mkPmId #-} -- We'll CPR deeply, that should be enough

-- | All warning flags that need to run the pattern match checker.
allPmCheckWarnings :: [WarningFlag]
allPmCheckWarnings =
  [ Opt_WarnIncompletePatterns
  , Opt_WarnIncompleteUniPatterns
  , Opt_WarnIncompletePatternsRecUpd
  , Opt_WarnOverlappingPatterns
  , Opt_WarnIncompleteRecordSelectors
  ]

-- | Check whether the redundancy checker should run (redundancy only)
overlapping :: DynFlags -> HsMatchContext fn -> Bool
-- See Note [Inaccessible warnings for record updates]
overlapping _      RecUpd = False
overlapping dflags _      = wopt Opt_WarnOverlappingPatterns dflags

-- | Check whether the exhaustiveness checker should run (exhaustiveness only)
exhaustive :: DynFlags -> HsMatchContext fn -> Bool
exhaustive  dflags = maybe False (`wopt` dflags) . exhaustiveWarningFlag

-- | Check whether unnecessary bangs should be warned about
redundantBang :: DynFlags -> Bool
redundantBang dflags = wopt Opt_WarnRedundantBangPatterns dflags

-- | Denotes whether an exhaustiveness check is supported, and if so,
-- via which 'WarningFlag' it's controlled.
-- Returns 'Nothing' if check is not supported.
exhaustiveWarningFlag :: HsMatchContext fn -> Maybe WarningFlag
exhaustiveWarningFlag FunRhs{}           = Just Opt_WarnIncompletePatterns
exhaustiveWarningFlag CaseAlt            = Just Opt_WarnIncompletePatterns
exhaustiveWarningFlag IfAlt              = Just Opt_WarnIncompletePatterns
exhaustiveWarningFlag (LamAlt LamSingle) = Just Opt_WarnIncompleteUniPatterns
exhaustiveWarningFlag (LamAlt _case)     = Just Opt_WarnIncompletePatterns
exhaustiveWarningFlag PatBindRhs         = Just Opt_WarnIncompleteUniPatterns
exhaustiveWarningFlag PatBindGuards      = Just Opt_WarnIncompletePatterns
exhaustiveWarningFlag (ArrowMatchCtxt c) = arrowMatchContextExhaustiveWarningFlag c
exhaustiveWarningFlag RecUpd             = Just Opt_WarnIncompletePatternsRecUpd
exhaustiveWarningFlag LazyPatCtx         = Just Opt_WarnIncompleteUniPatterns
exhaustiveWarningFlag ThPatSplice        = Nothing
exhaustiveWarningFlag PatSynCtx          = Nothing
exhaustiveWarningFlag ThPatQuote         = Nothing
-- Don't warn about incomplete patterns in list comprehensions, pattern guards
-- etc. They are often *supposed* to be incomplete
exhaustiveWarningFlag StmtCtxt{}         = Nothing

arrowMatchContextExhaustiveWarningFlag :: HsArrowMatchContext -> Maybe WarningFlag
arrowMatchContextExhaustiveWarningFlag = \ case
  ProcExpr              -> Just Opt_WarnIncompleteUniPatterns
  ArrowCaseAlt          -> Just Opt_WarnIncompletePatterns
  ArrowLamAlt LamSingle -> Just Opt_WarnIncompleteUniPatterns
  ArrowLamAlt _         -> Just Opt_WarnIncompletePatterns

-- | Check whether any part of pattern match checking is enabled for this
-- 'HsMatchContext' (does not matter whether it is the redundancy check or the
-- exhaustiveness check).
isMatchContextPmChecked :: DynFlags -> Origin -> HsMatchContext fn -> Bool
isMatchContextPmChecked dflags origin ctxt
  =  requiresPMC origin
  && (overlapping dflags ctxt || exhaustive dflags ctxt)

-- | Check whether exhaustivity checks are enabled for this 'HsMatchContext',
-- when dealing with a single pattern (using the 'matchSinglePatVar' function).
isMatchContextPmChecked_SinglePat :: DynFlags -> Origin -> HsMatchContext fn -> LPat GhcTc -> Bool
isMatchContextPmChecked_SinglePat dflags origin ctxt pat
  | not (needToRunPmCheck dflags origin)
  = False
  | StmtCtxt {} <- ctxt
  -- For @StmtCtxt@, we are interested in propagating pattern-match information
  -- but not in the actual outcome of pattern-match checking, so we skip
  -- if the pattern is "boring" (gives rise to no long-distance information).
  -- (This is done purely for runtime performance.)
  = not (isBoringHsPat pat) -- See Note [Boring patterns] in GHC.Hs.Pat.
  | otherwise
  = overlapping dflags ctxt || exhaustive dflags ctxt

-- | Return True when any of the pattern match warnings ('allPmCheckWarnings')
-- are enabled, in which case we need to run the pattern match checker.
needToRunPmCheck :: DynFlags -> Origin -> Bool
needToRunPmCheck dflags origin
  =  requiresPMC origin
  && any (`wopt` dflags) allPmCheckWarnings

{- Note [Inaccessible warnings for record updates]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Consider (#12957):

  data T a where
    T1 :: { x :: Int } -> T Bool
    T2 :: { x :: Int } -> T a
    T3 :: T a

  f :: T Char -> T a
  f r = r { x = 3 }

In GHC.Tc.Gen.Expr.desugarRecordUpd, we will conservatively generate a case
for T1 even though it's impossible:

  f r = case r of
          T1 x -> T1 3   -- Inaccessible branch
          T2 x -> T2 3
          _    -> error "Missing"

We don't want to warn about the inaccessible branch because the programmer
didn't put it there!  So we filter out the warning here.
The test case T12957a checks this.

The same can happen for long distance term constraints instead of type
constraints (#17783):

  data T = A { x :: Int } | B
  f r@A{} = r { x = 3 }
  f _     = B

Here, the long distance info from the FunRhs match (@r ~ A x@) will make the
clause matching on @B@ of the desugaring to @case@ redundant. It's generated
code that we don't want to warn about.
-}

{- Note [Implicit absurd clauses of retained matches]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A match group with a retained column can omit an impossible row:

  zip :: foreach (m n :: Nat) -> Vec a m -> Vec b n -> m :~: n -> Vec (a, b) m
  zip Zero     Zero     VNil         VNil         Refl = VNil
  zip (Succ m) (Succ n) (VCons x xs) (VCons y ys) Refl = ...

The row zip Zero (Succ _) _ _ w can occur only when w is bottom. Agda accepts
such a definition, because its coverage checker splits w and finds no
constructor. Haskell values can be bottom, so the desugarer evaluates the
proof instead. When no equation matches, it forces each inspected value
argument, from left to right, and then calls the ordinary pattern-match
failure. The omission relies on the proof w, so the program runs the proof
first, as an empty case on w does (Eisenberg's thesis, §3: equality proofs
must be run).

  * An argument is inspected when an equation matches it with a constructor
    pattern or a bang pattern. A variable, a wildcard or a lazy pattern does
    not inspect it. The compiler never forces an argument that no equation
    forces. When the type checker groups linear arguments into an inner
    dispatch, it puts a bang on the operand that the inner dispatch forces at
    once.
  * A retained column is a column with match variable x in which an
    equation has a constructor pattern with a proof TermVarTy x ~# 'K ys in
    its evidence. The type checker adds this proof only for a retained
    constructor pattern on a foreach binder, so a stock match group never
    has a retained column. The retained columns and the evidence arguments
    are not forced.
  * The rule uses only the program text. The result does not depend on the
    warning flags, which control whether the pattern-match checker runs.

The pattern-match checker models the forcing with the fact x ≁ ⊥ for each
forced x on the uncovered set, before it reports the missing equations.
matchWrapper also gives it the type of each evidence argument as a Given,
because the evidence holds in every row (for example co :: n' ~# 'Succ m in
the lambda of a dependent case). It
does not report a row that the forcing refutes. For other rows, the forcing
changes only which bottom value the failure gives.
See Note [Refuting absurd foreach branches via GADT indices] in
GHC.Tc.Gen.Match.
-}

-- | The match variables that the failure of a match group forces, from left
-- to right. See Note [Implicit absurd clauses of retained matches].
retainedAbsurdForcedVars :: [Id] -> [LMatch GhcTc (LHsExpr GhcTc)] -> [Id]
retainedAbsurdForcedVars vars matches
  -- The first test is cheap and fails for every stock match group.
  | any (any (retained_con (const True) . unLoc) . hsLMatchPats) matches
  , let columns = zip vars (transpose [ map unLoc (hsLMatchPats m) | m <- matches ])
        retained (v, col) = any (retained_con (== v)) col
  , any retained columns
  = [ v | c@(v, col) <- columns
        , not (isPredTy (varType v))
        , not (retained c)
        , any inspects col ]
  | otherwise = []
  where
    -- A constructor pattern on the column variable x with the proof
    -- TermVarTy x ~# 'K ys.
    retained_con this pat = case strip pat of
      ConPat { pat_con_ext = ConPatTc { cpt_dicts = dicts } } -> any (retained_proof this) dicts
      _                                                     -> False
    retained_proof this d
      | Just (_, TermVarTy x, _) <- getEqPredTys_maybe (varType d) = this x
      | otherwise                                                = False

    -- A constructor pattern or a bang pattern under transparent wrappers.
    inspects :: Pat GhcTc -> Bool
    inspects (ParPat _ (L _ p))        = inspects p
    inspects (SigPat _ (L _ p) _)      = inspects p
    inspects (AsPat _ _ (L _ p))       = inspects p
    inspects (XPat (CoPat _ p _))      = inspects p
    inspects (XPat (ExpansionPat _ p)) = inspects p
    inspects BangPat {}                = True
    inspects ConPat {}                 = True
    inspects _                         = False

    strip :: Pat GhcTc -> Pat GhcTc
    strip (ParPat _ (L _ p))        = strip p
    strip (BangPat _ (L _ p))       = strip p
    strip (AsPat _ _ (L _ p))       = strip p
    strip (SigPat _ (L _ p) _)      = strip p
    strip (XPat (CoPat _ p _))      = strip p
    strip (XPat (ExpansionPat _ p)) = strip p
    strip p                         = p
