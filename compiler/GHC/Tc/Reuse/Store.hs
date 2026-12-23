-- | Collect the definitions of a module that GHC can store.
module GHC.Tc.Reuse.Store
  ( collectDefinitions
  ) where

import GHC.Prelude

import GHC.Data.Bag (bagToList, isEmptyBag)
import GHC.Driver.DynFlags (DynFlags, GeneralFlag(Opt_CheckReusedDefinitions), gopt)
import GHC.Driver.Env (HscEnv, hscEPS, hsc_dflags)
import GHC.Driver.Ppr (showSDoc)
import GHC.Hs
import GHC.HsToCore.Errors.Types (DsMessage)
import GHC.Iface.Syntax (freeNamesIfExpr)
import GHC.Tc.Gen.SourceTable (nominalBindPrecheck, readEmbSpec)
import GHC.Tc.Gen.Totality.Scan
import GHC.Tc.Reuse.File (definitionHash)
import GHC.Tc.Reuse.Group (whyNotStored, untrackedUses, reachesUntrackedUse)
import GHC.Tc.Reuse.State
import GHC.Tc.Types (TcGblEnv(..))
import GHC.Tc.Types.Evidence (TcEvBinds(..))
import GHC.Types.Error (Messages, errMsgSpan, getMessages)
import GHC.Types.Id (idName)
import GHC.Types.Name (Name, nameIsLocalOrFrom, stableNameCmp)
import GHC.Types.Name.Env
import GHC.Types.Name.Reader (greName)
import GHC.Types.Name.Set (NameSet, filterNameSet, nameSetElemsStable)
import GHC.Types.SrcLoc
import GHC.Unit.External (eps_complete_matches)
import GHC.Unit.Module (Module)
import GHC.Utils.Outputable
import GHC.Utils.Panic (GhcException(ProgramError), throwGhcExceptionIO)

import Control.Monad (unless)
import Data.Either (rights)
import Data.Foldable (for_)
import Data.List (sortBy)
import Data.Maybe (isJust, mapMaybe)

-- | Keep the results of the module that GHC can store, after the desugarer. The
-- messages are all messages of the desugarer and of the coverage checker.
--
-- GHC stores a function only if its check gave no message, because a reused function
-- gives none. A message belongs to the function around its position. If a message is
-- outside all bindings, GHC does not know where it belongs and stores nothing.
collectDefinitions :: HscEnv -> TcGblEnv -> Messages DsMessage -> IO ()
collectDefinitions hsc_env env messages = for_ (tcg_reuse env) $ \st -> do
    source  <- sourceHashes st
    checked <- checkedDefinitions st
    forms   <- coreForms st
    reused  <- reusedDefinitions st
    eps     <- hscEPS hsc_env
    let found = mkNameEnv [ (cd_name def, def) | def <- checked ]
        binds = mkNameEnv [ (idName v, bind) | bind <- tcg_binds env
                                             , v <- collectHsBindBinders CollNoDictBinders (unLoc bind) ]
        spans     = map (locA . getLoc) (tcg_binds env)
        reported  = map errMsgSpan (bagToList (getMessages messages))
        placed    = all (\at -> any (at `isSubspanOf`) spans) reported
        silent at = not (any (`isSubspanOf` at) reported)
        facts     = sourceFacts (tcg_semantic_mod env) (enablePmcFlags (hsc_dflags hsc_env))
                                (completeMatchNames (tcg_complete_match_env env ++ eps_complete_matches eps))
        missing   = untrackedUses (tcg_semantic_mod env) (maybe [] sh_definitions source) found forms
        store def
          | reachesUntrackedUse missing def = Nothing
          | Just old <- lookupNameEnv reused (ds_name def), not compare_only = Just old
          | Nothing <- whyNotStored (tcg_semantic_mod env) def checked_def shapes
          , Just c <- checked_def, Just hash <- ds_hash def, Just visible <- cd_visible c
          , Just [form] <- rights <$> shapes
          , let core = cf_core form
          , Just bind <- lookupNameEnv binds (ds_name def), silent (locA (getLoc bind))
          , Just known <- facts (nameSetElemsStable (filterNameSet local (freeNamesIfExpr core))) bind
          = Just StoredDefinition { st_name = ds_name def, st_source = hash, st_visible = visible
                                  , st_layout = if cf_has_position form then ds_layout def else Nothing
                                  , st_core = core, st_facts = known, st_uses = storedUses (ds_name def) (cd_uses c) }
          | otherwise = Nothing
          where checked_def = lookupNameEnv found (ds_name def)
                shapes      = lookupNameEnv forms (ds_name def)
        local = nameIsLocalOrFrom (tcg_semantic_mod env)
        compare_only = gopt Opt_CheckReusedDefinitions (hsc_dflags hsc_env)
        new = case source of
          Just hashes | isJust (sh_rest hashes), placed -> mapMaybe store (sh_definitions hashes)
          _ -> []
        -- GHC would have reused these, but a new check has another result.
        wrong = [ name | compare_only, old <- nonDetNameEnvElts reused, let name = st_name old
                       , fmap definitionHash (lookupNameEnv (mkNameEnv [ (st_name def, def) | def <- new ]) name)
                         /= Just (definitionHash old) ]
    unless (null wrong) $ throwGhcExceptionIO $ ProgramError $ showSDoc (hsc_dflags hsc_env) $
      text "-dcheck-reused-definitions: a new check has another result for"
        <+> pprWithCommas ppr (sortBy stableNameCmp wrong)
    setNewDefinitions st new

{- Note [Coverage of stored definitions]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A stored function has no patterns. The scanner can say which matches would
get a coverage check, but it cannot say whether the check succeeded. An edit
can add a TOTAL pragma to a caller, or introduce a call to funext. Either
change can start the first totality check of the stored function.

So 'GHC.HsToCore.deSugar' also runs the shared coverage check when GHC can
store definitions. 'dsTopLHsBinds' records failures for each binding, even
for generated matches that give no warning. Use the raw messages before
filtering warnings.

Some bindings need a private desugaring without COMPLETE pragmas or rewrite
rules. A COMPLETE pragma can hide a missing constructor even in an empty
case. Rewrite rules can change a list literal to a call to build. If the
module needs no binding audit, 'checkStoredCoverage' in GHC.Tc.Gen.Totality
checks these candidates privately. A coverage failure prevents storage.
So does a second form of Core, because the cache holds only one form.
-}

-- | What later passes read from the syntax of a checked function. 'Nothing' if they
-- need more than 'SourceFacts' has.
-- See Note [Stand-in for a reused definition] in GHC.Hs.Expr.
sourceFacts :: Module -> DynFlags -> NameSet -> [Name] -> LHsBind GhcTc -> Maybe SourceFacts
sourceFacts this_mod dflags complete_names mentions bind
  | isJust (readEmbSpec (unLoc bind)) = Nothing
  | has_equations (Just this_mod) /= has_equations Nothing = Nothing
  | otherwise = Just SourceFacts
      { sf_has_equations = has_equations Nothing
      , sf_list_rewrite = bs_list_rewrite scan, sf_uses_complete = bs_uses_complete scan
      , sf_has_pat_error = bs_has_pat_error scan, sf_all_checked = bs_all_checked scan
      , sf_mentions = mentions }
  where
    scan = scanBindForTotality True dflags complete_names bind
    -- The certifier of source tables refuses a function with evidence of its own.
    has_equations codata = case nominalBindPrecheck codata (unLoc bind) of
      Just (_, _, evidence) -> all empty evidence
      Nothing               -> False
    empty (EvBinds evs) = isEmptyBag evs
    empty TcEvBinds{}   = False

storedUses :: Name -> SourceUses -> StoredUses
storedUses name uses = StoredUses
    { su_tables = names so_tables, su_evaluated = names so_evaluated, su_bodies = names so_bodies
    , su_type_heads = names so_type_heads, su_keep = names so_keep
    , su_imports = map greName (so_imports uses)
    , su_asked_rules = so_asked_rules uses, su_close_co = so_close_co uses
    -- 'whyCheckNotStored' ensures that these names are all names of the two environments.
    , su_rule_types = [ (n, nameSetElemsStable types) | n <- names so_tables, Just types <- [lookupNameEnv (so_rule_types uses) n] ]
    , su_proofs = [ (name, deps) | Just deps <- [lookupNameEnv (so_proofs uses) name] ]
    , su_proof_uses = so_proof_uses uses }
  where
    names field = nameSetElemsStable (field uses)
