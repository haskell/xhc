{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE MagicHash #-}
-- | Check one definition and find what belongs to it.
module GHC.Tc.Reuse.Group
  ( recordSource, visibleState, checkAlone, reuseDefinition
  , dumpDefinitionReuse, whyNotStored, untrackedUses, reachesUntrackedUse
  ) where

import GHC.Prelude

import GHC.Core.Coercion.Axiom (coAxiomName, toBranchedAxiom)
import GHC.Core.FamInstEnv (famInstAxiom)
import GHC.Core.InstEnv (instanceDFunId)
import GHC.Core.TyCon (closedFamilyTyConCoAxiom_maybe, tyConName)
import GHC.Data.Bag (lengthBag)
import GHC.Driver.Flags (DumpFlag(Opt_D_dump_reused_definitions), GeneralFlag(Opt_CheckReusedDefinitions))
import GHC.Hs (GhcPs, GhcRn, HsGroup(hs_ruleds), LIE)
import GHC.Iface.Decl (tyThingToIfaceDecl)
import GHC.Iface.Recomp.Binary (computeFingerprint, putNameLiterally)
import GHC.Iface.Syntax (freeNamesIfExpr)
import GHC.Tc.Reuse.GroupHash (hashSource, sourceFunctionOcc)
import GHC.Tc.Reuse.State
import GHC.Tc.Types
import GHC.Tc.Utils.Monad
import GHC.Types.Error (getErrorMessages, getMessages)
import GHC.Types.Id (idDetails, idName)
import GHC.Types.Name.Env (NameEnv, elemNameEnv, emptyNameEnv, extendNameEnv, lookupNameEnv, mkNameEnv, nonDetNameEnvElts)
import GHC.Unit.Module (Module)
import GHC.Types.Name (Name, OccName, getName, isExternalName, nameIsLocalOrFrom, nameOccName)
import GHC.Types.Name.Reader (globalRdrEnvElts, gre_lcl, greName, greOccName, lookupGRE_Name)
import GHC.Types.Name.Set (emptyNameSet, extendNameSetList, mkNameSet, nameSetElemsStable, unionNameSet)
import GHC.Types.SrcLoc (SrcSpan)
import GHC.Types.TyThing (TyThing(..))
import GHC.Types.TypeEnv (typeEnvElts)
import GHC.Types.Var.Env (emptyVarEnv)
import GHC.Unit.Module.Env (installedModuleEnvElts)
import GHC.Utils.Fingerprint (Fingerprint, fingerprintFingerprints, fingerprintString)
import GHC.Utils.Logger (DumpFormat(FormatText), Logger, putDumpFileMaybe')
import GHC.Utils.Outputable

import Control.Monad (filterM, when)
import Data.Foldable (find, for_)
import Data.IORef (readIORef, writeIORef)
import Data.List (sort)
import qualified Data.Map.Strict as Map
import Data.Either (lefts, rights)
import Data.Maybe (isNothing, mapMaybe)
import qualified Data.Set as Set
import Data.Traversable (for)
import GHC.Exts (isTrue#, reallyUnsafePtrEquality#)

{- Note [Checking a definition alone]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
'SourceCheckState' collects facts for the whole module. To store the result of one
definition, GHC must know which facts belong to it. So 'checkAlone' gives the check
a state of its own:

* The sets of uses start empty, so they hold the uses of this definition afterwards.
  Then GHC adds them to the sets of the module.
* The caches start empty. With a result from a cache, GHC does not add the use to the
  sets again, so this definition would miss a use that an earlier one has. Afterwards
  GHC takes the caches of the module again. They are still valid, because they only
  save work.
* The uses of rules and proofs ('SourceRuleUses') also start empty. No check reads what
  another function added there; the passes at the end of the module read them, and
  check each rule again. Only the two fields that belong to signatures stay.
* All other fields stay. If the check changes one of them, GHC does not store the
  result ('so_unclassified'). This compares pointers, so it can say "changed" without
  a reason, but it never misses a change. A new field in 'SourceCheckState' must get
  a place in 'alone', 'merged' or 'unclassified_changed'.

The mutable references of 'TcGblEnv' need the same. 'tcg_used_gres', 'tcg_keep' and
'tcg_has_close_co' start empty, so they hold what this definition adds. GHC does not
store the result after a change of another reference ('other_references'). One of them
is 'tcg_synth_type_state': a family that the check makes has a name that can depend on
other definitions, see Note [Names of synthesized families] in GHC.Tc.Gen.HsType.

If the check gives an error or leaves a constraint open, GHC restores everything, also
the messages and the constraints, and then checks the function as without the flag
('checkAlone' returns 'Nothing'). Both can be a result of the order: GHC solves the
constraints of the function at once, but an instance of the module can get its certified
methods later. Then the solver does not know a dictionary that it would know at the end
of the module. So an error always comes from the ordinary path.
-}

-- | Hash the renamed source of the module, if GHC can reuse definitions in it. A
-- boot file below the module can stand for definitions that change later. If the
-- module has rules, the check of a function must see them, because a rule can change a
-- function that a type evaluates. But GHC checks the rules after the functions, so it
-- cannot solve the constraints of a function with the function.
-- See Note [When GHC can reuse a definition] in GHC.Tc.Reuse.State.
recordSource :: Bool -> Maybe [LIE GhcPs] -> HsGroup GhcRn -> TcM ()
recordSource has_header exports group = do
    env <- getGblEnv
    let no_boot = case tcg_self_boot env of
          NoSelfBoot -> null (installedModuleEnvElts (imp_boot_mods (tcg_imports env)))
          SelfBoot{} -> False
    for_ (tcg_reuse env) $ \st -> when (no_boot && null (hs_ruleds group)) $ liftIO $
      setSourceHashes st =<< hashSource (tcg_semantic_mod env) (bound env) has_header exports (tcg_rn_imports env) group
  where
    bound env = Set.fromList [greOccName gre | gre <- globalRdrEnvElts (tcg_rdr_env env), gre_lcl gre]

-- | Hash what the check of a function can see of the module now: the instances, what
-- GHC knows of each name, the equations of each table, and the definitions that it
-- can evaluate. Functions that this one does not reach do not count. 'Nothing' if GHC
-- cannot store the result of the function.
-- See Note [When GHC can reuse a definition] in GHC.Tc.Reuse.State.
--
-- GHC asks this before each function, and between two functions only few entries of the
-- type environment change. So keep the hash of each entry ('rs_thing_hashes').
visibleState :: ReuseState -> Name -> TcM (Maybe Fingerprint)
visibleState st name = do
    env <- getGblEnv
    source <- liftIO (sourceHashes st)
    let mb_reached = do
          definitions <- sh_definitions <$> source
          reached     <- ds_reaches <$> find ((== name) . ds_name) definitions
          pure (Set.fromList (map (nameOccName . ds_name) definitions) `Set.difference` reached)
    for mb_reached $ \others -> liftIO $ do
      let counts n = not (sourceFunctionOcc (nameOccName n) `Set.member` others)
          names    = sort . map (text_of . ppr . nameOccName)
      things <- mapM hash_thing (filter (counts . getName) (typeEnvElts (tcg_type_env env)))
      pure $ fingerprintFingerprints $ map fingerprintFingerprints
        [ sort things
        , names (map (idName . instanceDFunId) (tcg_insts env))
        , names (map (coAxiomName . famInstAxiom) (tcg_fam_insts env))
        , names (filter counts (map (idName . fst) (nonDetNameEnvElts (tcg_local_open_defs env)))) ]
  where
    text_of = fingerprintString . showSDocUnsafe
    hash_thing t = do
      known <- readIORef (rs_thing_hashes st)
      case lookupNameEnv known (getName t) of
        Just (old, hash) | same old t -> pure hash
        _ -> do
          let !hash = fingerprintFingerprints (thing t)
          writeIORef (rs_thing_hashes st) (extendNameEnv known (getName t) (t, hash))
          pure hash
    thing (AnId v)    = [text_of (ppr (nameOccName (idName v)) <+> ppr (idDetails v))]
    thing (ATyCon tc) = text_of (ppr (nameOccName (tyConName tc))) :
                        [ computeFingerprint putNameLiterally (tyThingToIfaceDecl (ACoAxiom (toBranchedAxiom ax)))
                        | Just ax <- [closedFamilyTyConCoAxiom_maybe tc] ]
    thing other       = [text_of (ppr (nameOccName (getName other)))]

-- | Say for each function with a signature if GHC can store its result, or why not.
--
-- Each local function that the check used must be one that the source reaches, see
-- Note [When GHC can reuse a definition] in GHC.Tc.Reuse.State. Print a use that is
-- not: it is an error in GHC. The last line tells how much GHC can reuse after an
-- edit of one function, as a mean over all functions.
dumpDefinitionReuse :: Logger -> NamePprCtx -> TcGblEnv -> IO ()
dumpDefinitionReuse logger name_ppr_ctx env = do
    source  <- maybe (pure Nothing) sourceHashes (tcg_reuse env)
    checked <- maybe (pure []) checkedDefinitions (tcg_reuse env)
    forms   <- maybe (pure emptyNameEnv) coreForms (tcg_reuse env)
    reused_now <- maybe (pure emptyNameEnv) reusedDefinitions (tcg_reuse env)
    let found = mkNameEnv [ (cd_name def, def) | def <- checked ]
        result def = lookupNameEnv found (ds_name def)
        missing = untrackedUses (tcg_semantic_mod env) (maybe [] sh_definitions source) found forms
        report defs = vcat (map line defs ++ escapes ++ [summary])
          where
            count = length defs
            -- After an edit of one function, GHC reuses each function that does not reach it.
            reused = sum [ count - Set.size (ds_reaches def) | def <- defs, isNothing (reason def (result def)) ]
            summary = int (length (filter (\def -> isNothing (reason def (result def))) defs)) <+> text "of"
              <+> speakNOf count (text "function") <+> text "can be stored."
              <+> text "Reused after an edit of one function:"
              <+> int reused <+> text "of" <+> int (count * count)
            escapes =
              [ text "ERROR:" <+> ppr name <+> text "used" <+> ppr occ <+> text "but does not reach it"
              | (name, occ) <- missing ]
        line def = ppr (ds_name def) <> colon <+> case reason def (result def) of
          Just why -> text "not stored:" <+> text why
          Nothing  -> text (if ds_name def `elemNameEnv` reused_now then "reused," else "can be stored,")
                      <+> text "reaches"
                      <+> speakNOf (Set.size (ds_reaches def) - 1) (text "other function")
                      <> case lookupNameEnv forms (ds_name def) of
                           Just (_ : _ : _) -> text ", has several forms of Core"
                           _                -> empty
        reason def mb_checked
          | reachesUntrackedUse missing def = Just "its source hash misses a dependency"
          | ds_name def `elemNameEnv` reused_now = Nothing
          | otherwise = whyNotStored (tcg_semantic_mod env) def mb_checked (lookupNameEnv forms (ds_name def))
    putDumpFileMaybe' logger name_ppr_ctx Opt_D_dump_reused_definitions "Reuse of definitions" FormatText $ case source of
      Just hashes | Nothing <- sh_rest hashes -> text "No reuse: a declaration has no hash"
                  | otherwise                 -> report (sh_definitions hashes)
      Nothing -> text "No reuse in this module"

-- | Find local functions used by a check or its Core but absent from
-- the source hash. See Note [When GHC can reuse a definition] in GHC.Tc.Reuse.State.
untrackedUses :: Module -> [DefinitionSource] -> NameEnv CheckedDefinition
              -> NameEnv [Either String CoreForm] -> [(Name, OccName)]
untrackedUses this_mod defs found forms =
    [ (name, occ)
    | def <- defs, let name = ds_name def
    , let used = Set.fromList [ sourceFunctionOcc (nameOccName n)
                              | n <- check_names name ++ core_names name
                              , isExternalName n, nameIsLocalOrFrom this_mod n ]
    , occ <- Set.toList ((used `Set.intersection` occs) `Set.difference` ds_reaches def) ]
  where
    occs = Set.fromList (map (nameOccName . ds_name) defs)
    check_names name = case lookupNameEnv found name of
      Nothing -> []
      Just c  -> let uses = cd_uses c
                 in map greName (so_imports uses) ++ concatMap nameSetElemsStable
                      [ so_tables uses, so_evaluated uses, so_bodies uses
                      , so_type_heads uses, so_local_bodies uses, so_keep uses ]
    core_names name = [ n | Just shapes <- [lookupNameEnv forms name]
                          , Right form <- shapes, n <- nameSetElemsStable (freeNamesIfExpr (cf_core form)) ]

-- | Exclude both the function with an untracked dependency and its callers.
reachesUntrackedUse :: [(Name, OccName)] -> DefinitionSource -> Bool
reachesUntrackedUse missing def = any (\(n, _) -> nameOccName n `Set.member` ds_reaches def) missing

-- | Why GHC cannot store the result of a function, from its source, its check, and the
-- forms of its Core.
whyNotStored :: Module -> DefinitionSource -> Maybe CheckedDefinition -> Maybe [Either String CoreForm] -> Maybe String
whyNotStored this_mod def mb_checked forms
  | isNothing (ds_hash def) = Just "its source has no hash"
  | otherwise = case mb_checked of
      Nothing -> Just "GHC cannot check it alone"
      Just c | Just why <- whyCheckNotStored this_mod c -> Just why
             | otherwise -> case forms of
                 Nothing     -> Just "GHC did not desugar it"
                 Just shapes
                   | why : _ <- lefts shapes -> Just why
                   | any cf_has_position (rights shapes), isNothing (ds_layout def) -> Just "its layout has no hash"
                   | otherwise -> Nothing

-- | Run the check of a definition with its own state. Return what it used, with a mark
-- if it changed something that GHC cannot store, and if it gave no message. The check says
-- if it solved all its constraints. 'Nothing' if not, or after an error: then nothing has
-- changed. See Note [Checking a definition alone].
checkAlone :: ReuseState -> TcM (Bool, a) -> TcM (Maybe (a, SourceUses, Bool))
checkAlone state check = do
    env <- getGblEnv
    let source_ref = tcg_source_check env
    errs_ref     <- getErrsVar
    before       <- readTcRef source_ref
    messages     <- readTcRef errs_ref
    others       <- mapM (traverse readOther) (other_references env)
    own          <- mapM readOther [Reference (tcg_used_gres env), Reference (tcg_keep env), Reference (tcg_has_close_co env)]
    _            <- liftIO (takeLocalBodies state)
    writeTcRef source_ref (alone before)
    ((((outcome, close_co), keep), used_gres), open) <- captureConstraints $
      from_empty [] (++) (tcg_used_gres env) $
      from_empty emptyNameSet unionNameSet (tcg_keep env) $
      from_empty False (||) (tcg_has_close_co env) $ tryM check
    after        <- readTcRef source_ref
    messages_now <- readTcRef errs_ref
    changed      <- map fst <$> filterM (fmap not . isSame . snd) others
    local_bodies <- liftIO (takeLocalBodies state)
    let failed = error_count messages_now > error_count messages
    case outcome of
      Right (True, result) | not failed -> do
        writeTcRef source_ref (merged before after)
        emitConstraints open
        pure $ Just (result, SourceUses
          { so_tables = scs_table_uses after, so_evaluated = scs_evaluated_uses after
          , so_bodies = scs_read_bodies after, so_type_heads = scs_type_heads after
          , so_local_bodies = local_bodies
          , so_rule_modules = Map.keys (scs_home_rule_deps after)
          , so_asked_rules = scs_asked_rules after
          , so_rule_types = sourceRuleTypes (scs_rule_uses after)
          , so_proofs = sourceProofDefinitions (scs_rule_uses after)
          , so_proof_uses = [ (name, deps) | (name, _, deps) <- sourceProofOccurrences (scs_rule_uses after) ]
          , so_imports = used_gres, so_keep = keep, so_close_co = close_co
          , so_unclassified = unclassified_changed (alone before) after ++ changed }
          , lengthBag (getMessages messages_now) == lengthBag (getMessages messages))
      _ -> do
        writeTcRef source_ref before
        writeTcRef errs_ref messages
        mapM_ restore (map snd others ++ own)
        pure Nothing
  where
    -- Run an action with another content of a reference. Return the content that the
    -- action leaves, and combine it with the old one.
    from_empty :: a -> (a -> a -> a) -> TcRef a -> TcM b -> TcM (b, a)
    from_empty start combine ref action = do
      old    <- readTcRef ref
      writeTcRef ref start
      result <- action
      new    <- readTcRef ref
      writeTcRef ref (combine new old)
      pure (result, new)
    error_count = lengthBag . getErrorMessages

-- | A mutable reference, and one with its content.
data Reference = forall a. Reference (TcRef a)
data Content   = forall a. Content (TcRef a) a

readOther :: Reference -> TcM Content
readOther (Reference ref) = Content ref <$> readTcRef ref

restore :: Content -> TcM ()
restore (Content ref old) = writeTcRef ref old

-- | Does the reference still have this content?
isSame :: Content -> TcM Bool
isSame (Content ref old) = same old <$> readTcRef ref

-- | The references of 'TcGblEnv' that the check of a definition must not change, if GHC
-- is to store its result. These are all references without the ones in 'checkAlone' and
-- without 'tcg_knot_vars', 'tcg_known_key_maps' and 'tcg_plugins', which only save work
-- or do not exist with -freuse-definitions.
other_references :: TcGblEnv -> [(String, Reference)]
other_references env =
    maybe [] (\ref -> [("local_open_demands", Reference ref)]) (tcg_local_open_demands env) ++
    [ ("synth_type_state", Reference (tcg_synth_type_state env)), ("has_dep_imports", Reference (tcg_has_dep_imports env)), ("has_logical_imports", Reference (tcg_has_logical_imports env))
    , ("terminating", Reference (tcg_terminating env)), ("total", Reference (tcg_total env)), ("partial", Reference (tcg_partial env)), ("programmatic", Reference (tcg_programmatic env))
    , ("logical", Reference (tcg_logical env))
    , ("trusted", Reference (tcg_trusted env)), ("trusted_tcs", Reference (tcg_trusted_tcs env)), ("funext_proofs", Reference (tcg_funext_proofs env))
    , ("coinductive", Reference (tcg_coinductive env)), ("coinductive_checked", Reference (tcg_coinductive_checked env))
    , ("dfun_n", Reference (tcg_dfun_n env)), ("zany_n", Reference (tcg_zany_n env)), ("cc_st", Reference (tcg_cc_st env)), ("next_wrapper_num", Reference (tcg_next_wrapper_num env))
    , ("safe_infer", Reference (tcg_safe_infer env)), ("safe_infer_reasons", Reference (tcg_safe_infer_reasons env))
    , ("dependent_files", Reference (tcg_dependent_files env)), ("dependent_dirs", Reference (tcg_dependent_dirs env))
    , ("th_used", Reference (tcg_th_used env)), ("th_needed_deps", Reference (tcg_th_needed_deps env)), ("th_topdecls", Reference (tcg_th_topdecls env))
    , ("th_foreign_files", Reference (tcg_th_foreign_files env)), ("th_topnames", Reference (tcg_th_topnames env)), ("th_modfinalizers", Reference (tcg_th_modfinalizers env))
    , ("th_coreplugins", Reference (tcg_th_coreplugins env)), ("th_state", Reference (tcg_th_state env)), ("th_remote_state", Reference (tcg_th_remote_state env))
    , ("th_docs", Reference (tcg_th_docs env)) ]

-- | The stored result of a function, if its check would see the same. GHC already
-- compared the source. Put back what the check added to the state of the module. With
-- -dcheck-reused-definitions, only keep the result for the comparison.
-- See Note [When GHC can reuse a definition] in GHC.Tc.Reuse.State.
reuseDefinition :: ReuseState -> SrcSpan -> Name -> TcM (Maybe StoredDefinition)
reuseDefinition st loc name = do
    stored  <- liftIO (storedDefinition st name)
    visible <- visibleState st name
    compare_only <- goptM Opt_CheckReusedDefinitions
    case stored of
      Just def | Just (st_visible def) == visible -> do
        liftIO (setReused st def)
        if compare_only then pure Nothing else Just def <$ putBack loc (st_uses def)
      _ -> pure Nothing

-- | Put the uses back. A use of a proof gets the position of the whole function.
putBack :: SrcSpan -> StoredUses -> TcM ()
putBack loc uses = do
    env <- getGblEnv
    updTcRef (tcg_source_check env) $ \scs -> scs
      { scs_table_uses = extendNameSetList (scs_table_uses scs) (su_tables uses)
      , scs_evaluated_uses = extendNameSetList (scs_evaluated_uses scs) (su_evaluated uses)
      , scs_read_bodies = extendNameSetList (scs_read_bodies scs) (su_bodies uses)
      , scs_type_heads = extendNameSetList (scs_type_heads scs) (su_type_heads uses)
      , scs_asked_rules = scs_asked_rules scs || su_asked_rules uses
      , scs_rule_uses = plusSourceRuleUses rules (scs_rule_uses scs) }
    updTcRef (tcg_used_gres env) (mapMaybe (lookupGRE_Name (tcg_rdr_env env)) (su_imports uses) ++)
    updTcRef (tcg_keep env) (`extendNameSetList` su_keep uses)
    updTcRef (tcg_has_close_co env) (|| su_close_co uses)
  where
    rules = emptySourceRuleUses
      { sourceRuleTypes = mkNameEnv [ (name, mkNameSet types) | (name, types) <- su_rule_types uses ]
      , sourceProofDefinitions = mkNameEnv (su_proofs uses)
      , sourceProofOccurrences = [ (name, loc, deps) | (name, deps) <- su_proof_uses uses ] }

-- | The state for the check of one definition.
alone :: SourceCheckState -> SourceCheckState
alone scs = scs
    { scs_table_uses = emptyNameSet, scs_evaluated_uses = emptyNameSet, scs_read_bodies = emptyNameSet
    , scs_rule_uses = (scs_rule_uses scs)
        { sourceRuleTypes = emptyNameEnv, sourceProofDefinitions = emptyNameEnv, sourceProofOccurrences = [] }
    , scs_type_heads = emptyNameSet, scs_home_rule_deps = Map.empty, scs_asked_rules = False
    , scs_closed_eval_cache = Map.empty, scs_type_eval_bodies = Map.empty, scs_open_eval_ifaces = Map.empty
    , scs_open_eval_defs = emptyVarEnv
    , scs_checked_source_uses = ((0, 0), emptyNameEnv), scs_checked_family_uses = ((0, 0), emptyNameEnv) }

-- | The state of the module after the check.
merged :: SourceCheckState -> SourceCheckState -> SourceCheckState
merged before after = after
    { scs_table_uses = both scs_table_uses, scs_evaluated_uses = both scs_evaluated_uses
    , scs_read_bodies = both scs_read_bodies, scs_type_heads = both scs_type_heads
    , scs_home_rule_deps = Map.union (scs_home_rule_deps after) (scs_home_rule_deps before)
    , scs_asked_rules = scs_asked_rules before || scs_asked_rules after
    , scs_rule_uses = plusSourceRuleUses (scs_rule_uses after) (scs_rule_uses before)
    , scs_closed_eval_cache = scs_closed_eval_cache before, scs_type_eval_bodies = scs_type_eval_bodies before
    , scs_open_eval_ifaces = scs_open_eval_ifaces before, scs_open_eval_defs = scs_open_eval_defs before
    , scs_checked_source_uses = scs_checked_source_uses before
    , scs_checked_family_uses = scs_checked_family_uses before }
  where
    both field = field before `unionNameSet` field after

-- | Did the check change a field that GHC cannot store? The fields that are not here
-- are in 'alone', or they only save the work to find which rules count
-- ('scs_visible_rules', 'scs_unloaded_heads').
unclassified_changed :: SourceCheckState -> SourceCheckState -> [String]
unclassified_changed before after = concat
    [ changed "closed_eval_units" scs_closed_eval_units
    -- These two belong to signatures.
    , changed "proof_closed_results" (sourceProofClosedResults . scs_rule_uses)
    , [ "proof_signature" | signature before /= signature after ]
    , changed "optional_uses" scs_optional_uses, changed "closed_reach" scs_closed_reach
    , changed "logical_rule_uses" scs_logical_rule_uses, changed "logical_bodies" scs_logical_bodies
    , changed "discarded" scs_discarded
    , [ "closed_eval_cache" | not (Map.null (scs_closed_eval_cache after)) ] ]   -- a type ran compiled code
  where
    signature = sourceProofSignature . scs_rule_uses
    changed :: String -> (SourceCheckState -> a) -> [String]
    changed name field = [ name | not (same (field before) (field after)) ]

-- | Are two values the same object? Both are evaluated, because the fields are strict.
same :: a -> a -> Bool
same !x !y = isTrue# (reallyUnsafePtrEquality# x y)
