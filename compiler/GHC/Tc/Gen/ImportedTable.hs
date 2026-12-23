-- | Source tables of functions from modules that publish no tables.
--
-- See Note [Source tables of imported functions].
module GHC.Tc.Gen.ImportedTable
  ( certifyImportedModule
  , importedModuleCore
  ) where

import GHC.Prelude

import GHC.Core (Bind(NonRec), CoreExpr, Expr(Var), Unfolding(..), flattenBinds, mkConApp, mkLams)
import GHC.Core.DataCon (classDataCon)
import GHC.Core.FVs (exprSomeFreeVarsList)
import GHC.Core.InstEnv (updateClsInstDFuns)
import GHC.Core.Rules.Trust (bootRuleUnit)
import GHC.Core.TyCon (closedFamilyTyConCoAxiom_maybe)
import GHC.Tc.Utils.TcType (tcSplitDFunTy)
import GHC.Driver.Env (HscEnv(hsc_type_env_vars), hsc_HUG, hsc_all_home_unit_ids, hsc_units)
import GHC.Driver.Env.KnotVars (emptyKnotVars)
import GHC.Data.FastString (fsLit)
import GHC.Types.SrcLoc (mkRealSrcLoc, realSrcLocSpan)
import GHC.Unit.Home.Graph (lookupHugByModule)
import GHC.Unit.Home.ModInfo (hm_iface)
import GHC.Iface.Env (lookupOrig)
import GHC.Iface.Load (findAndReadIface)
import GHC.Iface.Syntax
import GHC.Iface.Type (IfaceType(IfaceForAllTy, IfaceTyConApp))
import GHC.IfaceToCore (tcIfaceExpr, tcIfaceGlobal, tcTopIfaceBindings)
import GHC.Tc.Gen.SourceTable
  ( CaseTableScope(..), canHaveImportedSourceTable, caseTablesFromCore, isEligibleSourceDFun
  , certifyImportedRecordSelector, publishCheckedMapMethodsWith, publishListFoldMethodsWith, sourceMapperType )
import GHC.Tc.Utils.Monad
import GHC.Types.Avail (availsToNameSet)
import GHC.Types.Basic (SourceTableOrigin(NominalSourceTable))
import GHC.Types.Id (idName, isClassOpId_maybe, isDFunId, isDataConId_maybe, isRecordSelector, realIdUnfolding, sourceTableId_maybe)
import GHC.Types.Id.Info (IdDetails(CheckedClosureSourceTableId, DFunId, SourceTableId))
import GHC.Types.InlinePragma (isNeverActive)
import GHC.Types.Name (Name, getName, getOccName, isExternalName, nameModule_maybe)
import GHC.Types.Name.Env (elemNameEnv, isEmptyNameEnv, lookupNameEnv, mkNameEnv)
import GHC.Types.Name.Occurrence (sourceTableTermOcc)
import GHC.Types.Name.Set (NameSet, elemNameSet, emptyNameSet, extendNameSet, mkNameSet, unitNameSet)
import GHC.Types.SourceFile (HscSource(HsSrcFile), isHsBootOrSig)
import GHC.Types.TyThing (TyThing(..))
import GHC.Types.TypeEnv (emptyTypeEnv, extendTypeEnvList, lookupTypeEnv)
import GHC.Types.Var (Id, idDetails, isId, setIdDetails, varType)
import GHC.Unit.External (ExternalPackageState(..), forgetHomeSourceTables)
import GHC.Unit.Module (Module, getModuleInstantiation, isHoleModule, mkModule, moduleUnit)
import GHC.Unit.Module.Deps (dep_direct_mods)
import GHC.Unit.Module.Env (elemModuleSet, extendModuleEnv, lookupModuleEnv, mkModuleSet, moduleSetElts)
import GHC.Unit.Module.ModIface
import GHC.Unit.Types (GenWithIsBoot(..), IsBootInterface(NotBoot), isInteractiveModule, toUnitId)
import GHC.Data.Maybe (MaybeErr(..))
import GHC.Utils.Misc (strictMap)
import GHC.Utils.Outputable (ppr, text, (<+>))

import Control.Concurrent (ThreadId, myThreadId)
import Control.Concurrent.STM (TVar, atomically, newTVarIO, readTVar, retry, writeTVar)
import Control.Exception (bracket_)
import Control.Monad (forM, void, when)
import Data.Foldable (toList)
import Data.IORef (newIORef)
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, mapMaybe)
import qualified Data.Set as Set
import System.IO.Unsafe (unsafePerformIO)

{- Note [Source tables of imported functions]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A module without -XDependentTypes writes no source tables into its
interface (see Note [Exporting function bodies] in GHC.Tc.Gen.SourceTable).
A module with -XDependentTypes can still call such a function `f` in a
type. GHC then builds the table `T:f` on the importer side, from the Core of
`f` in the interface of the module M that defines `f`.

* The Core of `f` is its unfolding. If the interface has no unfolding of
  `f` and M is a module of another unit, the Core is the binding of `f` in
  the simplified Core of M, which -fwrite-if-simplified-core writes. GHC builds the boot libraries with this
  flag, so their interfaces give the Core of every function, also of
  recursive functions such as `map`. If the interface has no Core of `f`,
  calls of `f` in types stay stuck. The simplifier can make `f` an alias of
  another function of M, as in `id = breakpoint`. Then `f` takes the Core of
  that function.

* `certifyImportedModule` gives the Core of all top-level functions of M to
  `caseTablesFromCore`. These are the checks that M would run for its case
  tables. A user rule of M can change a function of M, so the checks treat
  the rule heads of M as changed. GHC trusts the rules of the boot libraries
  (`bootRuleUnit` in GHC.Core.Rules.Trust), so in a module of a boot library
  no function counts as changed. A rule of another module that can change a
  call is checked where a type uses the table.

* A call of a function of another module N uses the table that the
  interface of N declares. If N is below M (in another unit, or a direct
  import of M in its own unit), GHC first certifies N and uses its tables
  too. For example, the table of `span` calls the table of `fst`. Both kinds
  of table depend only on interfaces, so the result does not depend on the
  order in which GHC certifies modules. A module that is not below M, for
  example in an import cycle through a boot file, gives only its declared
  tables.

* The tables keep the names that M would give them, such as M.T:f. GHC adds
  the tables, their axioms and the owners with their new IdDetails to the
  external package state, once in each session. So all modules of a session
  share one TyCon for M.T:f. The interface of an importer can refer to
  M.T:f. When GHC reads such an interface in a later session, the interface
  of M does not declare M.T:f. Then `importDecl` in GHC.Iface.Load runs the
  same certification through `importedSourceTablesHook`.

* The certification can start while GHC typechecks a declaration that
  mentions M.T:f. So it must not force the things in the external package
  state: it looks up only the names that the interface of M declares. It
  can also start inside `dontLeakTheHUG` in GHC.Iface.Load, which replaces
  the interactive context and the knot variables of the session with panics
  in --make mode and in GHCi. So it runs in its own TcM for M, with no knot
  variables, and does not read the interactive context.

* A module of a home unit can change in the same build. Its unfoldings are
  in its ABI hash, but its simplified Core is not. So GHC certifies
  a home module from its unfoldings only. Then a change to a body at -O1
  recompiles the importer. GHC keys the
  result by the interface hash of M and certifies M again when the hash
  changes. See Note [Reloading home source tables] in GHC.Unit.External.
  The home package table keeps the Ids of a home module without
  their tables, so a lookup of an owner prefers the Id in the external
  package state (`lookupImportedOwner` in GHC.Tc.Gen.SourceTable).

* For a module of another unit, record the full interface hash for
  proof uses. This hash covers the simplified Core. An installed unit
  must stay unchanged during a build. See Note [Installed proof dependencies]
  in GHC.Iface.Make.

* A declaration of an importer that mentions M.T:f, its axiom or a companion
  family needs a fingerprint for that name. The interface of M has none, so
  `importedTableOwnerHash` in GHC.Iface.Recomp uses the fingerprint of `f`.

* Other code that looks up a function of M by name to use its table, such as
  `lookupBootModuleIdMaybe` in GHC.Tc.Gen.SourceTable, certifies M first.
  Code can also hold an Id of M from before the certification, for example
  the Id of a call in a retained argument. `tcLookupSourceTableIdAt`
  certifies M and looks the Id up again (`currentImportedId`).

* A module with published tables, or with a withheld body, enables
  -XDependentTypes or -fwrite-source-equations. Its interface decides about
  its bodies, so GHC does not certify it.
* `certifyImportedModule` also certifies instance-method tables and dictionary
  aliases (`publishListFoldMethodsWith` and `publishCheckedMapMethodsWith`)
  from the DFun unfoldings and method workers in the interface. It installs
  the updated DFuns in `eps_PTE` and updates `eps_inst_env` with
  `updateClsInstDFuns`, without forcing unrelated external package state
  entries.
-}

{- Note [Serialising concurrent imported-table certification]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
`certifyImportedModule` records `(key, False)` in `eps_source_table_mods`
before it builds the source tables of a module and installs them in `eps_PTE`.
That early marker breaks recursive certification cycles on the same thread.

Under parallel `--make -jN`, a second worker thread can call
`certifyImportedModule` for the same module while the first thread is still
certifying it. Without serialisation, the second thread sees the `(key, False)`
marker, returns at once, and then fails to find the unpopulated `T:f` family in
`eps_PTE`.

Guard `certifyImportedModule` with a re-entrant lock keyed by `ThreadId`.
Recursive calls on the owning thread increment the depth counter and continue
to break cycles through `(key, False)`. Other threads block in STM until the
owning thread finishes and commits `eps_PTE` and `(key, True)`.
-}

{-# NOINLINE certifyLock #-}
certifyLock :: TVar (Maybe (ThreadId, Int))
certifyLock = unsafePerformIO (newTVarIO Nothing)

withCertifyLock :: IO a -> IO a
withCertifyLock action = do
  tid <- myThreadId
  bracket_ (acquire tid) (release tid) action
  where
    acquire tid = atomically $ do
      cur <- readTVar certifyLock
      case cur of
        Nothing -> writeTVar certifyLock (Just (tid, 1))
        Just (owner, !n)
          | owner == tid -> writeTVar certifyLock (Just (tid, n + 1))
          | otherwise    -> retry

    release tid = atomically $ do
      cur <- readTVar certifyLock
      case cur of
        Just (owner, !n)
          | owner == tid ->
              writeTVar certifyLock (if n > 1 then Just (tid, n - 1) else Nothing)
        _ -> pure ()

-- | Certify the source tables of a module that publishes no tables, and add
-- them to the external package state. Do this at most once for each
-- interface of the module in a session.
-- See Note [Source tables of imported functions] and
-- Note [Serialising concurrent imported-table certification].
certifyImportedModule :: HscEnv -> Module -> IO ()
certifyImportedModule hsc_env mod
  | isHoleModule mod || isInteractiveModule mod = pure ()
  | (installed, Nothing) <- getModuleInstantiation mod
  -- Use neither the interactive context nor the knot variables of the
  -- session: importDecl can run this inside dontLeakTheHUG in
  -- GHC.Iface.Load, which replaces both with panics.
  = withCertifyLock $ void $ initTc NoTcMPlugins (hsc_env { hsc_type_env_vars = emptyKnotVars }) HsSrcFile False mod loc $ do
      let home = toUnitId (moduleUnit mod) `Set.member` hsc_all_home_unit_ids hsc_env
      from_hpt <- liftIO $ lookupHugByModule mod (hsc_HUG hsc_env)
      loaded <- case from_hpt of
        Just hmi -> pure (Succeeded (hm_iface hmi))
        Nothing  -> fmap fst <$> liftIO (findAndReadIface hsc_env doc installed mod NotBoot)
      case loaded of
        Succeeded iface -> do
          -- A module of a home unit can change in a build. Key the result
          -- by its interface hash.
          let key = mi_iface_hash iface
          first <- updateEps $ \eps -> case lookupModuleEnv (eps_source_table_mods eps) mod of
            Just (seen, _) | seen == key -> (eps, False)
            _ ->
              let fresh = forgetHomeSourceTables eps mod
                  markers = extendModuleEnv (eps_source_table_mods fresh) mod (key, False)
              in (fresh { eps_source_table_mods = markers }, True)
          let decides = withholdsBodies iface || publishesTables iface
          when (first && not (isHsBootOrSig (mi_hsc_src iface)) && not decides) $ do
                -- GHC trusts the rules of the boot libraries. A user rule
                -- elsewhere is checked where a type uses the table.
                -- That check follows the functions that a call reaches
                -- through unfoldings and the right-hand sides of rules
                -- (ruleReach in GHC.Core.Rules.Trust, with bootRuleUnit),
                -- so a user rule for build cannot change a call of map.
                -- The certification here does not use it, because the
                -- rules that a session sees vary.
                let rule_heads = mkNameSet [ifRuleHead r | r <- mi_rules iface, isUserRule r]
                    is_boot = bootRuleUnit (hsc_units hsc_env) (toUnitId (moduleUnit mod))
                    heads | is_boot   = emptyNameSet
                          | otherwise = rule_heads
                pairs_with_aliases <- initIfaceTcRn $ initIfaceLcl mod doc NotBoot
                                        (importedModuleCoreWithAliases (not . isRecordSelector) heads home iface)
                let pairs = [(b, e) | (b, e, _) <- pairs_with_aliases]
                    alias_env = mkNameEnv [(idName b, as) | (b, _, as) <- pairs_with_aliases, not (null as)]
                -- Certify the modules below M whose functions the Core calls.
                let below m = m /= mod && (moduleUnit m /= moduleUnit mod || m `elemModuleSet` imported)
                    imported = mkModuleSet [ mkModule (moduleUnit mod) name
                                           | (_, uid, GWIB name NotBoot) <- Set.toList (dep_direct_mods (mi_deps iface))
                                           , uid == toUnitId (moduleUnit mod) ]
                    callee_mods = moduleSetElts $ mkModuleSet
                      [ m | (b, e) <- pairs
                          , canHaveImportedSourceTable b
                          , v <- exprSomeFreeVarsList isCallee e
                          , canHaveImportedSourceTable v
                          , Just m <- [nameModule_maybe (idName v)], below m ]
                liftIO $ mapM_ (certifyImportedModule hsc_env) callee_mods
                -- Do not force the things of the external package state: the
                -- declaration that asked for a table of M can be one of them.
                implicit <- mapM (lookupOrig mod) (concatMap (ifaceDeclImplicitBndrs . snd) (mi_decls iface))
                eps <- getEps
                let names = map (ifName . snd) (mi_decls iface) ++ implicit
                    things = mkNameEnv [(n, t) | n <- names, Just t <- [lookupTypeEnv (eps_PTE eps) n]]
                    scope = CaseTableScope
                      { cts_public = const True, cts_characters = False
                      , cts_witness_companions = False
                      , cts_final_core = True, cts_structural = True
                      , cts_changed = Just (\o -> idName o `elemNameSet` heads
                                               || (is_boot && idName o `elemNameSet` rule_heads
                                                   && sourceMapperType (varType o))) }
                    certified m = maybe False snd (lookupModuleEnv (eps_source_table_mods eps) m)
                    current v = case lookupTypeEnv (eps_PTE eps) (idName v) of
                      Just (AnId c) -> c
                      _             -> v
                    callee v = case nameModule_maybe (idName v) of
                      Just m | below m -> sourceTableId_maybe (current v)
                             | certified m -> Nothing
                      _ -> sourceTableId_maybe v
                (record_tables, tables, fields) <- updGblEnv (\env -> env { tcg_mod = mod, tcg_semantic_mod = mod
                                                                        , tcg_type_env = things
                                                                        , tcg_exports = mi_exports iface }) $ do
                  let exported = availsToNameSet (mi_exports iface)
                  records <- fmap catMaybes $ forM
                    [(o, e) | (o, e) <- pairs, isRecordSelector o
                            , idName o `elemNameSet` exported, not (idName o `elemNameSet` rule_heads)] $
                    uncurry certifyImportedRecordSelector
                  (tables, fields) <- caseTablesFromCore scope callee emptyNameSet
                    [(pure (Just e), o) | (o, e) <- pairs, not (isDFunId o || isRecordSelector o)]
                  pure (records, tables, fields)
                let owners = [ case (idDetails o, lookupNameEnv alias_env (idName o)) of
                                 (SourceTableId _ _ NominalSourceTable, Just as) ->
                                   setIdDetails o (CheckedClosureSourceTableId (idName o) t as)
                                 (SourceTableId _ _ origin, _)
                                   | sourceTableId_maybe o == Just t -> o
                                   | otherwise -> setIdDetails o (SourceTableId (idName o) t origin)
                                 (_, Just as) ->
                                   setIdDetails o (CheckedClosureSourceTableId (idName o) t as)
                                 _ | sourceTableId_maybe o == Just t -> o
                                   | otherwise -> setIdDetails o (SourceTableId (idName o) t NominalSourceTable)
                             | (o, t) <- tables ] ++ map fst record_tables
                    case_tycons = map snd (record_tables ++ tables)
                    owner_env = mkNameEnv [(idName o, o) | o <- owners]
                    updated_binds = [ NonRec (fromMaybe o (lookupNameEnv owner_env (idName o))) e | (o, e) <- pairs ]
                    fold_binds = publishListFoldMethodsWith current mod updated_binds
                    fold_dfuns = [ b | NonRec b _ <- fold_binds, DFunId _ (Just _) <- [idDetails b] ]
                    things_with_owners = extendTypeEnvList things
                      (map AnId (owners ++ fold_dfuns) ++ map ATyCon (case_tycons ++ fields))
                (method_ids, method_tcs) <- updGblEnv (\env -> env { tcg_mod = mod, tcg_semantic_mod = mod
                                                                   , tcg_type_env = things_with_owners
                                                                   , tcg_exports = mi_exports iface }) $ do
                  env' <- getGblEnv
                  fromMaybe (pure ([], [])) $
                    publishCheckedMapMethodsWith (const True) (\o -> idName o `elemNameSet` heads) current env' fold_binds
                let method_names = mkNameSet (map idName method_ids)
                    all_owners = owners
                              ++ filter (\b -> not (idName b `elemNameSet` method_names)) fold_dfuns
                              ++ method_ids
                    all_dfuns = mkNameEnv [(idName d, d) | d <- all_owners, DFunId _ (Just _) <- [idDetails d]]
                    tycons = case_tycons ++ fields ++ method_tcs
                    new = map AnId all_owners ++ map ATyCon tycons ++
                          [ACoAxiom ax | tc <- tycons, Just ax <- [closedFamilyTyConCoAxiom_maybe tc]]
                    upd_dfun d = fromMaybe d (lookupNameEnv all_dfuns (idName d))
                traceTc "importedSourceTables" (ppr mod <+> ppr (case_tycons ++ method_tcs))
                updateEps_ $ \e -> e
                  { eps_PTE = extendTypeEnvList (eps_PTE e) new
                  , eps_home_source_names =
                      if isJust from_hpt
                      then let !names = strictMap getName new
                           in extendModuleEnv (eps_home_source_names e) mod names
                      else eps_home_source_names e
                  , eps_inst_env = if isJust from_hpt || isEmptyNameEnv all_dfuns then eps_inst_env e
                                   else updateClsInstDFuns upd_dfun (eps_inst_env e)
                  , eps_source_table_mods = extendModuleEnv (eps_source_table_mods e) mod (key, True) }
        Failed _ -> pure ()
  | otherwise = pure ()
  where
    doc = text "imported source tables"
    loc = realSrcLocSpan (mkRealSrcLoc (fsLit "<imported source tables>") 1 1)
    isCallee v = isId v && isExternalName (idName v)
                 && isNothing (isDataConId_maybe v)
                 && not (isDFunId v)
                 && isNothing (isClassOpId_maybe v)
    isUserRule r = ifRuleKind r `notElem` [IfaceAutoRule, IfaceRetainedAutoRule]
                   && not (isNeverActive (ifActivation r))

-- | Whether the interface of a module withholds the body of a function.
withholdsBodies :: ModIface -> Bool
withholdsBodies iface =
  or [ True
     | (_, IfaceId { ifIdDetails = dets }) <- mi_decls iface
     , case dets of { IfWithheldBodyId -> True; IfUninterpTableId _ True -> True; _ -> False } ]

-- | Whether the interface of a module declares a source table.
publishesTables :: ModIface -> Bool
publishesTables iface = any (isJust . sourceTableTermOcc . getOccName . ifName . snd) (mi_decls iface)

-- | The Core of the top-level functions of a module, from its interface: the
-- unfolding of a function, else its binding in the simplified Core.
-- See Note [Source tables of imported functions].
importedModuleCore :: Bool -> ModIface -> IfL [(Id, CoreExpr)]
importedModuleCore home iface =
    map (\(b, e, _) -> (b, e)) <$> importedModuleCoreWithAliases (const True) emptyNameSet home iface

importedModuleCoreWithAliases :: (Id -> Bool) -> NameSet -> Bool -> ModIface -> IfL [(Id, CoreExpr, [Name])]
importedModuleCoreWithAliases follow_alias blocked_heads home iface = do
    ty_var <- liftIO (newIORef emptyTypeEnv)
    binds <- tcTopIfaceBindings ty_var (mapMaybe with_rhs simplified ++ unfolded)
    let pairs = flattenBinds binds
        core_env = mkNameEnv [(idName b, e) | (b, e) <- pairs]
        -- The simplifier can make one function an alias of another, as in
        -- @id = breakpoint@. Follow the alias unless the target has an active
        -- non-boot rule, and record any external alias targets so callers check
        -- active and orphan RULES on them.
        unalias seen aliases (Var v)
          | not (idName v `elemNameSet` seen)
          , not (idName v `elemNameSet` blocked_heads)
          , Just e <- lookupNameEnv core_env (idName v)
          = let aliases' = if isExternalName (idName v) then idName v : aliases else aliases
            in unalias (extendNameSet seen (idName v)) aliases' e
        unalias _ aliases e = (e, reverse aliases)
    dfun_pairs <- fmap catMaybes $ forM dfun_decls $ \(nm, bs, ops) ->
      if nm `elemNameEnv` core_env then pure Nothing else do
        thing <- tcIfaceGlobal nm
        case thing of
          AnId dfun | isEligibleSourceDFun dfun -> case realIdUnfolding dfun of
            CoreUnfolding { uf_tmpl = rhs_e } -> pure (Just (dfun, rhs_e, []))
            DFunUnfolding { df_bndrs = bndrs, df_con = con, df_args = args } ->
              pure (Just (dfun, mkLams bndrs (mkConApp con args), []))
            _ | null bs -> do
                let (_, _, cls, _) = tcSplitDFunTy (varType dfun)
                ops' <- mapM tcIfaceExpr ops
                pure (Just (dfun, mkConApp (classDataCon cls) ops', []))
            _ -> pure Nothing
          _ -> pure Nothing
    pure $ [ (b, e', as)
           | (b, e) <- pairs, isExternalName (idName b)
           , let (e', as) | follow_alias b = unalias (unitNameSet (idName b)) [] e
                          | otherwise = (e, []) ]
        ++ dfun_pairs
  where
    noIfaceContext (IfaceForAllTy _ _ t) = noIfaceContext t
    noIfaceContext (IfaceTyConApp _ _)   = True
    noIfaceContext _                     = False
    dfun_decls = [ (name, bs, ops)
                 | (_, IfaceId { ifName = name, ifType = ty, ifIdDetails = dets, ifIdInfo = items }) <- mi_decls iface
                 , case dets of { IfDFunId -> True; IfSourceDFunId{} -> True; _ -> False }
                 , noIfaceContext ty
                 , HsUnfold _ (IfDFunUnfold bs ops) <- items ]
    templates = [ (name, template)
                | (_, IfaceId { ifName = name, ifIdInfo = items }) <- mi_decls iface
                , HsUnfold _ (IfCoreUnfold _ _ _ template) <- items ]
    template_env = mkNameEnv templates
    -- The ABI hash does not cover the simplified Core, so a module of
    -- a home unit gives only its unfoldings.
    simplified | home      = []
               | otherwise = maybe [] mi_sc_extra_decls (mi_simplified_core iface)
    in_simplified = mkNameSet [name | bind <- simplified, IfGblTopBndr name <- toList bind]
    -- A global binder can share its unfolding with the simplified Core. The
    -- external package state can drop that unfolding, so take it from the
    -- declaration.
    rhs (IfGblTopBndr name) IfUseUnfoldingRhs = IfRhs <$> lookupNameEnv template_env name
    rhs _ r = Just r
    with_rhs (IfaceNonRec b r) = IfaceNonRec b <$> rhs b r
    with_rhs (IfaceRec pairs) = IfaceRec <$> traverse (\(b, r) -> (b,) <$> rhs b r) pairs
    unfolded = [ IfaceNonRec (IfGblTopBndr name) (IfRhs template)
               | (name, template) <- templates, not (name `elemNameSet` in_simplified) ]
