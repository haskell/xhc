-- | Read and write the stored definitions of a module.
module GHC.Tc.Reuse.Load
  ( loadDefinitions, saveDefinitions
  ) where

import GHC.Prelude

import GHC.Driver.DynFlags (GeneralFlag(Opt_WriteSelfRecompInfo), gopt)
import GHC.Driver.Env
import GHC.Iface.Load (WhereFrom(ImportBySystem), loadInterface)
import GHC.Iface.Recomp (oldIfaceWithoutSource)
import GHC.Tc.Reuse.File
import GHC.Tc.Reuse.Key (hashFlags)
import GHC.Tc.Reuse.State
import GHC.Tc.Types
import GHC.Tc.Utils.Monad
import GHC.Types.Name.Env (lookupNameEnv, mkNameEnv)
import GHC.Unit.External (eps_PIT)
import GHC.Unit.Finder (InstalledFindResult(InstalledFound), findExactModule, runFinderM)
import GHC.Unit.Module
import GHC.Unit.Module.ModIface (ModIface_)
import GHC.Unit.Module.ModSummary (ModSummary, ms_mod)
import GHC.Utils.Binary (BinData)
import GHC.Utils.Fingerprint (Fingerprint)
import GHC.Utils.Outputable (text)

import Control.Monad (when)
import Data.Foldable (for_)
import Data.List (sortBy)
import Data.Maybe (isNothing)
import qualified Data.Set as Set

-- | Find the definitions of the last compilation that have the same source now. The
-- type checker still compares what each check can see before it reuses a result.
-- See Note [When GHC can reuse a definition] in GHC.Tc.Reuse.State.
loadDefinitions :: ModSummary -> TcM ()
loadDefinitions summary = do
    env     <- getGblEnv
    hsc_env <- getTopEnv
    for_ (tcg_reuse env) $ \st -> do
      source <- liftIO (sourceHashes st)
      case source of
        -- Without self-recompilation data, check each group as usual
        -- for -freuse-definitions, but do not consult the old cache.
        Just hashes | gopt Opt_WriteSelfRecompInfo (hsc_dflags hsc_env)
                    , Just rest <- sh_rest hashes -> do
          old <- liftIO (oldIfaceWithoutSource hsc_env summary)
          for_ old $ \(iface, bytes) -> do
            key <- liftIO (moduleKey hsc_env summary rest iface)
            (loaded, defs) <- liftIO $ maybe (pure ([], [])) (readDefinitions (hsc_NC hsc_env) bytes) key
            let now  = mkNameEnv [ (ds_name def, def) | def <- sh_definitions hashes ]
                same = [ def | def <- defs, Just source_now <- [lookupNameEnv now (st_name def)]
                             , ds_hash source_now == Just (st_source def)
                             , isNothing (st_layout def) || st_layout def == ds_layout source_now ]
            when (not (null same)) $ do
              -- A reused function does not load the interfaces that its check loaded.
              -- A missing interface leaves an empty one in the external package state,
              -- so look for the file first.
              for_ loaded $ \mod -> do
                found <- liftIO (runFinderExact hsc_env mod)
                when found $ () <$ initIfaceTcRn (loadInterface (text "stored definitions") mod ImportBySystem)
              liftIO (setStoredDefinitions st same)
        _ -> pure ()
  where
    runFinderExact hsc_env mod = do
      result <- runFinderM (findExactModule hsc_env (fst (getModuleInstantiation mod)) NotBoot)
      pure $ case result of { InstalledFound _ -> True; _ -> False }

-- | Prepare the field for the primary interface. Keep it separate from
-- the interface that GHC fingerprints and keeps in the home package table.
saveDefinitions :: HscEnv -> ModSummary -> TcGblEnv -> ModIface_ phase -> IO (Maybe BinData)
saveDefinitions hsc_env summary env iface = case tcg_reuse env of
  Nothing -> pure Nothing
  Just st -> do
    source <- sourceHashes st
    defs   <- newDefinitions st
    case source of
      Just hashes | Just rest <- sh_rest hashes, not (null defs) -> do
        key <- moduleKey hsc_env summary rest iface
        eps <- hscEPS hsc_env
        -- Not the interfaces of home modules. With -c, they are in the external package
        -- state, and the next compilation can have other home modules.
        let external mod = moduleUnitId mod `Set.notMember` hsc_all_home_unit_ids hsc_env
            loaded = sortBy stableModuleCmp (filter external (moduleEnvKeys (eps_PIT eps)))
        traverse (\k -> writeDefinitions k loaded defs) key
      _ -> pure Nothing

moduleKey :: HscEnv -> ModSummary -> Fingerprint -> ModIface_ phase -> IO (Maybe ModuleKey)
moduleKey hsc_env summary rest iface = case interfaceIdentity iface of
    Nothing       -> pure Nothing
    Just identity -> do
      compiler <- compilerIdentity
      pure $ Just ModuleKey { mk_compiler = compiler, mk_module = ms_mod summary, mk_interface = identity
                            , mk_flags = hashFlags (hsc_dflags hsc_env), mk_rest = rest }
