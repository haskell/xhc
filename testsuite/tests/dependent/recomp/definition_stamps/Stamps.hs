-- | Make and check definition stamps. See Note [Definition stamps] in
-- GHC.Iface.DefinitionStamp.
--
-- Stamps LIBDIR FLAG... -- COMMAND, where the flags are for GHC and COMMAND is one of
--
--   stamp FILE USE...  write the stamps of some uses to FILE
--   check FILE [USE...]  check these uses, or all stamps
--   store FILE M       add the stamps to the interface of M
--   stored M           print the stamps and the uses in the interface of M
--   walk M USE...      check the uses against the stamps in the interface of M,
--                      and then the stamps of each module that a use is in
--   interpreted M FILE USE...
--                      load M for the interpreter, check the uses against FILE,
--                      then stamp and check them again in the same session
--
-- A use is d:M.name (the declaration) or b:M.name (with the body). A name with a
-- capital letter is in the type namespace, and 'name is a constructor. M can be
-- UNIT/M for a module of another unit.
module Main (main) where

import Control.Monad.IO.Class (liftIO)
import Data.Char (isUpper)
import Data.Containers.ListUtils (nubOrd)
import GHC
import GHC.Driver.Env
import GHC.Driver.Session (targetProfile)
import GHC.Iface.Binary
import GHC.Iface.DefinitionStamp
import GHC.Iface.Env (lookupNameCache)
import GHC.Iface.Load (readIface, writeIface)
import GHC.Types.Name
import GHC.Types.TypeEnv (emptyTypeEnv)
import GHC.Unit.Home (mkHomeModule)
import GHC.Unit.Types (Definite (..), GenUnit (..), stringToUnitId)
import GHC.Unit.Module.ModIface (mi_ext_fields, set_mi_ext_fields)
import GHC.Utils.Binary (readBinMem, writeBinMem, openBinMem)
import GHC.Utils.Outputable (ppr, showSDocUnsafe)
import qualified GHC.Data.Maybe as Maybe
import GHC.Driver.Backend (bytecodeBackend)
import System.Environment (getArgs)

main :: IO ()
main = do
  (libdir : options, command) <- fmap (drop 1) . break (== "--") <$> getArgs
  runGhc (Just libdir) $ do
    flags0 <- getSessionDynFlags
    logger <- getLogger
    (flags, _, _) <- parseDynamicFlags logger flags0 (map noLoc options)
    case command of
      "interpreted" : m : _ -> do
        setSessionDynFlags flags {ghcMode = CompManager, ghcLink = LinkInMemory, backend = bytecodeBackend}
        target <- guessTarget m Nothing Nothing
        setTargets [target]
        load LoadAllTargets >>= \case
          Failed -> liftIO (fail "the interpreter does not load the modules")
          Succeeded -> pure ()
      _ -> setSessionDynFlags flags {ghcMode = OneShot}
    env <- getSession
    let home m = case break (== '/') m of
          (unit, _ : name) -> mkModule (RealUnit (Definite (stringToUnitId unit))) (mkModuleName name)
          _ -> mkHomeModule (hsc_home_unit env) (mkModuleName m)
        name spec = case break (== '.') spec of
          (m, _ : '\'' : con) -> lookupNameCache (hsc_NC env) (home m) (mkDataOcc con)
          (m, _ : occ@(c : _)) | isUpper c || ':' `elem` occ -> lookupNameCache (hsc_NC env) (home m) (mkTcOcc occ)
                               | otherwise -> lookupNameCache (hsc_NC env) (home m) (mkVarOcc occ)
          _ -> fail ("not a name: " ++ spec)
        use ('d' : ':' : spec) = (,DeclarationUse) <$> name spec
        use ('b' : ':' : spec) = (,BodyUse) <$> name spec
        use spec = fail ("not a use: " ++ spec)
        shown = showSDocUnsafe . ppr
        readStamps file = readBinMem file >>= getWithUserData (hsc_NC env)
        reason c = shown (dc_changed c) ++ case dc_reason c of
          DefinitionMissing -> " is missing"
          DefinitionChanged -> " has changed"
          DefinitionUnstamped -> " has no stamp"
        check stamps [] = changedStamp env stamps >>= putStrLn . maybe "up to date" reason
        check stamps uses = do
          listed <- mapM use uses
          changedDefinition env stamps listed >>= putStrLn . maybe "up to date" (\(n, c) -> shown n ++ ": " ++ reason c)
        stamp uses done = do
          listed <- mapM use uses
          stampDefinitions env (home "Own") emptyTypeEnv listed >>= \case
            Left bad -> putStrLn ("no stamp for " ++ shown bad)
            Right result -> done result
        -- Check the uses of a module. Then do the same for what the module of
        -- each use stamped itself.
        walk m uses =
          loadDefinitionStamps env m >>= \case
            Nothing -> putStrLn "no interface"
            Just stamps ->
              changedDefinition env stamps uses >>= \case
                Just (n, c) -> putStrLn (moduleNameString (moduleName m) ++ " uses " ++ shown n ++ ": " ++ reason c)
                Nothing -> go (nubOrd [nameModule n | (n, _) <- uses, nameModule n /= m])
          where
            go [] = putStrLn "up to date"
            go (b : bs) = loadDefinitionStamps env b >>= \case
              Just own | more@(_ : _) <- stampedUses own -> walk b more
              _ -> go bs
    liftIO $ case command of
      "stamp" : file : uses -> stamp uses $ \result -> do
        putStrLn ("stamps: " ++ unwords (map shown (stampedNames (sd_stamps result))))
        if null (sd_own result) then pure () else putStrLn ("own: " ++ unwords (map shown (sd_own result)))
        bh <- openBinMem 4096
        putWithUserData QuietBinIFace NormalCompression bh (sd_stamps result)
        writeBinMem bh file
      "check" : file : uses -> readStamps file >>= \stamps -> check stamps uses
      "walk" : m : uses -> mapM use uses >>= walk (home m)
      "interpreted" : _ : file : uses -> do
        readStamps file >>= \stamps -> check stamps uses
        stamp uses (\result -> check (sd_stamps result) uses)
      ["store", file, m] -> do
        stamps <- readStamps file
        let hi = m ++ ".hi"
            dflags = hsc_dflags env
        readIface (hsc_hooks env) (hsc_logger env) dflags (hsc_NC env) (home m) hi >>= \case
          Maybe.Failed _ -> fail ("no interface: " ++ m)
          Maybe.Succeeded iface -> do
            fields <- writeDefinitionStamps stamps (mi_ext_fields iface)
            writeIface (hsc_logger env) (targetProfile dflags) NormalCompression hi (set_mi_ext_fields fields iface)
      ["stored", m] ->
        loadDefinitionStamps env (home m) >>= \case
          Nothing -> putStrLn "no interface"
          Just stamps -> do
            putStrLn ("stored: " ++ unwords (map shown (stampedNames stamps)))
            putStrLn ("uses: " ++ unwords [(case u of DeclarationUse -> "d:"; BodyUse -> "b:") ++ shown n | (n, u) <- stampedUses stamps])
      _ -> fail "bad arguments"
