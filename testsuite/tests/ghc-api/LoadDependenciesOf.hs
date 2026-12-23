module Main (main) where

import Control.Monad (unless)
import Control.Monad.IO.Class (liftIO)
import qualified Data.ByteString as BS
import GHC
import GHC.Data.Bag (bagToList)
import GHC.Driver.Errors.Types (DriverMessage (DriverModuleGraphCycle, DriverModuleNotFound), GhcMessage (GhcDriverMessage))
import GHC.Types.Error (errMsgDiagnostic, getMessages)
import GHC.Types.SourceError (srcErrorMessages)
import GHC.Types.SourceFile (isHsBootFile)
import GHC.Unit.Module (GenModule (Module), HomeUnitModule)
import GHC.Unit.Module.Graph (mgNodeIsModule, moduleNodeInfoModuleName)
import GHC.Unit.Module.ModSummary (ms_unitid)
import System.Directory (createDirectory, doesFileExist, withCurrentDirectory)
import System.Environment (getArgs)

main :: IO ()
main = do
  [libdir] <- getArgs
  let run label files test = do
        createDirectory label
        withCurrentDirectory label $ do
          mapM_ (uncurry writeFile) files
          runGhc (Just libdir) $ do
            flags <- getSessionDynFlags
            setSessionDynFlags flags { ghcLink = NoLink, verbosity = 0 }
            test
        putStrLn label
      target = ("Target.hs", "module Target where\nanswer = 42 :: Int\n")
      invalid = ("Target.hs", "module Target where\nimport Dep\nanswer = False :: Int\n")
      dep = ("Dep.hs", "module Dep where\nvalue = 1 :: Int\n")
      boot = ("Target.hs-boot", "module Target where\ndata T\nseed :: T\n")
      closer = ("Target.hs", "module Target where\nimport Dep\ndata T = T\nseed = T\nanswer :: T\nanswer = fromBoot\n")
      intermediate = ("Dep.hs", "module Dep where\nimport {-# SOURCE #-} Target\nfromBoot :: T\nfromBoot = seed\n")

  run "no home imports" [target] $ do
    root <- select ["Target.hs"] "Target"
    loadOk (LoadDependenciesOf root)
    artifacts "Target" False

  run "dependency of ill-typed target" [invalid, dep] $ do
    root <- select ["Target.hs"] "Target"
    loadOk (LoadDependenciesOf root)
    artifacts "Dep" True
    artifacts "Target" False

  run "boot of skipped target" [closer, intermediate, boot] $ do
    root <- select ["Target.hs"] "Target"
    loadOk (LoadDependenciesOf root)
    file "Target.hi-boot" True
    artifacts "Dep" True
    artifacts "Target" False
    loadOk (LoadUpTo [root])
    artifacts "Target" True

  run "source import without its real module"
    [ ("Target.hs", "module Target where\nimport {-# SOURCE #-} Dep\nanswer = value\n")
    , ("Dep.hs-boot", "module Dep where\nvalue :: Int\n")
    , ("Dep.hs", "module Dep where\nimport Target\nimport Other\nvalue = answer :: Int\n")
    , ("Other.hs", "module Other where\nimport Dep\nother = value\n")
    ] $ do
      root <- select ["Target.hs"] "Target"
      loadOk (LoadDependenciesOf root)
      file "Dep.hi-boot" True
      artifacts "Dep" False
      artifacts "Other" False
      artifacts "Target" False

  run "closed dependency loop" [closer, intermediate, boot,
      ("Outer.hs", "module Outer where\nimport Target\nouter = answer\n")] $ do
    root@(Module unit _) <- select ["Outer.hs"] "Outer"
    loadOk (LoadDependenciesOf root)
    file "Target.hi-boot" True
    artifacts "Target" True
    artifacts "Dep" True
    artifacts "Outer" False
    loadOk (LoadUpTo [root, Module unit (mkModuleName "Target"), root])
    artifacts "Outer" True

  run "unresolved cycle through requested module"
    [ ("Target.hs", "module Target where\nimport Dep\nanswer = value\n")
    , ("Dep.hs", "module Dep where\nimport Target\nvalue = answer :: Int\n")
    ] $ do
      root <- select ["Target.hs"] "Target"
      let wanted (GhcDriverMessage (DriverModuleGraphCycle nodes)) =
            let names = [moduleNodeInfoModuleName info | node <- nodes,
                          Just info <- [mgNodeIsModule node]]
            in all (`elem` names) (map mkModuleName ["Target", "Dep"])
          wanted _ = False
          reject selection = handleSourceError (\err -> unless
            (any (wanted . errMsgDiagnostic) (bagToList (getMessages (srcErrorMessages err))))
            (fail "wrong module cycle diagnostic")) $ do
              _ <- load selection
              fail "the cycle did not raise a SourceError"
      mapM_ reject [LoadUpTo [root], LoadDependenciesOf root]
      artifacts "Target" False
      artifacts "Dep" False

  run "missing requested module" [target] $ do
    Module unit _ <- select ["Target.hs"] "Target"
    let missing = mkModuleName "Missing"
        wanted (GhcDriverMessage (DriverModuleNotFound u m)) = u == unit && m == missing
        wanted _ = False
    handleSourceError (\err -> unless
      (any (wanted . errMsgDiagnostic) (bagToList (getMessages (srcErrorMessages err))))
      (fail "wrong missing module diagnostic")) $ do
      _ <- load (LoadDependenciesOf (Module unit missing))
      fail "the missing module did not raise a SourceError"
    artifacts "Target" False

  run "multiple targets and dependency recompilation"
    [ ("Target.hs", "module Target where\nimport Dep\nanswer = value\n"), dep
    , ("Other.hs", "module Other where\nother = False :: Int\n")
    ] $ do
      root <- select ["Target.hs", "Other.hs"] "Target"
      loadOk (LoadUpTo [root])
      before <- liftIO $ mapM BS.readFile ["Target.hi", "Target.o", "Dep.hi"]
      liftIO $ do
        uncurry writeFile invalid
        writeFile "Dep.hs" "module Dep where\nvalue = True\n"
      loadOk (LoadDependenciesOf root)
      after <- liftIO $ mapM BS.readFile ["Target.hi", "Target.o", "Dep.hi"]
      unless (take 2 before == take 2 after && last before /= last after) $
        fail "the load did not preserve the target and recompile its dependency"
      artifacts "Dep" True
      artifacts "Other" False

select :: [FilePath] -> String -> Ghc HomeUnitModule
select paths name = do
  targets <- mapM (\path -> guessTarget path Nothing Nothing) paths
  setTargets targets
  graph <- depanal [] False
  case [Module (ms_unitid ms) (ms_mod_name ms) | ms <- mgModSummaries graph,
          ms_mod_name ms == mkModuleName name, not (isHsBootFile (ms_hsc_src ms))] of
    [root] -> pure root
    _ -> fail "the selected module is not unique"

loadOk :: LoadHowMuch -> Ghc ()
loadOk selection = do
  result <- load selection
  case result of
    Succeeded -> pure ()
    Failed -> fail "load failed"

artifacts :: FilePath -> Bool -> Ghc ()
artifacts name expected = do
  file (name ++ ".hi") expected
  file (name ++ ".o") expected

file :: FilePath -> Bool -> Ghc ()
file path expected = do
  present <- liftIO $ doesFileExist path
  unless (present == expected) $ fail ("unexpected artifact state: " ++ path)
