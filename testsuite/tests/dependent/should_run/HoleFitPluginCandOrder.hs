{-# LANGUAGE GHC2024 #-}
module Main (main) where

import Control.Monad (unless)
import Control.Monad.IO.Class (liftIO)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (sort)
import qualified GHC
import GHC.Driver.Env (hsc_home_unit, hsc_logger, hsc_plugins)
import GHC.Driver.Monad (modifySession)
import GHC.Iface.Env (lookupOrig)
import GHC.Plugins
import GHC.Tc.Errors.Hole.FitTypes (HoleFit (TcHoleFit), HoleFitCandidate (..), hfCand)
import GHC.Tc.Errors.Hole.Plugin (HoleFitPlugin (..), HoleFitPluginR (..))
import GHC.Tc.Utils.Monad (getGlobalRdrEnv, getTopEnv, newTcRef)
import GHC.Types.Name.Reader (globalRdrEnvElts, greName, gre_lcl)
import GHC.Unit.Home (homeUnitAsUnit)
import GHC.Utils.Logger (pushLogHook)
import System.Environment (getArgs)

main :: IO ()
main = do
  [libdir] <- getArgs
  depFits <- runCase libdir "HoleFitPluginCandOrderDep.hs" addDepCand
  unless ("proofLem" `elem` depFits) $
    fail ("Expected plugin NameHFCand proofLem in dependent hole fits, got: " ++ show (sort depFits))
  putStrLn "dep: ok"

  rigidFits <- runCase libdir "HoleFitPluginCandOrderRigid.hs" addRigidCands
  unless (all (`elem` rigidFits) ["x", "polyLem", "polyGreLem"]) $
    fail ("Expected x, polyLem, and polyGreLem in rigid hole fits, got: " ++ show (sort rigidFits))
  putStrLn "rigid: ok"

  depRigidFits <- runCase libdir "HoleFitPluginCandOrderDepRigid.hs" addDepRigidCands
  unless ("y" `elem` depRigidFits && "polyLem" `elem` depRigidFits && "polyGreLem" `notElem` depRigidFits) $
    fail ("Expected y and polyLem (without built-in polyGreLem) in dependent rigid hole fits, got: " ++ show (sort depRigidFits))
  putStrLn "dep-rigid: ok"

addDepCand :: CandPlugin
addDepCand _ cands = do
  hsc <- getTopEnv
  nm <- lookupOrig
    (mkModule (homeUnitAsUnit (hsc_home_unit hsc)) (mkModuleName "HoleFitPluginCandOrderProv"))
    (mkVarOcc "proofLem")
  pure (cands ++ [NameHFCand nm])

addRigidCands :: CandPlugin
addRigidCands _ cands = do
  let incoming = [occNameString (nameOccName (getName c)) | c <- cands]
  unless ("polyGreLem" `notElem` incoming) $
    liftIO $ fail ("only_locals should omit built-in global polyGreLem before candPlugin, got: " ++ show incoming)
  hsc <- getTopEnv
  nm <- lookupOrig
    (mkModule (homeUnitAsUnit (hsc_home_unit hsc)) (mkModuleName "HoleFitPluginCandOrderProv"))
    (mkVarOcc "polyLem")
  rdr <- getGlobalRdrEnv
  let nonLocalGre =
        [ GreHFCand gre
        | gre <- globalRdrEnvElts rdr
        , not (gre_lcl gre)
        , occNameString (nameOccName (greName gre)) == "polyGreLem"
        ]
  unless (length nonLocalGre == 1) $
    liftIO $ fail ("Expected exactly one non-local GRE for polyGreLem, got: " ++ show (length nonLocalGre))
  pure (cands ++ [NameHFCand nm] ++ nonLocalGre)

addDepRigidCands :: CandPlugin
addDepRigidCands _ cands = do
  let incoming = [occNameString (nameOccName (getName c)) | c <- cands]
  unless ("Pair" `elem` incoming && "polyGreLem" `elem` incoming) $
    liftIO $ fail ("Dependent rigid hole should expose globals Pair and polyGreLem to candPlugin, got: " ++ show incoming)
  hsc <- getTopEnv
  nm <- lookupOrig
    (mkModule (homeUnitAsUnit (hsc_home_unit hsc)) (mkModuleName "HoleFitPluginCandOrderProv"))
    (mkVarOcc "polyLem")
  pure (cands ++ [NameHFCand nm])

recordFits :: IORef [String] -> FitPlugin
recordFits outRef _ fits = do
  let names = [occNameString (nameOccName (getName (hfCand hf))) | TcHoleFit hf <- fits]
  liftIO $ modifyIORef' outRef (++ names)
  pure fits

runCase :: FilePath -> FilePath -> CandPlugin -> IO [String]
runCase libdir file candPlug = do
  outRef <- newIORef []
  let hooks = HoleFitPlugin { candPlugin = candPlug, fitPlugin = recordFits outRef }
      plugin = defaultPlugin
        { holeFitPlugin = \_ -> Just (HoleFitPluginR (newTcRef ()) (const hooks) (const (pure ())))
        , pluginRecompile = purePlugin
        }
  GHC.runGhc (Just libdir) $ do
    initial <- GHC.getSessionDynFlags
    logger <- GHC.getLogger
    (flags, _, _) <- GHC.parseDynamicFlags logger initial (map noLoc ["-i.", "-fno-code", "-fforce-recomp"])
    _ <- GHC.setSessionDynFlags flags
    modifySession $ \env ->
      env { hsc_logger = pushLogHook (\_ _ _ _ _ -> pure ()) (hsc_logger env)
          , hsc_plugins = (hsc_plugins env) { staticPlugins = [StaticPlugin (PluginWithArgs plugin []) False] }
          }
    t <- GHC.guessTarget file Nothing Nothing
    GHC.setTargets [t]
    _ <- GHC.load GHC.LoadAllTargets
    pure ()
  readIORef outRef
