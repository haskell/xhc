-- The flat field-type API on constructors with retained fields:
-- dataConInstOrigArgTys_maybe and dataConInstArgTys_maybe instantiate a
-- constructor when no returned type mentions a retained field and it binds
-- no type variable after a field, and return Nothing otherwise.
module Main (main) where

import GHC
import GHC.Core.ConLike (ConLike (RealDataCon))
import GHC.Core.DataCon (dataConInstArgTys_maybe, dataConInstOrigArgTys_maybe, dataConUnivTyVars)
import GHC.Core.Type (mkTyVarTys)
import GHC.Core.TyCo.Rep (scaledThing)
import GHC.Types.Name (getOccString)
import GHC.Utils.Outputable (showPprUnsafe)
import Control.Monad (forM_)
import Control.Monad.IO.Class (liftIO)
import Data.List (sortOn)
import System.Environment (getArgs)

main :: IO ()
main = do
  [libdir] <- getArgs
  runGhc (Just libdir) $ do
    dflags <- getSessionDynFlags
    _ <- setSessionDynFlags dflags
    target <- guessTarget "RetainedConInstTarget.hs" Nothing Nothing
    setTargets [target]
    _ <- load LoadAllTargets
    graph <- getModuleGraph
    let [summary] = [ ms | ms <- mgModSummaries graph
                         , moduleNameString (ms_mod_name ms) == "RetainedConInstTarget" ]
    checked <- typecheckModule NoTcMPlugins =<< parseModule summary
    let cons = sortOn getOccString
                 [ dc | AConLike (RealDataCon dc) <- modInfoTyThings (moduleInfo checked)
                      , getOccString dc `elem` ["MkR1", "LTNat", "MkD", "MkR3"] ]
    forM_ cons $ \dc -> do
      let tys = mkTyVarTys (dataConUnivTyVars dc)
          orig = map scaledThing <$> dataConInstOrigArgTys_maybe dc tys
          rep = map scaledThing <$> dataConInstArgTys_maybe dc tys
      liftIO $ putStrLn (getOccString dc ++ ": orig " ++ showPprUnsafe orig ++ ", rep " ++ showPprUnsafe rep)
