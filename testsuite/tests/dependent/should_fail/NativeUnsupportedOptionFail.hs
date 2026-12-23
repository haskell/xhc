-- A module with retained dependent types and no code-generating backend
-- gets an ordinary GHC-47213 error when Core simplification is invoked.
module Main (main) where

import Control.Exception (catch)
import Control.Monad (void)
import Control.Monad.IO.Class (liftIO)
import GHC
import GHC.Driver.Backend (noBackend)
import GHC.Driver.Errors (printMessages)
import GHC.Driver.Main (hscSimplify)
import GHC.Driver.Config.Diagnostic (initDiagOpts, initPrintConfig)
import GHC.Driver.Session (ghcLink, GhcLink (NoLink))
import GHC.Types.SourceError (SourceError, srcErrorMessages)
import GHC.Unit.Types (mainUnit, mkModule)
import System.Environment (getArgs)
import System.Exit (exitFailure)

main :: IO ()
main = do
  [libdir] <- getArgs
  runGhc (Just libdir) $ do
    dflags0 <- getSessionDynFlags
    let dflags = dflags0 { backend = noBackend, ghcLink = NoLink }
    _ <- setSessionDynFlags dflags
    target <- guessTarget "NativeUnsupportedOptionTarget.hs" Nothing Nothing
    setTargets [target]
    _ <- depanal [] False
    summary <- getModSummary (mkModule mainUnit (mkModuleName "NativeUnsupportedOptionTarget"))
    parsed <- parseModule summary
    checked <- typecheckModule NoTcMPlugins parsed
    desugared <- desugarModule checked
    env <- getSession
    logger <- getLogger
    liftIO $
      (void (hscSimplify env [] (coreModule desugared)))
        `catch` \(err :: SourceError) -> do
          printMessages logger (initPrintConfig dflags) (initDiagOpts dflags) (srcErrorMessages err)
          exitFailure
