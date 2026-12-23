-- A home module can lose the unfolding that justified an imported equation.
-- Reuse the same session and check both equalities against the new provider.
module Main (main) where

import Control.Monad (forM_, unless, when)
import Control.Monad.IO.Class (liftIO)
import Data.Foldable (toList)
import GHC
import GHC.Driver.Env (hsc_home_unit)
import GHC.Types.Error (Diagnostic(diagnosticCode), DiagnosticCode(..), errMsgDiagnostic, getMessages)
import GHC.Types.SourceError (srcErrorMessages)
import GHC.Unit.Home (mkHomeModule)
import System.Environment (getArgs)

main :: IO ()
main = do
  [libdir] <- getArgs
  forM_ ["Moved", "Sum", "Hidden", "Fn"] $ \variant ->
    forM_ ["Fresh", "Warm"] $ \mode -> runGhc (Just libdir) $ do
      flags <- getSessionDynFlags
      logger <- getLogger
      (df, [], _) <- parseDynamicFlags logger flags $ map noLoc
        ["-package-env", "-", "-no-user-package-db", "-XGHC2024", "-O2",
         "-fforce-recomp", "-fexternal-interpreter", "-dcore-lint", "-dstg-lint", "-v0"]
      setSessionDynFlags df{ghcLink = NoLink, importPaths = ["."]}
      -- Each session uses its own interpreter to isolate runtime symbols.
      let provider = "Provider" ++ variant ++ mode
      when (mode == "Warm") $ do
        loadProvider provider variant True
        checkResults provider True
      loadProvider provider variant False
      checkResults provider False
      liftIO $ putStrLn (variant ++ " " ++ mode)

-- | Move the projection to the second slot. Keep or remove its unfolding.
loadProvider :: String -> String -> Bool -> Ghc ()
loadProvider provider variant old = do
  let fields | old = "pick :: a, spare :: a"
             | otherwise = "spare :: a, pick :: a"
      addCon = if not old && variant == "Sum" then " | Other a" else ""
      decls
        | variant == "Fn" =
            [ "data R a = MkR a a"
            , "pick :: R a -> a"
            , "pick (MkR x y) = " ++ if old then "x" else "y" ]
        | otherwise = ["data R a = MkR { " ++ fields ++ " }" ++ addCon]
      hide = ["{-# OPTIONS_GHC -fomit-interface-pragmas #-}" |
              not old, variant `elem` ["Hidden", "Fn"]]
      path = provider ++ ".hs"
  liftIO $ writeFile path $ unlines $ hide ++
    [ "{-# OPTIONS_GHC -fno-write-source-equations #-}"
    , "module " ++ provider ++ " where" ] ++ decls
  target <- guessTarget path Nothing Nothing
  setTargets [target]
  ok <- load LoadAllTargets
  unless (succeeded ok) $ fail "provider load failed"

-- | Require the correct proof and reject the other proof for an actual mismatch.
checkResults :: String -> Bool -> Ghc ()
checkResults provider old = do
  a <- check True
  b <- check False
  unless (a == old && b /= old) $
    liftIO $ putStrLn (provider ++ " expected " ++ show old ++ ", accepted (True,False) = " ++ show (a,b))
  where
    check result = do
      let client = "Client" ++ provider ++ show old ++ show result
          file = client ++ ".hs"
      liftIO $ writeFile file $ unlines
        [ "{-# LANGUAGE DependentTypes #-}"
        , "module " ++ client ++ " where"
        , "import " ++ provider
        , "import Data.Type.Equality ((:~:)(Refl))"
        , "proof :: pick ('MkR True False) :~: " ++ show result
        , "proof = Refl" ]
      target <- guessTarget file Nothing Nothing
      setTargets [target]
      _ <- depanal [] False
      home <- hsc_home_unit <$> getSession
      parsed <- parseModule =<< getModSummary (mkHomeModule home (mkModuleName client))
      handleSourceError refused $ do
        _ <- typecheckModule NoTcMPlugins parsed
        pure True

    refused err = do
      let codes = map (diagnosticCode . errMsgDiagnostic) (toList (getMessages (srcErrorMessages err)))
      unless (any (\n -> Just (DiagnosticCode "GHC" n) `elem` codes) [5617, 83865]) $ do
        printException err
        fail "unexpected error"
      pure False
