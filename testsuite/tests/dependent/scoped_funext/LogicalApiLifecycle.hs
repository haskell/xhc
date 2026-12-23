{-# LANGUAGE ScopedTypeVariables #-}
module Main (main) where

import Control.Exception (SomeException)
import Control.Monad (forM_, unless, when)
import qualified Control.Monad.Catch as MC
import Control.Monad.IO.Class (liftIO)
import Data.Foldable (toList)
import Data.IORef (readIORef)
import Data.List (find)
import GHC
import GHC.Tc.Types (TcMPluginsState (..), tcg_plugins)
import GHC.Types.Error (
  Diagnostic (diagnosticCode),
  DiagnosticCode (..),
  errMsgDiagnostic,
  getMessages,
 )
import GHC.Types.SourceError (srcErrorMessages)
import GHC.Unit.Module.ModSummary (msHsFilePath, ms_mod_name, ms_unitid)
import GHC.Unit.Types (GenModule (Module))
import System.Environment (getArgs)

main :: IO ()
main = do
  [libdir] <- getArgs
  writeFile "Partial.hs" $
    unlines
      [ "{-# LANGUAGE Logical #-}"
      , "module Partial where"
      , "bad :: %L Bool"
      , "bad = (undefined :: Bool) `seq` True"
      ]
  -- This module has no logical declaration. The evidence of its logical argument takes a type
  -- constructor out of a datatype, and only the check after the desugarer sees that.
  writeFile "Reuse.hs" $
    unlines
      [ "{-# LANGUAGE DependentTypes, Logical, TypeOperators #-}"
      , "module Reuse where"
      , "import Data.Type.Equality"
      , "reuse :: foreach (a %L :: Bool) -> (a :~: True) %L -> a :~: True"
      , "reuse _ eq = eq"
      ]
  writeFile "Boxed.hs" $
    unlines
      [ "{-# LANGUAGE DataKinds, DependentTypes, GADTs, LogicalTypes, TypeFamilies, TypeOperators #-}"
      , "module Boxed where"
      , "import Data.Kind (Type)"
      , "import Data.Type.Equality"
      , "import Reuse"
      , "data Box = B (Type -> Type)"
      , "data P (x :: Box) = MkP"
      , "type family IsMaybe (x :: Box) :: Bool where { IsMaybe ('B Maybe) = 'True; IsMaybe x = 'False }"
      , "opened :: forall (t :: Type -> Type). foreach (b %L :: Bool) (r :: IsMaybe ('B t) :~: b) (q :: P ('B t) :~: P ('B Maybe)) -> b :~: True"
      , "opened b r q = case q of Refl -> case r of Refl -> reuse b Refl"
      ]
  forCore libdir compileToCoreModule
  forCore libdir compileToCoreSimplified
  session libdir $ do
    summary <- summarise provider
    result <- load (LoadDependenciesOf (Module (ms_unitid summary) (ms_mod_name summary)))
    case result of
      Failed -> fail "could not load the signed provider's dependency"
      Succeeded -> pure ()
    parsed <- parseModule summary
    checked <- typecheckModule StartAndKeepRunningTcMPlugins parsed
    let plugins = tcg_plugins (fst (tm_internals_ checked))
    requireRunning plugins
    _ <- desugarModule checked
    requireStopped plugins
    stopped <- typecheckModule StartAndStopTcMPlugins parsed
    requireStopped (tcg_plugins (fst (tm_internals_ stopped)))
    without <- typecheckModule NoTcMPlugins parsed
    requireRunning (tcg_plugins (fst (tm_internals_ without)))
  session libdir $ do
    parsed <- parseModule =<< summarise "Partial.hs"
    forM_ [StartAndKeepRunningTcMPlugins, StartAndStopTcMPlugins] $ \mode ->
      handleSourceError checkPartial $ do
        _ <- typecheckModule mode parsed
        fail "logical validation accepted the partial definition"
  session libdir $ do
    summary <- summarise "Boxed.hs"
    _ <- load (LoadDependenciesOf (Module (ms_unitid summary) (ms_mod_name summary)))
    parsed <- parseModule summary
    accepted <- MC.try (typecheckModule StartAndStopTcMPlugins parsed)
    case accepted of
      Left (_ :: SomeException) -> pure ()
      Right _ -> fail "logical validation accepted the proof of opened"
 where
  provider = "fixtures/LocalProviderDirect.hs"

  session libdir action = runGhc (Just libdir) $ do
    flags <- getSessionDynFlags
    logger <- getLogger
    (flags', [], _) <-
      parseDynamicFlags logger flags $
        map noLoc ["-package-env", "-", "-ftotality-scope=all", "-fwrite-totality"]
    setSessionDynFlags flags'{ghcLink = NoLink, importPaths = ["fixtures", "."]}
    action

  summarise path = do
    target <- guessTarget path Nothing Nothing
    setTargets [target]
    graph <- depanal [] False
    case find ((== path) . msHsFilePath) (mgModSummaries graph) of
      Just summary -> pure summary
      Nothing -> fail ("missing module summary for " ++ path)

  forCore libdir compile = session libdir $ do
    result <- compile provider
    when (null (cm_binds result)) $ fail "expected Core for the signed provider"

  requireRunning ref = liftIO $ do
    state <- readIORef ref
    case state of
      TcMPluginsRunning _ -> pure ()
      _ -> fail "expected running type-checker plugins"

  requireStopped ref = liftIO $ do
    state <- readIORef ref
    case state of
      TcMPluginsStopped -> pure ()
      _ -> fail "expected stopped type-checker plugins"

  checkPartial err =
    unless (Just (DiagnosticCode "GHC" 77138) `elem` codes) $
      fail "expected GHC-77138 for the partial logical definition"
   where
    codes =
      map (diagnosticCode . errMsgDiagnostic) $
        toList (getMessages (srcErrorMessages err))
