module Main (main) where

import Control.Exception (ErrorCall, displayException, evaluate, throwIO, try)
import Data.List (isPrefixOf)
import SystemDEStrictLogicalProvider

acceptsUnusedInput :: (Bool -> Bool) -> IO Bool
acceptsUnusedInput f = do
  outcome <- try (evaluate (f (error "unused input"))) :: IO (Either ErrorCall Bool)
  case outcome of
    Left err
      | "unused input" `isPrefixOf` displayException err -> pure False
      | otherwise -> throwIO err
    Right result -> pure result

main :: IO ()
main = do
  controls <- mapM acceptsUnusedInput [programmaticForced, programmaticLazy, ordinaryForced, ordinaryLazy]
  print ([logicalForward True, logicalForward False], controls)
