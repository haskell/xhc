module Main (main) where

import Control.Exception (ErrorCall, displayException, evaluate, try)
import Data.List (isPrefixOf)
import SystemDELogicalTidyResultProvider (keepProgrammatic, partialResult)

main :: IO ()
main = do
  good <- evaluate (partialResult True)
  missing <- try (evaluate (partialResult False)) :: IO (Either ErrorCall Bool)
  unused <- evaluate (keepProgrammatic (error "unused input"))
  print (good, either (isPrefixOf "partial result" . displayException) (const False) missing, unused)
