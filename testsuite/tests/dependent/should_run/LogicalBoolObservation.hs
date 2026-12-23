{-# LANGUAGE LogicalTypes, TypeApplications #-}
module Main (main) where

import Control.Exception (ErrorCall, displayException, evaluate, try)
import Control.Monad (unless)
import Data.List (isInfixOf)
import LogicalBoolObservationProvider (report, reportAlias, unary)

main :: IO ()
main = do
  let partial = report True
      partialAlias = reportAlias False
  unless (partial False && partialAlias True) (fail "finite partial call")
  unless (unary (not False)) (fail "saturated unary call")
  unless (const True (unary (error "unused Bool operand"))) (fail "unused unary call")
  result <- try @ErrorCall (evaluate (unary (error "observed Bool operand")))
  case result of
    Left err | "observed Bool operand" `isInfixOf` displayException err -> pure ()
    _ -> fail "saturated call did not force its operand"
  putStrLn "finite partial calls and saturated Bool observations"
