module Main (main) where

import Control.Exception (ErrorCall(..), evaluate, try)
import Control.Monad (unless)
import SystemDELogicalEqualityGateProvider

main :: IO ()
main = do
  unless (acceptsLogical True && reflects && applyCallback checkedCallback) $
    fail "Expected successful use of the logical interface"
  unless (ignoresProgrammatic undefined) $
    fail "Expected an unused programmatic argument to stay lazy"
  result <- try (evaluate (matchBoxed (error "boxed proof was demanded")))
  case result of
    Left (ErrorCall "boxed proof was demanded") -> pure ()
    _ -> fail "Expected the ordinary Refl match to demand its scrutinee"
