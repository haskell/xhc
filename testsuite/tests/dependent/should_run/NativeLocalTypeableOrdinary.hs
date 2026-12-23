{-# LANGUAGE NoDependentTypes, TypeApplications #-}
module Main (main) where

import Control.Exception (Exception, evaluate, throw, try)
import Type.Reflection (typeRep)

data Local = Local deriving Show
instance Exception Local

main :: IO ()
main = do
  print (typeRep @Local)
  result <- try (evaluate (throw Local :: Bool))
  case result of
    Left Local -> putStrLn "caught"
    Right _ -> fail "expected Local"
