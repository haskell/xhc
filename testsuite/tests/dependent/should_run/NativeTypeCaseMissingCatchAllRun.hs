{-# LANGUAGE DependentTypes #-}
{-# OPTIONS_GHC -Wno-incomplete-patterns #-}
-- A runtime type case without a catch-all alternative is accepted: matched
-- types take their branch, and any other type raises a pattern-match failure.
module Main where

import Control.Exception (PatternMatchFail (..), evaluate, try)
import Data.Kind (Type)

pick :: foreach (a :: Type) -> Maybe a
pick a = case a of
  Int  -> Just 0
  Bool -> Just True

main :: IO ()
main = do
  print (pick Int)
  print (pick Bool)
  r <- try (evaluate (pick Char))
  case r of
    Left (PatternMatchFail msg) -> putStrLn msg
    Right v -> print v
