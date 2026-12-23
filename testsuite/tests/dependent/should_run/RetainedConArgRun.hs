{-# LANGUAGE AllowAmbiguousTypes, DependentTypes #-}
-- Runtime and cross-module unfolding test for retained constructor applications
-- passed directly as retained arguments.
module Main where

import Data.Type.Equality ((:~:) (Refl))
import RetainedFieldTableLib
import RetainedConArg

main :: IO ()
main = do
  case appRULeaf of Refl -> putStrLn "leaf"
  case appRUNested of Refl -> putStrLn "nested"
  print appRUInfer
  print appRInfer
  case appTmConNil of Refl -> putStrLn "nil"
  case appTmConCons of Refl -> putStrLn "cons"
  case appWNode of Refl -> putStrLn "w"
  case appPNode of Refl -> putStrLn "p"
  -- Direct cross-module call on a retained constructor argument.
  case lawTmApp @Z (Con Z ANil) of Refl -> putStrLn "direct"
