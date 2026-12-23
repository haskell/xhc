{-# LANGUAGE DependentTypes #-}
module Main where

import Control.Exception (ErrorCall, displayException, evaluate, try)
import Data.List (isPrefixOf)
import Data.Type.Equality ((:~:))
import NativeStrictImportedIndexedMatch
import NativeStrictImportedIndexedProvider

observe :: String -> [String] -> a -> IO ()
observe label expected expression = do
  result <- try (evaluate (expression `seq` ())) :: IO (Either ErrorCall ())
  case result of
    Right () | null expected -> putStrLn (label ++ " returned")
    Left err | any (`isPrefixOf` displayException err) expected -> putStrLn (label ++ " raised")
    _ -> fail (label ++ ": " ++ show result)

main :: IO ()
main = do
  let a, b, other, bottomInput :: Wrapped (Succ Zero)
      a = Wrap True
      b = Wrap False
      other = Other
      bottomInput = error "bottom input"
      bottomFlag = error "bottom flag" :: Bool
      bottomProof = error "bottom proof" :: Bool :~: Bool
  observe "finite True" [] (inspect Zero a True)
  observe "finite Other" [] (inspect Zero other True)
  observe "strict True" ["bottom flag"] (inspect Zero a bottomFlag)
  observe "strict False" ["bottom flag"] (inspect Zero b bottomFlag)
  observe "partial" [] (inspect Zero bottomInput)
  observe "saturated" ["bottom input"] (inspect Zero bottomInput True)
  observe "both bottom" ["bottom input", "bottom flag"] (inspect Zero bottomInput bottomFlag)
  observe "boxed implicit bang" ["bottom proof"] (boxedStrict bottomProof)
  observe "boxed lazy override" [] (boxedLazy bottomProof)
  observe "boxed explicit bang" ["bottom proof"] (boxedExplicit bottomProof)
