{-# LANGUAGE DependentTypes #-}

module Main where

import Control.Exception (ErrorCall, evaluate, try)
import GHC.Exts.Heap (GenClosure(..), getClosureData)
import UnpackRetainedWitnessLazy
import UnpackRetainedWitnessProvider

{-# NOINLINE getIndependent #-}
getIndependent :: Independent -> Int
getIndependent (Independent n) = readTag n (tag n)

{-# NOINLINE getDependent #-}
getDependent :: Dependent -> Int
getDependent (Dependent n t) = readTag n t

layout :: a -> IO (Int, Int)
layout x = do
  value <- evaluate x
  closure <- getClosureData value
  case closure of
    ConstrClosure {ptrArgs = ptrs, dataArgs = words'} -> return (length ptrs, length words')
    _ -> fail "expected a constructor"

main :: IO ()
main = do
  let independent = Independent 7
      dependent = Dependent 8 (tag 8)
  print (getIndependent independent, getDependent dependent)
  print =<< layout independent
  print . (> 0) . fst =<< layout dependent
  print (Lazy (error "lazy witness") `seq` True)
  forced <- try (evaluate (Independent (error "strict witness"))) :: IO (Either ErrorCall Independent)
  print (either (const True) (const False) forced)
