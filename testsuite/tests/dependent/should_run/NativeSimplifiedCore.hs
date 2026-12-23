{-# LANGUAGE DependentTypes, DataKinds #-}
module Main where

import NativeSimplifiedCoreProv

main :: IO ()
main = do
  let n1 = S Z
      n2 = S (S Z)
      inc :: Nat -> Nat
      inc x = S x
      s1 = vecSum (replicateVec (add n1 n2) 42)
      r1 = vecToList (refineCall inc n1)
      r2 = vecSum (refineSourceCall n1 n2)
      p  = unpackSum (packVec n2 27)
  print (s1, r1, r2, p)
