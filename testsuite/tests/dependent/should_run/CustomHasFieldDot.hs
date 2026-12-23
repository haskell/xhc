{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedRecordDot #-}
module Main where

import GHC.Records (HasField(..))

data Nat = Z | S Nat

foo :: foreach (n :: Nat) -> Int
foo _ = 999

instance HasField "foo" Nat Int where
  getField _ = 42

data Sigma a = MkSigma a

first :: Sigma a -> a
first (MkSigma x) = x

instance HasField "first" (Sigma Int) Int where
  getField (MkSigma x) = x + 10

main :: IO ()
main = let z = Z in print (z.foo, (MkSigma (5 :: Int)).first)
