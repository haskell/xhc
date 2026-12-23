{-# LANGUAGE ExistentialTypes #-}
module Main where

import GHC.Tuple (Unit)
import GHC.Types (List)

-- A list literal packs an implicit existential, as (:) does.
v1 :: exists a. List a
v1 = [True]

v2 :: exists a. List a
v2 = True : []

v3 :: exists a. List a
v3 = ['x', 'y', 'z']

main :: IO Unit
main = do
  print (length v1, length v2, length v3)
