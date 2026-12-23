{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE PatternSynonyms #-}
module Main where

import GHC.Tuple (Unit)
import GHC.Types (List)

-- Pattern synonyms accept existential types in argument position.
-- See NativeExistsPatSynResult for existential result types.

data T where
  MkT :: (exists a. List a) -> T

pattern Q :: (exists a. List a) -> T
pattern Q xs = MkT xs

size :: T -> Int
size (Q xs) = length xs

main :: IO Unit
main = print (size (Q [True, False]), size (Q "abc"))
