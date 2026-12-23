{-# LANGUAGE DataKinds, DependentTypes, ListTuplePuns #-}
-- A retained record field can mention the first field inside a pair.
module NativeNamedSiblingDeclField where

import PackedVecLibrary (Nat, Vec)

data PairField = PairField
  { pairLength :: Nat, pairPayload :: (Vec Char pairLength, Bool) }
