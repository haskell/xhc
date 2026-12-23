{-# LANGUAGE DependentTypes, NoListTuplePuns #-}

-- The retained field of a nested domain must equal the result index.
module NativeRetainedNestedListFail where

import Data.Kind (Type)
import GHC.List (List)

data T = Leaf | Node (List T)

data E = MkE T

type IsEs :: List E -> Type
data IsEs es where
  IsEs :: foreach (h :: List E) -> IsEs h

bad :: IsEs (MkE Leaf : [])
bad = IsEs [MkE (Node [])]
