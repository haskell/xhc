-- Plain Haskell client (no DependentTypes) passing an imported top-level
-- constant as a retained argument.
module TopLevelConstantIndexPlain where

import TopLevelConstantIndexProv

okPlainInt :: Int
okPlainInt = count two

okPlainLocal :: Nat -> Bool
okPlainLocal n = case index n of
    Res -> True

okPlainIndexed :: Bool
okPlainIndexed = case index two of
    Res -> True

okPlainNoInline :: Bool
okPlainNoInline = case indexNoInline two of
    Res -> True
