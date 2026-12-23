{-# LANGUAGE DependentTypes #-}

-- Check that both DependentTypes and plain Haskell clients can pass an
-- imported top-level constant as a retained index at -O2 with Core Lint.
module TopLevelConstantIndex where

import TopLevelConstantIndexProv
import TopLevelConstantIndexPlain

okInt :: Int
okInt = count two

okLocal :: Nat -> Bool
okLocal n = case index n of
    Res -> True

okIndexed :: Bool
okIndexed = case index two of
    Res -> True

okNoInline :: Bool
okNoInline = case indexNoInline two of
    Res -> True

okBoth :: Bool
okBoth = okIndexed && okNoInline && okPlainIndexed && okPlainNoInline
