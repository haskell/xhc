{-# LANGUAGE DependentTypes #-}

-- Provider for ImportedTermOnlyCallee: calls Prelude (++) without importing
-- Prelude.Dependent.
module ImportedTermOnlyCalleeProv (rev (..)) where

rev :: [a] -> [a]
rev [] = []
rev (x : xs) = rev xs ++ [x]
