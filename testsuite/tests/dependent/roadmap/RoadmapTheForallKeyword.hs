-- Roadmap card the-forall-keyword: forall is a keyword in terms: it cannot name a variable.
-- Expected: GHC rejects this module with the diagnostic code in the .stderr file.
{-# LANGUAGE Haskell2010 #-}
module RoadmapTheForallKeyword where

forall :: Int
forall = 3
