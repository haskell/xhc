-- Roadmap card term-variable-capture: -Wterm-variable-capture reports an implicitly quantified type variable that has the name of a term in scope (as an error with -Werror).
-- Expected: GHC rejects this module with the diagnostic code in the .stderr file.
{-# LANGUAGE Haskell2010 #-}
module RoadmapTermVariableCapture where

a :: Int
a = 15

f :: a -> a
f y = y
