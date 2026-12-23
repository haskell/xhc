-- Roadmap card deprecate-cusks: enabling -XCUSKs reports a deprecated-flag warning (here as an error with -Werror=deprecated-flags).
-- Expected: GHC rejects this module with the diagnostic code in the .stderr file.
{-# LANGUAGE CUSKs #-}
module RoadmapDeprecateCusksFlag where

data T = MkT
