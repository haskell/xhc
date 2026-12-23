-- Roadmap card deprecate-cusks: disabling -XNoCUSKs does not emit a deprecated-flag warning.
-- Expected: this module compiles cleanly with -Werror=deprecated-flags.
{-# LANGUAGE NoCUSKs #-}
module RoadmapDeprecateNoCusksFlag where

data T = MkT
