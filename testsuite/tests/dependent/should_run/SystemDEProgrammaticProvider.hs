{-# LANGUAGE DependentTypes, LogicalTypes #-}

module SystemDEProgrammaticProvider
  ( Tag (..)
  , throughAlias
  , throughFallback
  , retainedAlias
  , retainedFallback
  ) where

import qualified GHC.TerminationMode as Mode

type DefaultMode = Mode.P
type ModeKind = Mode.TerminationMode

data Tag (b :: Bool) = Tag

throughAlias :: Int %(DefaultMode :: ModeKind) -> Int
throughAlias = (+ 1)

throughFallback :: Int %P -> Int
throughFallback = (+ 2)

retainedAlias :: foreach (b %Mode.Programmatic :: Bool) -> Tag b
retainedAlias _ = Tag

retainedFallback :: foreach (b %P :: Bool) -> Tag b
retainedFallback _ = Tag
