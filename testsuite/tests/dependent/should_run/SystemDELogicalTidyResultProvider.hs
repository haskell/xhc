{-# LANGUAGE LogicalTypes #-}
module SystemDELogicalTidyResultProvider (partialResult, keepProgrammatic) where

{-# NOINLINE partialResult #-}
partialResult :: Bool %L -> Bool
partialResult value = if value then False else error "partial result"

{-# NOINLINE keepProgrammatic #-}
keepProgrammatic :: Bool %P -> Bool
keepProgrammatic _ = True
