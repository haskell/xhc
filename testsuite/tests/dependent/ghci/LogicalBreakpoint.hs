{-# LANGUAGE LogicalTypes #-}
module LogicalBreakpoint where

observe :: Maybe Bool %L -> Bool
observe x = case x of
  Nothing -> False
  Just b -> b

choose :: Bool %L -> Bool
choose b =
  observe (case b of
    False -> Nothing
    True -> Just b)
