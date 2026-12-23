{-# LANGUAGE DependentTypes #-}
module NativeTopLevelWildcardTypeSynonymFail where

-- Wildcard synonyms remain disallowed at the top level.
type _ = Int
