{-# LANGUAGE DependentTypes #-}

-- A client of a module with a lifted newtype retained field loads its
-- interface cleanly.
module NativeNewtypeRetainedFieldIface where

import NativeNewtypeRetainedFieldIfaceProv (Box (..), mk)

used :: Bool
used = case mk of MkBox _ _ -> True
