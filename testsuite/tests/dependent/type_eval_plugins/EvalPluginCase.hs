{-# LANGUAGE DependentTypes #-}
module EvalPluginCase where

import EvalPluginFamilies

type Selected (b :: Bool) = case ExternalIdentity b of
  True -> Bool
  False -> Int

-- Check both conversion directions inside this plugin-enabled module.
-- Export concrete types so EvalPluginMain does not need the plugin or DependentTypes.
selectedFlag :: Selected True
selectedFlag = True

selectedCount :: Selected False
selectedCount = (7 :: Int)

flag :: Bool
flag = selectedFlag

count :: Int
count = selectedCount
