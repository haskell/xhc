{-# LANGUAGE DependentTypes #-}
module EvalPluginNative where

import EvalPluginFamilies

type Selected = case NativeIdentity True of
  True -> Bool
  False -> Int

value :: Selected
value = True
