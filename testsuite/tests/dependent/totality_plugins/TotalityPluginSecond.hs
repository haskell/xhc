module TotalityPluginSecond (plugin) where

import GHC.Plugins

plugin :: Plugin
plugin = defaultPlugin
  { totalityCheckPlugin = hook
  , pluginRecompile     = purePlugin
  }
  where
    hook _ = Just TotalityCheckPlugin
      { totalityPluginInit  = \_ -> pure ()
      , totalityPluginCheck = \_ ctx bindings -> do
          let names = [ occNameString (getOccName (tbId b)) | b <- bindings ]
          -- TotalityPluginNotTotal from the first plugin must stop the chain.
          if "refutedFn" `elem` names
            then fail "Second totality plugin ran after first plugin returned TotalityPluginNotTotal"
            else if "fallbackToSecond" `elem` names
              then case tcc_builtin_reason ctx of
                     (ReasonNoDecrease, _) -> pure (TotalityPluginTotal "second-plugin")
                     _                     -> pure TotalityPluginUnknown
              else pure TotalityPluginUnknown
      , totalityPluginStop  = \_ -> pure ()
      }
