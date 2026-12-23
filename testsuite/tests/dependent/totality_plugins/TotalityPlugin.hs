module TotalityPlugin (plugin) where

import GHC.Plugins

plugin :: Plugin
plugin = defaultPlugin
  { totalityCheckPlugin = hook
  , pluginRecompile     = purePlugin
  }
  where
    hook opts = case reverse opts of
      []       -> Nothing
      mode : _ -> Just TotalityCheckPlugin
        { totalityPluginInit  = \_ -> appendFile ("lifecycle-" ++ mode ++ ".log") "start\n"
        , totalityPluginCheck = \_ -> check mode
        , totalityPluginStop  = \_ -> appendFile ("lifecycle-" ++ mode ++ ".log") "stop\n"
        }

check :: String -> TotalityCheckCtx -> [TotalityBinding] -> IO TotalityPluginResult
check mode _ctx bindings = do
  let names = [ occNameString (getOccName (tbId b)) | b <- bindings ]
  -- Built-in total and definitely partial bindings must never reach plugins.
  if any (`elem` ["coreTotal", "uncondBottom", "explicitPartial"]) names
    then fail ("Totality plugin must not be called on built-in Total/NotTotal SCC: " ++ show names)
    else pure $ case mode of
      "certify"
        | any (`elem` ["nonSctGcd", "branchSafeHead", "pluginProof"]) names ->
            TotalityPluginTotal "test-totality"
        | "refutedFn" `elem` names ->
            TotalityPluginNotTotal "refuter" (text "counterexample found")
        | otherwise ->
            TotalityPluginUnknown
      "empty-prov"
        | "nonSctGcd" `elem` names ->
            TotalityPluginTotal "   "
        | otherwise ->
            TotalityPluginUnknown
      _ -> TotalityPluginUnknown
