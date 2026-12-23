{-# LANGUAGE Haskell2010 #-}
module TestLatePlugin (plugin) where

import GHC.Plugins

plugin :: Plugin
plugin = defaultPlugin
  { latePlugin      = \_ opts x@(guts, _) -> do
      case opts of
        path : _ -> appendFile path
          ("late:" ++ moduleNameString (moduleName (cg_module guts))
           ++ ":" ++ show (length (flattenBinds (cg_binds guts))) ++ "\n")
        [] -> pure ()
      pure x
  , pluginRecompile = purePlugin
  }
