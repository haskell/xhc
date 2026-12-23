-- | What must be the same for all stored results of a module.
module GHC.Tc.Reuse.Key
  ( hashFlags
  , pluginsPreventReuse
  ) where

import GHC.Prelude

import qualified GHC.Data.EnumSet as EnumSet
import GHC.Driver.Backend (backendName)
import GHC.Driver.DynFlags
import GHC.Driver.Env (HscEnv, hsc_dflags, hsc_plugins)
import GHC.Driver.Plugins (pluginsWithArgs)
import GHC.Types.Basic (IntWithInf)
import GHC.Utils.Fingerprint (Fingerprint, fingerprintString)
import GHC.Utils.Outputable (ppr, showSDocUnsafe)

{- Note [Plugins and definition reuse]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A plugin can inspect or change the checked syntax. A reused definition
has only a stand-in for that syntax. Disable reuse for all plugins,
including external libraries and plugins that report 'NoForceRecompile'.
Plugins can also read imported bodies. Record full fingerprints for
their uses even when -freuse-definitions is off.

With -freuse-definitions, this choice also changes constraint solving.
The recompilation check must detect the switch even if a pure plugin
requests no recompilation. Check the flags as well as the loaded plugins
so both checks agree before and after plugin initialisation.
-}

-- | See Note [Plugins and definition reuse].
pluginsPreventReuse :: HscEnv -> Bool
pluginsPreventReuse env =
    not (null (pluginsWithArgs (hsc_plugins env))
         && null (pluginModNames flags) && null (externalPluginSpecs flags))
  where
    flags = hsc_dflags env

-- | Hash the flags that can change the result of a check.
--
-- The recompilation check compares fewer flags: it leaves out the warnings, and GHCi
-- ignores the optimisation flags. But GHC stores only the result of a check without a
-- message, and after a change of the flags the check can give one. So this covers all
-- extensions, general flags and warnings, and the limits of the solver and of the
-- coverage checker. A general flag that does not matter only costs a reuse.
hashFlags :: DynFlags -> Fingerprint
hashFlags dflags = fingerprintString $ show
    ( ( enums (extensionFlags dflags), enums (foldr EnumSet.delete (generalFlags dflags) harmless)
      , enums (warningFlags dflags), enums (fatalWarningFlags dflags)
      , show (customWarningCategories dflags), show (fatalCustomWarningCategories dflags)
      , fmap fromEnum (language dflags) )
    , ( show (backendName (backend dflags)), mode_number (ghcMode dflags), show (ways dflags)
      , showSDocUnsafe (ppr (safeHaskell dflags)), safeInfer dflags, debugLevel dflags )
    , ( maxPmCheckModels dflags, maxUncoveredPatterns dflags, limit (reductionDepth dflags), limit (solverIterations dflags)
      , givensFuel dflags, wantedsFuel dflags, qcsFuel dflags )
    )
  where
    -- They do not change a result: one only compares, the other one says where to print.
    harmless = [Opt_CheckReusedDefinitions, Opt_DumpToFile]
    enums :: Enum a => EnumSet.EnumSet a -> [Int]
    enums = map fromEnum . EnumSet.toList
    limit :: IntWithInf -> String
    limit = showSDocUnsafe . ppr
    mode_number mode = case mode of { CompManager -> 0 :: Int; OneShot -> 1; MkDepend -> 2 }
