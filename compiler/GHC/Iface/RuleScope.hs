-- | Which rewrite rules count when GHC checks a proof or a source table.
module GHC.Iface.RuleScope
  ( RuleScope
  , ruleModulesBelow
  , ruleModulesForInterface
  , loadRuleScope, loadRuleScopeIO
  , countedRules, countsForModule
  ) where

import GHC.Prelude

import GHC.Core (CoreRule(..))
import GHC.Core.Rules (RuleBase)
import GHC.Core.Rules.Trust (bootRuleUnit)
import GHC.Driver.Env (HscEnv, hsc_units)
import GHC.Iface.Load (loadModuleInterfaces, loadSysInterface)
import GHC.Tc.Types (SourceCheckState(..), TcGblEnv(..), TcM)
import GHC.Tc.Utils.Monad (getTopEnv, initIfaceLoad, updTcRef)
import GHC.Types.Name (Name, nameIsLocalOrFrom, nameModule_maybe)
import GHC.Types.Name.Set (NameSet, nameSetAny)
import GHC.Types.Unique.FM (mapMaybeUFM)
import GHC.Unit.Module (Module, ModuleSet, elemModuleSet, mkModuleSet)
import GHC.Unit.Module.Deps (ImportAvails(..))
import GHC.Unit.Types (isInteractiveModule, moduleUnitId)
import GHC.Utils.Outputable

import Data.IORef (modifyIORef')

{- Note [Rules that count for a module]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
GHC refuses a proof or a source table that uses a function with an active user
rule, if it cannot verify the rule. So it must know the rules of the function.
The external package state has the rules of all interfaces that GHC loaded in
this session. This set does not depend on the module only:

* It can be too small. A package module W has the rule "W/f" forall n. f (e n) = Z,
  where f comes from another module and e from W. A module below which W is can
  use f, and nothing in it loads W.
* It can be too large. An earlier module of the same session loaded W, and W is
  not below the module that GHC checks now.

A rule counts for a module X in two cases:

  (1) The rule and its function come from the same module. GHC loads the rule
      together with the function.
  (2) The rule comes from a module W below X, and its function from another one.
      'dep_rule_mods' lists these modules. It is transitive and crosses packages,
      as 'dep_finsts'. GHC loads their interfaces before it looks at rules.

No other rule can fire in the code of X. A rule of a module that is not below X
is an orphan, and the optimiser does not see it, or it mentions a name of its own
module on the left. The code of X cannot mention this name, also after inlining:
an interface below X refers only to modules below X.

The list leaves out the boot libraries, because GHC trusts their rules. So a rule
of a boot library counts only in case (1). Home modules in 'hugRulesBelow' are all
below X. In GHCi, all loaded rules count.

If a check asked for rules ('scs_asked_rules'), the module records the interface
hash of each module on its list (installedProofUses in GHC.Iface.Make). All checks
must run before GHC computes the usages. If a later one asks for the first time,
'GHC.Iface.Make.lateRecompUsageInfo' computes them again. The list is part of the
orphan-like hash, so GHC compiles the importers again when the list changes.
A proof in an installed package records only the modules that were on its list. It
does not notice when another module below it gets its first rule of case (2) and
the package keeps its unit ID. See Note [Installed proof dependencies].
-}

-- | The modules of case (2) in Note [Rules that count for a module], or
-- 'Nothing' if all loaded rules count.
type RuleScope = Maybe ModuleSet

-- | The modules below this one with a user rule for a function of another
-- module, without the boot libraries.
ruleModulesBelow :: HscEnv -> TcGblEnv -> [Module]
ruleModulesBelow hsc_env env = filter (not . is_boot) (imp_rule_mods (tcg_imports env))
  where
    is_boot = bootRuleUnit (hsc_units hsc_env) . moduleUnitId

-- | The list for the interface of this module, which includes the module itself.
-- The last argument has the heads of its own active user rules.
ruleModulesForInterface :: HscEnv -> TcGblEnv -> NameSet -> [Module]
ruleModulesForInterface hsc_env env heads = [ this | own ] ++ filter (/= this) (ruleModulesBelow hsc_env env)
  where
    this = tcg_mod env
    own = nameSetAny (not . nameIsLocalOrFrom (tcg_semantic_mod env)) heads
          && not (bootRuleUnit (hsc_units hsc_env) (moduleUnitId this))

-- | Load the interfaces whose rules count for the module. Record that a check asked
-- for rules. Each reader of rules calls this function or 'loadRuleScopeIO'.
loadRuleScope :: TcGblEnv -> TcM RuleScope
loadRuleScope env
  | isInteractiveModule (tcg_mod env) = pure Nothing
  | otherwise = do
      hsc_env <- getTopEnv
      updTcRef (tcg_source_check env) asked
      let mods = ruleModulesBelow hsc_env env
      loadModuleInterfaces rule_doc mods
      pure (Just (mkModuleSet mods))

-- | 'loadRuleScope' after type checking.
loadRuleScopeIO :: HscEnv -> TcGblEnv -> IO RuleScope
loadRuleScopeIO hsc_env env
  | isInteractiveModule (tcg_mod env) = pure Nothing
  | otherwise = do
      modifyIORef' (tcg_source_check env) asked
      let mods = ruleModulesBelow hsc_env env
      initIfaceLoad hsc_env (mapM_ (loadSysInterface rule_doc) mods)
      pure (Just (mkModuleSet mods))

asked :: SourceCheckState -> SourceCheckState
asked scs = scs { scs_asked_rules = True }

rule_doc :: SDoc
rule_doc = text "Loading modules with rules for other modules"

-- | Does a rule of the module for the function count?
countsForModule :: RuleScope -> Module -> Name -> Bool
countsForModule Nothing     _      _    = True
countsForModule (Just mods) origin head_name =
  nameModule_maybe head_name == Just origin || origin `elemModuleSet` mods

-- | Keep the external rules that count for the module.
countedRules :: RuleScope -> RuleBase -> RuleBase
countedRules Nothing base = base
countedRules scope   base = mapMaybeUFM keep base
  where
    keep rules = case filter counts rules of
      []   -> Nothing
      kept -> Just kept
    counts BuiltinRule{}                             = True
    counts Rule{ ru_origin = origin, ru_fn = head_name } = countsForModule scope origin head_name
