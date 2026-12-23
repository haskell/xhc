-- | Which rewrite rules GHC trusts not to change the value of an expression.
-- See Note [Rewrite rules and closed calls] in GHC.Tc.Gen.ClosedEval.
module GHC.Core.Rules.Trust
  ( trustedClosedRule
  , bootRuleUnit
  , ruleReach
  ) where

import GHC.Prelude

import GHC.Core (CoreExpr, CoreRule (..), isAutoRule, ruleActivation)
import GHC.Core.FVs (exprSomeFreeVarsList)
import GHC.Core.Rules (RuleEnv, getRules)
import GHC.Types.Id (globaliseId)
import GHC.Types.InlinePragma (isNeverActive)
import GHC.Types.Var (Id, Var)
import GHC.Types.Var.Set (elemVarSet, emptyVarSet, extendVarSet, mkVarSet)
import GHC.Unit.Info (unitPackageNameString)
import GHC.Unit.State (UnitState (globalDbUnits), lookupUnitId)
import GHC.Unit.Types (UnitId, moduleUnitId, wiredInUnitIds)

import qualified Data.Set as Set

-- | A rule that cannot make a closed call disagree with its run-time value.
-- See Note [Rewrite rules and closed calls] in GHC.Tc.Gen.ClosedEval.
trustedClosedRule :: UnitState -> CoreRule -> Bool
trustedClosedRule _ BuiltinRule{} = True
trustedClosedRule units rule =
  isAutoRule rule || isNeverActive (ruleActivation rule) ||
  bootRuleUnit units (moduleUnitId (ru_origin rule))

-- | The functions that a call of the roots can reach in optimised code, in a
-- stable order: the roots, the functions in the definitions that the second
-- argument gives, and the functions in the right-hand sides of the active
-- rules for a reached function. The third argument selects the variables to
-- follow.
-- See Note [Rewrite rules and closed calls] in GHC.Tc.Gen.ClosedEval.
ruleReach :: RuleEnv -> (Id -> Maybe CoreExpr) -> (Var -> Bool) -> [Id] -> [Id]
ruleReach rules definition follow = go emptyVarSet
  where
    go _ [] = []
    go seen (v : vs)
      | v `elemVarSet` seen = go seen vs
      | otherwise = v : go (extendVarSet seen v) (callees v ++ vs)
    callees v = maybe [] (exprSomeFreeVarsList follow) (definition v) ++
      [ u | Rule{ru_bndrs = bndrs, ru_rhs = rhs, ru_act = act} <- getRules rules (globaliseId v)
          , not (isNeverActive act)
          , let bound = mkVarSet bndrs
          , u <- exprSomeFreeVarsList follow rhs
          , not (u `elemVarSet` bound) ]

-- | Whether a unit is a compiler-shipped GHC boot library whose rewrite rules
-- GHC trusts. Require either a wired-in 'UnitId' or a unit loaded from GHC's
-- own global package database ('globalDbUnits') whose package name is a GHC
-- boot library, so @-package-name@ flags and user package databases cannot
-- forge trust.
-- See Note [Rewrite rules and closed calls] in GHC.Tc.Gen.ClosedEval.
bootRuleUnit :: UnitState -> UnitId -> Bool
bootRuleUnit units uid =
  uid `elem` wiredInUnitIds
  || (uid `Set.member` globalDbUnits units
      && maybe False ((`elem` bootRulePackages) . unitPackageNameString) (lookupUnitId units uid))

-- | The GHC boot libraries whose rewrite rules GHC trusts when loaded from
-- GHC's own global package database. Keep in step with @stagedPackages@ in
-- @hadrian/src/Settings/Default.hs@.
bootRulePackages :: [String]
bootRulePackages =
  [ "array", "base", "binary", "bytestring", "Cabal", "Cabal-syntax", "containers"
  , "deepseq", "directory", "exceptions", "file-io", "filepath", "ghc", "ghc-bignum"
  , "ghc-boot", "ghc-boot-th", "ghc-compact", "ghc-experimental", "ghc-heap"
  , "ghc-internal", "ghc-platform", "ghc-prim", "ghc-toolchain", "ghci"
  , "haddock-api", "haddock-library", "haskeline", "hpc", "integer-gmp", "mtl"
  , "os-string", "parsec", "pretty", "process", "semaphore-compat", "stm"
  , "template-haskell", "template-haskell-lift", "template-haskell-quasiquoter"
  , "terminfo", "text", "time", "transformers", "unix", "Win32", "xhtml" ]
