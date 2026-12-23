module GHC.Driver.Config.Core.Lint.Interactive
  ( lintInteractiveExpr, lintInteractiveExprAfterPrep
  ) where

import GHC.Prelude

import GHC.Driver.Env
import GHC.Driver.DynFlags
import GHC.Driver.Config.Core.Lint

import GHC.Core
import GHC.Core.Dependent ( hasLogicalExpr )
import GHC.Core.Ppr
import GHC.Core.Lint
import GHC.Core.Lint.Interactive
import qualified GHC.LanguageExtensions as LangExt

import GHC.Data.Bag

import GHC.Utils.Outputable as Outputable

lintInteractiveExpr :: SDoc -- ^ The source of the linted expression
                    -> HscEnv
                    -> CoreExpr -> IO ()
lintInteractiveExpr = lintInteractiveExprWith False

-- | Check an interactive expression after CorePrep lowered its literals.
lintInteractiveExprAfterPrep :: SDoc -> HscEnv -> CoreExpr -> IO ()
lintInteractiveExprAfterPrep = lintInteractiveExprWith True

-- | Check an interactive expression when @-dcore-lint@ is active or the
-- expression requires pre-erasure logical verification.
-- See Note [Always-on pre-erasure logical verification] in GHC.Driver.Config.Core.Lint.
lintInteractiveExprWith :: Bool -> SDoc -> HscEnv -> CoreExpr -> IO ()
lintInteractiveExprWith after_prep what hsc_env expr
  | not (gopt Opt_DoCoreLinting dflags || xopt LangExt.LogicalTypes dflags || hasLogicalExpr expr)
  = return ()
  | Just err <- lintExpr config expr
  = displayLintResults logger what (pprCoreExpr expr) (emptyBag, err)
  | otherwise
  = return ()
  where
    dflags = hsc_dflags hsc_env
    logger = hsc_logger hsc_env
    initial = initLintConfig dflags (interactiveInScope (hsc_IC hsc_env))
    -- The check before CorePrep has judged the evidence.
    -- See Note [Judging logical evidence one time] in GHC.Core.Lint.
    config = initial { l_flags = (l_flags initial) { lf_after_core_prep = after_prep
                                                   , lf_judge_evidence = not after_prep } }
