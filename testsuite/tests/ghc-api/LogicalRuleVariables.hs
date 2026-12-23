-- A logical variable of a rewrite rule is evidence only if the left-hand side
-- demands evidence for it. See Note [Logical variables in rules] in GHC.Core.Lint.
module Main (main) where

import Control.Monad (forM_)
import Data.Maybe (isJust)
import GHC (getSessionDynFlags, runGhc)
import GHC.Builtin.Modules (gHC_INTERNAL_BASE)
import GHC.Builtin.WiredIn.Types (boolTy, justDataCon, manyDataConTy, maybeTyCon, unmatchableDataConTy)
import GHC.Core (CoreExpr, CoreRule, Expr (..), mkApps)
import GHC.Core.DataCon (dataConWorkId)
import GHC.Core.Lint (lintRule)
import GHC.Core.Rules (mkRule)
import GHC.Core.Type (Type, mkFunTy, mkTyConApp)
import GHC.Data.Bag (bagToList)
import GHC.Data.FastString (fsLit)
import GHC.Driver.Config.Core.Lint (initLintConfig)
import GHC.Types.Id (Id, idName, mkSysLocal)
import GHC.Types.InlinePragma (ActivationX (AlwaysActive))
import GHC.Types.Unique (mkUniqueIntGrimily)
import GHC.Types.Var (FunTyFlag (..), TerminationMode (..), setVarTermMode)
import GHC.Utils.Outputable (showSDocUnsafe)
import System.Environment (getArgs)

local :: Int -> String -> Type -> Id
local key name = mkSysLocal (fsLit name) (mkUniqueIntGrimily key) manyDataConTy

main :: IO ()
main = do
    [libdir] <- getArgs
    flags <- runGhc (Just libdir) getSessionDynFlags
    let maybeBool = mkTyConApp maybeTyCon [boolTy]
        arrow flag = mkFunTy flag unmatchableDataConTy manyDataConTy
        logical = arrow FTF_Logical
        programmatic = arrow FTF_T_T

        -- The callee of each right-hand side demands evidence.
        g = local 1 "g" (boolTy `logical` boolTy)
        f = local 2 "f" (boolTy `logical` boolTy)
        h = local 3 "h" (boolTy `programmatic` boolTy)
        fieldL = local 4 "fieldL" (maybeBool `logical` boolTy)
        fieldP = local 5 "fieldP" (maybeBool `programmatic` boolTy)
        both = local 6 "both" (boolTy `logical` (boolTy `programmatic` boolTy))

        sc = setVarTermMode LogicalMode (local 7 "sc" boolTy)
        other = setVarTermMode LogicalMode (local 8 "other" boolTy)
        plain = local 9 "plain" boolTy

        just v = mkApps (Var (dataConWorkId justDataCon)) [Type boolTy, Var v]
        call fun args = mkApps (Var fun) args

        rule :: Id -> [Id] -> [CoreExpr] -> CoreExpr -> CoreRule
        rule fun bndrs = mkRule gHC_INTERNAL_BASE False True (fsLit "rule") AlwaysActive (idName fun) bndrs

        errors fun r = lintRule (initLintConfig flags [g, f, h, fieldL, fieldP, both]) fun r

        accepted =
            [ ("a logical operand", f, rule f [sc] [Var sc] (call g [Var sc]))
            , ("a field of a logical operand", fieldL, rule fieldL [sc] [just sc] (call g [Var sc]))
            , ("a logical operand of a nested call", h, rule h [sc] [call f [Var sc]] (call g [Var sc]))
            , ("a rule without logical operands", h, rule h [plain] [Var plain] (call h [Var plain]))
            ]
        rejected =
            [ ("a programmatic operand", h, rule h [sc] [Var sc] (call g [Var sc]))
            , ("a field of a programmatic operand", fieldP, rule fieldP [sc] [just sc] (call g [Var sc]))
            , ("the other operand", both, rule both [sc, other] [Var sc, Var other] (call g [Var other]))
            , ("a programmatic variable", f, rule f [plain] [Var plain] (call g [Var plain]))
            ]

    forM_ accepted $ \(label, fun, r) -> case errors fun r of
        Nothing -> pure ()
        Just errs -> fail (unlines (("Lint rejected " ++ label) : map showSDocUnsafe (bagToList errs)))
    forM_ rejected $ \(label, fun, r) ->
        if isJust (errors fun r) then pure () else fail ("Lint accepted " ++ label)
    putStrLn "logical rule variables"
