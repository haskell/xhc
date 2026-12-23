module Main (main) where

import Control.Monad (forM_)
import GHC (getSessionDynFlags, runGhc)
import GHC.Builtin.WiredIn.Types (
    boolTy,
    falseDataCon,
    manyDataConTy,
    trueDataCon,
    unmatchableDataConTy,
 )
import GHC.Core (Alt (..), AltCon (..), Bind (..), CoreExpr, Expr (..), collectBinders)
import GHC.Core.DataCon (dataConWorkId)
import GHC.Core.Lint (lintExpr)
import GHC.Core.Opt.CSE (cseLogicalProgramWithMode, cseProgramWithMode)
import GHC.Core.Opt.OccurAnal (SimplCoreMode (..))
import GHC.Core.Type (Type, mkFunTy)
import GHC.Core.Utils (exprType)
import GHC.Data.Bag (bagToList)
import GHC.Data.FastString (fsLit)
import GHC.Driver.Config.Core.Lint (initLintConfig)
import GHC.Types.Id (Id, mkSysLocal, setInlinePragma)
import GHC.Types.InlinePragma (InlineSpec (NoInline), neverInlinePragma, setInlinePragmaSpec)
import GHC.Types.Unique (mkUniqueIntGrimily)
import GHC.Types.Var (FunTyFlag (..))
import GHC.Utils.Outputable (showSDocUnsafe)
import System.Environment (getArgs)

-- | Create a local binder with a distinct key in this test.
local :: Int -> String -> Type -> Id
local key name = mkSysLocal (fsLit name) (mkUniqueIntGrimily key) manyDataConTy

-- | Keep the constructor in a let so it supplies evidence at the application.
input :: FunTyFlag -> CoreExpr
input arrow =
    Lam bit
        $ Lam consume
        $ Case
            (Var bit)
            wild
            boolTy
            [ Alt (DataAlt falseDataCon) [] (call (Var (dataConWorkId falseDataCon)))
            , Alt (DataAlt trueDataCon) [] trueBranch
            ]
  where
    bit = local 1 "bit" boolTy
    wild = local 2 "wild" boolTy
    witness =
        setInlinePragma
            (local 3 "witness" boolTy)
            (setInlinePragmaSpec neverInlinePragma NoInline)
    consume = local 4 "consume" (mkFunTy arrow unmatchableDataConTy manyDataConTy boolTy boolTy)
    call = App (Var consume)
    trueBranch = Let (NonRec witness (Var (dataConWorkId trueDataCon))) (call (Var witness))

main :: IO ()
main = do
    [libdir] <- getArgs
    flags <- runGhc (Just libdir) getSessionDynFlags
    let lint label expr = case lintExpr (initLintConfig flags []) expr of
            Nothing -> pure ()
            Just errs -> fail (unlines (label : map showSDocUnsafe (bagToList errs)))
        checkCase label rewrite expectedRhs expr = do
            lint (label ++ " input") expr
            let resultBinder = local 5 "result" (exprType expr)
            case rewrite [NonRec resultBinder expr] of
                [NonRec _ output] -> do
                    lint (label ++ " output") output
                    case collectBinders output of
                        ([bit, _], Case _ _ _ [_, Alt _ [] (Let (NonRec _ (Var rhs)) _)])
                            | rhs == expectedRhs bit -> pure ()
                        _ -> fail (label ++ " rewrote the constructor binding incorrectly")
                _ -> fail (label ++ " produced an unexpected binding shape")
    let modes = [("ordinary", OrdinaryCore), ("retained", RetainedCore)]
    forM_ modes $ \(label, mode) -> do
        checkCase (label ++ " programmatic") (cseProgramWithMode mode) id (input FTF_T_T)
        checkCase
            (label ++ " logical")
            (cseLogicalProgramWithMode mode)
            (const (dataConWorkId trueDataCon))
            (input FTF_Logical)
