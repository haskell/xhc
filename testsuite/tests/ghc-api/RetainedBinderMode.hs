module Main (main) where

import Control.Monad (forM_, unless)
import Data.Maybe (isNothing)
import GHC (getSessionDynFlags, runGhc)
import GHC.Core (Expr(..))
import GHC.Core.Lint (lintExpr)
import GHC.Core.Utils (exprType)
import GHC.CoreToIface (toIfaceExpr)
import GHC.Driver.Config.Core.Lint (initLintConfig)
import GHC.Iface.Syntax (IfaceExpr(..))
import qualified GHC.Iface.Type as Iface
import System.Environment (getArgs)
import GHC.Builtin.WiredIn.Types (boolTy, manyDataConTy)
import GHC.Core.Map.Type (emptyTypeMap, extendTypeMap, lookupTypeMap)
import GHC.Core.TyCo.Compare (eqType)
import GHC.Core.TyCo.Rep (Type (..), mkDepFunTyWithVis)
import GHC.Data.FastString (fsLit)
import GHC.Types.Id (mkSysLocal)
import GHC.Types.Unique (mkUniqueGrimilyWithTag)
import GHC.Types.Var
import GHC.Utils.Binary

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)

main :: IO ()
main = do
  [libdir] <- getArgs
  dflags <- runGhc (Just libdir) getSessionDynFlags
  let flags = [setDepFunTermMode mode vis
              | mode <- [ProgrammaticMode, LogicalMode]
              , vis <- [DepFunVisible, DepFunInvisible, DepFunInferred]]
      binder = mkSysLocal (fsLit "n") (mkUniqueGrimilyWithTag 'n' 42) manyDataConTy boolTy
      ty vis = mkDepFunTyWithVis vis binder boolTy
      types = map ty flags
  forM_ (zip [0..] flags) $ \(tag, flag) -> do
    writer <- openBinMem 16
    begin <- tellBinWriter writer
    put_ writer flag
    end <- tellBinWriter writer
    reader <- freezeWriteHandle writer
    seekBinReader reader begin
    raw <- getByte reader
    check "interface tag" (raw == tag)
    let ordinary = case flag of
          DepFunVisible   -> True
          DepFunInvisible -> True
          _               -> False
    check "default binder patterns" (ordinary == (depFunTermMode flag == ProgrammaticMode))
    seekBinReader reader begin
    decoded <- get reader
    consumed <- tellBinReader reader
    check "interface decode" (decoded == flag && consumed == end)
    check "type-map normalization" (depFunTermMode (normalizeDepFunVis flag) == depFunTermMode flag)
    forM_ flags $ \other -> do
      let same = depFunTermMode flag == depFunTermMode other
              && isInvisibleDepFunFlag flag == isInvisibleDepFunFlag other
      check "retained equality" (eqDepFunVis flag other == same)
      check "retained ordering" ((cmpDepFunVis flag other == EQ) == same)
      check "type equality" (eqType (ty flag) (ty other) == same)
      let table = extendTypeMap emptyTypeMap (ty flag) True
      check "type-map lookup" (lookupTypeMap table (ty other) == if same then Just True else Nothing)
  let mode = setDepFunTermMode LogicalMode DepFunVisible
      logicalBinder = setVarTermMode LogicalMode binder
      fun = mkSysLocal (fsLit "consume") (mkUniqueGrimilyWithTag 'n' 43) manyDataConTy (ty mode)
      consume x = App (Var fun) (Var x)
      accepted expr = isNothing (lintExpr (initLintConfig dflags [fun]) expr)
  check "logical lambda type" (eqType (exprType (Lam logicalBinder (Var logicalBinder))) (ty mode))
  check "logical forwarding" (accepted (Lam logicalBinder (consume binder)))
  check "ordinary binder cannot supply a logical argument" (not (accepted (Lam binder (consume binder))))
  case toIfaceExpr (Lam logicalBinder (Var logicalBinder)) of
    IfaceLam (Iface.IfaceIdBndr _, _, LogicalMode) (IfaceLcl _) -> pure ()
    _ -> fail "logical lambda unfolding"
  case types of
    [FunTy {}, DepFunTy {}, DepFunTy {}, FunTy {}, DepFunTy {}, DepFunTy {}] -> pure ()
    _ -> fail "vacuous binder canonicalization"
