module Main (main) where

import Control.Monad (unless)
import Control.Monad.IO.Class (liftIO)
import Data.Word (Word64)
import qualified GHC
import GHC.Builtin.WiredIn.Types (boolTy)
import GHC.Core.DataCon (promoteDataCon)
import GHC.Core.Lint (LintConfig)
import GHC.Core.Lint.Induction (checkStructuralInduction)
import GHC.Core.TyCon (TyCon, tyConDataCons)
import GHC.Core.Type (Type, mkTyConApp, mkTyConTy, mkTyVarTy)
import GHC.Data.FastString (fsLit)
import GHC.Driver.Config.Core.Lint (initLintConfig)
import GHC.Driver.Env (hsc_logger)
import GHC.Types.Name (getOccString, mkSysTvName)
import GHC.Types.Unique (mkUniqueGrimilyWithTag)
import GHC.Types.Unique.Supply (mkSplitUniqSupplyGrimily, uniqsFromSupply)
import GHC.Types.Var (TerminationMode(..), TyVar, mkTyVar, setVarTermMode)
import System.Environment (getArgs)
import System.Exit (die)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [libdir] -> GHC.runGhc (Just libdir) run
    _ -> die "usage: StructuralInductionLint LIBDIR"

run :: GHC.Ghc ()
run = do
  env <- GHC.getSession
  flags <- GHC.getSessionDynFlags
  (configured, extra, _) <- GHC.parseDynamicFlags (hsc_logger env) flags
    (map GHC.noLoc ["-package-env", "-", "-no-user-package-db", "-fno-code"])
  unless (null extra) $ liftIO $ die "unexpected driver flags"
  GHC.setSessionDynFlags configured
  let fixture = "StructuralInductionLintFixture"
  target <- GHC.guessTarget (fixture ++ ".hs") Nothing Nothing
  GHC.setTargets [target]
  loaded <- GHC.load GHC.LoadAllTargets
  case loaded of
    GHC.Succeeded -> pure ()
    GHC.Failed -> liftIO $ die "fixture failed to compile"
  modl <- GHC.findModule (GHC.mkModuleName fixture) Nothing
  tree <- tyCon modl "Tree"
  nat <- tyCon modl "Nat"
  mirror <- tyCon modl "Mirror"
  plus <- tyCon modl "Plus"
  observe <- tyCon modl "Observe"
  modes <- tyCon modl "CountMode"
  noBase <- tyCon modl "NoBase"
  current <- GHC.getSessionDynFlags
  liftIO (checkFixture (initLintConfig current []) tree nat mirror plus observe modes noBase)

tyCon :: GHC.Module -> String -> GHC.Ghc TyCon
tyCon modl label = do
  info <- GHC.getModuleInfo modl
  let names = maybe [] GHC.modInfoExports info
  things <- traverse GHC.lookupName [name | name <- names, getOccString name == label]
  case [tc | Just (GHC.ATyCon tc) <- things] of
    [tc] -> pure tc
    _ -> liftIO (die ("expected one TyCon for " ++ label))

constructor :: TyCon -> String -> Type
constructor tc label = case [con | con <- tyConDataCons tc, getOccString con == label] of
  [con] -> mkTyConTy (promoteDataCon con)
  _ -> error ("expected one constructor for " ++ label)

index :: Word64 -> Type -> TyVar
index number = setVarTermMode LogicalMode . mkTyVar name
  where name = mkSysTvName (mkUniqueGrimilyWithTag 'i' number) (fsLit "index")

checkFixture :: LintConfig -> TyCon -> TyCon -> TyCon -> TyCon -> TyCon -> TyCon -> TyCon -> IO ()
checkFixture lint tree nat mirror plus observe modes noBase = do
  supply <- mkSplitUniqSupplyGrimily 'p'
  let t = index 1 (mkTyConApp tree [boolTy])
      n = index 2 (mkTyConTy nat)
      b = index 3 (mkTyConTy noBase)
      escaped = index 4 (mkTyConApp tree [boolTy])
      tv = mkTyVarTy t
      nv = mkTyVarTy n
      bv = mkTyVarTy b
      twice x = mkTyConApp mirror [mkTyConApp mirror [x]]
      addZero x = mkTyConApp plus [x, constructor nat "Z"]
      observeCount mode = mkTyConApp observe [constructor modes mode, tv]
      check = checkStructuralInduction lint (uniqsFromSupply supply)

  _ <- accepted "mirror uses both child hypotheses" (check [] t [] (twice tv) tv)
  reject "wrong mirror motive" "no nominal proof for constructor Fork" $
    check [] t [] (twice tv) (mkTyConApp mirror [tv])
  reject "unbound index" "structural induction requires a closed homogeneous motive" $
    check [] t [] (twice tv) (mkTyVarTy escaped)
  reject "programmatic index" "structural induction requires distinct finite binders" $
    check [] (setVarTermMode ProgrammaticMode t) [] (twice tv) tv
  reject "no base constructor" "structural induction requires a base constructor" $
    check [] b [] bv bv
  rightIdentity <- accepted "right identity of addition" (check [] n [] (addZero nv) nv)
  let observeWith lemmas mode =
        let operand = observeCount mode
        in check lemmas t [] (addZero operand) operand
  reject "prior theorem is necessary" "no nominal proof for constructor Fork" $
    observeWith [] "Total"
  _ <- accepted "lemma at a total family operand" (observeWith [rightIdentity] "Total")
  reject "lemma at a partial family operand" "no nominal proof for constructor Fork" $
    observeWith [rightIdentity] "Partial"
  reject "lemma at a cyclic family operand" "no nominal proof for constructor Fork" $
    observeWith [rightIdentity] "Cyclic"

accepted :: String -> Either String a -> IO a
accepted label result = case result of
  Right value -> putStrLn ("PASS " ++ label) >> pure value
  Left why -> die (label ++ ": " ++ why)

reject :: String -> String -> Either String a -> IO ()
reject label expected result = case result of
  Left actual | actual == expected -> putStrLn ("REJECT " ++ label)
  Left actual -> die (label ++ ": " ++ actual)
  Right _ -> die ("unexpected acceptance: " ++ label)
