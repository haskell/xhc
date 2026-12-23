{-# LANGUAGE GHC2024 #-}
-- | Regression test: zonkCoVarOcc must zonk EvBind CoVar occurrences in
-- ZonkTcM (via zonkEvBndr) so no raw TcTyVar leaks into desugared Core.
module Main (main) where

import Control.Monad (unless)
import Control.Monad.IO.Class (liftIO)
import GHC
import GHC.Core (Alt (..), Bind (..), CoreExpr, Expr (..))
import GHC.Core.TyCo.FVs (tyCoVarsOfCoList, tyCoVarsOfTypeList)
import GHC.Core.TyCo.Rep (Coercion, Type)
import GHC.Types.Var (Var, isTcTyVar, varType)
import GHC.Unit.Module.ModGuts (mg_binds)
import GHC.Utils.Outputable (showPprUnsafe)
import System.Environment (getArgs)

collectBind :: Bind Var -> ([Var], Int)
collectBind (NonRec b e) = combine (checkVar b, 0) (collectExpr e)
collectBind (Rec prs) =
  foldr (\(b, e) acc -> combine (checkVar b, 0) (combine (collectExpr e) acc)) ([], 0) prs

collectExpr :: CoreExpr -> ([Var], Int)
collectExpr e = case e of
  Var v          -> (checkVar v, 0)
  Lit _          -> ([], 0)
  App f a        -> combine (collectExpr f) (collectExpr a)
  Lam b body     -> combine (checkVar b, 0) (collectExpr body)
  Let bd body    -> combine (collectBind bd) (collectExpr body)
  Case s b t alts ->
    foldr combine
      (combine (collectExpr s) (checkVar b ++ checkTy t, 0))
      [combine (concatMap checkVar bs, 0) (collectExpr r) | Alt _ bs r <- alts]
  Cast x co      -> combine (collectExpr x) (checkCo co, 1)
  Tick _ x       -> collectExpr x
  Type t         -> (checkTy t, 0)
  Coercion co    -> (checkCo co, 1)
  Pack s w x     -> combine (checkTy s ++ checkTy w, 0) (collectExpr x)
  Unpack w p s b -> combine (checkVar w ++ checkVar p, 0) (combine (collectExpr s) (collectExpr b))

checkVar :: Var -> [Var]
checkVar v = [v | isTcTyVar v] ++ checkTy (varType v)

checkTy :: Type -> [Var]
checkTy = filter isTcTyVar . tyCoVarsOfTypeList

checkCo :: Coercion -> [Var]
checkCo = filter isTcTyVar . tyCoVarsOfCoList

combine :: ([Var], Int) -> ([Var], Int) -> ([Var], Int)
combine (vs1, n1) (vs2, n2) = (vs1 ++ vs2, n1 + n2)

main :: IO ()
main = do
  [libdir] <- getArgs
  runGhc (Just libdir) $ do
    dflags <- getSessionDynFlags
    _ <- setSessionDynFlags dflags
    target <- guessTarget "ZonkCoVarOccNoTcTyVarTarget.hs" Nothing Nothing
    setTargets [target]
    _ <- load LoadAllTargets
    graph <- getModuleGraph
    let [summary] = [ ms | ms <- mgModSummaries graph
                         , moduleNameString (ms_mod_name ms) == "ZonkCoVarOccNoTcTyVarTarget" ]
    tc_mod <- typecheckModule NoTcMPlugins =<< parseModule summary
    ds_mod <- desugarModule tc_mod
    let binds = mg_binds (coreModule ds_mod)
        (leaks, coCount) = foldr (combine . collectBind) ([], 0) binds
    liftIO $ do
      unless (coCount > 0) $
        fail "Expected at least one coercion in desugared Core"
      unless (null leaks) $
        fail ("Found leaked TcTyVars in desugared Core: " ++ showPprUnsafe leaks)
      putStrLn "zonk-covar-occ: ok"
