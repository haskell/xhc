module Main (main) where

import Control.Monad (forM_, unless)
import Data.Maybe (fromJust)
import GHC (CoreModule(..), compileToCoreModule, getSessionDynFlags, runGhc, setSessionDynFlags)
import GHC.Builtin.WiredIn.Types (manyDataConTy)
import GHC.Core (Alt(..), AltCon(..), Bind(..), Expr(..), flattenBinds, mkApps)
import GHC.Core.Coercion (Role(Nominal, Representational), mkNomReflCo, mkReflCo, mkUnivCo)
import GHC.Core.DataCon (DataCon, dataConWorkId, dataConWrapId, promoteDataCon)
import GHC.Core.Termination (isLogicalArgumentCo, isLogicalIndexedDomain, isLogicalIndexedPremise, isLogicalProofArgumentForLint)
import GHC.Core.TyCo.Rep (UnivCoProvenance(PluginProv))
import GHC.Core.TyCon (TyCon, tyConDataCons, tyConTyVars)
import GHC.Core.Type (Type, mkTyConApp, mkTyConTy, mkTyVarTys)
import GHC.Core.Utils (exprType)
import GHC.Data.FastString (fsLit)
import GHC.Types.Id (Id, mkSysLocal)
import GHC.Types.Name (getOccString)
import GHC.Types.TypeEnv (typeEnvTyCons)
import GHC.Types.Unique (mkUniqueGrimilyWithTag)
import GHC.Types.Var.Env (VarEnv, emptyVarEnv, mkVarEnv)
import System.Environment (getArgs)

main :: IO ()
main = do
  [libdir] <- getArgs
  core <- runGhc (Just libdir) $ do
    _ <- getSessionDynFlags >>= setSessionDynFlags
    compileToCoreModule "LogicalIndexedProofData.hs"
  let tycons = [(getOccString tc, tc) | tc <- typeEnvTyCons (cm_types core)]
      tycon name = fromJust (lookup name tycons) :: TyCon
      con name = head [c | (_, tc) <- tycons, c <- tyConDataCons tc, getOccString c == name] :: DataCon
      bottomId = head [v | (v, _) <- flattenBinds (cm_binds core), getOccString v == "bottom"]
      generic tc = mkTyConApp tc (mkTyVarTys (tyConTyVars tc))

  -- The datatype rule.
  let accepted = ["Lt", "Strict", "Both", "Even", "Odd", "Never"]
      refused = ["Context", "Transitive", "Parameter", "Hidden", "Function", "Negative", "Runtime"
                , "Nested", "Wrapped", "Plain", "Evidence", "Nat"]
  forM_ accepted $ \name ->
    unless (isLogicalIndexedPremise (generic (tycon name))) (fail ("refused " ++ name))
  forM_ refused $ \name ->
    unless (not (isLogicalIndexedPremise (generic (tycon name)))) (fail ("accepted " ++ name))
  unless (not (isLogicalIndexedPremise (mkTyConApp (tycon "Lt") [zeroTy con]))) $
    fail "accepted an unsaturated premise"

  -- The judgment on Core. No source check runs on these expressions.
  let zero = zeroTy con
      suc t = mkTyConApp (promoteDataCon (con "Succ")) [t]
      ltTy k n = mkTyConApp (tycon "Lt") [k, n]
      ltZero m = mkApps (Var (dataConWrapId (con "LtZero"))) [Type m]
      ltSucc k m p = mkApps (Var (dataConWrapId (con "LtSucc"))) [Type k, Type m, p]
      worker m = mkApps (Var (dataConWorkId (con "LtZero")))
                   [ Type zero, Type (suc m), Type m
                   , Coercion (mkNomReflCo zero), Coercion (mkNomReflCo (suc m)) ]
      local n ty = mkSysLocal (fsLit "proof") (mkUniqueGrimilyWithTag 'i' n) manyDataConTy ty :: Id
      known = local 1 (ltTy zero (suc zero))
      unknown = local 2 (ltTy zero (suc zero))
      scope = mkVarEnv [(known, True), (unknown, False)] :: VarEnv Bool
      check = isLogicalProofArgumentForLint scope
      bot = mkApps (Var bottomId) [Type zero, Type zero]
      forged role from to = mkUnivCo (PluginProv "forged") [] role from to
      falseTy = ltTy zero zero
      accept label e = unless (check e) (fail ("rejected " ++ label))
      reject label e = unless (not (check e)) (fail ("accepted " ++ label))
      one = ltZero zero
      two = ltSucc zero (suc zero) (ltZero zero)

  unless (isLogicalIndexedDomain (exprType two)) (fail "constructor index")

  -- The argument of a cast between two logical functions. An ordinary cast keeps it.
  let trueTy = ltTy zero (suc zero)
      natTy = mkTyConTy (tycon "Nat")
      argument label expected co =
        unless (isLogicalArgumentCo co == expected) (fail ("a cast of a logical argument: " ++ label))
  argument "the same proposition" True (mkReflCo Representational trueTy)
  argument "a closed type" True (mkReflCo Representational natTy)
  argument "another proposition" False (forged Representational trueTy falseTy)
  argument "a proposition and a closed type" False (forged Representational trueTy natTy)
  argument "a type that cannot be a logical argument" False (mkReflCo Representational (generic (tycon "Function")))
  accept "a constructor" one
  accept "a constructor tree" two
  accept "a worker with reflexive evidence" (worker zero)
  accept "a logical variable" (Var known)
  accept "a logical variable in a field" (ltSucc zero (suc zero) (Var known))
  accept "a shared proof" (Let (NonRec unknown one) (ltSucc zero (suc zero) (Var unknown)))
  accept "a case on a logical variable"
    (Case (Var known) unknown (exprType two) [Alt DEFAULT [] (ltSucc zero (suc zero) (Var unknown))])

  reject "a programmatic variable" (Var unknown)
  reject "a variable out of scope" (Var (local 3 (ltTy zero (suc zero))))
  reject "a bottom" bot
  reject "a bottom in a field" (ltSucc (suc zero) (suc zero) bot)
  reject "a programmatic field" (ltSucc zero (suc zero) (Var unknown))
  reject "a shared bottom" (Let (NonRec known bot) (Var known))
  reject "a recursive proof" (Let (Rec [(known, Var known)]) (Var known))
  reject "a partial application" (mkApps (Var (dataConWrapId (con "LtSucc"))) [Type zero, Type (suc zero)])
  reject "a forged cast" (Cast one (forged Representational (exprType one) falseTy))
  reject "forged evidence"
    (mkApps (Var (dataConWorkId (con "LtZero")))
       [ Type zero, Type zero, Type zero, Coercion (mkNomReflCo zero)
       , Coercion (forged Nominal zero (suc zero)) ])
  reject "a case on a programmatic variable"
    (Case (Var unknown) known (exprType one) [Alt DEFAULT [] (Var known)])
  reject "a refused datatype"
    (mkApps (Var (dataConWrapId (con "Runtime"))) [Type zero, Var (dataConWorkId (con "Zero"))])
  unless (not (isLogicalProofArgumentForLint emptyVarEnv (Var known))) (fail "evidence without a scope")
  putStrLn "indexed proofs"

zeroTy :: (String -> DataCon) -> Type
zeroTy con = mkTyConTy (promoteDataCon (con "Zero"))
