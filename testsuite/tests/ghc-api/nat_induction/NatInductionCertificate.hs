module Main (main) where

import Control.Monad (unless)
import Control.Monad.IO.Class (liftIO)
import Data.Foldable (traverse_)
import qualified GHC
import GHC.Builtin.WiredIn.Types (boolTyCon)
import GHC.Core.Coercion (Role(..), coercionKind, coercionRole, mkForAllCo, mkInstCo, mkNomReflCo, mkSelCo, mkSubCo)
import GHC.Core.FamInstEnv (emptyFamInstEnvs, reduceTyFamApp_maybe)
import GHC.Core.Lint (LintConfig, lintCoercion_InScope)
import GHC.Core.TyCo.Compare (eqType)
import GHC.Core.TyCo.Rep (Type(..), Coercion(..), CoSel(..))
import GHC.Core.TyCon (TyCon)
import GHC.Core.Type (mkTyConTy, mkTyVarTy)
import GHC.Data.Bag (isEmptyBag)
import GHC.Data.FastString (fsLit)
import GHC.Data.Pair (Pair(..))
import GHC.Driver.Config.Core.Lint (initLintConfig)
import GHC.Driver.Env (hsc_logger)
import GHC.Types.Name (getOccString, mkSysTvName)
import GHC.Types.Unique (mkUniqueGrimilyWithTag)
import GHC.Types.Var (TerminationMode(..), VarBndr(..), mkTyVar, forAllTermMode)
import GHC.Types.Var.Env (emptyInScopeSet, mkInScopeSet)
import GHC.Types.Var.Set (unitVarSet)
import NatCertificate
import System.Environment (getArgs)
import System.Exit (die)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [libdir, source] -> GHC.runGhc (Just libdir) (run source)
    _ -> die "usage: nat-certificate LIBDIR NatProducer.hs"

run :: FilePath -> GHC.Ghc ()
run source = do
  env <- GHC.getSession
  flags <- GHC.getSessionDynFlags
  (configured, extra, _) <- GHC.parseDynamicFlags (hsc_logger env) flags
    (map GHC.noLoc ["-package-env", "-", "-no-user-package-db", "-fno-code"])
  unless (null extra) $ liftIO $ die "unexpected driver flags"
  GHC.setSessionDynFlags configured
  target <- GHC.guessTarget source Nothing Nothing
  GHC.setTargets [target]
  loaded <- GHC.load GHC.LoadAllTargets
  case loaded of
    GHC.Succeeded -> pure ()
    GHC.Failed -> liftIO $ die "producer failed to compile"
  producer <- GHC.findModule (GHC.mkModuleName "NatProducer") Nothing
  proxyModule <- GHC.findModule (GHC.mkModuleName "Data.Proxy") Nothing
  nat <- tyCon producer "Nat"
  plus <- tyCon producer "Plus"
  copy <- tyCon producer "Copy"
  proxy <- tyCon proxyModule "Proxy"
  current <- GHC.getSessionDynFlags
  liftIO (checkFixture (initLintConfig current []) nat plus copy proxy)

tyCon :: GHC.Module -> String -> GHC.Ghc TyCon
tyCon mod label = do
  info <- GHC.getModuleInfo mod
  let names = maybe [] GHC.modInfoExports info
  things <- traverse GHC.lookupName [name | name <- names, getOccString name == label]
  case [tc | Just (GHC.ATyCon tc) <- things] of
    [tc] -> pure tc
    _ -> liftIO (die ("expected one TyCon for " ++ label))

checkFixture :: LintConfig -> TyCon -> TyCon -> TyCon -> TyCon -> IO ()
checkFixture lint nat plus copy proxy = do
  s <- either die pure (schema nat proxy)
  let mkName i = mkSysTvName (mkUniqueGrimilyWithTag 'i' i) (fsLit "k")
      p = mkTyVar (mkName 1) (mkTyConTy nat)
      k = logicalVar p
      sameSpelling = logicalVar (mkTyVar (mkName 2) (mkTyConTy nat))
      z = zero s
      one = successor s z
      two = successor s one
      f = Family plus [] [z]
      g = Family copy [] []
      check = verify lint s
      coercions = fromEquations s
      attempt = either die pure
  rightUnit@(base, sf, sg) <- attempt (coercions k f Identity)
  verified <- attempt (check f Identity rightUnit)
  twoFamilies <- attempt (coercions sameSpelling f g >>= check f g)
  let Pair claimL claimR = claim verified (mkName 3)
  yes "both quantified claim endpoints lint" (lintCo lint (mkNomReflCo claimL) && lintCo lint (mkNomReflCo claimR))
  yes "neutral claim binds a logical index and remains nonconvertible" $ case (claimL, claimR) of
    (ForAllTy _ (Bndr _ lf) _, ForAllTy _ (Bndr _ rf) _) ->
      forAllTermMode lf == LogicalMode && forAllTermMode rf == LogicalMode && not (eqType claimL claimR)
    _ -> False
  yes "ordinary family reducer stays stuck on open Plus k Zero" $
    case reduceTyFamApp_maybe emptyFamInstEnvs Nominal plus [mkTyVarTy k, z] of
      Nothing -> True
      Just _ -> False
  traverse_ (checkFinite lint f Identity verified) [("zero", z), ("one", one), ("two", two)]
  checkFinite lint f g twoFamilies ("two families at two", two)
  (inst, projected) <- attempt (stepAt verified True one)
  let rawProjection = mkSelCo (SelTyCon 1 Nominal) inst
  yes "finite raw InstCo and both nominal Proxy projections lint" $
    lintCo lint inst && lintCo lint rawProjection && lintCo lint projected
      && sameEndpoints rawProjection projected
  (_, programmatic, _) <- attempt (coercions p f Identity)
  (_, foreignStep, _) <- attempt (coercions sameSpelling g Identity)
  rejected "programmatic step binder" "left step: expected specified logical Nat binders" (check f Identity (base, programmatic, sg))
  rejected "representational step" "left step: expected nominal coercion" (check f Identity (base, mkSubCo sf, sg))
  rejected "step from a different family" "left step: unsupported coercion or unlisted family axiom" (check f Identity (base, foreignStep, sg))
  rejected "wrong step endpoints" "left step: step has the wrong endpoints" (check f Identity (base, sg, sg))
  rejected "different bases" "base reductions end at different Nat terms" (coercions k f (Family plus [one] []))
  case sf of
    ForAllCo old fl fr ma kind body -> do
      let renamedBody = mkInstCo sf (mkNomReflCo (mkTyVarTy sameSpelling))
          renamed = mkForAllCo sameSpelling fl fr ma kind renamedBody
          escaped = mkForAllCo sameSpelling fl fr ma kind body
          underOuter = lintCoercion_InScope lint (mkInScopeSet (unitVarSet old)) escaped
      yes "smart instantiation and re-abstraction preserve the step under a fresh Unique" $
        lintCo lint renamed && sameEndpoints sf renamed
      yes "same spelling and distinct unique lint under the outer binder" (isEmptyBag (snd underOuter))
      rejected "escaped predecessor" "left step: free variable in certificate" (check f Identity (base, escaped, sg))
    _ -> die "expected a nonreflexive family step ForAllCo"
  rejected "programmatic argument" "induction needs a closed finite Nat" (specialize verified (mkTyVarTy p))
  rejected "open logical argument" "induction needs a closed finite Nat" (specialize verified (mkTyVarTy sameSpelling))
  rejected "wrong Nat schema" "expected one zero constructor and one unary recursive constructor" (schema boolTyCon proxy)

checkFinite :: LintConfig -> Endo -> Endo -> Verified -> (String, Type) -> IO ()
checkFinite lint f g verified (label, n) = do
  co <- either die pure (specialize verified n)
  let Pair l r = coercionKind co
  yes label (coercionRole co == Nominal && eqType l (applyEndo f n)
    && eqType r (applyEndo g n) && lintCo lint co)

sameEndpoints :: Coercion -> Coercion -> Bool
sameEndpoints a b =
  let Pair l1 r1 = coercionKind a
      Pair l2 r2 = coercionKind b
  in eqType l1 l2 && eqType r1 r2

lintCo :: LintConfig -> Coercion -> Bool
lintCo lint = isEmptyBag . snd . lintCoercion_InScope lint emptyInScopeSet

yes :: String -> Bool -> IO ()
yes label ok = if ok then putStrLn ("PASS " ++ label) else die ("FAIL " ++ label)

rejected :: String -> String -> Either String a -> IO ()
rejected label expected result = case result of
  Left actual | actual == expected -> putStrLn ("REJECT " ++ label ++ " | " ++ actual)
  Left actual -> die ("unexpected diagnostic for " ++ label ++ ": " ++ actual)
  Right _ -> die ("unexpected acceptance: " ++ label)
