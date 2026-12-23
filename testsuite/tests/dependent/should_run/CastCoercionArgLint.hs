{-# LANGUAGE BlockArguments #-}
-- Verify mkCastTy (CoercionTy co) kco across Nominal, Representational,
-- Phantom, bogus non-equality RHS, and mismatched equality TyCon cases.
-- See (EQ5) in Note [Respecting definitional equality] in GHC.Core.TyCo.Rep.
module Main (main) where

import Control.Exception (SomeException, evaluate, try)
import Control.Monad (unless)
import Control.Monad.IO.Class (liftIO)
import System.Environment (getArgs)
import System.Exit (exitFailure)

import GHC (runGhc, getSessionDynFlags)
import GHC.Builtin.WiredIn.Prim (mkTemplateTyConBinders)
import GHC.Builtin.WiredIn.Types
  ( intTy, boolTy, charTy, doubleTy
  , liftedTypeKind, zeroBitRepTy, cONSTRAINTTyCon
  )
import GHC.Core (Expr(Coercion))
import GHC.Core.Coercion
  ( Coercion, CoVar, Role(..)
  , mkCoercionType, mkCoVar, mkCoVarCo, mkNomReflCo, mkPhantomCo, mkReflCo
  )
import GHC.Core.Lint (lintExpr)
import GHC.Core.Predicate (mkNomEqPred)
import GHC.Core.TyCo.Compare (eqType)
import GHC.Core.TyCo.Rep (Type(CoercionTy))
import GHC.Core.TyCon
  ( TyCon, mkFamilyTyCon, FamTyConFlav(..), Injectivity(..) )
import GHC.Core.Type
  ( mkCastTy, mkTyConApp, mkTyVarTy, mkVisFunTyManyU, isCoercionTy, typeKind )
import GHC.Data.FastString (fsLit)
import GHC.Driver.Config.Core.Lint (initLintConfig)
import GHC.Types.Name (mkInternalName)
import GHC.Types.Name.Occurrence (mkTcOccFS, mkTyVarOccFS, mkVarOccFS)
import GHC.Types.SrcLoc (noSrcSpan)
import GHC.Types.Unique (mkUniqueGrimily)
import GHC.Types.Var (TyVar, mkTyVar)
import GHC.Utils.Error (pprMessageBag)
import GHC.Utils.Outputable (renderWithContext, defaultSDocContext, ppr)

mkTv :: Int -> String -> Type -> TyVar
mkTv i s =
  mkTyVar $
    mkInternalName (mkUniqueGrimily (fromIntegral i))
                   (mkTyVarOccFS (fsLit s))
                   noSrcSpan

mkCv :: Int -> String -> Type -> CoVar
mkCv i s =
  mkCoVar $
    mkInternalName (mkUniqueGrimily (fromIntegral i))
                   (mkVarOccFS (fsLit s))
                   noSrcSpan

mkOpenFam :: Int -> String -> TyCon
mkOpenFam i s =
  let res_kind = mkTyConApp cONSTRAINTTyCon [zeroBitRepTy]
      tc_kind  = mkVisFunTyManyU liftedTypeKind res_kind
      bndrs    = mkTemplateTyConBinders [] (const [liftedTypeKind])
  in mkFamilyTyCon
       (mkInternalName (mkUniqueGrimily (fromIntegral i))
                       (mkTcOccFS (fsLit s))
                       noSrcSpan)
       tc_kind
       bndrs
       0
       res_kind
       Nothing
       OpenTypeFamilyTyCon
       Nothing
       NotInjective

main :: IO ()
main = do
  [libdir] <- getArgs
  runGhc (Just libdir) $ do
    dflags <- getSessionDynFlags
    liftIO $ do
      let a_tv = mkTv 1 "a" liftedTypeKind
          c_tv = mkTv 2 "c" (mkTyConApp cONSTRAINTTyCon [zeroBitRepTy])
          fam_tc = mkOpenFam 3 "F"
          fam_a = mkTyConApp fam_tc [mkTyVarTy a_tv]

          -- 1. Nominal: (Int ~# Int) ~N (Bool ~# Bool)
          nom_co = mkNomReflCo intTy
          nom_lhs = mkCoercionType Nominal intTy intTy
          nom_rhs = mkCoercionType Nominal boolTy boolTy
          nom_cv = mkCv 10 "kco_nom" (mkNomEqPred nom_lhs nom_rhs)

          -- 2. Representational: (Int ~R# Int) ~N (Bool ~R# Bool)
          rep_co = mkReflCo Representational intTy
          rep_lhs = mkCoercionType Representational intTy intTy
          rep_rhs = mkCoercionType Representational boolTy boolTy
          rep_cv = mkCv 11 "kco_rep" (mkNomEqPred rep_lhs rep_rhs)

          -- 3. Phantom: (Int ~P# Bool) ~N (Char ~P# Double)
          ph_co = mkPhantomCo (mkNomReflCo liftedTypeKind) intTy boolTy
          ph_lhs = mkCoercionType Phantom intTy boolTy
          ph_rhs = mkCoercionType Phantom charTy doubleTy
          ph_cv = mkCv 12 "kco_ph" (mkNomEqPred ph_lhs ph_rhs)

          -- 4. Bogus type family RHS: (Int ~# Int) ~N F a
          fam_cv = mkCv 13 "kco_fam" (mkNomEqPred nom_lhs fam_a)

          -- 5. Bogus type variable RHS: (Int ~# Int) ~N c
          var_cv = mkCv 14 "kco_var" (mkNomEqPred nom_lhs (mkTyVarTy c_tv))

          -- 6. Mismatched equality TyCon: (Int ~# Bool) ~N (Int ~R# Bool)
          eq_nom_cv = mkCv 15 "co_nb" (mkCoercionType Nominal intTy boolTy)
          mis_lhs = mkCoercionType Nominal intTy boolTy
          mis_rhs = mkCoercionType Representational intTy boolTy
          mis_cv = mkCv 16 "kco_mis" (mkNomEqPred mis_lhs mis_rhs)

          vars = [a_tv, c_tv, nom_cv, rep_cv, ph_cv, fam_cv, var_cv, eq_nom_cv, mis_cv]
          cfg = initLintConfig dflags vars

          checkCase :: String -> Bool -> Coercion -> CoVar -> Type -> IO Bool
          checkCase label expectPushed co kcv expectedKind = do
            res <- try $ do
              ty <- evaluate (mkCastTy (CoercionTy co) (mkCoVarCo kcv))
              let pushed = isCoercionTy ty
              tk <- evaluate (typeKind ty)
              mbErrs <- evaluate (lintExpr cfg (Coercion (mkNomReflCo ty)))
              pure (ty, pushed, tk, mbErrs)
            case res of
              Left (err :: SomeException) -> do
                putStrLn $ "FAIL " ++ label ++ ": panicked: " ++ show err
                pure False
              Right (ty, pushed, tk, mbErrs) -> do
                if pushed /= expectPushed then do
                  putStrLn $ "FAIL " ++ label ++ ": expected pushed=" ++ show expectPushed
                             ++ ", got " ++ renderWithContext defaultSDocContext (ppr ty)
                  pure False
                else if not (tk `eqType` expectedKind) then do
                  putStrLn $ "FAIL " ++ label ++ ": kind mismatch, got "
                             ++ renderWithContext defaultSDocContext (ppr tk)
                  pure False
                else case mbErrs of
                  Just errs -> do
                    putStrLn $ "FAIL " ++ label ++ ": Lint failed:\n"
                               ++ renderWithContext defaultSDocContext (pprMessageBag errs)
                    pure False
                  Nothing -> do
                    putStrLn $ "PASS " ++ label
                    pure True

      r1 <- checkCase "nominal"    True  nom_co nom_cv nom_rhs
      r2 <- checkCase "repr"       True  rep_co rep_cv rep_rhs
      r3 <- checkCase "phantom"    True  ph_co  ph_cv  ph_rhs
      r4 <- checkCase "family-rhs" False nom_co fam_cv fam_a
      r5 <- checkCase "var-rhs"    False nom_co var_cv (mkTyVarTy c_tv)
      r6 <- checkCase "mismatch"   False (mkCoVarCo eq_nom_cv) mis_cv mis_rhs
      unless (and [r1, r2, r3, r4, r5, r6]) exitFailure
