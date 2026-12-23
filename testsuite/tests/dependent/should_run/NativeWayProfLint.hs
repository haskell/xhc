-- Exercise the WayProf desugaring, simplification, tidying, CorePrep, STG, and
-- Cmm pipeline with full linting on native dependent Core and scoped-dictionary
-- Core, even when profiling libraries are not installed.
module Main (main) where

import Control.Monad (forM_, unless)
import Control.Monad.IO.Class (liftIO)
import System.Environment (getArgs)

import GHC
import GHC.Core (Alt(..), Bind(..), CoreProgram, Expr(..))
import GHC.Core.Opt.CallerCC.Types (parseCallerCcFilter)
import GHC.Driver.Backend (ncgBackend)
import GHC.Driver.Env (HscEnv(..))
import GHC.Driver.Main (hscDesugar, hscGenHardCode, hscSimplify, hscTidy)
import GHC.Driver.Main.Hsc (checkNativeDependentModule)
import GHC.Driver.Session
import GHC.Platform.Ways (Way(..), addWay)
import GHC.Tc.Utils.Monad (TcMPluginHandling(..))
import GHC.Types.Tickish (GenTickish(..))
import GHC.Unit.Module.Graph (mgModSummaries)
import GHC.Unit.Module.ModGuts (CgGuts(..), ModGuts(..))

countProfNotes :: CoreProgram -> Int
countProfNotes = sum . map countBind
  where
    countBind (NonRec _ e) = countExpr e
    countBind (Rec bs)     = sum (map (countExpr . snd) bs)
    countExpr (Tick ProfNote{} e) = 1 + countExpr e
    countExpr (Tick _ e)          = countExpr e
    countExpr (App f a)           = countExpr f + countExpr a
    countExpr (Lam _ e)           = countExpr e
    countExpr (Let b e)           = countBind b + countExpr e
    countExpr (Case s _ _ alts)   = countExpr s + sum [countExpr r | Alt _ _ r <- alts]
    countExpr (Cast e _)          = countExpr e
    countExpr (Pack _ _ e)        = countExpr e
    countExpr (Unpack _ _ p b)    = countExpr p + countExpr b
    countExpr _                   = 0

runConfig :: FilePath -> FilePath -> String -> Int -> (DynFlags -> DynFlags) -> IO ()
runConfig libdir src label optLvl tweak = runGhc (Just libdir) $ do
  df0 <- getSessionDynFlags
  let df1 = updOptLevel optLvl
          $ gopt_set (gopt_set (gopt_set df0 Opt_DoCoreLinting) Opt_DoStgLinting) Opt_DoCmmLinting
      df2 = df1 { backend = ncgBackend, ghcLink = NoLink }
  _ <- setSessionDynFlags df2
  tgt <- guessTarget src Nothing Nothing
  setTargets [tgt]
  mg <- depanal [] False
  let [modSum] = mgModSummaries mg
  p <- parseModule modSum
  tc <- typecheckModule StartAndKeepRunningTcMPlugins p
  hsc0 <- getSession
  let dfProf0 = tweak (ms_hspp_opts modSum)
      dfProf  = dfProf0 { targetWays_ = addWay WayProf (targetWays_ dfProf0) }
      hscProf = hsc0 { hsc_dflags = dfProf }
      modSum' = modSum { ms_hspp_opts = dfProf }
      mod_loc = ms_location modSum'
      tc_gbl  = fst (tm_internals_ tc)
  liftIO $ do
    guts0 <- hscDesugar hscProf modSum' tc_gbl
    let n0 = countProfNotes (mg_binds guts0)
    guts1 <- hscSimplify hscProf [] guts0
    (cg_guts, _) <- hscTidy hscProf guts1
    let n1 = countProfNotes (cg_binds cg_guts)
    _ <- checkNativeDependentModule hscProf (cg_binds cg_guts) [] (cg_tycons cg_guts)
    _ <- hscGenHardCode hscProf cg_guts mod_loc (label ++ "_" ++ src ++ ".s")
    unless (n0 > 0 || n1 > 0) $
      fail (src ++ "/" ++ label ++ ": expected ProfNotes")
    putStrLn (src ++ " " ++ label ++ " OK")

main :: IO ()
main = do
  [libdir] <- getArgs
  let allFilter = case parseCallerCcFilter "*.*" of
        Right f -> f
        Left e  -> error e
      configs =
        [ ("O0_prof_auto_all",    0, \d -> d { profAuto = ProfAutoAll })
        , ("O0_prof_auto_calls",  0, \d -> d { profAuto = ProfAutoCalls })
        , ("O1_prof_auto_all",    1, \d -> d { profAuto = ProfAutoAll })
        , ("O1_prof_auto_calls",  1, \d -> d { profAuto = ProfAutoCalls })
        , ("O1_prof_callers_all", 1, \d -> d { callerCcFilters = [allFilter] })
        , ("O1_prof_late_inline", 1, \d -> gopt_set d Opt_ProfLateInlineCcs)
        , ("O1_prof_late_all",    1, \d -> gopt_set (gopt_set (gopt_set d Opt_ProfLateCcs) Opt_ProfLateOverloadedCcs) Opt_ProfLateoverloadedCallsCCs)
        , ("O2_prof_auto_calls",  2, \d -> d { profAuto = ProfAutoCalls, callerCcFilters = [allFilter] })
        ]
  forM_ ["NativeDependentProfCore.hs", "NativeDependentProfScoped.hs"] $ \src ->
    forM_ configs $ \(lbl, lvl, tw) ->
      runConfig libdir src lbl lvl tw
