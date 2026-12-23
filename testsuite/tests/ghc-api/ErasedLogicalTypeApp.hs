module Main (main) where

import Prelude
import Control.Monad (unless)
import Data.Maybe (isNothing)
import GHC (getSession, getSessionDynFlags, runGhc, setSessionDynFlags)
import GHC.Builtin.WiredIn.Types (boolTy, eqTyCon, intTy, manyDataConTy, trueDataCon, unmatchableDataConTy)
import GHC.Core.DataCon (dataConName, promoteDataCon)
import GHC.Core.TyCo.Compare (eqType)
import GHC.Core.TyCo.Rep (mkForAllTy, mkFunTy)
import GHC.Core.Type (mkTyConApp)
import GHC.Data.FastString (fsLit)
import GHC.Hs
import GHC.Parser.Annotation (noAnn, noLocA)
import GHC.Tc.Errors.Ppr ()
import GHC.Tc.Gen.App (tcApp)
import GHC.Tc.Gen.Head (splitHsApps)
import GHC.Tc.Module (runTcInteractive)
import GHC.Tc.Types.Origin (SkolemInfoAnon(ForAllSkol), TyVarBndrs(HsTyVarBndrsRn), mkSkolemInfo)
import GHC.Tc.Utils.Env (tcExtendIdEnv, tcExtendNameTyVarEnv)
import GHC.Tc.Utils.Instantiate (tcInstSkolTyVars)
import GHC.Tc.Utils.Monad (TcMPluginHandling(NoTcMPlugins))
import GHC.Tc.Utils.TcMType (runInferRho)
import GHC.Tc.Utils.TcType (mkPhiTy)
import GHC.Types.Error (Diagnostic(diagnosticCode), DiagnosticCode(..), errMsgDiagnostic, getMessages, isEmptyMessages)
import GHC.Types.Id (mkSysLocal)
import GHC.Types.Name (Name, getOccName, mkSysTvName)
import GHC.Types.Name.Reader (WithUserRdr(..), mkRdrUnqual)
import GHC.Types.SrcLoc (unLoc)
import GHC.Types.Unique (mkUniqueGrimilyWithTag)
import GHC.Types.Var
import System.Environment (getArgs)

main :: IO ()
main = do
  [libdir] <- getArgs
  env <- runGhc (Just libdir) $ do
    dflags <- getSessionDynFlags
    setSessionDynFlags dflags
    getSession
  let name n spelling = mkSysTvName (mkUniqueGrimilyWithTag 'q' n) (fsLit spelling)
      variable n spelling = mkTyVar (name n spelling) boolTy
      binder = Bndr (variable 1 "b") (InvisibleForAll LogicalMode SpecifiedSpec)
      sig = mkForAllTy unmatchableDataConTy binder intTy
      f = mkSysLocal (fsLit "f") (mkUniqueGrimilyWithTag 'q' 2) manyDataConTy sig
      occurrence :: Name -> LIdOccP GhcRn
      occurrence n = noLocA (WithUserRdr (mkRdrUnqual (getOccName n)) n)
      typeName :: PromotionFlag -> Name -> LHsType GhcRn
      typeName p n = noLocA (HsTyVar noAnn p (occurrence n))
      apply :: LHsExpr GhcRn -> LHsType GhcRn -> LHsExpr GhcRn
      apply fn arg = noLocA (HsAppType Nothing fn (mkEmptyWildCardBndrs arg))
      varExpr n = noLocA (mkHsVar (noLocA n) :: HsExpr GhcRn)
      infer source = runInferRho $ \expected -> do
        let expr = unLoc source
        (headExpr, args) <- splitHsApps expr
        tcApp expr headExpr args expected
      run arg = runTcInteractive NoTcMPlugins env $
        tcExtendIdEnv [f] (infer (apply (varExpr (varName f)) arg))
      forward callee headExpr mode = runTcInteractive NoTcMPlugins env $ do
        info <- mkSkolemInfo (ForAllSkol (HsTyVarBndrsRn ([] :: [HsTyVarBndr Specificity GhcRn])))
        (_, [skolem]) <- tcInstSkolTyVars info
          [setVarTermMode mode (variable 3 "freshSkolem")]
        let writtenName = name 4 "written"
        tcExtendIdEnv [callee] $
          tcExtendNameTyVarEnv [(writtenName, skolem)] $
            infer (apply headExpr (typeName NotPromoted writtenName))
      g = mkSysLocal (fsLit "g") (mkUniqueGrimilyWithTag 'q' 5) manyDataConTy
            (mkFunTy FTF_T_T unmatchableDataConTy manyDataConTy boolTy sig)
      trueTy = mkTyConApp (promoteDataCon trueDataCon) []
      predicate = mkTyConApp eqTyCon [boolTy, trueTy, trueTy]
      h = mkSysLocal (fsLit "h") (mkUniqueGrimilyWithTag 'q' 6) manyDataConTy
            (mkPhiTy [predicate] sig)
      trueName = dataConName trueDataCon
      saturated = noLocA (HsApp noExtField (varExpr (varName g)) (varExpr trueName))
      accepted label (msgs, result) =
        unless (isEmptyMessages msgs && maybe False ((`eqType` intTy) . snd) result) $
          fail label
      rejected label (msgs, result) =
        unless (isNothing result && any unavailable (getMessages msgs)) $
          fail label
      unavailable envelope =
        diagnosticCode (errMsgDiagnostic envelope) == Just (DiagnosticCode "GHC" 43987)
  run (typeName IsPromoted trueName) >>= accepted "explicit constructor"
  forward f (varExpr (varName f)) LogicalMode >>= accepted "explicit lexical logical skolem"
  forward f (varExpr (varName f)) ProgrammaticMode >>= rejected "explicit programmatic skolem"
  run (noLocA (HsWildCardTy (HoleVar (noLocA unnamedHoleRdrName)))) >>= rejected "explicit wildcard"
  (runTcInteractive NoTcMPlugins env $
    tcExtendIdEnv [g] (infer (apply saturated (typeName IsPromoted trueName))))
      >>= accepted "explicit constructor after a plain value argument"
  forward g saturated LogicalMode >>= accepted "logical index after a plain value argument"
  forward g saturated ProgrammaticMode >>= rejected "programmatic index after a plain value argument"
  (runTcInteractive NoTcMPlugins env $
    tcExtendIdEnv [h] (infer (apply (varExpr (varName h)) (typeName IsPromoted trueName))))
      >>= rejected "explicit argument after runtime dictionary"
