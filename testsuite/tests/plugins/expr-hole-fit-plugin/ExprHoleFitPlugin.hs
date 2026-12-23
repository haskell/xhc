module ExprHoleFitPlugin (plugin) where

import Data.List (find)
import Data.Maybe (catMaybes)

import GHC.Hs (GhcPs, GhcRn, HoleKind (..), HsExpr (..), LHsExpr, noAnn, noExtField, noLocA)
import GHC.Hs.DocString (mkGeneratedHsDocStringGhc)
import GHC.Plugins
import GHC.Tc.Types (TcM, TcRef)
import GHC.Tc.Types.Constraint (Hole (..))
import GHC.Tc.Utils.Monad (newTcRef, readTcRef, writeTcRef)

plugin :: Plugin
plugin = defaultPlugin
  { holeFitPlugin = \_ -> Just (HoleFitPluginR initP runP stopP)
  , pluginRecompile = purePlugin
  }
  where
    initP :: TcM (TcRef [HoleFitCandidate])
    initP = newTcRef []

    stopP :: TcRef [HoleFitCandidate] -> TcM ()
    stopP _ = pure ()

    runP :: TcRef [HoleFitCandidate] -> HoleFitPlugin
    runP ref = HoleFitPlugin
      { candPlugin = \_ cands -> writeTcRef ref cands >> pure cands
      , fitPlugin  = checkFits ref
      }

checkFits :: TcRef [HoleFitCandidate] -> FitPlugin
checkFits ref hole fits = do
  cands <- readTcRef ref
  case holeOccStr hole of
    Just "_rn_ok" -> do
      let findNm s = getName <$> find (\c -> occNameString (getOccName c) == s) cands
      case (findNm "reverse", findNm "not", findNm "xs") of
        (Just revNm, Just notNm, Just xsNm) -> do
          let goodRn = rnApp (rnVar revNm) (rnVar xsNm)
              badRn  = rnApp (rnVar notNm) (rnVar xsNm)
          -- Check the ill-typed candidate first to prove rollback leaves no
          -- leaked errors or metavariable pollution before checking goodRn.
          mbBad  <- tcCheckExprHoleFit hole badRn
          mbGood <- tcCheckExprHoleFit hole goodRn
          let addDoc ef = ef { ehfDoc = Just [mkGeneratedHsDocStringGhc "verified by ExprHoleFitPlugin"] }
              found = map (ExprHoleFit . addDoc) (catMaybes [mbBad, mbGood])
          pure (found ++ fits)
        _ -> pure fits
    Just "_ps_ok" -> do
      let badPs  = psApp (psVar "noSuchFunction") (psVar "xs")
          goodPs = psApp (psVar "reverse") (psVar "xs")
      mbBad  <- tcCheckPsExprHoleFit hole badPs
      mbGood <- tcCheckPsExprHoleFit hole goodPs
      pure (map ExprHoleFit (catMaybes [mbBad, mbGood]) ++ fits)
    Just "_sub_hole" -> do
      let partialPs = psApp (psApp (psVar "fmap") psHole) (psVar "xs")
      mbPartial <- tcCheckPsExprHoleFit hole partialPs
      pure (map ExprHoleFit (catMaybes [mbPartial]) ++ fits)
    Just "_rel_ct" -> do
      let badNoShow = psVar "id"
          goodShow  = psApp (psVar "not") (psVar "b")
      mbBad  <- tcCheckPsExprHoleFit hole badNoShow
      mbGood <- tcCheckPsExprHoleFit hole goodShow
      pure (map ExprHoleFit (catMaybes [mbBad, mbGood]) ++ fits)
    Just "_poly_ok" -> do
      let goodPoly = psApp (psVar "reverse") (psVar "xs")
      mbGood <- tcCheckPsExprHoleFit hole goodPoly
      pure (map ExprHoleFit (catMaybes [mbGood]) ++ fits)
    Just "_lin_dup" -> do
      let badDup  = psApp (psApp (psVar "mkPair") (psVar "x")) (psVar "x")
          goodLin = psApp (psVar "mkZeroPair") (psVar "x")
      mbBad  <- tcCheckPsExprHoleFit hole badDup
      mbGood <- tcCheckPsExprHoleFit hole goodLin
      pure (map ExprHoleFit (catMaybes [mbBad, mbGood]) ++ fits)
    Just "_dep_fail" -> do
      let badArg  = noLocA (HsIf noAnn (psCon "True") (psCon "True") (psCon "False"))
          badDep  = psApp (psApp (psVar "withPoly") (psHoleNamed "_a1"))
                          (psApp (psVar "depFn") badArg)
          goodDep = psVar "goodInt"
      mbBad  <- tcCheckPsExprHoleFit hole badDep
      mbGood <- tcCheckPsExprHoleFit hole goodDep
      pure (map ExprHoleFit (catMaybes [mbBad, mbGood]) ++ fits)
    _ -> pure fits

holeOccStr :: TypedHole -> Maybe String
holeOccStr (TypedHole { th_hole = Just (Hole { hole_occ = occ }) }) = Just (occNameString (occName occ))
holeOccStr _ = Nothing

rnVar :: Name -> LHsExpr GhcRn
rnVar nm = noLocA (HsVar noExtField (noLocA (noUserRdr nm)))

rnApp :: LHsExpr GhcRn -> LHsExpr GhcRn -> LHsExpr GhcRn
rnApp f a = noLocA (HsApp noExtField f a)

psVar :: String -> LHsExpr GhcPs
psVar s = noLocA (HsVar noExtField (noLocA (mkRdrUnqual (mkVarOcc s))))

psCon :: String -> LHsExpr GhcPs
psCon s = noLocA (HsVar noExtField (noLocA (mkRdrUnqual (mkDataOcc s))))

psApp :: LHsExpr GhcPs -> LHsExpr GhcPs -> LHsExpr GhcPs
psApp f a = noLocA (HsApp noExtField f a)

psHole :: LHsExpr GhcPs
psHole = psHoleNamed "_"

psHoleNamed :: String -> LHsExpr GhcPs
psHoleNamed s = noLocA (HsHole (HoleVar (noLocA (mkRdrUnqual (mkVarOcc s)))))
