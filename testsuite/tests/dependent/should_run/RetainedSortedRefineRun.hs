{-# LANGUAGE DependentTypes #-}
-- Cross-module runtime check for dependent branch refinement on sorted
-- datatypes with post-field nominal equalities and retained result equalities.
module Main where

import Data.Type.Equality ((:~:)(Refl))
import RetainedSortedRefineLib
import RetainedSortedRefine

showEq :: (a :~: b) -> String
showEq Refl = "ok"

showTmEqShape :: TmEqShape t -> String
showTmEqShape VarEqShape = "var"
showTmEqShape ConEqShape = "con"

showTmMixShape :: TmMixShape t -> String
showTmMixShape VarMixShape = "var"
showTmMixShape ConMixShape = "con"

showTmResWitness :: TmResWitness t -> String
showTmResWitness WVarRes     = "var"
showTmResWitness (WConRes _) = "con"

showTmTrailShape :: TmTrailShape t -> String
showTmTrailShape VarTrailShape = "var"
showTmTrailShape ConTrailShape = "con"

showBothShape :: BothShape t -> String
showBothShape SBase = "base"
showBothShape SCon  = "con"
showBothShape STwo  = "two"

main :: IO ()
main = do
  let e1 = VarEq HasExpr Z
      e2 = VarEq HasExpr (S Z)
      eAdd = ConEq Add (AConsEq e1 (AConsEq e2 ANilEq))
  putStrLn (show (isVarEqCheck e1) ++ ":" ++ show (isVarEqCheck eAdd))
  putStrLn (showEq (lawTmEq e1))
  putStrLn (showEq (lawTmEq eAdd))
  putStrLn (showEq (lawTmEqE eAdd))
  putStrLn (showTmEqShape (tmEqShape e1) ++ ":" ++ showTmEqShape (tmEqShape eAdd))
  putStrLn (show (checkOwnEq eAdd) ++ ":" ++ show (checkWrappedEq eAdd))

  let m1 = VarMix Expr Z
      m2 = VarMix Ty (S Z)
      mLam = ConMix Lam (AConsMix m2 (AConsMix m1 ANilMix))
  putStrLn (showEq (lawTmMix m1))
  putStrLn (showEq (lawTmMix mLam))
  putStrLn (showEq (lawTmMixE mLam))
  putStrLn (showTmMixShape (tmMixShape m1) ++ ":" ++ showTmMixShape (tmMixShape mLam))
  putStrLn (show (checkOwnMix m1) ++ ":" ++ show (checkOwnMix mLam))

  let r1 = VarRes Expr Z
      r2 = VarRes Ty (S Z)
      rLam = ConRes Lam (AConsRes r2 (AConsRes r1 ANilRes))
  putStrLn (showTmResWitness (witnessTmRes r1) ++ ":" ++ showTmResWitness (witnessTmRes rLam))
  putStrLn (showTmResWitness (witnessTmResE rLam))
  putStrLn (show (checkOwnRes r1) ++ ":" ++ show (checkOwnRes rLam) ++ ":" ++ show (checkOwnResHet rLam))

  let tr1 = VarTrail HasExpr Z
      trAdd = ConTrail Add (AConsEq e1 (AConsEq e2 ANilEq))
  putStrLn (showEq (lawTmTrail tr1))
  putStrLn (showEq (lawTmTrail trAdd))
  putStrLn (showEq (lawTmTrailE trAdd))
  putStrLn (showTmTrailShape (tmTrailShape trAdd) ++ ":" ++ show (checkOwnTrail trAdd))

  let bBase = BothBase Expr Z :: BothTm Z Expr
      bCon  = BothCon Add Z
      bTwo  = BothTwo Arr (S Z)
  putStrLn (showBothShape (bothShape bBase) ++ ":" ++ showBothShape (bothShape bCon) ++ ":" ++ showBothShape (bothShape bTwo))
  putStrLn (show (checkBoth bBase) ++ ":" ++ show (checkBoth bCon) ++ ":" ++ show (checkBoth bTwo))
