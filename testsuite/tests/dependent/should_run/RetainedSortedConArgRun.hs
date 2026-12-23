{-# LANGUAGE AllowAmbiguousTypes, DependentTypes #-}
-- Runtime and cross-module unfolding test for retained constructors with
-- post-field nominal equalities and homogeneous retained result equalities
-- passed directly as retained arguments.
module Main where

import Data.Type.Equality ((:~:) (Refl))
import RetainedSortedRefineLib
import RetainedSortedRefine
import RetainedSortedConArg

main :: IO ()
main = do
  let addEq    = ConEq Add (AConsEq (VarEq HasExpr Z) (AConsEq (VarEq HasExpr (S Z)) ANilEq)) :: TmEq Expr
      addMix   = ConMix Add (AConsMix (VarMix Expr Z) (AConsMix (VarMix Expr (S Z)) ANilMix)) :: TmMix Expr
      addRes   = ConRes Add (AConsRes (VarRes Expr Z) (AConsRes (VarRes Expr (S Z)) ANilRes))
      addTrail = ConTrail Add (AConsEq (VarEq HasExpr Z) (AConsEq (VarEq HasExpr Z) ANilEq)) :: TmTrail Expr
      bothC    = BothCon Add Z :: BothTm (S Z) Expr
      bothT    = BothTwo Arr (S Z) :: BothTm (S (S Z)) Ty
  case appConEqAdd of Refl -> putStrLn "eq-add"
  case appConEqAddVta of Refl -> putStrLn "eq-vta"
  print appConEqAddInfer
  print (appConEqBranch addEq)
  print (appConEqBoxed @Expr Add (AConsEq (VarEq HasExpr Z) (AConsEq (VarEq HasExpr Z) ANilEq)))
  case appVarMix of Refl -> putStrLn "mix-var"
  print appVarMixInfer
  case appConMixAdd of Refl -> putStrLn "mix-con"
  print (appConMixBranch addMix)
  case appVarRes of WVarRes -> putStrLn "res-var"
  case appConResAdd of WConRes _ -> putStrLn "res-con"
  print appConResAddInfer
  print (appConResBranch addRes)
  print (appConResBoxed @Expr Add (AConsRes (VarRes Expr Z) (AConsRes (VarRes Expr Z) ANilRes)))
  case appConTrailAdd of Refl -> putStrLn "trail-add"
  print (appConTrailBranch addTrail)
  case appBothBase of SBase -> putStrLn "both-base"
  case appBothConAdd of SCon -> putStrLn "both-con"
  print (appBothConBranch bothC)
  print (appBothConBranch bothT)
  case appBothTwoAdd of STwo -> putStrLn "both-two"
  print (appBothTwoBranch Arr Z)
  case appConEq2Custom of WEq2Con -> putStrLn "custom-eq2"
  case appConRes2Custom of WRes2Con -> putStrLn "custom-res2"
  case appConEq2CustomVar (S Z) of WEq2Con -> putStrLn "custom-eq2-var"
  case appConRes2CustomVar (S Z) of WRes2Con -> putStrLn "custom-res2-var"
  print caseConEq2Custom
  print caseConRes2Custom
  -- Direct cross-module calls on constructed retained arguments.
  case lawTmEq @Expr (ConEq Add (AConsEq (VarEq HasExpr Z) (AConsEq (VarEq HasExpr Z) ANilEq))) of
    Refl -> putStrLn "xmod-eq"
  case witnessTmRes (ConRes Add (AConsRes (VarRes Expr Z) (AConsRes (VarRes Expr Z) ANilRes))) of
    WConRes _ -> putStrLn "xmod-res"
  case witnessEq2 (ConEq2 (Custom (S Z)) (AConsEq2 (VarEq2 Ty Z) ANilEq2)) of
    WEq2Con -> putStrLn "xmod-custom-eq2"
  case witnessRes2 (ConRes2 (Custom (S Z)) (AConsRes2 (VarRes2 Ty Z) ANilRes2)) of
    WRes2Con -> putStrLn "xmod-custom-res2"
