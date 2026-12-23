{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LinearTypes #-}
{-# LANGUAGE Modifiers #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeData #-}
{-# OPTIONS_GHC -Wno-unrecognised-modifiers #-}

module ThModifiersLib where

import Data.Data (showConstr, toConstr)
import Language.Haskell.TH
import Language.Haskell.TH.Syntax (Lift (..))

quotedDecls :: Q [Dec]
quotedDecls =
  [d|
    %()
    data MD
      = %() MD1 Int
      | %True MD2 Bool

    %()
    data MG where
      %() MG1 :: Int %1 -> MG
      %True MG2 :: forall a. a %1 -> MG

    %()
    newtype MN = %True MN Int

    %()
    type data MTD
      = %() MTD1 Int

    %() %True
    class MC a where
      mcVal :: a -> Int

    %()
    instance MC MD where
      mcVal (MD1 n) = n
      mcVal (MD2 True) = 1
      mcVal (MD2 False) = 0

    %()
    default (Int)

    %()
    mSig :: Int -> Int
    mSig x = x + 1

    mPat :: Int
    %() mPat = 42
  |]

quotedLinearLet :: Q Exp
quotedLinearLet =
  [|
    (\x -> let %1 y = x in y) :: a %1 -> a
  |]

quotedModPatExpr :: Q Exp
quotedModPatExpr =
  [|
    \(%() x) -> x + (5 :: Int)
  |]

quotedModPat :: Q Pat
quotedModPat = [p| %() z |]

builtModPat :: Q Pat
builtModPat = modifiedP [tupleT 0] (varP (mkName "z"))

builtDecls :: Q [Dec]
builtDecls = do
  let tyNm = mkName "BuiltMod"
      conNm = mkName "MkBuiltMod"
      valNm = mkName "builtVal"
  d1 <-
    modifiedD
      [tupleT 0]
      (dataD (cxt []) tyNm [] Nothing [modifiedC [promotedT 'True] (normalC conNm [bangType (bang noSourceUnpackedness noSourceStrictness) (conT ''Int)])] [])
  d2 <- modifiedD [tupleT 0] (sigD valNm (conT ''Int))
  d3 <- modifiedD [tupleT 0] (valD (varP valNm) (normalB [| 77 :: Int |]) [])
  pure [d1, d2, d3]

inspectModifierAsts :: Q Exp
inspectModifierAsts = do
  ds <- quotedDecls
  p <- quotedModPat
  e <- quotedLinearLet
  let dTags = [showConstr (toConstr d) | d <- ds]
      cTags =
        [ showConstr (toConstr c)
        | ModifiedD _ inner <- ds
        , c <- case inner of
            DataD _ _ _ _ cs _ -> cs
            NewtypeD _ _ _ _ c0 _ -> [c0]
            TypeDataD _ _ _ cs -> cs
            _ -> []
        ]
      pTag = showConstr (toConstr p)
      hasLinearLetMod = case e of
        SigE (LamE _ (LetE [ModifiedD [_] (ValD (VarP _) _ _)] _)) _ -> True
        _ -> False
      sampleD = ModifiedD [TupleT 0] (SigD (mkName "f") (ConT ''Int))
      sampleC = ModifiedC [TupleT 0] (NormalC (mkName "MkS") [(Bang NoSourceUnpackedness NoSourceStrictness, ConT ''Int)])
      sampleP = ModifiedP [TupleT 0] (VarP (mkName "z"))
  liftedD <- lift sampleD
  liftedC <- lift sampleC
  liftedP <- lift sampleP
  pure
    ( TupE
        [ Just (LitE (StringL (show (dTags, cTags, pTag, hasLinearLetMod))))
        , Just liftedD
        , Just liftedC
        , Just liftedP
        ]
    )
