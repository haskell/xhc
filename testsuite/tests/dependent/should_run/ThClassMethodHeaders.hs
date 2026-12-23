{-# LANGUAGE ClassMethodHeaders #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RequiredTypeArguments #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}

module Main where

import Data.Kind (Type)
import Language.Haskell.TH (Dec (..), BndrVis (..), pprint)
import ThClassMethodHeadersLib

$(quotedClasses)
$(builtClass)
$(cloneReifiedClass ''SrcBits "ClonedBits" "clonedBitSize" [(BndrReq, "b")])
$(cloneReifiedClass ''SrcMix "ClonedMix" "clonedMix" [(BndrReq, "b"), (BndrInvis, "a")])
$(cloneReifiedClass ''SrcShowDef "ClonedShowDef" "clonedShowDef" [(BndrReq, "a")])
$(cloneReifiedClass ''SrcPolyTag "ClonedPolyTag" "clonedPolyTag" [(BndrInvis, "k"), (BndrReq, "a")])
$(cloneReifiedClass ''SrcInferredPoly "ClonedInferredPoly" "clonedInferredPoly" [(BndrInvis, "k"), (BndrReq, "a")])

instance QBits Int where
  qBitSize Int = 64

instance QMix Int Bool where
  qMix Bool n = n + 1

instance QShowDef Int where

instance QPolyTag Maybe where
  qPolyTag Maybe = 99

instance QInferredPoly Maybe where
  qInferredPoly Maybe n = n + 5

instance BuiltMix Int Char where
  builtMix Char n = n + 10

instance ClonedBits Int where
  clonedBitSize Int = 32

instance ClonedMix Int Bool where
  clonedMix Bool n = n + 2

instance ClonedShowDef Int where

instance ClonedPolyTag Maybe where
  clonedPolyTag Maybe = 88

instance ClonedInferredPoly Maybe where
  clonedInferredPoly Maybe n = n + 6

main :: IO ()
main = do
  print (qBitSize Int)
  print (qMix Bool @Int 41)
  print (qShowDef Int)
  print (qPolyTag Maybe)
  print (qInferredPoly Maybe 10)
  print (builtMix Char @Int 32)
  print (clonedBitSize Int)
  print (clonedMix Bool @Int 40)
  print (clonedShowDef Int)
  print (clonedPolyTag Maybe)
  print (clonedInferredPoly Maybe 10)
  let (quotedSummary, liftedDec) = $(inspectHeaderAst)
  putStrLn quotedSummary
  putStrLn (case liftedDec of ClassMethodHeaderD [(BndrReq, _), (BndrInvis, _)] (SigD _ _) -> "LIFT_OK"; _ -> "LIFT_BAD")
  putStrLn (pprint liftedDec)
  putStrLn $(inspectReifiedHeaders)
