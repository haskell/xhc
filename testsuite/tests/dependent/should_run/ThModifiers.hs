{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LinearTypes #-}
{-# LANGUAGE Modifiers #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeData #-}
{-# OPTIONS_GHC -Wno-unrecognised-modifiers #-}

module Main where

import Language.Haskell.TH (Con (..), Dec (..), Pat (..), pprint)
import ThModifiersLib

$(quotedDecls)
$(builtDecls)

unMG :: MG -> Int
unMG (MG1 n) = n
unMG (MG2 _) = 9

unMN :: MN -> Int
unMN (MN n) = n

unBuilt :: BuiltMod -> Int
unBuilt (MkBuiltMod n) = n

patFn :: Int -> Int
patFn $(builtModPat) = z + 3

main :: IO ()
main = do
  print (mcVal (MD1 10) + mcVal (MD2 True))
  print (unMG (MG1 20) + unMG (MG2 "hi"))
  print (unMN (MN 30))
  print (mSig mPat)
  print (unBuilt (MkBuiltMod builtVal))
  print (($(quotedLinearLet) :: Int %1 -> Int) 55)
  print ($(quotedModPatExpr) 12)
  print (patFn 10)
  let (summary, ld, lc, lp) = $(inspectModifierAsts)
  putStrLn summary
  putStrLn (case (ld, lc, lp) of (ModifiedD [_] _, ModifiedC [_] _, ModifiedP [_] _) -> "LIFT_OK"; _ -> "LIFT_BAD")
  putStrLn (pprint lc)
  putStrLn (pprint lp)
