{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeOperators #-}
module Main where

import Data.Char (toUpper)
import Data.Type.Equality ((:~:) (Refl))
import UnpackRetainedRecordDefs

matchPuns :: Rec -> Int
matchPuns (MkRec { rlen, rvec, rcount }) = natToInt rlen + vlen rvec + rcount

matchWild :: Rec -> Int
matchWild (MkRec {..}) = natToInt rlen + vlen rvec + rcount + fst rpair + rauto

matchOmit :: Rec -> Int
matchOmit (MkRec { rcount = c }) = c

clientZipRec :: foreach (r :: Rec) -> Vec (rlen r) Char -> String
clientZipRec (MkRec _ v c _ _ _) w = show (sameLenZip v w) ++ ":" ++ show c

clientCaseRec :: foreach (r :: Rec) -> Vec (rlen r) Char -> String
clientCaseRec r w = case r of
  MkRec _ v c pr _ a -> show (sameLenZip v w) ++ ":" ++ show (c + fst pr + a)

main :: IO ()
main = do
  let r0 = MkRec
        { rlen   = S (S Z)
        , rvec   = 'a' :> 'b' :> VNil
        , rcount = 10
        , rpair  = (3, True)
        , runit  = ()
        , rauto  = 7
        }
  print (vlen (rvec r0), vlen r0.rvec, natToInt r0.rlen, r0.rcount + fst r0.rpair + r0.rauto)
  print (matchPuns r0, matchWild r0, matchOmit r0, matchNested r0)

  putStrLn (zipWithRec r0 r0.rvec)
  putStrLn (caseRec r0 r0.rvec)
  putStrLn (clientZipRec r0 r0.rvec)
  putStrLn (clientCaseRec r0 r0.rvec)

  let r1 = r0 { rcount = 99, rauto = 1 }
      r2 = r0 { rvec = mapVec toUpper r0.rvec }
      r3 = r0 { rlen = S Z, rvec = 'z' :> VNil, rcount = 5 }
  print (r1.rcount + r1.rauto, vecToList r1.rvec, vecToList r2.rvec, r2.rcount,
         natToInt r3.rlen, vecToList r3.rvec, r3.rcount, fst r3.rpair)

  let o = MkOuter 42 r0
      letDotLen = let inner = o.oInner in vlen inner.rvec
  print (letDotLen, vlen o.oInner.rvec, o.oInner.rcount)

  let c0 = MkCols (S (S Z)) ('x' :> 'y' :> VNil) 7
      c1 = c0 { cvec = mapVec toUpper (cvec c0) }
      c2 = c0 { cvec = mapVec (== 'x') (cvec c0) } :: Cols Bool
      c3 = c0 { clen = clen c0 }
  print (vecToList (cvec c1), ctag c1, vecToList (cvec c2), ctag c2, vecToList (cvec c3), ctag c3)

  let ma  = MA (S Z) ('m' :> VNil)
      mb  = MB (S (S Z)) ('p' :> 'q' :> VNil) 11 (2, False)
      mc  = MC (S Z) ('r' :> VNil) 55
      ma1 = ma { mvec = mapVec toUpper ma.mvec }
      mb1 = mb { mvec = mapVec toUpper mb.mvec, mcount = 22 }
      mb2 = mb { mlen = S Z, mvec = 'k' :> VNil }
  print (vecToList ma1.mvec, vecToList mb1.mvec, mb1.mcount, fst mb1.mpair,
         vecToList mb2.mvec, mb2.mcount)
  putStrLn (zipMulti ma ma.mvec ++ "|" ++ zipMulti mb mb.mvec ++ "|" ++ zipMulti mc mc.mvec)

  let er = MkEqRec (S Z) ('e' :> VNil) (Refl :: Int :~: Int) 33
      (s1, n1, k1) = useEqRec er (77 :: Int)
  print (s1, n1, k1, vecToList er.eqVec, er.eqCount)
