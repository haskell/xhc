{-# LANGUAGE DependentTypes, LambdaCase, NoListTuplePuns, TypeFamilies #-}
module Main (main) where

import Data.IORef (newIORef, readIORef)
import Data.Type.Equality ((:~:)(Refl))
import GHC.Tuple (Tuple2, Unit)
import GHC.TypeNats (Nat)
import NativePromotedSugarTerms (observeTerms)

-- Check both the expansion and a concrete result for each direct form.
type Choice = if False then False else True
type LeftSection = (True :) [False]
type RightSection = (+ 1) (2 :: Nat)
type Case = (\case { True -> False; False -> True }) False
type Cases = (\cases { True x -> x; False _ -> False }) True True

checkIf :: Tuple2 (Choice :~: (case False of { True -> False; False -> True }))
                  (Choice :~: True)
checkIf = (Refl, Refl)

type family Stuck :: Bool

lazyIf :: (if False then Stuck else True) :~: True
lazyIf = Refl

checkLeft :: Tuple2 (LeftSection :~: ((\x -> True : x) [False]))
                    (LeftSection :~: [True,False])
checkLeft = (Refl, Refl)

checkRight :: Tuple2 (RightSection :~: ((\x -> x + 1) (2 :: Nat)))
                     (RightSection :~: 3)
checkRight = (Refl, Refl)

checkCase :: Tuple2 (Case :~: ((\b -> case b of { True -> False; False -> True }) False))
                    (Case :~: True)
checkCase = (Refl, Refl)

checkCases :: Tuple2 (Cases :~: ((\b x -> case b of { True -> x; False -> False }) True True))
                     (Cases :~: True)
checkCases = (Refl, Refl)

-- A wildcard in a later column leaves that argument uninspected.
lazyCases :: ((\cases { False _ -> True; _ False -> False; _ True -> False })
              False Stuck) :~: True
lazyCases = Refl

-- A retained input selects the result type in both equations.
choose :: foreach (b :: Bool) -> (if b then Int else Char)
choose True  = 7
choose False = 'q'

main :: IO Unit
main = case (checkIf, lazyIf, checkLeft, checkRight, checkCase, checkCases, lazyCases) of
  ( (Refl, Refl), Refl, (Refl, Refl), (Refl, Refl)
    , (Refl, Refl), (Refl, Refl), Refl ) -> do
    flag <- newIORef False >>= readIORef
    print (observeTerms flag, (choose True, choose False))
