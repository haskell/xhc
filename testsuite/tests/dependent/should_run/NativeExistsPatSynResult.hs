{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE PatternSynonyms #-}
module Main where

import GHC.Exists (data Pack)
import NativeExistsPatSynResultProv

isEmptyDot :: (exists a. Maybe a) -> Bool
isEmptyDot PEmpty = True
isEmptyDot _      = False

isEmptySyn :: Hidden -> Bool
isEmptySyn REmpty = True
isEmptySyn _      = False

mixedCase :: (exists a. Maybe a) -> Int
mixedCase pkg = case pkg of
  PEmpty -> 0
  Just _ -> 1

concreteSubsumption :: Maybe Int -> Bool
concreteSubsumption PEmpty = True
concreteSubsumption _      = False

getTagged :: (exists a. (a, Int)) -> Int
getTagged (PTagged n) = n

getPairSecond :: (exists a. (a, Int)) -> Int
getPairSecond (PPair _ n) = n

checkView :: (exists a | Maybe a) -> Int
checkView (QView n) = n

checkBarEmpty :: (exists a | Maybe a) -> Bool
checkBarEmpty PBarEmpty = True
checkBarEmpty _         = False

checkBarJust :: (exists a | Maybe a) -> Bool
checkBarJust (PBarJust _) = True
checkBarJust _            = False

checkBarVis :: (exists a | Maybe a) -> Bool
checkBarVis (PBarVis _ _) = True
checkBarVis _             = False

main :: IO ()
main = do
  print (isEmptyDot (Nothing @Int), isEmptyDot (Just True))
  print (isEmptySyn (Nothing @Char), isEmptySyn (Just (1 :: Int)))
  print (mixedCase (Nothing @Int), mixedCase (Just "ok"))
  print (concreteSubsumption Nothing, concreteSubsumption (Just 7))
  print (getTagged (PTagged 42), getPairSecond (PPair "hi" 7))
  print (checkView (Pack @Int Nothing))
  print (checkBarEmpty (Pack @Int Nothing), checkBarEmpty (PBarJust (1 :: Int)))
  print (checkBarJust (PBarJust True), checkBarJust (Pack @Int Nothing))
  print (checkBarVis (PBarVis Int 9), checkBarVis (Pack @Int Nothing))
