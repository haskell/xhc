{-# LANGUAGE DataKinds, DependentTypes, GADTs, ListTuplePuns, LogicalTypes #-}

module Main (main) where

import Control.Exception (ErrorCall, PatternMatchFail, displayException, evaluate, try)
import Data.List (isInfixOf)
import Data.Type.Equality ((:~:) (Refl))
import LogicalIndexedDecisionProvider

position :: forall {t :: Bool} {ts :: [Bool]}. Dec (Member t ts) -> Int
position (No _) = -1
position (Yes proof) = walk proof
  where
    walk :: forall {u :: Bool} {us :: [Bool]}. Member u us -> Int
    walk (Here Refl) = 0
    walk (There p) = 1 + walk p

emptyChoice :: Bool -> Bool
emptyChoice b = case choose b [] of
  Absent -> True
  Present p -> p

nonemptyChoice :: Bool -> Bool
nonemptyChoice b = case choose b (True : []) of
  Absent -> False
  Present p -> p

coverageResult :: forall {b :: Bool}. Choice b '[] -> Bool
coverageResult Absent = False
coverageResult (Present value) = value

main :: IO ()
main = do
  print (emptyChoice (error "unused first column"), nonemptyChoice False, nonemptyChoice True)
  print ( position (find False [])
        , position (find True ((:) True []))
        , position (find False ((:) True ((:) False [])))
        , position (find False ((:) True [])) )
  print (const True (forceEmpty (error "discarded scrutinee")))
  demanded <- try (evaluate (forceEmpty (error "demanded scrutinee"))) :: IO (Either ErrorCall Bool)
  case demanded of
    Left exc | "demanded scrutinee" `isInfixOf` displayException exc -> putStrLn "demanded scrutinee"
    _ -> fail "empty case did not demand its scrutinee"
  reached <- try (evaluate (forceInhabited True)) :: IO (Either PatternMatchFail Bool)
  case reached of
    Left _ -> putStrLn "reachable match failure"
    Right _ -> fail "an inhabited empty case returned"
  print (coverageResult (cover False), coverageResult (cover True))
  print (const True (forceCoverage (error "discarded indexed scrutinee")))
  forced <- try (evaluate (forceCoverage (error "demanded indexed scrutinee"))) :: IO (Either ErrorCall Bool)
  case forced of
    Left exc | "demanded indexed scrutinee" `isInfixOf` displayException exc -> putStrLn "demanded indexed scrutinee"
    _ -> fail "the indexed case did not demand its scrutinee"
