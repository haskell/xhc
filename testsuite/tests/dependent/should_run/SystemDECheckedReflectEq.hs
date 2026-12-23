{-# LANGUAGE DataKinds, NoDependentTypes, TypeApplications #-}
module Main (main) where

import Control.Exception (ErrorCall(..), evaluate, try)
import Data.Type.Equality ((:~:)(Refl))
import SystemDECheckedReflectProvider
  ( Nat(..), Vec(..), first, fromMatch, step, composed, liftApplication
  , projectedArgument, projectedHead
  , shared, retainedExample, retainedDemand, programRefl
  , HeaderAt(..), ReverseHeaderAt(..), checkedFrame, checkedReverseFrame
  )

reflectEq :: Bool -> Bool
reflectEq = not

main :: IO ()
main = do
  let xs = (42 :: Int) :> VNil
  demand <- try (evaluate (first (fromMatch @('S 'Z) (error "outer witness") xs)))
  print (first (step @'Z xs), reflectEq True, first (fromMatch @('S 'Z) Refl xs), isError demand)
  firstWitness <- try (evaluate (composed (error "first witness" :: Int :~: Int) Refl (41 :: Int)))
  secondWitness <- try (evaluate (composed Refl (error "second witness" :: Int :~: Int) (41 :: Int)))
  print (composed Refl Refl (41 :: Int), isError firstWitness, isError secondWitness)
  missing <- try (evaluate (shared (error "outer witness" :: Int :~: Int) 7))
  print (shared Refl (7 :: Int), isError missing)
  let present y = case y of Just _ -> True; Nothing -> False
      payload = Just (error "unused element" :: Int)
  badHead <- try (evaluate (present (liftApplication (error "head" :: Maybe :~: Maybe) Refl payload)))
  badArg <- try (evaluate (present (liftApplication Refl (error "argument" :: Int :~: Int) payload)))
  print (present (liftApplication Refl Refl payload), isError badHead, isError badArg)
  let app = Refl :: Maybe Bool :~: Maybe Bool
      missingApp = error "application proof" :: Maybe Bool :~: Maybe Bool
  badProjection <- try (evaluate (projectedArgument missingApp True))
  print (projectedArgument app True, present (projectedHead app payload), failsWith "application proof" badProjection)
  retainedWitness <- try (evaluate (first retainedDemand))
  let demanded = case retainedWitness of
        Left (ErrorCall message) -> message == "retained proof"
        Right _ -> False
  print (retainedExample, demanded)
  print (programRefl (error "unused programmatic index") 43)
  let packet = Frame True :: HeaderAt 'False
  leftPacket <- try (evaluate (checkedFrame (error "first header") packet))
  rightPacket <- try (evaluate (checkedFrame packet (error "second header")))
  print (checkedFrame packet packet, checkedReverseFrame (ReverseFrame True :: ReverseHeaderAt 'False),
         failsWith "first header" leftPacket, failsWith "second header" rightPacket)
  where
    isError :: Either ErrorCall a -> Bool
    isError (Left _) = True
    isError (Right _) = False

    failsWith :: String -> Either ErrorCall a -> Bool
    failsWith expected (Left (ErrorCall actual)) = expected == actual
    failsWith _ (Right _) = False
