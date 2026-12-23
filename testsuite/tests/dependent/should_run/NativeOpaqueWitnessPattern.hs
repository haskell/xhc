{-# LANGUAGE DependentTypes, GADTs, TypeApplications #-}
module Main (main) where

import Control.Exception (ErrorCall (..), evaluate, try)
import Data.Type.Equality ((:~:) (Refl))
import NativeOpaqueWitnessPatternData

observe :: Capsule b -> Bool
observe capsule = case capsule of
  Capsule (Matched _) Refl _ -> True
  Capsule _ _ _ -> False

requireFalse :: False :~: False -> Bool
requireFalse Refl = True

refineEarlier :: Capsule b -> Bool
refineEarlier capsule = case capsule of
  Capsule (Matched _) _ proof -> requireFalse proof
  Capsule _ _ _ -> False

sameWitness :: forall (w :: Witness False). (w :~: w) -> Bool
sameWitness Refl = True

data Refine (b :: Bool) where
  IsFalse :: Refine False

keepFirst :: Refine b -> Bool -> Capsule b -> Bool
keepFirst IsFalse skip capsule = case capsule of
  Capsule ((w@(Matched _)) :: Witness False) proof _
    | not skip -> sameWitness @w proof
  Capsule _ _ _ -> False

keepLater :: Refine b -> Bool -> Capsule b -> Bool
keepLater IsFalse skip capsule = case capsule of
  Capsule _ _ _ | skip -> False
  Capsule ((w@(Matched _)) :: Witness False) proof _ -> sameWitness @w proof

main :: IO ()
main = do
  let noMatch = Passed
      matched = Matched (error "lazy payload")
      skipped = Capsule noMatch (error "unused proof") Refl
      good = Capsule matched Refl Refl
      bad = Capsule matched (error "matched proof") Refl
      absent = error "witness demanded" :: Witness False
      bottom = Capsule absent Refl Refl
  result <- try (evaluate (observe bad))
  firstBottom <- try (evaluate (keepFirst IsFalse True bottom))
  let forced = case result of
        Left (ErrorCall "matched proof") -> True
        _ -> False
      ordered = case firstBottom of
        Left (ErrorCall "witness demanded") -> True
        _ -> False
  print (observe skipped, observe good, forced, refineEarlier good,
         keepFirst IsFalse False good, keepLater IsFalse False good,
         ordered, keepLater IsFalse True bottom)
