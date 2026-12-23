{-# LANGUAGE DependentTypes #-}
module Main where

import Control.Exception (SomeException, evaluate, try)
import Data.Type.Equality ((:~:)(Refl))
import NativeExistentialCallCaseProv (Nat(..), Choice(..), Package(..), seal (..), advance (..))

law :: forall {xs} (x :: Nat). foreach (c :: Choice xs) ->
       seal (Next c :: Choice (x : xs)) :~: (advance (seal c) :: Package (x : xs))
law c = case seal c of
  Box _ _ -> Refl

bottomBit :: Bool
bottomBit = error "bit"
{-# NOINLINE bottomBit #-}

lazyPayload :: Choice [Z, S Z]
lazyPayload = Next (First bottomBit)

bottomTail :: Choice [Z, S Z]
bottomTail = Next (error "membership tail")

main :: IO ()
main = do
  case law @Z lazyPayload of Refl -> putStrLn "ignored payload"
  print (const True (law @Z bottomTail))
  forced <- try (evaluate (case law @Z bottomTail of Refl -> ())) :: IO (Either SomeException ())
  case forced of
    Left _ -> putStrLn "forced scrutinee"
    Right _ -> fail "the proof skipped the scrutinee"
