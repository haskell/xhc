{-# LANGUAGE BangPatterns, DependentTypes, RankNTypes #-}
module Main where

import Control.Exception (SomeException, displayException, evaluate, try)
import Data.Kind (Type)
import Data.List (isInfixOf)

data Nat = Zero | Succ Nat
data Choice = A | B

type Shell :: Nat -> Type
data Shell n where
  Box :: (forall a. Show a => a -> Bool) -> (forall a. a -> Bool) -> Choice -> Shell (Succ n)
  End :: Shell (Succ n)

ordinary :: Shell (Succ n) -> Bool
ordinary (Box !_ !_ A) = True
ordinary (Box _ _ B) = False
ordinary End = True

written :: foreach (n :: Nat) (s :: Shell (Succ n)) -> Bool
written n s = case s of
  Box !_ !_ A -> keep n s
  Box _ _ B -> False
  End -> True

keep :: foreach (n :: Nat) (s :: Shell (Succ n)) -> Bool
keep _ _ = True

{-# NOINLINE dictBody #-}
dictBody :: forall a. Show a => a -> Bool
dictBody = error "dictionary selected"

{-# NOINLINE bottom #-}
bottom :: forall a. a -> Bool
bottom = error "polymorphic field forced"

defined :: forall a. a -> Bool
defined _ = True

observe :: String -> Bool -> IO ()
observe tag result = do
  response <- try (evaluate result) :: IO (Either SomeException Bool)
  case response of
    Right _ -> putStrLn (tag ++ " returned")
    Left err
      | "polymorphic field forced" `isInfixOf` displayException err -> putStrLn (tag ++ " forced")
      | otherwise -> fail (tag ++ ": " ++ displayException err)

main :: IO ()
main = do
  observe "direct defined" (ordinary (Box dictBody defined A))
  observe "direct bottom" (ordinary (Box dictBody bottom A))
  observe "lowered defined" (written Zero (Box dictBody defined A))
  observe "lowered bottom A" (written Zero (Box dictBody bottom A))
  observe "lowered bottom B" (written Zero (Box dictBody bottom B))
  observe "lowered end" (written Zero End)
