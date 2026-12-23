{-# LANGUAGE BangPatterns, DependentTypes #-}
module Main where

import Control.Exception (ErrorCall, displayException, evaluate, try)
import Data.Kind (Type)
import Data.Type.Equality ((:~:) (Refl))

data Nat = Zero | Succ Nat
data Scope = Bounds Nat Nat
data Choice = A | B

data Pair = Pair Bool Choice

type Shell :: Scope -> Type
data Shell s where
  Box :: Pair -> Shell (Bounds d n)
  End :: Shell (Bounds d n)

{-# NOINLINE probe #-}
probe :: foreach (d :: Nat) (s :: Shell (Bounds (Succ d) Zero)) -> (s :~: s) -> Bool
probe _ (Box (Pair _ A)) _ = True
probe _ (Box (Pair True B)) _ = False
probe _ (Box (Pair False B)) _ = True
probe _ End _ = False

observe :: String -> Bool -> IO ()
observe name value = do
  result <- try (evaluate value) :: IO (Either ErrorCall Bool)
  putStrLn (name ++ " " ++ either (takeWhile (/= '\n') . displayException) show result)

main :: IO ()
main = do
  let bottom = error "data-field-bottom" :: Bool
      a, b, goodA, goodB :: Shell (Bounds (Succ Zero) Zero)
      a = Box (Pair bottom A)
      b = Box (Pair bottom B)
      goodA = Box (Pair True A)
      goodB = Box (Pair True B)
  observe "A" (probe Zero a Refl)
  observe "B" (probe Zero b Refl)
  observe "finite A" (probe Zero goodA Refl)
  observe "finite B" (probe Zero goodB Refl)
  observe "end" (probe Zero End Refl)
  observe "discarded" (const True (probe Zero a Refl))
