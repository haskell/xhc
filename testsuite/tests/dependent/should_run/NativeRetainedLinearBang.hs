{-# LANGUAGE BangPatterns, DependentTypes, LinearTypes #-}
module Main where

import Control.Exception (SomeException, displayException, evaluate, try)
import Data.List (isInfixOf)
import Data.Type.Equality ((:~:)(Refl))
import NativeRetainedLinearBangProvider

withErased :: foreach (d :: Nat) (e :: Wrapped (Bounds (Succ d) Zero)) (flag %1 :: Bool) -> (Bool, e :~: e, flag :~: flag)
withErased _ (Wrap A) !flag = (flag, Refl, Refl)
withErased _ (Wrap _) flag = (flag, Refl, Refl)
withErased _ Other flag = (flag, Refl, Refl)

viaCall :: foreach (d :: Nat) (e :: Wrapped (Bounds (Succ d) Zero)) (flag %1 :: Bool) -> (Bool, flag :~: flag)
viaCall _ (Wrap A) flag = consume flag
viaCall _ (Wrap _) flag = consume flag
viaCall _ Other flag = consume flag

lazyFallback :: Bool -> foreach (d :: Nat) (e :: Fork (Bounds (Succ d) Zero)) (b %1 :: Bool) -> (Bool, e :~: e, b :~: b)
lazyFallback _ _ (LeftChoice A) b = (b, Refl, Refl)
lazyFallback _ _ (RightChoice A) b = (b, Refl, Refl)
lazyFallback _ _ (LeftChoice _) b = (b, Refl, Refl)
lazyFallback _ _ (RightChoice _) b = (b, Refl, Refl)
lazyFallback _ _ Neither b = (b, Refl, Refl)

strictFallback :: Bool -> foreach (d :: Nat) (e :: Fork (Bounds (Succ d) Zero)) (b %1 :: Bool) -> (Bool, e :~: e, b :~: b)
strictFallback _ _ (LeftChoice A) b = (b, Refl, Refl)
strictFallback _ _ (RightChoice A) b = (b, Refl, Refl)
strictFallback !_ _ (LeftChoice _) b = (b, Refl, Refl)
strictFallback _ _ (RightChoice _) b = (b, Refl, Refl)
strictFallback _ _ Neither b = (b, Refl, Refl)

strictSelected :: Bool -> foreach (d :: Nat) (e :: Fork (Bounds (Succ d) Zero)) (b %1 :: Bool) -> (Bool, e :~: e, b :~: b)
strictSelected _ _ (LeftChoice A) b = (b, Refl, Refl)
strictSelected _ _ (RightChoice A) b = (b, Refl, Refl)
strictSelected !_ _ (LeftChoice B) b = (b, Refl, Refl)
strictSelected _ _ (RightChoice B) b = (b, Refl, Refl)
strictSelected _ _ Neither b = (b, Refl, Refl)

observe :: String -> a -> IO ()
observe tag expression = do
  result <- try (evaluate (expression `seq` ())) :: IO (Either SomeException ())
  case result of
    Right () -> putStrLn (tag ++ " returned")
    Left err
      | "linear-bottom" `isInfixOf` displayException err -> putStrLn (tag ++ " flag")
      | otherwise -> fail (tag ++ ": " ++ displayException err)

main :: IO ()
main = do
  let flag = error "linear-bottom" :: Bool
  observe "fresh binder partial" (withErased Zero (Wrap A))
  observe "fresh binder A" (withErased Zero (Wrap A) flag)
  observe "fresh binder B" (withErased Zero (Wrap B) flag)
  observe "fresh binder B field" (case withErased Zero (Wrap B) flag of (b, _, _) -> b)
  observe "lazy retained call" (viaCall Zero (Wrap A) flag)
  observe "lazy fallback" (lazyFallback flag Zero (LeftChoice B) True)
  observe "shared fallback left A" (strictFallback flag Zero (LeftChoice A) True)
  observe "shared fallback right A" (strictFallback flag Zero (RightChoice A) True)
  observe "shared fallback partial" (strictFallback flag Zero (LeftChoice B))
  observe "shared fallback left B" (strictFallback flag Zero (LeftChoice B) True)
  observe "shared fallback right B" (strictFallback flag Zero (RightChoice B) True)
  observe "shared fallback neither" (strictFallback flag Zero Neither True)
  observe "shared fallback finite" (strictFallback True Zero Neither True)
  observe "complete suffix left A" (strictSelected flag Zero (LeftChoice A) True)
  observe "complete suffix left B" (strictSelected flag Zero (LeftChoice B) True)
  observe "complete suffix right B" (strictSelected flag Zero (RightChoice B) True)
  observe "complete suffix neither" (strictSelected flag Zero Neither True)
