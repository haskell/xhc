{-# LANGUAGE DependentTypes #-}
module Main (main) where

import Control.Exception (ErrorCall, displayException, evaluate, try)
import Data.List (isPrefixOf)
import Data.Type.Equality ((:~:)(Refl))
import NativeInlinedResultCaseProv

law :: forall {xs} (x :: Nat). foreach (c :: Choice xs) ->
       seal (Next c :: Choice (x : xs)) :~: (advance (seal c) :: Package (x : xs))
law _ = Refl

expect :: String -> Bool -> IO ()
expect label result
  | result = pure ()
  | otherwise = fail label

expectError :: String -> Bool -> IO ()
expectError label expression = do
  result <- try (evaluate expression) :: IO (Either ErrorCall Bool)
  case result of
    Left err -> expect label (label `isPrefixOf` displayException err)
    Right _ -> fail ("expected " ++ label)

bottomPackage :: Package '[Z]
bottomPackage = error "package"
{-# NOINLINE bottomPackage #-}

lazyFields :: Package '[Z]
lazyFields = Box (error "member") (error "payload")
{-# NOINLINE lazyFields #-}

bottomTail :: Choice '[Z, Z]
bottomTail = Next (error "tail")
{-# NOINLINE bottomTail #-}

bottomBit :: Choice '[Z, Z]
bottomBit = Next (First (error "bit"))
{-# NOINLINE bottomBit #-}

main :: IO ()
main = do
  expect "equation" (case law @Z bottomBit of Refl -> True)
  expect "wildcard" (ignorePackage bottomPackage)
  expect "discarded call" (const True (seal bottomTail))
  expectError "package" (forcePackage bottomPackage)
  expect "outer match" (forcePackage lazyFields)
  expectError "payload" (forceField lazyFields)
  expectError "tail" (case seal bottomTail of Box _ _ -> True)
  expect "lazy fields" (case advance lazyFields :: Package '[Z, Z] of
    Box (There _) _ -> True
    _ -> False)
  expect "lazy bit" (case seal bottomBit of Box (There Here) _ -> True; _ -> False)
  expectError "bit" (case seal bottomBit of Box _ (Bit bit) -> bit)
