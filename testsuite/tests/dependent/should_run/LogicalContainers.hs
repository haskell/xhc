{-# LANGUAGE LogicalTypes, ScopedTypeVariables #-}
module Main where

import Control.Exception (ErrorCall, evaluate, try)
import Data.List (isPrefixOf)
import qualified Data.IntMap.Lazy as LazyIntMap
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import qualified Data.Map.Internal as RawMap
import qualified Data.Map.Lazy as LazyMap
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import GHC.TerminationMode (L)
import LogicalContainerProvider
import LogicalContainerValidators

-- The wrappers on the logical interface never inspect the runtime operand.
checkBottom :: String -> a -> IO ()
checkBottom message value = do
  result <- try (evaluate value)
  case result of
    Left (err :: ErrorCall) | message `isPrefixOf` show err -> pure ()
    _ -> fail message

check :: String -> Bool -> IO ()
check label ok = if ok then pure () else fail label

hasStoredFields :: Map.Map Bool [Bool] %L -> Bool
hasStoredFields value = case value of
  RawMap.Bin 99 False [True] RawMap.Tip RawMap.Tip -> True
  _ -> False

matchNested :: Maybe Bool -> Bool
matchNested value = case value of
  matched@(Just True) -> reportMaybe matched
  _ -> False

observeVariable :: Bool -> Maybe Bool
observeVariable value = observe value

accepts :: Bool %L -> Bool
accepts b = not b

whole :: Bool -> Bool
whole p = accepts (case p of {False -> False; True -> True})

main :: IO ()
main = do
  check "map" (validateMap (Map.singleton True [False]) reportMap)
  check "lazy map" (validateMap (LazyMap.singleton True [False]) reportMap)
  check "stored map fields" (validateMap (RawMap.Bin 99 False [True] RawMap.Tip RawMap.Tip) hasStoredFields)
  check "set" (validateSet (Set.fromList [[True],[False]]) reportSet)
  check "strict intmap" (validateIntMap (IntMap.fromList [(1,[True]),(5,[False])]) reportIntMap)
  check "lazy intmap" (validateIntMap (LazyIntMap.singleton 1 [False]) reportIntMap)
  check "intset" (validateIntSet (IntSet.fromList [1,2,65,-3]) reportIntSet)
  checkBottom "map element" (validateMap (Map.singleton True [error "map element"]) reportMap)
  checkBottom "set element" (validateSet (Set.singleton [error "set element"]) reportSet)
  checkBottom "strict intmap element" (validateIntMap (IntMap.singleton 1 [error "strict intmap element"]) reportIntMap)
  checkBottom "lazy intmap value" (validateIntMap (LazyIntMap.singleton 1 (error "lazy intmap value")) reportIntMap)
  checkBottom "intset input" (validateIntSet (error "intset input") reportIntSet)
  check "unused map" (const True (validateMap (error "unused map") reportMap))
  check "unused set" (const True (validateSet (error "unused set") reportSet))
  check "unused intmap" (const True (validateIntMap (error "unused intmap") reportIntMap))
  check "unused intset" (const True (validateIntSet (error "unused intset") reportIntSet))
  check "observation skips list contents" (observe (Map.null (Map.singleton True [error "unused observation payload"])) == Just True)
  checkBottom "map observation" (observe (Map.null (error "map observation" :: Map.Map Bool [Bool])))
  checkBottom "ordinary Bool operand" (observeVariable (error "ordinary Bool operand"))
  check "complete nested pattern" (matchNested (Just True))
  checkBottom "nested pattern field" (matchNested (Just (error "nested pattern field")))
  check "unused observation" (const True (observe (error "unused observation")))
  check "direct call with an ordinary case" (whole False && not (whole True))
  putStrLn "logical container checks passed"
