{-# LANGUAGE LogicalTypes, MagicHash #-}
module LogicalContainerValidators (validateBits, validateMap, validateSet, validateIntMap, validateIntSet) where

import qualified Data.IntMap.Internal as IntMap
import qualified Data.IntSet.Internal as IntSet
import Data.IntSet.Internal.IntTreeCommons (Prefix(..))
import qualified Data.Map.Internal as Map
import qualified Data.Set.Internal as Set
import GHC.Exts (Int(I#), Word(W#))
import GHC.TerminationMode (L)

-- Keep traversal in a programmatic call. Pass the checked tree to the
-- continuation on success. Each leaf and recursive child must be finite.
validateBits :: [Bool] -> ([Bool] %L -> Bool) -> Bool
validateBits input done = case input of
  [] -> done []
  bit : rest -> case bit of
    False -> validateBits rest (\bits -> done ((:) False bits))
    True  -> validateBits rest (\bits -> done ((:) True bits))

validateMap :: Map.Map Bool [Bool] -> (Map.Map Bool [Bool] %L -> Bool) -> Bool
validateMap input done = case input of
  Map.Tip -> done Map.Tip
  Map.Bin (I# size) key bits l r -> case key of
    False -> validateBits bits (\bs ->
      validateMap l (\left -> validateMap r (\right ->
        done (Map.Bin (I# size) False bs left right))))
    True -> validateBits bits (\bs ->
      validateMap l (\left -> validateMap r (\right ->
        done (Map.Bin (I# size) True bs left right))))

validateSet :: Set.Set [Bool] -> (Set.Set [Bool] %L -> Bool) -> Bool
validateSet input done = case input of
  Set.Tip -> done Set.Tip
  Set.Bin (I# size) bits l r -> validateBits bits (\bs ->
    validateSet l (\left -> validateSet r (\right -> done (Set.Bin (I# size) bs left right))))

validateIntMap :: IntMap.IntMap [Bool] -> (IntMap.IntMap [Bool] %L -> Bool) -> Bool
validateIntMap input done = case input of
  IntMap.Nil -> done IntMap.Nil
  IntMap.Tip (I# key) payload -> validateBits payload (\bs -> done (IntMap.Tip (I# key) bs))
  IntMap.Bin (Prefix (I# prefix)) l r -> validateIntMap l (\left ->
    validateIntMap r (\right -> done (IntMap.Bin (Prefix (I# prefix)) left right)))

validateIntSet :: IntSet.IntSet -> (IntSet.IntSet %L -> Bool) -> Bool
validateIntSet input done = case input of
  IntSet.Nil -> done IntSet.Nil
  IntSet.Tip (I# key) (W# bits) -> done (IntSet.Tip (I# key) (W# bits))
  IntSet.Bin (Prefix (I# prefix)) l r -> validateIntSet l (\left ->
    validateIntSet r (\right -> done (IntSet.Bin (Prefix (I# prefix)) left right)))
