{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE PartialTypeSignatures #-}
{-# OPTIONS_GHC -Wno-partial-type-signatures #-}
module NativeLocalWildcardTypeSynonym where

data Nat = Z | S Nat

-- Single and multiple wildcard local synonyms in let and where blocks,
-- including references to sibling local synonyms and retained indices.
inLet :: Int -> Int
inLet x =
  let type T = Int
      type _ = Int
      type _ = T
      inc :: _ -> Int
      inc y = y + x
  in inc 1

inWhere :: Int -> Int
inWhere x = inc x
  where
    type _ = Bool
    type _ = Maybe Int
    -- `_` remains a type wildcard and does not resolve to `Bool`.
    inc :: _ -> Int
    inc y = y + 1

withRetained :: foreach (n :: Nat) -> Int
withRetained n =
  let type _ = n
      type _ = S n
  in 42

inDo :: IO Int
inDo = do
  let type _ = Bool
      type _ = Int
  pure 7
