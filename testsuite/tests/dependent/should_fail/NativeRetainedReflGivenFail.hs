{-# LANGUAGE DependentTypes #-}
module NativeRetainedReflGivenFail where

import Data.Type.Equality ((:~:) (Refl))

data B = T | F

data K = KA | KB B

data Box (k :: K) where
  Box :: Box k

needsKA :: Box KA -> Int
needsKA Box = 0

needsKBT :: Box (KB T) -> Int
needsKBT Box = 0

data ViewKB (k :: K) where
  ViewKB :: foreach (b :: B) -> k :~: KB b -> ViewKB k

viewKB :: foreach (k :: K) -> Maybe (ViewKB k)
viewKB (KB b) = Just (ViewKB b Refl)
viewKB KA = Nothing

-- The Given 'k ~ KB b' does not give 'k ~ KA'.
wrongHead :: foreach (k :: K) -> Box k -> Int
wrongHead k bx = case viewKB k of
  Just (ViewKB _ Refl) -> needsKA bx
  Nothing -> 1

-- The Given 'k ~ KB b' does not give 'b ~ T'.
wrongField :: foreach (k :: K) -> Box k -> Int
wrongField k bx = case viewKB k of
  Just (ViewKB _ Refl) -> needsKBT bx
  Nothing -> 1

data BP (b :: B) = BP

fieldOf :: Box (KB b) -> BP b
fieldOf Box = BP

useBP :: BP b -> Int
useBP BP = 0

-- The retained field 'b' cannot escape its case alternative through
-- the type of the case expression.
escape :: foreach (k :: K) -> Box k -> Int
escape k bx = useBP (case viewKB k of
  Just (ViewKB _ Refl) -> fieldOf bx
  Nothing -> BP)
