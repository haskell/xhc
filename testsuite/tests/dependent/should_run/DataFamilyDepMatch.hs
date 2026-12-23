{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE TypeFamilies #-}
module Main where

import Data.Kind (Type)
import Data.Type.Equality ((:~:)(..))

data family DF a
data instance DF Bool = DFT | DFF
data instance DF (a, b) = DFPair a b

type family G (x :: DF Bool) :: Type where
  G DFT = Int
  G DFF = Bool

type family PairRes (p :: DF (Bool, Int)) :: Type where
  PairRes (DFPair True _)  = Int
  PairRes (DFPair False _) = String

-- 1. Multi-argument dependent equations on a data family.
pick :: foreach (x :: DF Bool) -> G x -> String
pick DFT n = show (n + 1)
pick DFF b = show (not b)

-- 2. Single-argument dependent result on a data family.
makeVal :: foreach (x :: DF Bool) -> G x
makeVal DFT = 42
makeVal DFF = True

-- 3. Explicit case on a retained data-family value refining both a captured
--    variable and an explicit equality proof.
explicitCase :: foreach (x :: DF Bool) -> G x -> String
explicitCase x v = case x of
  DFT -> case (Refl :: x :~: DFT) of Refl -> show (v + 10)
  DFF -> case (Refl :: x :~: DFF) of Refl -> show (not v)

-- 4. Guarded dependent case branch on a data family.
guardedPick :: foreach (x :: DF Bool) -> G x -> String
guardedPick x v = case x of
  DFT | v > 0     -> "pos:" ++ show v
      | otherwise -> "nonpos:" ++ show v
  DFF -> show v

-- 5. Parameterized data family with fields.
showPair :: foreach (p :: DF (Bool, Int)) -> PairRes p -> String
showPair (DFPair b k) r = case b of
  True  -> show (k + r)
  False -> r ++ ":" ++ show k

main :: IO ()
main = do
  putStrLn (pick DFT 5)
  putStrLn (pick DFF False)
  print (makeVal DFT)
  print (makeVal DFF)
  putStrLn (explicitCase DFT 7)
  putStrLn (explicitCase DFF True)
  putStrLn (guardedPick DFT 3)
  putStrLn (guardedPick DFT (-1))
  putStrLn (guardedPick DFF False)
  putStrLn (showPair (DFPair True 10) 5)
  putStrLn (showPair (DFPair False 9) "ok")
