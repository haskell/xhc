{-# LANGUAGE DependentTypes, LogicalTypes #-}

-- Loops that carry a proof of an indexed premise. SpecConstr and full laziness
-- must keep the logical mode of the proof in each specialised or floated binding.
module Main (main) where

data Nat = Zero | Succ Nat

data Lt (k :: Nat) (n :: Nat) where
  LtZero :: forall (m :: Nat). Lt Zero (Succ m)
  LtSucc :: forall (k :: Nat) (m :: Nat). Lt k m -> Lt (Succ k) (Succ m)

-- The proof does not change in the loop.
same :: forall k n. Lt k n %L -> Int -> Int
same p i = if i == 0 then 0 else 1 + same p (i - 1)

-- The loop matches on the proof twice, so its shape is known at the call.
matched :: forall k n. Lt k n %L -> Int -> Int
matched p i = case p of
  LtZero -> i
  LtSucc _ -> case p of
    LtSucc _ -> if i == 0 then 0 else 2 + matched p (i - 1)

-- The proof grows. The recursion is polymorphic in the indices.
grow :: forall k n. Lt k n %L -> Int -> Int
grow p i = if i == 0 then height p else grow (LtSucc p) (i - 1)

-- Each call has the same closed proof.
closed :: Int -> Int
closed i = if i == 0 then 0 else same (LtSucc LtZero) i + closed (i - 1)

-- Two functions exchange a closed proof.
ping, pong :: forall k n. Lt k n %L -> Int -> Int
ping p i = if i == 0 then height p else pong (LtSucc LtZero) (i - 1)
pong p i = if i == 0 then height p + 10 else ping (LtSucc (LtSucc LtZero)) (i - 1)

height :: forall k n. Lt k n %L -> Int
height p = size p

size :: forall k n. Lt k n -> Int
size LtZero = 0
size (LtSucc p) = 1 + size p

main :: IO ()
main = do
  print (same (LtSucc LtZero) 10, matched (LtSucc LtZero) 3, matched LtZero 3)
  print (grow LtZero 3, grow (LtSucc LtZero) 4)
  print (closed 4)
  print (ping LtZero 0, ping LtZero 3, pong LtZero 3)
