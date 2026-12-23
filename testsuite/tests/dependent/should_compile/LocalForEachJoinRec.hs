{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
module LocalForEachJoinRec where

data Nat = Z | S Nat

data Vec (n :: Nat) where
  VNil  :: Vec Z
  VCons :: Int -> Vec n -> Vec (S n)

add :: Nat -> Nat -> Nat
add Z     m = m
add (S n) m = S (add n m)

check :: foreach (n :: Nat) -> Maybe (Vec n)
check Z     = Just VNil
check (S n) = case check n of
  Just v  -> Just (VCons 1 v)
  Nothing -> Nothing

{-# NOINLINE getNat #-}
getNat :: Int -> Nat
getNat 0 = Z
getNat _ = S Z

-- | Local helper with non-dependent result calling a local recursive foreach
-- helper in tail position with a non-atomic retained argument.
runOpaque :: [Bool] -> Int -> Either String Int
runOpaque xs k = goSig (getNat k)
  where
    goSig :: foreach (n :: Nat) -> Either String Int
    goSig n = case check n of
      Just v  -> walk n v xs
      Nothing -> Left "bad"

    walk :: foreach (n :: Nat) -> Vec n -> [Bool] -> Either String Int
    walk _ _ [] = Right 0
    walk n v (True : rest) = walk n v rest
    walk n v (False : rest) = case rest of
      [] -> finish n v
      _  -> walk n v rest

    finish :: foreach (n :: Nat) -> Vec n -> Either String Int
    finish _ VNil        = Right 1
    finish _ (VCons m _) = Right m

-- | Local helper with a dependent second argument calling a local recursive
-- foreach helper in tail position with a computed retained argument.
runComputed :: [Bool] -> foreach (a :: Nat) -> foreach (b :: Nat) -> Vec (add a b) -> Either String Int
runComputed xs a b v0 = goPair (add a b) v0
  where
    goPair :: foreach (n :: Nat) -> Vec n -> Either String Int
    goPair n v = case check n of
      Just _  -> walk n v xs
      Nothing -> Left "bad"

    walk :: foreach (n :: Nat) -> Vec n -> [Bool] -> Either String Int
    walk _ _ [] = Right 0
    walk n v (True : rest) = walk n v rest
    walk n v (False : rest) = walk n v rest
