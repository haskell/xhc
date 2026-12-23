{-# LANGUAGE DependentTypes #-}
-- Run the branches of a dependent case whose scope has a type variable with
-- a kind that mentions the scrutinee. See Note [Kind-dependent variables of
-- a dependent case] in GHC.Tc.Gen.Match.
module Main where

data Nat = Z | S Nat

data Tag (n :: Nat) = MkTag

data Q (n :: Nat) (t :: Tag n) = MkQ Int

pick :: foreach (n :: Nat) -> forall (t :: Tag n). Q n t -> Int
pick n @t q = case n of
  Z   -> case (q :: Q Z t) of MkQ k -> k
  S m -> case m of
    Z   -> case (q :: Q n t) of MkQ k -> 10 * k
    S _ -> -1
{-# NOINLINE pick #-}

-- Pass a variable index, so that the type argument's kind needs no cast.
run :: foreach (k :: Nat) -> Int -> Int
run k x = pick k @MkTag (MkQ x)
{-# NOINLINE run #-}

main :: IO ()
main = do
  print (run Z 1)
  print (run (S Z) 2)
  print (run (S (S Z)) 3)
