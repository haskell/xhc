{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE Strict #-}

-- Under -XStrict, unannotated newtype patterns are strict and refine the
-- retained index; explicit tilde patterns stay lazy and non-refining.
module Main where

import Control.Exception (SomeException, evaluate, try)
import Data.Proxy (Proxy (..))

data Nat = Zero | Succ Nat

toInt :: Nat -> Int
toInt Zero = 0
toInt (Succ n) = 1 + toInt n

newtype Wrap = MkWrap Nat

useWrap :: foreach (n :: Nat) -> Proxy ('MkWrap n) -> Int
useWrap n Proxy = 30 + toInt n

strictRefine :: foreach (w :: Wrap) -> Proxy w -> Int
strictRefine (MkWrap n) p = useWrap n p

strictCaseRefine :: foreach (w :: Wrap) -> Proxy w -> Int
strictCaseRefine w p = case w of
  MkWrap n -> useWrap n p

strictLazyTilde :: foreach (w :: Wrap) -> Proxy w -> Int
strictLazyTilde ~(MkWrap _) _ = 42

expectBoom :: String -> Int -> IO ()
expectBoom label ~val = do
  r <- try (evaluate val) :: IO (Either SomeException Int)
  case r of
    Left _  -> putStrLn (label ++ ": strict")
    Right v -> error (label ++ ": expected exception, got " ++ show v)

main :: IO ()
main = do
  let ~bot = undefined :: Wrap
  print (strictRefine (MkWrap (Succ Zero)) Proxy)
  print (strictCaseRefine (MkWrap (Succ (Succ Zero))) Proxy)
  print (strictLazyTilde bot Proxy)
  expectBoom "strictRefine" (strictRefine bot Proxy)
  expectBoom "strictCaseRefine" (strictCaseRefine bot Proxy)
