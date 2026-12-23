{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}

module Main where

import Control.Exception (ErrorCall, evaluate, try)
import Data.Kind (Type)

data Nat = Z | S Nat

data StrictBox (a :: Type) (n :: Nat) = MkSB !a a

data StrictPair (n :: Nat) = MkSP !Int Int

{-# NOINLINE mkStrictBox #-}
mkStrictBox :: forall a. foreach (n :: Nat) -> a -> a -> StrictBox a n
mkStrictBox _ x y = MkSB x y

{-# NOINLINE mkStrictBoxApp #-}
mkStrictBoxApp :: forall a. foreach (n :: Nat) -> (a -> a) -> a -> a -> StrictBox a n
mkStrictBoxApp _ f x y = MkSB (f x) y

{-# NOINLINE mkStrictPair #-}
mkStrictPair :: foreach (n :: Nat) -> Int -> Int -> StrictPair n
mkStrictPair _ x y = MkSP x y

{-# NOINLINE mkStrictPairExpr #-}
mkStrictPairExpr :: foreach (n :: Nat) -> Int -> Int -> StrictPair n
mkStrictPairExpr _ x y = MkSP (x + 1) y

expectBoom :: String -> IO Int -> IO ()
expectBoom label act = do
  r <- try (act >>= evaluate) :: IO (Either ErrorCall Int)
  case r of
    Left _  -> putStrLn (label ++ ": boom")
    Right _ -> error (label ++ ": unexpectedly succeeded")

main :: IO ()
main = do
  expectBoom "box-strict" $
    pure $ case mkStrictBox Z (error "boom1" :: Int) 42 of MkSB _ b -> b
  expectBoom "box-app-strict" $
    pure $ case mkStrictBoxApp Z id (error "boom2" :: Int) 42 of MkSB _ b -> b
  expectBoom "pair-strict" $
    pure $ case mkStrictPair Z (error "boom3") 42 of MkSP _ b -> b
  expectBoom "pair-expr-strict" $
    pure $ case mkStrictPairExpr Z (error "boom4") 42 of MkSP _ b -> b
  let b1 = case mkStrictBox Z (7 :: Int) (error "lazy1") of MkSB a _ -> a
      b2 = case mkStrictBoxApp Z (+ 1) (7 :: Int) (error "lazy2") of MkSB a _ -> a
      p1 = case mkStrictPair Z 10 (error "lazy3") of MkSP a _ -> a
      p2 = case mkStrictPairExpr Z 10 (error "lazy4") of MkSP a _ -> a
  print (b1, b2, p1, p2)
