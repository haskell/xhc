{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE GADTs #-}

module Main (main) where

import Control.Exception (ErrorCall, displayException, evaluate, try)

data Nat = Zero | Succ Nat

data Witness n where
    Any :: Witness n
    Suffix :: Witness n
    OnlyZero :: Witness Zero

{-# NOINLINE witnessFirst #-}
witnessFirst :: foreach (n :: Nat) -> Witness n -> Bool
witnessFirst _ Any = True
witnessFirst Zero Suffix = False
witnessFirst (Succ _) Suffix = True
witnessFirst _ OnlyZero = False

observe :: String -> Bool -> IO ()
observe name value = do
    result <- try (evaluate value) :: IO (Either ErrorCall Bool)
    putStrLn (name ++ " " ++ either (takeWhile (/= '\n') . displayException) show result)

main :: IO ()
main = do
    let ~n = error "count-bottom" :: Nat
    observe "leading" (witnessFirst n Any)
    observe "reached suffix" (witnessFirst n Suffix)
    observe "discarded" (const True (witnessFirst n (error "witness-bottom")))
    observe "first match" (witnessFirst Zero Any)
    observe "defined suffix" (witnessFirst (Succ Zero) Suffix)
