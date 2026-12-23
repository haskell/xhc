{-# LANGUAGE DependentTypes #-}
{-# LANGUAGE StrictData #-}
module Main where

import Control.Exception (ErrorCall (..), evaluate, try)
import Data.Kind (Type)

data RetBox (a :: Type) where
  MkRetBox :: foreach (x :: a) -> !Int -> RetBox a

data StrictRetBox (a :: Type) where
  MkStrictRetBox :: foreach (x :: a) -> Int -> StrictRetBox a

{-# NOINLINE mkRet #-}
mkRet :: Bool -> Int -> RetBox Bool
mkRet b n = MkRetBox b n

{-# NOINLINE mkStrictRet #-}
mkStrictRet :: Bool -> Int -> StrictRetBox Bool
mkStrictRet b n = MkStrictRetBox b n

checkBang :: String -> a -> IO ()
checkBang label x = do
  r <- try (evaluate x)
  case r of
    Left (ErrorCall msg) -> putStrLn (label ++ ": " ++ takeWhile (/= '\n') msg)
    Right _              -> putStrLn (label ++ ": LAZY")

main :: IO ()
main = do
  checkBang "direct-bang" (MkRetBox True (error "RET_BANG_FIRED"))
  checkBang "noinline-bang" (mkRet True (error "RET_NOINLINE_FIRED"))
  checkBang "direct-strictdata" (MkStrictRetBox True (error "SD_BANG_FIRED"))
  checkBang "noinline-strictdata" (mkStrictRet True (error "SD_NOINLINE_FIRED"))
  case MkRetBox True 42 of
    MkRetBox b n -> print (if b then n else n + 1)
