{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RequiredTypeArguments #-}
{-# LANGUAGE TypeAbstractions #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Main where

import PatSynVisForAllLib

getT :: T a -> a
getT (P t x) = x :: t

getBox :: Box Int -> Int
getBox (PB Int x) = x

showSome :: Some -> String
showSome (Ex a v) = show (v :: a)

showSomeB :: Some -> String
showSomeB (ExB a v) = show (v :: a)

getU :: U Int Bool -> (Int, Bool)
getU (Q @Int b (x, y)) = (x, y :: b)

main :: IO ()
main = do
  print (getT (P Int 5))
  putStrLn (getT (P (type String) "ok"))
  print (getBox (PB Int 11))
  putStrLn (showSome (Ex Bool True))
  putStrLn (showSomeB (ExB Int 42))
  print (getU (Q @Int Bool (7, False)))
