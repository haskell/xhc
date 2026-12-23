-- A call with no retained index must not inspect every suffix of the chain.
module Main (main) where

depth :: Int
depth = 480

main :: IO ()
main = do
  putStrLn
    "{-# LANGUAGE ImpredicativeTypes, RankNTypes #-}\n\
    \module QuickLookOrdinaryChain where\n\
    \\n\
    \choose :: Maybe a -> Maybe a\n\
    \choose x = x\n\
    \\n\
    \test :: Maybe (forall a. a -> a)"
  putStrLn ("test = " ++ concat (replicate depth "choose (") ++ "Just id" ++ replicate depth ')')
