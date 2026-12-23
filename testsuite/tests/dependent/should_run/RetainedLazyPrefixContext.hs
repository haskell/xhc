{-# LANGUAGE DependentTypes, Strict #-}
module Main where

prefix :: Int -> foreach (b :: Bool) -> (b ~ b) => Int -> Int
prefix ~_ ~b result = result

unused :: Bool -> Int
unused ~b = prefix (error "ordinary prefix was forced") b 7

main :: IO ()
main = print ( unused (error "retained prefix was forced")
             , partial (error "partial application forced the retained prefix")
             , wild (error "retained wildcard was forced") )

partial :: Bool -> Int
partial ~b = (prefix (error "ordinary prefix was forced by partial application") b :: Int -> Int) `seq` 8

wildPrefix :: foreach (b :: Bool) -> (b ~ b) => Int -> Int
wildPrefix ~_ n = n

wild :: Bool -> Int
wild ~b = wildPrefix b 9
