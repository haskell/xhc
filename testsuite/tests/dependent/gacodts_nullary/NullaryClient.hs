module Main (main) where

import NullaryProvider

main :: IO ()
main = print (hd ones, hd (tl ones), hd (tl twos), hd bottomTail, ordinary True)
