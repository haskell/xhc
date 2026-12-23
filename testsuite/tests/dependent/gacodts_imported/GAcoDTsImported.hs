module Main (main) where

import Direct
import Provider (hd, tl)
import Qualified (fromFacade)

main :: IO ()
main = print (hd (positive True), hd (tl (positive True)), hd (fromFacade False), hd (badTail ()))
